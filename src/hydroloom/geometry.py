"""Functions that read flowline geometry (SPEC G, phase 3).

The geometry is read here, above the kernel boundary; the arrays below it are
coordinates and dense positions (K-1).
"""

from __future__ import annotations

import math
import warnings
from collections.abc import Sequence
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from numpy.typing import NDArray
from scipy.spatial import KDTree  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _identifier_values,
    _join,
    _repeated_ids,
    _route,
    _waterbody_alias_names,
    requires,
)
from hydroloom._kernels import geom, match
from hydroloom.errors import (
    CRSError,
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    _stack_level,
    msg,
)
from hydroloom.index_ids import _byte_rank

__all__ = [
    "index_points_to_lines",
    "index_points_to_waterbodies",
    "make_attribute_topology",
]

# D-10: distances are compared after rounding to this many meters.
_TIE_TOL = 1.0

_LINES = ("LineString", "MultiLineString")


def _is_number(value: Any) -> bool:
    # An int or float, numpy's included; a bool is neither (B-2).
    if isinstance(value, bool | np.bool_):
        return False

    return isinstance(value, int | float | np.integer | np.floating)


def _has_length_axes(crs: Any) -> bool:
    # PROJJSON gives a metre axis as the string "metre" and any other unit as a
    # dict; an angle or scale unit is not a unit of length.
    cs = crs.to_json_dict().get("coordinate_system")
    if not cs:
        return False
    units = [axis["unit"] for axis in cs["axis"]]

    return all(
        u == "metre" or (isinstance(u, dict) and u.get("type") == "LinearUnit")
        for u in units
    )


def _has_length_unit(crs: Any) -> bool:
    # A CRS that is not geographic whose axes carry a unit of length with a
    # known factor to meters: a projected CRS, or an engineering CRS in a unit
    # of length. None is not one, nor is the undefined Cartesian system a
    # GeoPackage written without a CRS reads back with (factor 0).
    if crs is None or crs.is_geographic:
        return False
    if not crs.is_projected and not _has_length_axes(crs):
        return False
    axes = crs.axis_info

    return bool(axes) and float(axes[0].unit_conversion_factor) > 0


def _meters_per_unit(
    crs: Any, *, geographic: str = "crs_geographic", missing: str = "crs_missing"
) -> float:
    """Return the meters in one axis unit of ``crs`` (G-4).

    A geographic CRS raises the ``geographic`` key; none, or one with no axis
    unit of length and a known factor, raises the ``missing`` key. A projected
    CRS, or an engineering CRS whose axes carry a unit of length, converts by
    the factor of that unit (G-2).
    """
    if crs is not None and crs.is_geographic:
        raise CRSError(msg(geographic, crs=crs.name))
    if not _has_length_unit(crs):
        raise CRSError(msg(missing))

    return float(crs.axis_info[0].unit_conversion_factor)


def _endpoints(
    geometry: gpd.GeoSeries,
) -> tuple[
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.float64],
]:
    """Return the start and end coordinates of each line (G-10).

    The start is the first point of the first part and the end the last point
    of the last part; a Z or M value is not read.
    """
    n = len(geometry)
    coords, index = shapely.get_coordinates(geometry.array, return_index=True)
    positions = np.arange(n)
    first = np.searchsorted(index, positions, side="left")
    last = np.searchsorted(index, positions, side="right") - 1

    return (
        coords[first, 0],
        coords[first, 1],
        coords[last, 0],
        coords[last, 1],
    )


def _make_attribute_topology_impl(
    net: pd.DataFrame, *, min_distance: float
) -> pd.DataFrame:
    """Connect each flowline to the starts at its end (make_attribute_topology.md).

    Checks, then the endpoint match, then one row per connection or outlet.
    """
    if not isinstance(net, gpd.GeoDataFrame):
        raise RepresentationError(msg("geometry_required"))

    ids = net["id"]
    geometry = net.geometry

    # G-13, then G-10: the flowlines by id, in input row order.
    blank = (geometry.isna() | geometry.is_empty).to_numpy()
    if blank.any():
        raise HydroloomError(msg("geometry_empty", rows=_join(ids[blank].tolist())))
    wrong = ~geometry.geom_type.isin(_LINES).to_numpy()
    if wrong.any():
        raise HydroloomError(
            msg("geometry_type_invalid", rows=_join(ids[wrong].tolist()))
        )
    if not ids.is_unique:
        raise HydroloomError(msg("lines_id_repeated", rows=_join(_repeated_ids(net))))

    scale = _meters_per_unit(net.crs)

    # Step 3: zero rows give zero rows, typed as id (I-11).
    n = len(net)
    uniques = pd.Index(ids.to_numpy(dtype=object))
    if n == 0:
        empty = pd.Series([], dtype=object)

        return pd.DataFrame({"id": empty, "toid": empty.copy()})

    start_x, start_y, end_x, end_y = _endpoints(geometry)
    indptr, indices = match.match_endpoints(
        end_x,
        end_y,
        start_x,
        start_y,
        min_distance / scale,
        scale,
        _TIE_TOL,
        _byte_rank(uniques),
    )

    # One row per connection; a flowline with none has one row, the outlet (I-5).
    counts = np.diff(indptr)
    rows = np.maximum(counts, 1)
    owner = np.repeat(np.arange(n), rows)
    toid = np.full(len(owner), "", dtype=object)
    toid[counts[owner] > 0] = uniques.to_numpy(dtype=object)[indices]

    return pd.DataFrame(
        {
            "id": pd.Series(uniques.to_numpy(dtype=object)[owner], dtype=object),
            "toid": pd.Series(toid, dtype=object),
        }
    )


@requires(columns=["geom"])
@doc("make_attribute_topology", lines="x")
def make_attribute_topology(
    lines: gpd.GeoDataFrame, *, min_distance: float
) -> pd.DataFrame:
    """Make an attribute topology from line geometry.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import make_attribute_topology
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [1, 2, 3]},
    ...     geometry=[
    ...         LineString([(0, 0), (0, 100)]),
    ...         LineString([(0, 100), (100, 200)]),
    ...         LineString([(0, 100), (-100, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> make_attribute_topology(lines, min_distance=10).to_numpy().tolist()
    [['1', '2'], ['1', '3'], ['2', ''], ['3', '']]
    """
    if not _is_number(min_distance) or math.isnan(min_distance) or min_distance < 0:
        raise HydroloomError(msg("min_distance_invalid"))

    try:
        active = isinstance(lines, gpd.GeoDataFrame) and lines.geometry is not None
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("geometry_required"))

    df, names = _as_hy(lines)
    native = {Representation.HY: _make_attribute_topology_impl}
    out: pd.DataFrame = _route(
        df, make_attribute_topology, native, min_distance=float(min_distance)
    )

    # The caller's name for id; toid keeps its hydroloom name (Signature).
    column = next((c for c, hy in names.items() if hy == "id"), "id")

    return out.rename(columns={"id": column})


# index_points_to_lines -----------------------------------------------------


def _is_whole(value: Any) -> bool:
    # One whole number of 1 or more: an int, or a float with no fraction, as
    # index_points_to_lines.md Preconditions say. A bool is neither, and a
    # numpy integer is not an int (P-1); numpy.float64 is a float.
    if isinstance(value, bool):
        return False
    if isinstance(value, int):
        return value >= 1
    if isinstance(value, float):
        return value.is_integer() and value >= 1

    return False


def _positive(value: Any) -> bool:
    # One number greater than 0; NaN is not (B-2).
    return _is_number(value) and not math.isnan(value) and value > 0


def _positive_python_number(value: Any) -> bool:
    # One int or float greater than 0, as index_points_to_lines.md
    # Preconditions say: not a bool, and not a numpy integer (P-1).
    return (
        isinstance(value, int | float)
        and not isinstance(value, bool)
        and not math.isnan(value)
        and value > 0
    )


def _text_values(values: Sequence[Any]) -> list[str | None]:
    """Return each value as text, ``None`` where missing (I-1).

    A whole number written as a float is its integer's decimal string.
    """
    out: list[str | None] = []
    for value in values:
        if value is None or value is pd.NA:
            out.append(None)
        elif isinstance(value, float | np.floating):
            if math.isnan(value):
                out.append(None)
            elif float(value).is_integer():
                out.append(str(int(value)))
            else:
                out.append(str(value))
        else:
            out.append(str(value))

    return out


def _point_geometry(points: Any) -> gpd.GeoSeries | None:
    if isinstance(points, gpd.GeoSeries):
        return points
    if isinstance(points, gpd.GeoDataFrame):
        try:
            return points.geometry
        except AttributeError:
            return None

    return None


def _has_unit_of_length(crs: Any) -> bool:
    return crs is not None and (
        crs.is_projected or crs.is_geographic or _has_length_axes(crs)
    )


def _search_vertices(
    coords: NDArray[np.float64], index: NDArray[np.int64], step: float | None
) -> tuple[NDArray[np.float64], NDArray[np.int64]]:
    """Return the search vertices and the flowline of each (Algorithm step 3).

    Each segment a to b of length L is split into k = max(1, ceil(L / step))
    equal parts; the vertices a + (b - a) j / k for j = 1 to k - 1 are added
    and the original vertices stay (G-8).
    """
    if step is None or len(coords) < 2:
        return coords, index

    seg = np.flatnonzero(index[:-1] == index[1:])
    a = coords[seg]
    b = coords[seg + 1]
    gap = b - a
    length = np.sqrt(gap[:, 0] * gap[:, 0] + gap[:, 1] * gap[:, 1])
    with np.errstate(divide="ignore", invalid="ignore"):
        k = np.maximum(1, np.ceil(length / step)).astype(np.int64)
    extra = k - 1
    total = int(extra.sum())
    if total == 0:
        return coords, index

    which = np.repeat(np.arange(len(seg)), extra)
    j = np.arange(total) - np.repeat(np.cumsum(extra) - extra, extra) + 1
    added = a[which] + gap[which] * j[:, None] / k[which][:, None]
    all_xy = np.concatenate([coords, added])
    owner = np.concatenate([index, index[seg][which]])

    return all_xy, owner


def _candidate_pairs(
    point_xy: NDArray[np.float64],
    search_xy: NDArray[np.float64],
    owner: NDArray[np.int64],
    radius: float,
    n_lines: int,
) -> tuple[NDArray[np.int64], NDArray[np.int64]]:
    """Return each (point, flowline) pair with a search vertex within the radius.

    The tree finds every vertex at a distance no greater than ``radius``; each
    flowline is kept once per point (Algorithm step 4).
    """
    hits = KDTree(search_xy).query_ball_point(point_xy, r=radius)
    sizes = np.fromiter((len(h) for h in hits), dtype=np.int64, count=len(hits))
    if sizes.sum() == 0:
        empty = np.zeros(0, dtype=np.int64)

        return empty, empty.copy()

    flat = np.concatenate([np.asarray(h, dtype=np.int64) for h in hits])
    point = np.repeat(np.arange(len(hits), dtype=np.int64), sizes)
    key = np.unique(point * n_lines + owner[flat])

    return key // n_lines, key % n_lines


def _boundary_order(
    order: NDArray[np.int64],
    point: NDArray[np.int64],
    rank: NDArray[np.float64],
    first_xy: NDArray[np.float64],
    last_xy: NDArray[np.float64],
    fraction: NDArray[np.float64],
) -> NDArray[np.int64]:
    """Apply the boundary rule of Algorithm step 6 (G-9) to the ranked order.

    Within one point and one rank, a pair whose projection is its flowline's
    last vertex follows immediately the first, in the order given, pair whose
    projection is the first vertex of a flowline starting at the same
    coordinates; several such pairs keep their order. Every other pair keeps
    its place relative to the rest.
    """
    inlet = fraction == 0.0
    outlet = fraction == 1.0
    if not (inlet.any() and outlet.any()):
        return order

    p, r = point[order], rank[order]
    new = np.ones(len(order), dtype=bool)
    new[1:] = (p[1:] != p[:-1]) | (r[1:] != r[:-1])
    group = np.cumsum(new) - 1
    n_groups = int(group[-1]) + 1
    has_inlet = np.bincount(group[inlet[order]], minlength=n_groups) > 0
    has_outlet = np.bincount(group[outlet[order]], minlength=n_groups) > 0
    todo = np.flatnonzero(has_inlet & has_outlet)
    if len(todo) == 0:
        return order

    bounds = np.append(np.flatnonzero(new), len(order))
    result: NDArray[np.int64] = order.copy()
    for g in todo.tolist():
        low, high = int(bounds[g]), int(bounds[g + 1])
        members = order[low:high].tolist()
        inlets = [i for i in members if inlet[i]]
        follows: dict[int, list[int]] = {}
        for i in members:
            if not outlet[i]:
                continue
            for j in inlets:
                if (first_xy[j] == last_xy[i]).all():
                    follows.setdefault(j, []).append(i)
                    break
        if not follows:
            continue
        moved = {i for rows in follows.values() for i in rows}
        placed: list[int] = []
        for i in members:
            if i in moved:
                continue
            placed.append(i)
            placed.extend(follows.get(i, []))
        result[low:high] = placed

    return result


def _index_points_to_lines_impl(
    net: pd.DataFrame,
    *,
    points: Any,
    search_radius: float,
    precision: float | None,
    max_matches: int,
    ids: Sequence[Any] | None,
    aggregate_ids: Sequence[Any] | None,
) -> pd.DataFrame:
    """Index points to flowlines (index_points_to_lines.md Algorithm).

    Checks, the search vertices, the candidate pairs, the projection kernel,
    the ranking, and the measures. The columns are hydroloom names.
    """
    if not isinstance(net, gpd.GeoDataFrame):
        raise RepresentationError(msg("index_lines_geometry_required"))

    line_ids = net["id"]
    geometry = net.geometry

    # G-13, then G-10: the flowlines by id, in input row order.
    bad = (
        geometry.isna() | geometry.is_empty | ~geometry.geom_type.isin(_LINES)
    ).to_numpy()
    if bad.any():
        raise HydroloomError(
            msg("index_lines_geometry_invalid", rows=_join(line_ids[bad].tolist()))
        )

    pts = _point_geometry(points)
    if pts is None:
        # No geometry at all: every position is named (G-13).
        count = len(points) if hasattr(points, "__len__") else 0
        every = [str(i + 1) for i in range(count)]
        raise HydroloomError(msg("points_geometry_invalid", rows=_join(every)))
    n_points = len(pts)
    wrong = (pts.isna() | pts.is_empty | ~pts.geom_type.isin(["Point"])).to_numpy()
    if wrong.any():
        positions = [str(i + 1) for i in np.flatnonzero(wrong).tolist()]
        raise HydroloomError(msg("points_geometry_invalid", rows=_join(positions)))

    # The ids and aggregate_ids checks.
    n_lines = len(net)
    id_text = np.asarray(_text_values(line_ids.tolist()), dtype=object)
    keep_text: NDArray[np.object_] | None = None
    line_key = id_text
    if aggregate_ids is not None:
        if "aggregate_id" not in net.columns:
            raise HydroloomError(msg("aggregate_id_required"))
        given = _text_values(list(aggregate_ids))
        if len(given) != n_points:
            raise HydroloomError(
                msg("aggregate_ids_length", ids=len(given), points=n_points)
            )
        absent = [str(i + 1) for i, v in enumerate(given) if v is None]
        if absent:
            raise HydroloomError(msg("aggregate_ids_missing", rows=_join(absent)))
        keep_text = np.asarray(given, dtype=object)
        line_key = np.asarray(_text_values(net["aggregate_id"].tolist()), dtype=object)
    elif ids is not None:
        given = _text_values(list(ids))
        if len(given) != n_points:
            raise HydroloomError(
                msg("index_ids_length", ids=len(given), points=n_points)
            )
        known = set(id_text.tolist())
        unknown = list(
            dict.fromkeys(
                "NA" if v is None else v for v in given if v is None or v not in known
            )
        )
        if unknown:
            raise HydroloomError(msg("index_ids_unknown", rows=_join(unknown)))
        keep_text = np.asarray(given, dtype=object)
        line_key = id_text

    # G-4, G-5: the points' CRS decides; the flowlines move to it.
    scale = _meters_per_unit(
        pts.crs,
        geographic="points_crs_geographic",
        missing="index_crs_missing",
    )
    if not _has_unit_of_length(net.crs):
        raise CRSError(msg("index_crs_missing"))
    if net.crs != pts.crs:
        warnings.warn(
            msg(
                "lines_crs_transformed",
                lines_crs=net.crs.name,
                points_crs=pts.crs.name,
            ),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )
        geometry = geometry.to_crs(pts.crs)

    if precision is not None and precision > search_radius:
        warnings.warn(
            msg(
                "precision_exceeds_search_radius",
                precision=precision,
                search_radius=search_radius,
            ),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    # Step 3: one line through the parts in stored order.
    coords, index = shapely.get_coordinates(geometry.array, return_index=True)
    index = index.astype(np.int64)
    counts = np.bincount(index, minlength=n_lines).astype(np.int64)
    starts = np.zeros(n_lines + 1, dtype=np.int64)
    np.cumsum(counts, out=starts[1:])
    parts = shapely.get_num_geometries(geometry.array)
    multi = parts > 1
    if multi.any():
        warnings.warn(
            msg("lines_multipart_combined", rows=_join(line_ids[multi].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    columns = ["point_id", "id", "id_measure"]
    measured = {"aggregate_id", "aggregate_id_from_measure"} <= set(net.columns)
    measured = measured and "aggregate_id_to_measure" in net.columns
    if "aggregate_id" in net.columns:
        columns.append("aggregate_id")
    if measured:
        columns.append("aggregate_id_measure")
    columns.append("offset")

    # Steps 2 and 4: the radius and step in CRS units; the candidates.
    point_xy = shapely.get_coordinates(pts.array)
    n_points = len(point_xy)
    step = None if precision is None else precision / scale
    search_xy, owner = _search_vertices(coords, index, step)
    if n_points:
        pair_point, pair_line = _candidate_pairs(
            point_xy, search_xy, owner, search_radius / scale, n_lines
        )
    else:
        pair_point = pair_line = np.zeros(0, dtype=np.int64)
    if keep_text is not None:
        same = line_key[pair_line] == keep_text[pair_point]
        pair_point, pair_line = pair_point[same], pair_line[same]

    # Step 5: the projection onto the original lines.
    size = counts[pair_line]
    line_start = np.zeros(len(size) + 1, dtype=np.int64)
    np.cumsum(size, out=line_start[1:])
    gather = np.repeat(starts[pair_line] - line_start[:-1], size) + np.arange(
        line_start[-1], dtype=np.int64
    )
    distance, fraction = geom.project_point_to_line(
        point_xy[pair_point], coords[gather], line_start
    )
    offset = distance * scale

    # Step 6: rank, byte order, boundary rule, max_matches.
    rank = np.round(offset / _TIE_TOL)
    id_codes, id_uniques = pd.factorize(id_text)
    byte = _byte_rank(id_uniques)[id_codes]
    order = np.lexsort((byte[pair_line], rank, pair_point)).astype(np.int64)
    if len(order):
        order = _boundary_order(
            order,
            pair_point,
            rank,
            coords[starts[pair_line]],
            coords[starts[pair_line + 1] - 1],
            fraction,
        )
    if ids is None and len(order):
        p = pair_point[order]
        first = np.ones(len(order), dtype=bool)
        first[1:] = p[1:] != p[:-1]
        within = np.arange(len(order)) - np.maximum.accumulate(
            np.where(first, np.arange(len(order)), 0)
        )
        order = order[within < max_matches]

    point_row = pair_point[order]
    line_row = pair_line[order]

    # Step 7: the measures.
    row_fraction = fraction[order]
    flat = np.isnan(row_fraction)
    id_measure = np.where(flat, 0.0, 100.0 - 100.0 * np.where(flat, 0.0, row_fraction))
    id_measure = np.clip(id_measure, 0.0, 100.0)
    if flat.any():
        zero = list(dict.fromkeys(line_ids.to_numpy(dtype=object)[line_row[flat]]))
        warnings.warn(
            msg("line_zero_length", rows=_join(zero)),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    out: dict[str, Any] = {
        "point_id": pd.Series([str(v) for v in (point_row + 1).tolist()], dtype=object),
        "id": pd.Series(id_text[line_row], dtype=object),
        "id_measure": pd.Series(id_measure, dtype=np.float64),
    }
    if "aggregate_id" in net.columns:
        aggregate = np.asarray(_text_values(net["aggregate_id"].tolist()), dtype=object)
        out["aggregate_id"] = pd.Series(aggregate[line_row], dtype=object)
    if measured:
        low = net["aggregate_id_from_measure"].to_numpy(dtype=np.float64)[line_row]
        high = net["aggregate_id_to_measure"].to_numpy(dtype=np.float64)[line_row]
        out["aggregate_id_measure"] = pd.Series(
            np.round(low + (high - low) * (id_measure / 100.0), 4), dtype=np.float64
        )
    out["offset"] = pd.Series(offset[order], dtype=np.float64)

    return pd.DataFrame({c: out[c] for c in columns})


@requires(columns=["geom"])
@doc("index_points_to_lines", lines="x")
def index_points_to_lines(
    lines: gpd.GeoDataFrame,
    points: gpd.GeoDataFrame | gpd.GeoSeries,
    *,
    search_radius: float | None = None,
    precision: float | None = None,
    max_matches: int = 1,
    ids: Sequence[Any] | None = None,
    aggregate_ids: Sequence[Any] | None = None,
) -> pd.DataFrame:
    """Index points to lines.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString, Point
    >>> from hydroloom import index_points_to_lines
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [9, 10]},
    ...     geometry=[
    ...         LineString([(100, 100), (100, 0)]),
    ...         LineString([(0, 100), (0, 0)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> points = gpd.GeoDataFrame(
    ...     geometry=[Point(10, 25), Point(60, 50), Point(1000, 1000)], crs=5070
    ... )
    >>> index_points_to_lines(lines, points).to_numpy().tolist()
    [['1', '10', 25.0, 10.0], ['2', '9', 50.0, 40.0]]
    """
    if search_radius is None:
        search_radius = 200.0
    elif not _positive_python_number(search_radius):
        raise HydroloomError(msg("search_radius_invalid"))
    if precision is not None and not _positive_python_number(precision):
        raise HydroloomError(msg("precision_invalid"))
    if not _is_whole(max_matches):
        raise HydroloomError(msg("max_matches_invalid"))
    if ids is not None and aggregate_ids is not None:
        raise HydroloomError(msg("aggregate_ids_with_ids"))

    try:
        active = isinstance(lines, gpd.GeoDataFrame) and lines.geometry is not None
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("index_lines_geometry_required"))

    df, names = _as_hy(lines)
    native = {Representation.HY: _index_points_to_lines_impl}
    out: pd.DataFrame = _route(
        df,
        index_points_to_lines,
        native,
        points=points,
        search_radius=float(search_radius),
        precision=None if precision is None else float(precision),
        max_matches=int(max_matches),
        ids=ids,
        aggregate_ids=aggregate_ids,
    )

    # The caller's names for id and aggregate_id; the measure is the
    # aggregate_id name with _measure appended (Signature).
    id_name = next((c for c, hy in names.items() if hy == "id"), "id")
    renames = {"id": id_name}
    if "aggregate_id" in out.columns:
        aggregate = next(
            (c for c, hy in names.items() if hy == "aggregate_id"), "aggregate_id"
        )
        renames["aggregate_id"] = aggregate
        renames["aggregate_id_measure"] = f"{aggregate}_measure"

    return out.rename(columns=renames)


# index_points_to_waterbodies -----------------------------------------------

_POLYGONS = ("Polygon", "MultiPolygon")
_OUTLET_COLUMNS = ("id", "wbid", "topo_sort")

# A hit of the dwithin predicate is a candidate only (D-10); the radius is
# widened by this fraction so a rounding difference between GEOS and the
# kernel never drops a boundary the kernel puts at the radius. The kernel's
# distance decides.
_WIDEN = 1e-9


def _require_geometry(waterbodies: Any) -> None:
    # G-14: a GeoDataFrame with an active geometry column, whatever its name.
    try:
        active = (
            isinstance(waterbodies, gpd.GeoDataFrame)
            and waterbodies.geometry is not None
        )
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("waterbodies_geometry_required"))


def _waterbody_table(
    waterbodies: Any,
) -> tuple[gpd.GeoSeries, NDArray[np.object_]]:
    """Check the waterbodies and return geometry and identifiers.

    The identifier column is found through the waterbody alias map, not the
    flowline one (RULES B-4), and ingested as ``as_hy`` ingests one (I-2); a
    failure names the waterbodies by position where the identifier is the
    problem and by identifier otherwise (index_points_to_waterbodies.md
    Preconditions).
    """
    _require_geometry(waterbodies)

    aligned = _waterbody_alias_names()
    geometry_name = waterbodies.geometry.name
    found = [
        c
        for c in waterbodies.columns
        if c != geometry_name and str(c).lower() in aligned
    ]
    if not found:
        raise HydroloomError(msg("waterbodies_wbid_required"))
    if len(found) > 1:
        raise HydroloomError(msg("waterbodies_wbid_conflict", columns=_join(found)))

    text = _identifier_values(waterbodies[found[0]], found[0])
    absent = [str(i + 1) for i, v in enumerate(text) if v is None]
    if absent:
        raise HydroloomError(msg("waterbodies_wbid_missing", rows=_join(absent)))
    names = np.asarray(text, dtype=object)

    # G-13, then G-10: the waterbodies by identifier, in input row order.
    geometry = waterbodies.geometry
    bad = (
        geometry.isna() | geometry.is_empty | ~geometry.geom_type.isin(_POLYGONS)
    ).to_numpy()
    if bad.any():
        rows = _join(list(dict.fromkeys(names[bad].tolist())))
        raise HydroloomError(msg("waterbodies_geometry_invalid", rows=rows))
    parts = shapely.get_num_geometries(geometry.array)
    multi = (geometry.geom_type == "MultiPolygon").to_numpy() & (parts > 1)
    if multi.any():
        rows = _join(list(dict.fromkeys(names[multi].tolist())))
        raise HydroloomError(msg("waterbodies_multipart", rows=rows))

    return geometry, names


def _boundary_distances(
    point_xy: NDArray[np.float64],
    pair_point: NDArray[np.int64],
    pair_wb: NDArray[np.int64],
    rings: Any,
    ring_poly: NDArray[np.int64],
    n_wb: int,
) -> NDArray[np.float64]:
    """Return d(p, w) in CRS units for each (point, waterbody) pair (step 5).

    ``project_point_to_line`` runs on each ring of the waterbody's boundary,
    on its original vertices; the pair's distance is the smallest over its
    rings.
    """
    ring_xy, ring_of = shapely.get_coordinates(rings, return_index=True)
    ring_size = np.bincount(ring_of, minlength=len(rings)).astype(np.int64)
    ring_vertex = np.cumsum(ring_size) - ring_size
    ring_count = np.bincount(ring_poly, minlength=n_wb).astype(np.int64)
    ring_first = np.cumsum(ring_count) - ring_count

    # One (point, ring) pair for each ring of each (point, waterbody) pair.
    per_pair = ring_count[pair_wb]
    pair_start = np.cumsum(per_pair) - per_pair
    owner = np.repeat(np.arange(len(pair_wb), dtype=np.int64), per_pair)
    ring_row = ring_first[pair_wb][owner] + (
        np.arange(len(owner), dtype=np.int64) - pair_start[owner]
    )

    size = ring_size[ring_row]
    line_start = np.zeros(len(size) + 1, dtype=np.int64)
    np.cumsum(size, out=line_start[1:])
    gather = np.repeat(ring_vertex[ring_row] - line_start[:-1], size) + np.arange(
        line_start[-1], dtype=np.int64
    )
    distance, _ = geom.project_point_to_line(
        point_xy[pair_point[owner]], ring_xy[gather], line_start
    )

    result: NDArray[np.float64] = np.minimum.reduceat(distance, pair_start)

    return result


def _outlets(flines: pd.DataFrame, target: NDArray[np.object_]) -> list[str | None]:
    """Return the outlet flowline of each target waterbody (Algorithm step 7).

    The flowline with the lowest ``topo_sort`` among those whose ``wbid`` is
    the target, then the first ``id`` in byte order (D-1). A missing target
    or ``wbid`` matches nothing.
    """
    wbid = np.asarray(_text_values(flines["wbid"].tolist()), dtype=object)
    ids = np.asarray(_text_values(flines["id"].tolist()), dtype=object)
    topo = pd.to_numeric(flines["topo_sort"], errors="coerce").to_numpy(
        dtype=np.float64
    )

    reached = {t for t in target.tolist() if t is not None}
    carries = np.array([w in reached for w in wbid.tolist()], dtype=bool)

    # B-1: a flowline that cannot be ranked stops the call.
    unranked = carries & np.isnan(topo)
    if unranked.any():
        rows = _join(list(dict.fromkeys(ids[unranked].tolist())))
        raise HydroloomError(msg("waterbodies_outlet_topo_sort_missing", rows=rows))

    rows_in = np.flatnonzero(carries)
    if len(rows_in) == 0:
        return [None] * len(target)
    id_rank = pd.factorize(ids[rows_in], sort=True)[0].astype(np.int64)
    wb_rank = pd.factorize(wbid[rows_in], sort=True)[0].astype(np.int64)
    order = np.lexsort((id_rank, topo[rows_in], wb_rank))
    head = np.ones(len(order), dtype=bool)
    head[1:] = wb_rank[order][1:] != wb_rank[order][:-1]
    chosen = rows_in[order][head]
    lookup = dict(zip(wbid[chosen].tolist(), ids[chosen].tolist(), strict=True))

    return [lookup.get(t) for t in target.tolist()]


def _index_points_to_waterbodies_impl(
    waterbodies: gpd.GeoDataFrame,
    *,
    points: Any,
    flines: pd.DataFrame | None,
    search_radius: float,
) -> pd.DataFrame:
    """Index points to waterbodies (index_points_to_waterbodies.md Algorithm).

    Checks, the in test, the boundary candidates, the projection kernel, the
    ranking, and the outlet join.
    """
    geometry, names = _waterbody_table(waterbodies)

    pts = _point_geometry(points)
    if pts is None:
        # No geometry at all: every position is named (G-13).
        count = len(points) if hasattr(points, "__len__") else 0
        every = [str(i + 1) for i in range(count)]
        raise HydroloomError(msg("waterbodies_points_invalid", rows=_join(every)))
    wrong = (pts.isna() | pts.is_empty | ~pts.geom_type.isin(["Point"])).to_numpy()
    if wrong.any():
        positions = [str(i + 1) for i in np.flatnonzero(wrong).tolist()]
        raise HydroloomError(msg("waterbodies_points_invalid", rows=_join(positions)))

    fl = None
    if flines is not None:
        fl, _ = _as_hy(flines)
        missing = [c for c in _OUTLET_COLUMNS if c not in fl.columns]
        if missing:
            raise HydroloomError(
                msg("waterbodies_flines_columns_missing", columns=", ".join(missing))
            )

    # G-4, G-5: the points' CRS decides; the waterbodies move to it.
    scale = _meters_per_unit(
        pts.crs,
        geographic="waterbodies_crs_geographic",
        missing="waterbodies_crs_missing",
    )
    if not _has_unit_of_length(geometry.crs):
        raise CRSError(msg("waterbodies_crs_missing"))
    if geometry.crs != pts.crs:
        warnings.warn(
            msg(
                "waterbodies_crs_transformed",
                waterbodies_crs=geometry.crs.name,
                points_crs=pts.crs.name,
            ),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )
        geometry = geometry.to_crs(pts.crs)

    # Step 3: a single-part MULTIPOLYGON is its POLYGON.
    polys = np.empty(len(geometry), dtype=object)
    for i, g in enumerate(geometry.tolist()):
        polys[i] = g.geoms[0] if g.geom_type == "MultiPolygon" else g
    n_wb = len(polys)
    point_xy = shapely.get_coordinates(pts.array)
    n_points = len(point_xy)
    radius = search_radius / scale

    in_wb = np.full(n_points, -1, dtype=np.int64)
    near_wb = np.full(n_points, -1, dtype=np.int64)
    near_dist = np.full(n_points, np.nan, dtype=np.float64)

    if n_wb and n_points:
        where = shapely.points(point_xy)
        byte = pd.factorize(names, sort=True)[0].astype(np.int64)

        # Step 2: in, boundary included; the first in byte order.
        hit_point, hit_wb = shapely.STRtree(polys).query(where, predicate="intersects")
        if len(hit_point):
            order = np.lexsort((byte[hit_wb], hit_point))
            p, w = hit_point[order], hit_wb[order]
            head = np.ones(len(p), dtype=bool)
            head[1:] = p[1:] != p[:-1]
            in_wb[p[head]] = w[head]

        # Step 4: every boundary within the radius; step 5: the kernel.
        rings, ring_poly = shapely.get_rings(polys, return_index=True)
        pair_point, pair_wb = shapely.STRtree(shapely.boundary(polys)).query(
            where, predicate="dwithin", distance=radius * (1 + _WIDEN)
        )
        if len(pair_point):
            distance = _boundary_distances(
                point_xy, pair_point, pair_wb, rings, ring_poly, n_wb
            )
            near = distance <= radius
            pair_point, pair_wb = pair_point[near], pair_wb[near]
            meters = distance[near] * scale

            # Step 6: rank, then identifier byte order.
            if len(pair_point):
                rank = np.round(meters / _TIE_TOL)
                order = np.lexsort((byte[pair_wb], rank, pair_point))
                p = pair_point[order]
                head = np.ones(len(p), dtype=bool)
                head[1:] = p[1:] != p[:-1]
                near_wb[p[head]] = pair_wb[order][head]
                near_dist[p[head]] = meters[order][head]

    # A -1 position reads the last element, None.
    known = np.concatenate([names, np.array([None], dtype=object)])
    near_id = known[near_wb]
    in_id = known[in_wb]

    # Step 8: the columns, under hydroloom names whatever the identifier column
    # is called (B-5).
    out: dict[str, Any] = {
        "near_wbid": pd.Series(near_id, dtype=object),
        "near_wb_dist": pd.Series(near_dist, dtype=np.float64),
        "in_wbid": pd.Series(in_id, dtype=object),
    }
    if fl is not None:
        # Step 7: the point's waterbody, then its outlet flowline.
        target = known[np.where(in_wb >= 0, in_wb, near_wb)]
        outlet = _outlets(fl, target)
        out["wb_outlet_id"] = pd.Series(outlet, dtype=object)

    return pd.DataFrame(out)


@doc("index_points_to_waterbodies")
def index_points_to_waterbodies(
    waterbodies: gpd.GeoDataFrame,
    points: gpd.GeoDataFrame | gpd.GeoSeries,
    flines: pd.DataFrame | None = None,
    *,
    search_radius: float | None = None,
) -> pd.DataFrame:
    """Index points to waterbodies.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Point, box
    >>> from hydroloom import index_points_to_waterbodies
    >>> waterbodies = gpd.GeoDataFrame(
    ...     {"wbid": [10, 9]},
    ...     geometry=[box(0, 0, 100, 100), box(300, 0, 700, 100)],
    ...     crs=5070,
    ... )
    >>> points = gpd.GeoDataFrame(
    ...     geometry=[Point(50, 50), Point(150, 50), Point(1000, 1000)], crs=5070
    ... )
    >>> index_points_to_waterbodies(waterbodies, points).to_numpy().tolist()
    [['10', 50.0, '10'], ['10', 50.0, None], [None, nan, None]]
    """
    if search_radius is None:
        search_radius = 200.0
    elif not _positive(search_radius):
        raise HydroloomError(msg("waterbodies_search_radius_invalid"))

    # The waterbodies are not a network (pattern none, A-4): no registry entry
    # and no route, and they do not go through as_hy. The impl checks their
    # geometry first.
    return _index_points_to_waterbodies_impl(
        waterbodies,
        points=points,
        flines=flines,
        search_radius=float(search_radius),
    )
