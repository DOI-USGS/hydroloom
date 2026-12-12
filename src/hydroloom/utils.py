"""Table utilities that take any table with a geometry column."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import pyproj
import shapely  # type: ignore[import-untyped]
from shapely.geometry import MultiLineString  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _align,
    _as_hy,
    _classify,
    _geometry_name,
    _identifier_values,
    _join,
    _route,
    requires,
)
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg
from hydroloom.geometry import _LINES, _endpoints, _has_length_unit

__all__ = [
    "check_valid",
    "fix_flowdir",
    "get_node",
    "rename_geometry",
    "st_compatibalize",
]


def _active_geometry_name(g: Any) -> Any:
    # The name of the active geometry column, or None for anything that is not
    # a GeoDataFrame with one (rename_geometry.md Preconditions). A
    # GeoDataFrame with no active geometry raises AttributeError in `_hy`'s
    # helper.
    try:
        return _geometry_name(g)
    except AttributeError:
        return None


def _rename_geometry_impl(g: gpd.GeoDataFrame, *, name: Any) -> gpd.GeoDataFrame:
    """Rename the active geometry column (rename_geometry.md steps 2 and 3).

    `rename_geometry` has checked ``g`` and ``name``. GeoDataFrame's own
    rename stops where ``name`` is already a column, the geometry column
    included, so the same-name call returns a copy.
    """
    if name == g.geometry.name:
        return g.copy()

    out: gpd.GeoDataFrame = g.rename_geometry(name)

    return out


@requires(columns=["geom"])
@doc("rename_geometry")
def rename_geometry(g: gpd.GeoDataFrame, *, name: str) -> gpd.GeoDataFrame:
    """Rename geometry.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Point
    >>> from hydroloom import rename_geometry
    >>> g = gpd.GeoDataFrame({"a": [1, 2]}, geometry=[Point(0, 0), Point(1, 1)])
    >>> rename_geometry(g, name="shape").geometry.name
    'shape'
    """
    current = _active_geometry_name(g)
    if current is None:
        raise RepresentationError(msg("rename_geometry_required"))
    if not isinstance(name, str) or name == "":
        raise HydroloomError(msg("geometry_name_invalid"))
    # Names compare as text, case included (rename_geometry.md Definition).
    if name != current and name in g.columns:
        raise HydroloomError(msg("geometry_name_taken", name=name))

    native = {Representation.HY: _rename_geometry_impl}
    out: gpd.GeoDataFrame = _route(g, rename_geometry, native, name=name)

    return out


def _has_crs(crs: Any) -> bool:
    # st_compatibalize.md Definition, "no CRS", as G-4 reads it: None, or a CRS
    # that is not geographic and whose axes carry no unit of length with a
    # known factor to meters, is no CRS. The test of a length unit is the one
    # `_meters_per_unit` makes.
    return crs is not None and (crs.is_geographic or _has_length_unit(crs))


def _st_compatibalize_impl(sf1: gpd.GeoDataFrame, *, sf2: gpd.GeoDataFrame) -> Any:
    """Transform ``sf1`` to the CRS of ``sf2``, then rename (steps 2 to 4).

    ``st_compatibalize`` has checked both tables. Neither table with a CRS, or
    the same CRS on both, keeps the coordinates of ``sf1`` (G-12).
    """
    out = sf1
    if _has_crs(sf1.crs) and sf1.crs != sf2.crs:
        out = sf1.to_crs(sf2.crs)

    return rename_geometry(out, name=sf2.geometry.name)


@requires(columns=["geom"])
@doc("st_compatibalize")
def st_compatibalize(sf1: gpd.GeoDataFrame, sf2: gpd.GeoDataFrame) -> gpd.GeoDataFrame:
    """St compatibalize.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Point
    >>> from hydroloom import st_compatibalize
    >>> sf1 = gpd.GeoDataFrame(
    ...     {"a": [1]}, geometry=[Point(-96, 23)], crs="EPSG:4326"
    ... ).rename_geometry("shape")
    >>> sf2 = gpd.GeoDataFrame({"b": [1]}, geometry=[Point(0, 0)], crs="EPSG:5070")
    >>> out = st_compatibalize(sf1, sf2)
    >>> out.geometry.name, out.crs.to_epsg()
    ('geometry', 5070)
    """
    for label, table in (("sf1", sf1), ("sf2", sf2)):
        if _active_geometry_name(table) is None:
            raise RepresentationError(
                msg("compatibalize_geometry_required", argument=label)
            )

    # One side with a CRS and the other without stops; neither passes (B-1).
    has1, has2 = _has_crs(sf1.crs), _has_crs(sf2.crs)
    if has1 != has2:
        argument, other = ("sf2", "sf1") if has1 else ("sf1", "sf2")
        raise CRSError(msg("compatibalize_crs_missing", argument=argument, other=other))

    # The check `rename_geometry` makes, with text that names sf1 and sf2.
    name = sf2.geometry.name
    if name != sf1.geometry.name and name in sf1.columns:
        raise HydroloomError(msg("compatibalize_geometry_name_taken", name=name))

    native = {Representation.HY: _st_compatibalize_impl}
    out: gpd.GeoDataFrame = _route(sf1, st_compatibalize, native, sf2=sf2)

    return out


def _feature_ids(lines: gpd.GeoDataFrame) -> list[str] | None:
    # The `id` of each feature as text, or None where the table has none
    # (get_node.md Preconditions). A column named `id` is read first; else the
    # column the name alignment reads as `id`, a source alias such as COMID
    # included. A table whose names do not align is read under its own names,
    # so its stop is the geometry stop. Run only where a feature stop names
    # features, never on the success path.
    attrs = [c for c in lines.columns if c != lines.geometry.name]
    # Two attribute columns named `id`: either could be the `id`, so the
    # features are not named (get_node.md Preconditions, RULES B-4).
    if attrs.count("id") > 1:
        raise KeyError(
            msg("column_name_duplicate", columns=_join([c for c in attrs if c == "id"]))
        )
    column: Any = "id" if "id" in attrs else None
    if column is None:
        try:
            names = _align(attrs, {}, warn=False)
        except KeyError:
            return None
        column = next((c for c, name in names.items() if name == "id"), None)
    if column is None:
        return None

    values = lines[column]
    try:
        text = _identifier_values(values, column)
    except (TypeError, HydroloomError):
        text = [None if pd.isna(v) else str(v) for v in values]

    return ["NA" if v is None else v for v in text]


def _get_node_impl(lines: gpd.GeoDataFrame, *, position: str) -> gpd.GeoDataFrame:
    """Return the first or last point of each line (get_node.md steps 2 to 4).

    `get_node` has checked the geometry. The coordinates come from the
    endpoint read `make_attribute_topology` makes: the first point of the
    first part and the last point of the last part, x and y only.
    """
    start_x, start_y, end_x, end_y = _endpoints(lines.geometry)
    x, y = (start_x, start_y) if position == "start" else (end_x, end_y)
    points = gpd.GeoSeries(shapely.points(x, y), index=lines.index, crs=lines.crs)

    return gpd.GeoDataFrame(geometry=points)


def _check_lines(lines: gpd.GeoDataFrame, *, function: str, argument: str) -> None:
    # The geometry checks of get_node.md Preconditions. ``function`` and
    # ``argument`` fill the messages: get_node and lines, or fix_flowdir and
    # the table or fn_list element it reads as the lines.
    if _active_geometry_name(lines) is None:
        raise RepresentationError(
            msg("get_node_geometry_required", function=function, argument=argument)
        )

    geometry = lines.geometry

    # G-13, then G-10: a count of the empty, then each other type once.
    # A table with an `id` names its features by it (RULES B-2); any other
    # input gets the count and the types.
    blank = (geometry.isna() | geometry.is_empty).to_numpy()
    if blank.any():
        ids = _feature_ids(lines)
        if ids is not None:
            rows = ", ".join(pd.unique(np.asarray(ids, dtype=object)[blank]))
            raise HydroloomError(
                msg("get_node_geometry_empty_ids", argument=argument, rows=rows)
            )
        raise HydroloomError(
            msg("get_node_geometry_empty", argument=argument, count=int(blank.sum()))
        )
    wrong = ~geometry.geom_type.isin(_LINES).to_numpy()
    if wrong.any():
        kinds = geometry.geom_type.str.upper().to_numpy()
        ids = _feature_ids(lines)
        if ids is not None:
            rows = ", ".join(
                f"{i} ({k})"
                for i, k in zip(np.asarray(ids)[wrong], kinds[wrong], strict=True)
            )
            raise HydroloomError(
                msg(
                    "get_node_geometry_type_invalid_ids",
                    function=function,
                    argument=argument,
                    rows=rows,
                )
            )
        types = pd.unique(kinds[wrong])
        raise HydroloomError(
            msg(
                "get_node_geometry_type_invalid",
                function=function,
                argument=argument,
                types=", ".join(types),
            )
        )


@requires(columns=["geom"])
@doc("get_node", lines="x")
def get_node(lines: gpd.GeoDataFrame, *, position: str = "end") -> gpd.GeoDataFrame:
    """Get line node.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import get_node
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [1, 2]},
    ...     geometry=[
    ...         LineString([(0, 0), (0, 100)]),
    ...         LineString([(0, 100), (100, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> get_node(lines, position="start").geometry.to_wkt().tolist()
    ['POINT (0 0)', 'POINT (0 100)']
    """
    if isinstance(lines, gpd.GeoSeries):
        # A geometry list alone gives the same points (get_node.md Signature).
        lines = gpd.GeoDataFrame(geometry=lines)
    _check_lines(lines, function="get_node", argument="lines")
    if not isinstance(position, str) or position not in ("start", "end"):
        raise HydroloomError(msg("get_node_position_invalid"))

    native = {Representation.HY: _get_node_impl}
    out: gpd.GeoDataFrame = _route(lines, get_node, native, position=position)

    return out


def _reverse_line(geometry: Any) -> Any:
    # fix_flowdir.md step 4: shapely.reverse reverses the coordinates of each
    # part and keeps the parts in order, so a MULTILINESTRING also takes its
    # parts in reverse order.
    if geometry.geom_type == "MultiLineString":
        return MultiLineString([shapely.reverse(p) for p in reversed(geometry.geoms)])

    return shapely.reverse(geometry)


def _check_direction(
    flowline: gpd.GeoDataFrame,
    features: Any,
    end: str,
    label: Any,
    *,
    argument: str,
    described: str,
) -> gpd.GeoSeries:
    """Keep or reverse a flowline by its ``end`` against ``features`` (steps 2 to 5).

    ``flowline`` is one row. `get_node` makes the geometry checks of the
    flowline and reads the end (step 3); ``features`` is the GeoSeries of the
    features checked against. ``argument`` is how the messages name the
    flowline's table and ``described`` how they name the flowline.
    """
    _check_lines(flowline, function="fix_flowdir", argument=argument)
    point = get_node(flowline, position=end).geometry.iloc[0]

    # Step 2: empty and missing features are dropped; none left stops.
    features = features[~(features.isna() | features.is_empty)]
    if len(features) == 0:
        raise HydroloomError(msg("fix_flowdir_no_neighbor", id=described))

    geometry = flowline.geometry.iloc[0]
    if not shapely.intersects(point, features.to_numpy()).any():
        geometry = _reverse_line(geometry)

    return gpd.GeoSeries(
        [geometry], index=[label], crs=flowline.crs, name=flowline.geometry.name
    )


def _fix_flowdir_impl(df: pd.DataFrame, *, id: Any, index: pd.Index) -> gpd.GeoSeries:
    """Check the flowline ``id`` of a topo or flownetwork frame (steps 1 to 5).

    `fix_flowdir` has checked the pattern. ``index`` is the index of the
    network as given, since `_as_hy` resets it (B-4).
    """
    if not isinstance(id, str):
        raise HydroloomError(msg("fix_flowdir_id_invalid"))
    match = (df["id"] == id).to_numpy()
    if not match.any():
        raise HydroloomError(msg("fix_flowdir_id_invalid"))
    if match.sum() > 1:
        raise RepresentationError(
            msg("needs_one_toid", function="fix_flowdir", rows=id)
        )

    position = int(match.argmax())
    flowline = df.iloc[[position]]
    if _active_geometry_name(df) is None:
        raise RepresentationError(
            msg(
                "get_node_geometry_required", function="fix_flowdir", argument="network"
            )
        )

    # Step 1: the end against the flowline downstream; an outlet's (I-4) start
    # against every flowline upstream.
    downstream = (df["id"] == df["toid"].iloc[position]).to_numpy()
    if downstream.any():
        end, rows = "end", downstream
    else:
        end, rows = "start", (df["toid"] == id).to_numpy()

    return _check_direction(
        flowline,
        df.geometry[rows],
        end,
        index[position],
        argument="network",
        described=f"id {id}",
    )


def _is_geometry_table(table: Any) -> bool:
    return isinstance(table, gpd.GeoDataFrame) and (
        _active_geometry_name(table) is not None
    )


def _fn_list_valid(fn_list: Any) -> bool:
    # fix_flowdir.md Preconditions: a mapping of one flowline, a network in its
    # CRS, and check_end.
    if not isinstance(fn_list, Mapping):
        return False
    flowline: Any = fn_list.get("flowline")
    network: Any = fn_list.get("network")
    end: Any = fn_list.get("check_end")

    return bool(
        _is_geometry_table(flowline)
        and len(flowline) == 1
        and _is_geometry_table(network)
        and flowline.crs == network.crs
        and isinstance(end, str)
        and end in ("start", "end")
    )


@requires(Representation.TOPO, columns=["geom"])
@doc("fix_flowdir")
def fix_flowdir(
    network: gpd.GeoDataFrame | None = None,
    id: str | None = None,
    *,
    fn_list: Mapping[str, Any] | None = None,
) -> gpd.GeoSeries:
    """Fix flowline direction.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import fix_flowdir
    >>> network = gpd.GeoDataFrame(
    ...     {"id": [1, 2], "toid": [2, 0]},
    ...     geometry=[
    ...         LineString([(0, 300), (0, 200)]),
    ...         LineString([(0, 100), (0, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> fix_flowdir(network, "2").to_wkt().tolist()
    ['LINESTRING (0 200, 0 100)']
    """
    if fn_list is not None:
        if not _fn_list_valid(fn_list):
            raise HydroloomError(msg("fix_flowdir_fn_list_invalid"))
        flowline = fn_list["flowline"]

        return _check_direction(
            flowline,
            fn_list["network"].geometry,
            fn_list["check_end"],
            flowline.index[0],
            argument='fn_list["flowline"]',
            described='fn_list["flowline"]',
        )
    if network is None:
        raise HydroloomError(msg("fix_flowdir_input_required"))

    df, _ = _as_hy(network)
    if _classify(df) is Representation.FLOWNETWORK:
        # One row per flowline is the flowline checked; its neighbors may have
        # a row per path, which the test reads as one feature each. `_route`
        # would stop on any repeated id, so the pattern check stops here.
        return _fix_flowdir_impl(df, id=id, index=network.index)

    native = {Representation.TOPO: _fix_flowdir_impl}
    out: gpd.GeoSeries = _route(df, fix_flowdir, native, id=id, index=network.index)

    return out


# The dimension of each simple type, by shapely type id: point 0, line 1,
# linear ring 2 (a line), polygon 3, multipoint 4, multilinestring 5,
# multipolygon 6; a collection (7) takes its parts' (check_valid.md step 3).
_DIMENSION = np.array([0, 1, 1, 2, 0, 1, 2, -1], dtype=np.int64)
_COLLECTION = 7
_EMPTY = {0: "POINT EMPTY", 1: "LINESTRING EMPTY", 2: "POLYGON EMPTY"}
_MULTI = {0: shapely.MultiPoint, 1: shapely.MultiLineString, 2: shapely.MultiPolygon}


def _dimension(geometry: Any) -> int:
    # The dimension of one feature read from its type: -1 for a missing
    # feature and an empty collection, a collection's highest part's at any
    # depth otherwise. An empty geometry counts by its type.
    if geometry is None:
        return -1
    type_id = shapely.get_type_id(geometry)
    if type_id != _COLLECTION:
        return int(_DIMENSION[type_id])

    return max([-1] + [_dimension(part) for part in geometry.geoms])


def _leaves(geometry: Any) -> list[Any]:
    # A collection's or multipart geometry's single parts, at any depth and in
    # stored order.
    if shapely.get_type_id(geometry) in (0, 1, 2, 3):
        return [geometry]

    return [leaf for part in geometry.geoms for leaf in _leaves(part)]


def _keep_dimension(geometry: Any, dimension: int) -> Any:
    # check_valid.md step 3, one feature. A missing feature stays missing.
    if geometry is None:
        return None
    if shapely.get_type_id(geometry) != _COLLECTION:
        if _dimension(geometry) == dimension:
            return geometry

        return shapely.from_wkt(_EMPTY[dimension])
    parts = [
        leaf
        for leaf in _leaves(geometry)
        if _dimension(leaf) == dimension and not leaf.is_empty
    ]
    if not parts:
        return shapely.from_wkt(_EMPTY[dimension])

    return parts[0] if len(parts) == 1 else _MULTI[dimension](parts)


def _dimensions(geometry: Any) -> Any:
    # The dimension of each feature read from its type: -1 for a missing
    # feature and an empty collection. Only a collection needs a loop.
    type_id = shapely.get_type_id(geometry)
    dimension = np.where(type_id >= 0, _DIMENSION[type_id], -1)
    for i in np.flatnonzero(type_id == _COLLECTION):
        dimension[i] = _dimension(geometry[i])

    return dimension


def _check_valid_geometry(
    geometry: Any, crs: Any, out_prj: pyproj.CRS | None
) -> tuple[Any, Any]:
    """Repair an array of shapely geometry (check_valid.md steps 3 to 8).

    ``crs`` is the CRS of ``geometry``, ``out_prj`` the CRS to transform to
    or ``None``. Returns the new geometry array and its CRS.
    """
    # Steps 1 and 2: Z and M go, then each feature GEOS finds invalid, a
    # missing one included, is repaired by the structure method.
    flat = shapely.force_2d(geometry)
    invalid = ~shapely.is_valid(flat)
    out = flat.copy()
    out[invalid] = shapely.make_valid(
        flat[invalid], method="structure", keep_collapsed=True
    )

    # Steps 3 and 4: each feature keeps its own input dimension, read from
    # the features as they came in, not the repair's. A feature with none (an
    # empty collection, a missing feature) is left as it is.
    dimension = _dimensions(flat)
    after = shapely.get_type_id(out)
    redo = (dimension >= 0) & ((after == _COLLECTION) | (_dimensions(out) != dimension))
    for i in np.flatnonzero(redo):
        out[i] = _keep_dimension(out[i], int(dimension[i]))
    polygon = dimension == 2
    out[polygon] = shapely.buffer(out[polygon], 0)

    # Step 5.
    if out_prj is not None:
        out = gpd.GeoSeries(out, crs=crs).to_crs(out_prj).to_numpy()
        crs = out_prj

    # Step 6: simplify at zero tolerance; an empty line comes back with Z.
    out = shapely.force_2d(shapely.simplify(out, 0, preserve_topology=False))

    return out, crs


def _check_valid_impl(
    x: gpd.GeoDataFrame, *, out_prj: pyproj.CRS | None
) -> gpd.GeoDataFrame:
    """Repair the active geometry of a table (check_valid.md steps 3 to 9).

    `check_valid` has checked ``x`` and the CRS; ``out_prj`` is ``None`` where
    the coordinates keep their CRS.
    """
    name = x.geometry.name
    geometry, crs = _check_valid_geometry(x.geometry.to_numpy(), x.crs, out_prj)
    result = x.copy()
    result[name] = gpd.array.from_shapely(geometry, crs=crs)
    if result.crs != crs:
        result = result.set_geometry(name, crs=crs)

    return result


@requires(columns=["geom"])
@doc("check_valid")
def check_valid(
    x: gpd.GeoDataFrame | gpd.GeoSeries, *, out_prj: Any = None
) -> gpd.GeoDataFrame | gpd.GeoSeries:
    """Check and repair geometry.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Polygon
    >>> from hydroloom import check_valid
    >>> bowtie = Polygon([(0, 0), (10, 10), (10, 0), (0, 10)])
    >>> polygons = gpd.GeoSeries([bowtie], crs=5070)
    >>> check_valid(polygons).to_wkt().tolist()
    ['MULTIPOLYGON (((0 0, 0 10, 5 5, 0 0)), ((5 5, 10 10, 10 0, 5 5)))']
    """
    series = isinstance(x, gpd.GeoSeries)
    if not series and (
        not isinstance(x, gpd.GeoDataFrame) or _active_geometry_name(x) is None
    ):
        raise RepresentationError(msg("check_valid_geometry_required"))

    # An out_prj of another CRS than x's needs x to have one, read as
    # st_compatibalize reads it; None is not given.
    target = None
    if out_prj is not None:
        target = pyproj.CRS.from_user_input(out_prj)
        if x.crs is None or target != x.crs:
            if not _has_crs(x.crs):
                raise CRSError(msg("check_valid_crs_missing"))
        else:
            target = None

    if series:
        frame = gpd.GeoDataFrame(
            geometry=gpd.GeoSeries(x.array, index=x.index, crs=x.crs)
        )
        native = {Representation.HY: _check_valid_impl}
        done = _route(frame, check_valid, native, out_prj=target)

        return gpd.GeoSeries(
            done.geometry.array, index=x.index, crs=done.crs, name=x.name
        )

    native = {Representation.HY: _check_valid_impl}
    out: gpd.GeoDataFrame = _route(x, check_valid, native, out_prj=target)

    return out
