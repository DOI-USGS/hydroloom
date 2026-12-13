"""Dissolve polygons by group (dissolve_polygons.md)."""

from __future__ import annotations

import math
from collections.abc import Mapping
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import pyproj
import shapely  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import Representation, _route, requires
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg
from hydroloom.geometry import _meters_per_unit
from hydroloom.utils import _active_geometry_name, _check_valid_geometry, _has_crs

__all__ = ["dissolve_polygons"]

_POLYGONS = ("Polygon", "MultiPolygon")
# Segments per quarter circle of the gap step's buffer (Algorithm, step 6).
_QUAD_SEGS = 30


class _Required:
    # The default of `work_crs`, which has none (SPEC G-5, RULES B-5): omitting
    # it raises `dissolve_work_crs_required`, whose text names EPSG:5070.
    def __repr__(self) -> str:
        return "<required>"


_REQUIRED = _Required()


def _union(parts: Any) -> Any:
    # Algorithm step 4. The coverage union is several times faster on a clean
    # coverage; it is kept only where it is valid and its area is the sum of
    # the parts' (a coverage does not overlap), else the group is unioned again.
    try:
        out = shapely.coverage_union_all(parts)
        if shapely.is_valid(out) and math.isclose(
            shapely.area(out), float(shapely.area(parts).sum()), rel_tol=1e-9
        ):
            return out
    except shapely.errors.GEOSException:
        pass

    return shapely.union_all(parts)


def _fill_part(part: Any, threshold: float, factor: float) -> Any:
    # Step 7, one polygon: keep the interior rings of area at least
    # `threshold`, in square meters.
    rings = shapely.get_rings(part)[1:]
    if len(rings) == 0:
        return part
    area = shapely.area(shapely.polygons(rings)) * factor**2
    keep = area >= threshold
    if keep.all():
        return part

    return shapely.Polygon(part.exterior, list(rings[keep]))


def _fill_holes(geometry: Any, threshold: float, factor: float) -> Any:
    parts = [_fill_part(p, threshold, factor) for p in shapely.get_parts(geometry)]
    if geometry.geom_type == "MultiPolygon":
        return shapely.MultiPolygon(parts)

    return parts[0]


def _largest(geometry: Any) -> Any:
    # Step 8: the part of largest area; among equal areas the smallest minimum
    # x, then the smallest minimum y, then the first in stored order.
    if geometry.geom_type != "MultiPolygon":
        return geometry
    parts = shapely.get_parts(geometry)
    bounds = shapely.bounds(parts)
    order = np.lexsort(
        (np.arange(len(parts)), bounds[:, 1], bounds[:, 0], -shapely.area(parts))
    )

    return parts[order[0]]


def _one_part(geometry: Any) -> Any:
    # No multipart geometry of one part (Postconditions).
    if shapely.get_type_id(geometry) == 6 and shapely.get_num_geometries(geometry) == 1:
        return shapely.get_geometry(geometry, 0)

    return geometry


def _dissolve_impl(
    df: gpd.GeoDataFrame,
    *,
    group_id: str | None,
    fns: Mapping[str, Any] | None,
    max_hole_area: float,
    gap_tolerance: float,
    single_polygon: bool,
    work: pyproj.CRS,
    factor: float,
) -> gpd.GeoDataFrame:
    """Dissolve the polygons of a table (dissolve_polygons.md steps 3 to 11).

    `dissolve_polygons` has made the checks of step 1 and found the working CRS
    ``work`` and its meters per unit ``factor``.
    """
    name = df.geometry.name
    source = df.crs
    geometry = df.geometry
    back = None
    if work != source:
        geometry = geometry.to_crs(work)
        back = source
    geoms = geometry.to_numpy()

    # Groups in the order their values first appear (D-14); a missing value is
    # a group like any other.
    if group_id is None:
        codes = np.zeros(len(df), dtype=np.int64)
    else:
        codes = pd.factorize(df[group_id], use_na_sentinel=False)[0].astype(np.int64)
    count = int(np.max(codes)) + 1 if len(codes) else 0
    order = np.argsort(codes, kind="stable")
    ends = np.cumsum(np.bincount(codes, minlength=count))
    members = np.split(order, ends[:-1]) if count else []

    # Steps 4 to 9, per group.
    out = np.empty(count, dtype=object)
    for i, rows in enumerate(members):
        out[i] = _union(geoms[rows])
    out, _ = _check_valid_geometry(out, work, None)
    if gap_tolerance > 0:
        d = gap_tolerance / factor
        closed = shapely.buffer(
            shapely.buffer(out, d, quad_segs=_QUAD_SEGS), -d, quad_segs=_QUAD_SEGS
        )
        out, _ = _check_valid_geometry(closed, work, None)
    if max_hole_area > 0:
        for i in range(count):
            out[i] = _fill_holes(out[i], max_hole_area, factor)
    if single_polygon:
        for i in range(count):
            out[i] = _largest(out[i])
    out, _ = _check_valid_geometry(out, work, back)
    for i in range(count):
        out[i] = _one_part(out[i])

    # Steps 10 and 11: the summaries read the group's input rows, whether or
    # not their polygons are in the result.
    columns: dict[str, Any] = {}
    if group_id is not None:
        first = [rows[0] for rows in members]
        columns[group_id] = df[group_id].iloc[first].reset_index(drop=True)
    for key, fn in (fns or {}).items():
        column = df[key]
        if count:
            columns[key] = pd.Series([fn(column.iloc[rows]) for rows in members])
        else:
            # The type its function returns on an empty column (I-11).
            probe = pd.Series([fn(column.iloc[0:0])])
            columns[key] = probe.iloc[0:0].reset_index(drop=True)
    columns[name] = gpd.array.from_shapely(out, crs=source)

    return gpd.GeoDataFrame(pd.DataFrame(columns), geometry=name)


def _check_numbers(**numbers: Any) -> None:
    # Preconditions: each argument is one number, an `int` or a `float`, numpy's
    # included. `None`, NaN, and `pd.NA` are missing; a `str`, a `bool`, a list,
    # or a `Decimal` is not converted. The first argument at fault is named,
    # `max_hole_area` before `gap_tolerance`.
    for argument, value in numbers.items():
        if value is None or value is pd.NA:
            raise HydroloomError(msg("dissolve_number_missing", argument=argument))
        real = isinstance(value, int | float | np.integer | np.floating)
        if not real or isinstance(value, bool):
            raise HydroloomError(msg("dissolve_number_invalid", argument=argument))
        if math.isnan(value):
            raise HydroloomError(msg("dissolve_number_missing", argument=argument))


def _check_polygons(geometry: gpd.GeoSeries) -> None:
    # Preconditions: each feature is a polygon, then none is empty or missing
    # (G-10, G-13).
    missing = geometry.isna().to_numpy()
    wrong = ~(geometry.geom_type.isin(_POLYGONS).to_numpy() | missing)
    if wrong.any():
        types = pd.unique(geometry.geom_type[wrong].str.upper().to_numpy())
        raise HydroloomError(msg("dissolve_not_polygon", types=", ".join(types)))
    blank = missing | geometry.is_empty.to_numpy()
    if blank.any():
        raise HydroloomError(msg("dissolve_geometry_empty", count=int(blank.sum())))


@requires(columns=["geom"])
@doc("dissolve_polygons", polygons="polys", fns=".fns")
def dissolve_polygons(
    polygons: gpd.GeoDataFrame | gpd.GeoSeries,
    *,
    group_id: str | None = None,
    fns: Mapping[str, Any] | None = None,
    max_hole_area: float = math.inf,
    gap_tolerance: float = 0.0,
    single_polygon: bool = False,
    work_crs: Any = _REQUIRED,
) -> gpd.GeoDataFrame | gpd.GeoSeries:
    """Dissolve polygons.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import box
    >>> from hydroloom import dissolve_polygons
    >>> squares = gpd.GeoDataFrame(
    ...     {"grp": ["b", "a", "b", "a"]},
    ...     geometry=[
    ...         box(0, 0, 100, 100),
    ...         box(500, 0, 600, 100),
    ...         box(100, 0, 200, 100),
    ...         box(300, 0, 400, 100),
    ...     ],
    ...     crs=5070,
    ... )
    >>> out = dissolve_polygons(squares, group_id="grp", work_crs=None)
    >>> out["grp"].tolist(), out.geom_type.tolist()
    (['b', 'a'], ['Polygon', 'MultiPolygon'])
    >>> out.area.tolist()
    [20000.0, 20000.0]
    """
    series = isinstance(polygons, gpd.GeoSeries)
    if not series and (
        not isinstance(polygons, gpd.GeoDataFrame)
        or _active_geometry_name(polygons) is None
    ):
        raise RepresentationError(msg("dissolve_geometry_required"))
    if work_crs is _REQUIRED:
        raise HydroloomError(msg("dissolve_work_crs_required"))

    if fns is not None and not (
        isinstance(fns, Mapping)
        and all(isinstance(k, str) and callable(v) for k, v in fns.items())
    ):
        raise HydroloomError(msg("dissolve_fns_invalid"))
    # An argument that names a column the table lacks raises KeyError (A-10,
    # RULES B-2); a GeoSeries has no columns.
    columns = [] if series else list(polygons.columns)
    if group_id is not None and group_id not in columns:
        raise KeyError(group_id)
    for key in fns or {}:
        if key not in columns:
            raise KeyError(key)
    # The result holds the group column and the geometry under their input
    # names, so a summary of either name has no column to take.
    taken = {group_id, None if series else _active_geometry_name(polygons)}
    clash = [key for key in fns or {} if key in taken]
    if clash:
        raise HydroloomError(msg("dissolve_fns_name_taken", names=", ".join(clash)))
    _check_numbers(max_hole_area=max_hole_area, gap_tolerance=gap_tolerance)

    _check_polygons(polygons.geometry if not series else polygons)

    # The working CRS and its meters per unit (step 3, G-4, G-5).
    if work_crs is None:
        working = polygons.crs
    else:
        if not _has_crs(polygons.crs):
            raise CRSError(msg("dissolve_crs_missing"))
        working = pyproj.CRS.from_user_input(work_crs)
    factor = _meters_per_unit(
        working, geographic="dissolve_crs_geographic", missing="dissolve_crs_missing"
    )

    if series:
        frame = gpd.GeoDataFrame(
            geometry=gpd.GeoSeries(
                polygons.array, index=polygons.index, crs=polygons.crs
            )
        )
    else:
        frame = polygons
    native = {Representation.HY: _dissolve_impl}
    out = _route(
        frame,
        dissolve_polygons,
        native,
        group_id=group_id,
        fns=fns,
        max_hole_area=max_hole_area,
        gap_tolerance=gap_tolerance,
        single_polygon=single_polygon,
        work=working,
        factor=factor,
    )
    if series:
        return gpd.GeoSeries(out.geometry.array, crs=out.crs, name=polygons.name)

    result: gpd.GeoDataFrame = out

    return result
