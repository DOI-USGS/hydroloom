"""Measures along a flowline (SPEC G-9, I-7, I-11)."""

from __future__ import annotations

import warnings
from collections.abc import Mapping
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from numpy.typing import ArrayLike, NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _hy_reverse,
    _identifier_values,
    _join,
    _route,
    align_names,
    requires,
)
from hydroloom._kernels import along, match
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    _stack_level,
    msg,
)
from hydroloom.geometry import _endpoints, _meters_per_unit, _text_values
from hydroloom.network import _put_column

__all__ = [
    "add_measures",
    "get_hydro_location",
    "get_partial_length",
    "rescale_measures",
]

# rescale_measures.md Definition: a measure less than this far outside the
# flowline's range reads as the nearer end; this far or more stops the call.
_TOLERANCE = 0.1

# add_measures.md Algorithm step 3: the link radius, in meters.
_LINK_RADIUS = 0.0001

_LINES = ("LineString", "MultiLineString")


def _numbers(values: ArrayLike) -> NDArray[np.float64]:
    # Preconditions: each argument is read as float64, None as NaN (I-7); a
    # value numpy cannot read raises numpy's own error, with no catalog key.
    return np.atleast_1d(np.asarray(values, dtype=np.float64)).ravel()


def _combined_lines(lines: ArrayLike, ids: NDArray[np.object_]) -> NDArray[np.object_]:
    # One line through the parts of each geometry in stored order, Z and M
    # dropped. A geometry of more than one part warns, listing its ``ids``.
    parts = np.asarray(lines, dtype=object)
    multi = shapely.get_num_geometries(parts) > 1
    if multi.any():
        warnings.warn(
            msg("lines_multipart_combined", rows=_join(ids[multi].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )
    if not len(parts):
        return np.empty(0, dtype=object)

    xy, owner = shapely.get_coordinates(parts, return_index=True)
    joined: NDArray[np.object_] = shapely.linestrings(xy, indices=owner)

    return joined


def _positions(mask: NDArray[np.bool_]) -> str:
    # Positions in the messages count from 1, after recycling.
    return _join((np.flatnonzero(mask) + 1).tolist())


@doc("rescale_measures", from_="from")
def rescale_measures(
    measure: ArrayLike, from_: ArrayLike, to: ArrayLike
) -> NDArray[np.float64]:
    """Rescale measures.

    Examples
    --------
    >>> from hydroloom import rescale_measures
    >>> rescale_measures([40, 60], [0, 50], [50, 100]).tolist()
    [80.0, 20.0]
    """
    values = [_numbers(measure), _numbers(from_), _numbers(to)]

    # Step 1: n is the longest length, or 0 when any argument is empty; each
    # argument has length 1 or n, and a length 1 is used for every element.
    lengths = [len(v) for v in values]
    n = 0 if 0 in lengths else max(lengths)
    if any(length not in (1, n) for length in lengths):
        raise HydroloomError(msg("measure_lengths_differ", lengths=_join(lengths)))
    m, f, t = (np.broadcast_to(v, (n,)) for v in values)

    # Steps 2 and 3: the stops read the elements where nothing is missing, the
    # range check on every element before the outside check.
    with np.errstate(invalid="ignore", divide="ignore"):
        present = ~(np.isnan(m) | np.isnan(f) | np.isnan(t))
        reversed_range = present & (f >= t)
        if reversed_range.any():
            raise HydroloomError(
                msg("measure_range_invalid", rows=_positions(reversed_range))
            )
        outside = present & ((f - m >= _TOLERANCE) | (m - t >= _TOLERANCE))
        if outside.any():
            raise HydroloomError(msg("measure_outside_range", rows=_positions(outside)))

        # Steps 4 and 5: 100 * (measure - from) / (to - from), in that order of
        # operations, then clamped to [0, 100]; NaN stays NaN.
        rescaled = 100 * (m - f) / (t - f)
        result: NDArray[np.float64] = np.clip(rescaled, 0, 100)

    return result


# add_measures --------------------------------------------------------------


def _bad_geometry(net: gpd.GeoDataFrame) -> None:
    # G-13, then G-10: the flowlines by id, each once, in input row order.
    geometry = net.geometry
    bad = (
        geometry.isna() | geometry.is_empty | ~geometry.geom_type.isin(_LINES)
    ).to_numpy()
    if bad.any():
        rows = list(dict.fromkeys(net["id"].to_numpy(dtype=object)[bad].tolist()))
        raise HydroloomError(msg("measures_geometry_invalid", rows=_join(rows)))


def _add_measures_impl(net: pd.DataFrame) -> pd.DataFrame:
    """Measure each flowline along its aggregate feature (add_measures.md).

    Checks, one flowline per ``id``, the links, the walk up each feature, and
    the two columns written on every row. The columns are hydroloom names.
    """
    if "aggregate_id" not in net.columns:
        raise HydroloomError(msg("measures_aggregate_id_required"))
    if not isinstance(net, gpd.GeoDataFrame):
        raise RepresentationError(msg("measures_geometry_required"))

    _bad_geometry(net)
    scale = _meters_per_unit(
        net.crs, geographic="measures_crs_geographic", missing="measures_crs_missing"
    )

    # Step 3: one flowline per distinct id, from its first row; codes are
    # positions in first-appearance order, so flowline order is row order.
    codes, uniques = pd.factorize(net["id"])
    n = len(uniques)
    first = np.unique(codes, return_index=True)[1].astype(np.int64)
    ids = uniques.to_numpy(dtype=object)
    lines = net.geometry.iloc[first]
    length = np.asarray(shapely.length(lines.array), dtype=np.float64)

    # Links: the toid rows where the table has them, else the geometry.
    if "toid" in net.columns:
        target = uniques.get_indexer(net["toid"]).astype(np.int64)
        known = target >= 0
        source = codes[known].astype(np.int64)
        target = target[known]
    else:
        start_x, start_y, end_x, end_y = _endpoints(lines)
        indptr, indices = match.match_endpoints(
            end_x,
            end_y,
            start_x,
            start_y,
            _LINK_RADIUS / scale,
            scale,
            None,
            np.arange(n, dtype=np.int64),
        )
        source = np.repeat(np.arange(n, dtype=np.int64), np.diff(indptr))
        target = indices

    # Step 4: the links inside one feature, each once.
    aggregate = net["aggregate_id"].to_numpy(dtype=object)[first]
    group, features = pd.factorize(pd.Series(aggregate, dtype=object))
    group = group.astype(np.int64)
    inside = (group[source] >= 0) & (group[source] == group[target])
    pair = np.unique(source[inside] * max(n, 1) + target[inside])
    source, target = pair // max(n, 1), pair % max(n, 1)
    depth, broken = along.chain_depth(source, target, group, len(features))
    if broken.any():
        rows = features.to_numpy(dtype=object)[broken].tolist()
        raise HydroloomError(msg("aggregate_id_not_linear", aggregates=_join(rows)))

    # Steps 5 and 6.
    low, high = along.chain_measures(length, group, depth)
    empty = length == 0.0
    if empty.any():
        warnings.warn(
            msg("measures_line_zero_length", rows=_join(ids[empty].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    # Step 7: every row carries its flowline's values.
    out = net
    for name, values in (
        ("aggregate_id_from_measure", low),
        ("aggregate_id_to_measure", high),
    ):
        column = pd.Series(values[codes], index=net.index, dtype=np.float64)
        out = _put_column(out, name, column)

    return out


@requires(
    Representation.TOPO,
    Representation.HY,
    Representation.NODE,
    Representation.FLOWNETWORK,
    columns=["aggregate_id", "geom"],
)
@doc("add_measures", lines="x")
def add_measures(lines: gpd.GeoDataFrame) -> gpd.GeoDataFrame:
    """Add measures.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import add_measures
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [1, 2], "aggregate_id": ["a", "a"]},
    ...     geometry=[
    ...         LineString([(0, 100), (0, 0)]),
    ...         LineString([(0, 400), (0, 100)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> out = add_measures(lines)
    >>> out["aggregate_id_from_measure"].tolist()
    [0.0, 25.0]
    >>> out["aggregate_id_to_measure"].tolist()
    [25.0, 100.0]
    """
    try:
        active = isinstance(lines, gpd.GeoDataFrame) and lines.geometry is not None
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("measures_geometry_required"))

    df, names = _as_hy(lines)
    native = {
        Representation.HY: _add_measures_impl,
        Representation.TOPO: _add_measures_impl,
        Representation.NODE: _add_measures_impl,
        Representation.FLOWNETWORK: _add_measures_impl,
    }
    out: gpd.GeoDataFrame = _route(df, add_measures, native)

    # as_hy numbers the rows from 0; the result has the input's index.
    out.index = lines.index

    return _hy_reverse(out, names)


# get_hydro_location --------------------------------------------------------

_FLOW_MEASURES = ("aggregate_id_from_measure", "aggregate_id_to_measure")
_INDEX_COLUMNS = ("id",)
_INDEX_MEASURES = ("aggregate_id_measure", "id_measure")


def _numeric(column: pd.Series) -> NDArray[np.float64]:
    values: NDArray[np.float64] = pd.to_numeric(column).to_numpy(
        dtype=np.float64, na_value=np.nan
    )

    return values


def _named_ids(id_text: NDArray[np.object_], rows: NDArray[np.bool_]) -> str:
    # The ids of the marked index rows, each once, in index row order.
    return _join(list(dict.fromkeys(id_text[rows].tolist())))


def _points_along(
    lines: NDArray[np.object_], fraction: NDArray[np.float64]
) -> NDArray[np.object_]:
    """Return the point at ``fraction`` of the length of each line (step 6).

    Fraction 0 and 1 are the first and last vertex exactly, and a line of
    zero length is its first vertex; GEOS places the others (G-11).
    """
    length = shapely.length(lines)
    points: NDArray[np.object_] = np.asarray(shapely.get_point(lines, 0), dtype=object)
    last = shapely.get_point(lines, -1)
    end = (length > 0) & (fraction >= 1)
    points[end] = last[end]
    inner = (length > 0) & (fraction > 0) & (fraction < 1)
    if inner.any():
        points[inner] = shapely.line_interpolate_point(
            lines[inner], fraction[inner], normalized=True
        )

    return points


def _get_hydro_location_impl(
    flow: gpd.GeoDataFrame, *, indexes: pd.DataFrame
) -> gpd.GeoSeries:
    """Place each row of ``indexes`` along its flowline (get_hydro_location.md).

    Checks, the match of ids, the measures, and one interpolation per row.
    """
    aligned = align_names(indexes)
    absent = [c for c in _INDEX_COLUMNS if c not in aligned.columns]
    if all(c not in aligned.columns for c in _INDEX_MEASURES):
        absent += list(_INDEX_MEASURES)
    if absent:
        raise HydroloomError(
            msg("hydro_location_indexes_columns_missing", columns=_join(absent))
        )

    # The measure is chosen once for the table: aggregate_id_measure where it
    # has that column, else id_measure, already on the flowline (G-9).
    aggregate = _INDEX_MEASURES[0] in aligned.columns
    absent = [c for c in _FLOW_MEASURES if c not in flow.columns]
    if aggregate and absent:
        raise HydroloomError(
            msg("hydro_location_flowpath_columns_missing", columns=_join(absent))
        )

    # Step 2: the fraction is a ratio of lengths, so the CRS is only checked.
    _meters_per_unit(
        flow.crs,
        geographic="hydro_location_crs_geographic",
        missing="hydro_location_crs_missing",
    )
    n = len(aligned)
    if n == 0:
        return gpd.GeoSeries(
            np.empty(0, dtype=object), index=aligned.index, crs=flow.crs
        )

    # Step 3: each id to the first row of flowpath with it, as text (I-1).
    id_text = np.asarray(_text_values(aligned["id"].tolist()), dtype=object)
    given = np.array([v is not None for v in id_text], dtype=bool)
    codes, uniques = pd.factorize(flow["id"])
    codes = codes.astype(np.int64)
    first_row = np.unique(codes, return_index=True)[1].astype(np.int64)
    found = uniques.get_indexer(pd.Index(np.where(given, id_text, ""), dtype=object))
    pos = np.where(given, found, -1).astype(np.int64)
    known = pos >= 0

    unknown = given & ~known
    if unknown.any():
        raise HydroloomError(
            msg("hydro_location_id_unknown", rows=_named_ids(id_text, unknown))
        )

    # A named id on rows that differ in geometry or either measure.
    base = first_row[codes]
    wkb = shapely.to_wkb(flow.geometry.array)
    if aggregate:
        low = _numeric(flow[_FLOW_MEASURES[0]])
        high = _numeric(flow[_FLOW_MEASURES[1]])
    else:
        # id_measure is 0 to 100 on every flowline; the aggregate measures
        # are not read.
        low = np.zeros(len(flow), dtype=np.float64)
        high = np.full(len(flow), 100.0, dtype=np.float64)
    same = wkb == wkb[base]
    for values in (low, high):
        same &= (values == values[base]) | (np.isnan(values) & np.isnan(values[base]))
    differ = np.unique(codes[~same])
    repeated = known & np.isin(pos, differ)
    if repeated.any():
        raise HydroloomError(
            msg("hydro_location_id_repeated", rows=_named_ids(id_text, repeated))
        )

    # A named flowline whose geometry is not a line (G-13, G-10).
    lines = flow.geometry.iloc[first_row]
    at = np.where(known, pos, 0)
    blank = (lines.isna() | lines.is_empty | ~lines.geom_type.isin(_LINES)).to_numpy()
    invalid = known & blank[at]
    if invalid.any():
        raise HydroloomError(
            msg("hydro_location_geometry_invalid", rows=_named_ids(id_text, invalid))
        )

    # Step 4: the stops of rescale_measures, with this function's text, then m.
    column = _INDEX_MEASURES[0] if aggregate else _INDEX_MEASURES[1]
    measure = _numeric(aligned[column])
    row_low = np.where(known, low[first_row[at]], np.nan)
    row_high = np.where(known, high[first_row[at]], np.nan)
    with np.errstate(invalid="ignore"):
        present = ~(np.isnan(measure) | np.isnan(row_low) | np.isnan(row_high))
        reversed_range = present & ~((row_high - row_low) > 0)
        if reversed_range.any():
            raise HydroloomError(
                msg(
                    "hydro_location_measure_range_invalid",
                    rows=_positions(reversed_range),
                )
            )
        outside = present & (
            (row_low - measure >= _TOLERANCE) | (measure - row_high >= _TOLERANCE)
        )
        if outside.any():
            raise HydroloomError(
                msg("hydro_location_measure_outside_range", rows=_positions(outside))
            )
    rescaled = rescale_measures(measure, row_low, row_high)

    # A named flowline of more than one part warns, in flowpath row order; one
    # line through the parts in stored order for each named flowline.
    named = np.unique(pos[known])
    combined = _combined_lines(
        lines.array[named], uniques.to_numpy(dtype=object)[named]
    )

    # Steps 5 to 7: the fraction from the first vertex, for each row with a
    # position.
    want = np.flatnonzero(~np.isnan(rescaled))
    values = np.full(n, None, dtype=object)
    if len(want):
        fraction = (100.0 - rescaled[want]) / 100.0
        values[want] = _points_along(
            combined[np.searchsorted(named, pos[want])], fraction
        )

    return gpd.GeoSeries(values, index=aligned.index, crs=flow.crs)


@requires(
    Representation.TOPO,
    Representation.HY,
    Representation.NODE,
    Representation.FLOWNETWORK,
    columns=["geom"],
)
@doc("get_hydro_location")
def get_hydro_location(
    indexes: pd.DataFrame, flowpath: gpd.GeoDataFrame
) -> gpd.GeoSeries:
    """Get hydro location.

    Examples
    --------
    >>> import geopandas as gpd
    >>> import pandas as pd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import get_hydro_location
    >>> flowpath = gpd.GeoDataFrame(
    ...     {
    ...         "id": [1, 2],
    ...         "aggregate_id_from_measure": [50.0, 0.0],
    ...         "aggregate_id_to_measure": [100.0, 50.0],
    ...     },
    ...     geometry=[
    ...         LineString([(0, 300), (0, 200), (60, 120)]),
    ...         LineString([(60, 120), (60, -80)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> indexes = pd.DataFrame({"id": [1, 1, 2], "aggregate_id_measure": [87.5, 62.5, 25]})
    >>> points = get_hydro_location(indexes, flowpath)
    >>> points.x.round(6).tolist(), points.y.round(6).tolist()
    ([0.0, 30.0, 60.0], [250.0, 160.0, 20.0])
    """
    try:
        active = (
            isinstance(flowpath, gpd.GeoDataFrame) and flowpath.geometry is not None
        )
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("hydro_location_geometry_required"))

    df, _ = _as_hy(flowpath)
    native = {
        Representation.HY: _get_hydro_location_impl,
        Representation.TOPO: _get_hydro_location_impl,
        Representation.NODE: _get_hydro_location_impl,
        Representation.FLOWNETWORK: _get_hydro_location_impl,
    }
    out: gpd.GeoSeries = _route(df, get_hydro_location, native, indexes=indexes)

    return out


# get_partial_length --------------------------------------------------------

_LOCATION_COLUMNS = ("aggregate_id", "aggregate_id_measure")
_PARTIAL_FLOWLINE_COLUMNS = (
    "aggregate_id",
    "aggregate_id_from_measure",
    "aggregate_id_to_measure",
    "length_km",
)


def _location_table(hydro_location: Any) -> pd.DataFrame:
    # Preconditions: a mapping of scalars is one row; any other mapping is read
    # with pd.DataFrame; a table is read as it is.
    if isinstance(hydro_location, pd.DataFrame):
        return hydro_location
    if isinstance(hydro_location, Mapping):
        if all(np.ndim(value) == 0 for value in hydro_location.values()):
            return pd.DataFrame({k: [v] for k, v in hydro_location.items()})

        return pd.DataFrame(hydro_location)

    return pd.DataFrame(hydro_location)


def _text_array(column: pd.Series, name: str) -> NDArray[np.object_]:
    # I-1: identifiers compare as decimal text; missing is None.
    values = np.empty(len(column), dtype=object)
    values[:] = _identifier_values(column, name)

    return values


def _not_missing(values: NDArray[np.object_]) -> NDArray[np.bool_]:
    # A bool array even for zero rows, where a list comprehension gives float64.
    return np.fromiter((v is not None for v in values), dtype=bool, count=len(values))


def _flowline_stops(
    n: int,
    argument: str,
    *,
    named: NDArray[np.bool_],
    present: NDArray[np.bool_],
    agg: NDArray[np.object_],
    ident: NDArray[np.object_],
    flow_agg: NDArray[np.object_],
    flow_id: NDArray[np.object_] | None,
    low: NDArray[np.float64],
    high: NDArray[np.float64],
    length: NDArray[np.float64],
) -> NDArray[np.int64]:
    """Run the stops on ids and measures; return each named row's flowline.

    The result holds the first row of the flowline each named row's ``id``
    names, and -1 for a row that is not named.
    """
    pos: NDArray[np.int64] = np.full(n, -1, dtype=np.int64)
    if flow_id is not None and named.any():
        codes, uniques = pd.factorize(pd.Series(flow_id, dtype=object))
        first = np.full(len(uniques), -1, dtype=np.int64)
        valid = np.flatnonzero(codes >= 0)
        first[codes[valid][::-1]] = valid[::-1]
        wanted = np.where(named, ident, "")
        found = uniques.get_indexer(pd.Index(wanted, dtype=object))
        unknown = named & (found < 0)
        if unknown.any():
            raise HydroloomError(
                msg(
                    "partial_length_id_unknown",
                    argument=argument,
                    rows=_named_ids(ident, unknown),
                )
            )

        # Rows of one id that differ in aggregate_id, a measure, or length_km.
        table = pd.DataFrame(
            {"id": flow_id, "agg": flow_agg, "low": low, "high": high, "len": length}
        )
        table = table[codes >= 0].drop_duplicates()
        differ = table["id"][table["id"].duplicated()].unique()
        repeated = named & pd.Series(ident).isin(differ).to_numpy()
        if repeated.any():
            raise HydroloomError(
                msg(
                    "partial_length_id_repeated",
                    argument=argument,
                    rows=_named_ids(ident, repeated),
                )
            )
        pos = np.where(named, first[np.where(named, found, 0)], -1).astype(np.int64)

    # The flowlines of a present row's aggregate_id: a missing or reversed
    # measure, or, for a named row, the flowline its id names with no extent.
    with np.errstate(invalid="ignore"):
        broken = np.isnan(low) | np.isnan(high) | (low > high)
    bad = pd.unique(flow_agg[broken & _not_missing(flow_agg)])
    invalid = present & pd.Series(agg).isin(bad).to_numpy()
    if named.any():
        at = np.where(named, pos, 0)
        same = flow_agg[at] == agg
        with np.errstate(invalid="ignore"):
            flat = named & same & (low[at] == high[at])
        invalid |= flat
    if invalid.any():
        raise HydroloomError(
            msg(
                "partial_length_measures_invalid",
                argument=argument,
                rows=_named_ids(agg, invalid),
            )
        )

    return pos


def _get_partial_length_impl(
    flow: pd.DataFrame, *, hydro_location: Any, argument: str
) -> pd.DataFrame:
    """Split the length of the flowline that holds each location (get_partial_length.md).

    Checks, the flowline of each row, m from `rescale_measures`, then `dn` and
    `up` from ``length_km``.
    """
    location = _location_table(hydro_location)
    aligned = align_names(location)
    flow = align_names(flow)

    # Steps 1 and 2: the columns of both tables.
    absent = [c for c in _LOCATION_COLUMNS if c not in aligned.columns]
    if absent:
        raise HydroloomError(
            msg("partial_length_location_columns_missing", columns=_join(absent))
        )
    has_id = "id" in aligned.columns
    absent = [c for c in _PARTIAL_FLOWLINE_COLUMNS if c not in flow.columns]
    if has_id and "id" not in flow.columns:
        absent.append("id")
    if absent:
        raise HydroloomError(
            msg(
                "partial_length_flowlines_columns_missing",
                argument=argument,
                columns=_join(absent),
            )
        )

    n = len(aligned)
    nothing = np.full(n, np.nan, dtype=np.float64)
    if n == 0:
        return pd.DataFrame({"dn": nothing, "up": nothing.copy()}, index=location.index)

    agg = _text_array(aligned["aggregate_id"], "aggregate_id")
    measure = _numeric(aligned["aggregate_id_measure"])
    present = np.array([a is not None for a in agg], dtype=bool) & ~np.isnan(measure)
    ident = (
        _text_array(aligned["id"], "id") if has_id else np.full(n, None, dtype=object)
    )
    named = present & np.array([i is not None for i in ident], dtype=bool)

    flow_agg = _text_array(flow["aggregate_id"], "aggregate_id")
    flow_id = _text_array(flow["id"], "id") if has_id else None
    low = _numeric(flow["aggregate_id_from_measure"])
    high = _numeric(flow["aggregate_id_to_measure"])
    length = _numeric(flow["length_km"])

    pos = _flowline_stops(
        n,
        argument,
        named=named,
        present=present,
        agg=agg,
        ident=ident,
        flow_agg=flow_agg,
        flow_id=flow_id,
        low=low,
        high=high,
        length=length,
    )

    # Step 3: the flowline of each present row, as a position in the table.
    chosen = np.full(n, -1, dtype=np.int64)
    missed = np.zeros(n, dtype=bool)
    split = np.zeros(n, dtype=bool)

    if named.any():
        at = np.where(named, pos, 0)
        with np.errstate(invalid="ignore"):
            held = (
                (flow_agg[at] == agg)
                & (low[at] - measure < _TOLERANCE)
                & (measure - high[at] < _TOLERANCE)
            )
        chosen[named & held] = pos[named & held]
        missed |= named & ~held

    by_position = present & ~named
    if by_position.any():
        table = pd.DataFrame({"agg": flow_agg, "low": low, "high": high, "len": length})
        table["row"] = np.arange(len(table))
        # One flowline for each distinct triple of measures and length_km.
        table = table[_not_missing(flow_agg)]
        table = table.drop_duplicates(["agg", "low", "high", "len"])
        table = table[table["low"] < table["high"]]
        rows = pd.DataFrame(
            {
                "r": np.flatnonzero(by_position),
                "agg": agg[by_position],
                "m": measure[by_position],
            }
        )
        hit = rows.merge(table, on="agg")
        hit = hit[(hit["low"] <= hit["m"]) & (hit["m"] <= hit["high"])].copy()
        grouped = hit.groupby("r")
        hit["size"] = grouped["r"].transform("size")
        hit["lower"] = hit["high"] == hit["m"]
        hit["n_low"] = hit.groupby("r")["lower"].transform("sum")
        hit["n_up"] = (hit["low"] == hit["m"]).groupby(hit["r"]).transform("sum")
        unique = hit["size"] == 1
        boundary = (hit["size"] == 2) & (hit["n_low"] == 1) & (hit["n_up"] == 1)
        pick = hit[unique | (boundary & hit["lower"])]
        chosen[pick["r"].to_numpy()] = pick["row"].to_numpy()
        split[np.unique(hit["r"].to_numpy())] = True
        split[pick["r"].to_numpy()] = False
        missed |= by_position & ~np.isin(np.arange(n), hit["r"].to_numpy())

    if missed.any():
        raise HydroloomError(
            msg(
                "partial_length_location_not_found",
                argument=argument,
                rows=_positions(missed),
            )
        )
    if split.any():
        raise HydroloomError(
            msg(
                "partial_length_location_ambiguous",
                argument=argument,
                rows=_positions(split),
            )
        )

    # Steps 4 and 5: m from the flowline's measures, then the split of its length.
    has = chosen >= 0
    row_low = np.full(n, np.nan, dtype=np.float64)
    row_high = np.full(n, np.nan, dtype=np.float64)
    row_length = np.full(n, np.nan, dtype=np.float64)
    row_low[has] = low[chosen[has]]
    row_high[has] = high[chosen[has]]
    row_length[has] = length[chosen[has]]
    m = rescale_measures(np.where(has, measure, np.nan), row_low, row_high)
    fraction = m / 100
    dn: NDArray[np.float64] = row_length * fraction
    up: NDArray[np.float64] = row_length * (1 - fraction)

    return pd.DataFrame({"dn": dn, "up": up}, index=location.index)


@requires(columns=list(_PARTIAL_FLOWLINE_COLUMNS))
@doc("get_partial_length")
def get_partial_length(
    hydro_location: Mapping[str, Any] | pd.DataFrame,
    network: pd.DataFrame | None = None,
    flowpath: pd.DataFrame | None = None,
) -> pd.DataFrame:
    """Get partial length.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_partial_length
    >>> flowlines = pd.DataFrame(
    ...     {
    ...         "id": [1, 2],
    ...         "aggregate_id": ["a", "a"],
    ...         "aggregate_id_from_measure": [50.0, 0.0],
    ...         "aggregate_id_to_measure": [100.0, 50.0],
    ...         "length_km": [2.0, 1.0],
    ...     }
    ... )
    >>> locations = pd.DataFrame(
    ...     {"aggregate_id": ["a", "a"], "aggregate_id_measure": [87.5, 25.0]}
    ... )
    >>> lengths = get_partial_length(locations, flowlines)
    >>> lengths["dn"].tolist(), lengths["up"].tolist()
    ([1.5, 0.5], [0.5, 0.5])
    """
    flowlines = flowpath if flowpath is not None else network
    if flowlines is None:
        raise HydroloomError(msg("partial_length_network_required"))
    argument = "flowpath" if flowpath is not None else "network"

    result: pd.DataFrame = _get_partial_length_impl(
        flowlines, hydro_location=hydro_location, argument=argument
    )

    return result
