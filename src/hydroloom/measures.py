"""Measures along a flowline (SPEC G-9, I-7, I-11)."""

from __future__ import annotations

import warnings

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
    _join,
    _route,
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
from hydroloom.geometry import _endpoints, _meters_per_unit
from hydroloom.network import _put_column

__all__ = ["add_measures", "rescale_measures"]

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
