"""Subpaths between two positions on an aggregate flowpath (SPEC G-9, G-10, G-11)."""

from __future__ import annotations

import warnings
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from numpy.typing import NDArray
from shapely.geometry import LineString  # type: ignore[import-untyped]
from shapely.ops import substring  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _geometry_name,
    _join,
    _route,
    requires,
)
from hydroloom._kernels.subpath import subpath_pieces
from hydroloom.errors import HydroloomError, HydroloomWarning, _stack_level, msg
from hydroloom.hydro_location_distance import (
    _aggregate_flowpath_axis,
    _clamped,
    _floats,
    _on_axis,
    _padded,
    _read_table,
    _rows,
    _Table,
)

__all__ = ["get_subpath"]

_NAME = "get_subpath"
_LINES = ("LineString", "MultiLineString")
_NEEDED = ("id", "id_measure")


def _snap_km(snap_m: Any) -> float:
    # Preconditions: one number; a missing value, text, or more than one value
    # stops. The distance is in meters at the API boundary (G-2).
    one = isinstance(snap_m, int | float | np.integer | np.floating) and not (
        isinstance(snap_m, bool | np.bool_)
    )
    if not one or np.isnan(snap_m):
        raise HydroloomError(msg("subpath_snap_invalid"))

    return float(snap_m) / 1000 if snap_m > 0 else 0.0


def _stop_on_invalid_length(net: pd.DataFrame) -> None:
    # An infinite or negative length_km on a flowline with an aggregate_id
    # stops before the axis is built, which an infinite length would turn to
    # NaN above it. The columns, where absent, are the axis's stops.
    if "aggregate_id" not in net.columns or "length_km" not in net.columns:
        return

    length = _floats(net["length_km"])
    has = net["aggregate_id"].notna().to_numpy()
    with np.errstate(invalid="ignore"):
        invalid = has & (np.isinf(length) | (length < 0))
    if invalid.any():
        rows = _join(net["id"].to_numpy(dtype=object)[invalid].tolist())
        raise HydroloomError(
            msg("aggregate_flowpath_length_invalid", rows=rows, function=_NAME)
        )


def _line_id(start: _Table, n: int) -> pd.Series:
    # `from`'s line_id where it has one, otherwise the row number from 1.
    column = start.columns.get("line_id", "line_id")
    if column in start.frame.columns:
        return start.frame[column].reset_index(drop=True)

    return pd.Series(np.arange(1, n + 1, dtype=np.int32))


def _cut(
    net: pd.DataFrame,
    flowline: NDArray[np.int64],
    from_measure: NDArray[np.float64],
    to_measure: NDArray[np.float64],
) -> NDArray[np.object_]:
    # The geometry of each piece (Definition, "The cut"); the one row of an
    # empty or missing subpath has an empty LineString.
    geometry = net.geometry
    used, inverse = np.unique(flowline[flowline >= 0], return_inverse=True)
    lines = geometry.iloc[used]
    blank = (lines.isna() | lines.is_empty | ~lines.geom_type.isin(_LINES)).to_numpy()
    ids = net["id"].to_numpy(dtype=object)
    if blank.any():
        raise HydroloomError(
            msg("subpath_geometry_invalid", rows=_join(ids[used[blank]].tolist()))
        )
    multi = shapely.get_num_geometries(lines.array) > 1
    if multi.any():
        warnings.warn(
            msg("lines_multipart_combined", rows=_join(ids[used[multi]].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    # One line through the parts in stored order; Z and M are dropped.
    xy, owner = shapely.get_coordinates(
        np.asarray(lines.array, dtype=object), return_index=True
    )
    joined = shapely.linestrings(xy, indices=owner) if len(used) else []

    out = np.full(len(flowline), LineString(), dtype=object)
    real = np.flatnonzero(flowline >= 0)
    first = 1 - to_measure[real] / 100
    last = 1 - from_measure[real] / 100
    for k, row in enumerate(real):
        out[row] = substring(joined[inverse[k]], first[k], last[k], normalized=True)

    return out


def _get_subpath_impl(
    net: pd.DataFrame,
    *,
    node: bool,
    from_: pd.DataFrame,
    to: pd.DataFrame,
    snap_km: float,
) -> pd.DataFrame:
    """List the pieces of each subpath of ``net`` (get_subpath.md).

    ``net`` is a ``hy_topo`` frame, or a ``hy_node`` frame where ``node`` is
    true. Rows are in the order of ``from_``, then walk order (D-14).
    """
    # Step 1: the axis and its stops.
    _stop_on_invalid_length(net)
    axis = _aggregate_flowpath_axis(net, _NAME, node=node)

    # Step 2: read and check the two tables, ``from`` first.
    start = _read_table(from_, "from", _NEEDED, "subpath_columns_missing")
    end = _read_table(to, "to", _NEEDED, "subpath_columns_missing")
    if len(start.id) != len(end.id):
        raise HydroloomError(
            msg("subpath_rows_differ", from_rows=len(start.id), to_rows=len(end.id))
        )

    # Step 3: each end's flowline and aggregate flowpath, and its measure.
    on_from = _on_axis(start, net, "from", "subpath_id_unknown")
    on_to = _on_axis(end, net, "to", "subpath_id_unknown")
    codes = _padded(axis.codes, -1)
    for table, on, argument in ((start, on_from, "from"), (end, on_to, "to")):
        off = (on >= 0) & (codes[on] < 0)
        if off.any():
            rows = _join(list(dict.fromkeys(table.id[off].tolist())))
            raise HydroloomError(
                msg("subpath_aggregate_id_missing", argument=argument, rows=rows)
            )
    m_from = _clamped(start, "from")
    m_to = _clamped(end, "to")

    # A missing id or id_measure leaves the end missing.
    on_from = np.where(np.isnan(m_from), -1, on_from).astype(np.int64)
    on_to = np.where(np.isnan(m_to), -1, on_to).astype(np.int64)
    both = (on_from >= 0) & (on_to >= 0)
    differs = both & (codes[on_from] != codes[on_to])
    if differs.any():
        raise HydroloomError(
            msg("subpath_aggregate_flowpath_differs", rows=_rows(differs))
        )

    # Steps 4 and 5: the pieces, below the boundary.
    row, segment, flowline, a, b, km, reverse = subpath_pieces(
        axis.codes,
        axis.rank,
        axis.link,
        _floats(net["length_km"]),
        on_from,
        m_from,
        on_to,
        m_to,
        snap_km,
    )

    ids = _padded(net["id"].to_numpy(dtype=object), None)[flowline]
    flag = reverse[row]
    if (flag < 0).any():
        reversed_col = np.where(flag < 0, None, flag == 1).astype(object)
    else:
        reversed_col = flag == 1
    line = _line_id(start, len(start.id))
    out = pd.DataFrame(
        {
            "line_id": line.iloc[row].reset_index(drop=True),
            "segment_order": segment.astype(np.int32),
            "id": pd.Series(ids, dtype=object),
            "id_from_measure": a,
            "id_to_measure": b,
            "length_km": km,
            "reversed": reversed_col,
        }
    )

    # Step 6: the cut of each piece, where x has line geometry.
    if _geometry_name(net) is None:
        return out

    pieces = _cut(net, flowline, a, b)

    return gpd.GeoDataFrame(
        out, geometry=gpd.GeoSeries(pieces, crs=net.crs), crs=net.crs
    )


def _subpath_topo(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _get_subpath_impl(net, node=False, **kw)


def _subpath_node(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _get_subpath_impl(net, node=True, **kw)


@requires(
    Representation.TOPO,
    Representation.NODE,
    columns=["aggregate_id", "length_km"],
)
@doc("get_subpath", from_="from")
def get_subpath(
    from_: pd.DataFrame, to: pd.DataFrame, x: pd.DataFrame, *, snap_m: float = 0
) -> pd.DataFrame:
    """Get subpath.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_subpath
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [0, 1, 2],
    ...         "aggregate_id": ["A", "A", "A"],
    ...         "length_km": [1.0, 2.0, 3.0],
    ...     }
    ... )
    >>> start = pd.DataFrame({"id": [1], "id_measure": [50.0]})
    >>> end = pd.DataFrame({"id": [3], "id_measure": [50.0]})
    >>> out = get_subpath(start, end, net)
    >>> out[["id", "id_from_measure", "id_to_measure", "length_km"]].values.tolist()
    [['1', 50.0, 100.0, 0.5], ['2', 0.0, 100.0, 2.0], ['3', 0.0, 50.0, 1.5]]
    >>> out["reversed"].tolist()
    [False, False, False]
    """
    snap_km = _snap_km(snap_m)
    df, _ = _as_hy(x)
    native: dict[Representation, Any] = {
        Representation.TOPO: _subpath_topo,
        Representation.NODE: _subpath_node,
    }
    out: pd.DataFrame = _route(
        df, get_subpath, native, from_=from_, to=to, snap_km=snap_km
    )

    return out
