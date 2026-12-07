"""Hydro locations on aggregate flowpaths (SPEC G-9, I-1, I-11, D-14)."""

from __future__ import annotations

import warnings
from dataclasses import dataclass
from typing import Any

import numpy as np
import pandas as pd  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _hy_reverse,
    _join,
    _route,
    requires,
)
from hydroloom.errors import HydroloomError, HydroloomWarning, _stack_level, msg

__all__ = ["get_confluences"]


@dataclass(frozen=True)
class _Axis:
    """The aggregate flowpath axis of a network (get_confluences.md Definition).

    Every array has one element per row of the table. ``codes`` numbers each
    aggregate flowpath in the order of its first row, -1 for a flowline with
    no ``aggregate_id``; ``link`` is the position of the next flowline down the
    aggregate flowpath, -1 for its bottom flowline and for a flowline on none;
    ``rank`` counts flowlines up from the bottom (0 at the bottom, -1 off the
    axis); ``from_km`` and ``to_km`` are the distances along the aggregate
    flowpath to the downstream and upstream end of the flowline, NaN off it.
    """

    agg: NDArray[np.object_]
    codes: NDArray[np.int64]
    link: NDArray[np.int64]
    rank: NDArray[np.int64]
    from_km: NDArray[np.float64]
    to_km: NDArray[np.float64]


def _text(values: pd.Series) -> NDArray[np.object_]:
    # Identifiers are text after `_as_hy`; a missing value is None.
    out: NDArray[np.object_] = np.array(values.to_numpy(dtype=object), dtype=object)
    out[pd.isna(out)] = None

    return out


def _floats(values: pd.Series) -> NDArray[np.float64]:
    # A missing value is NaN, whatever the column's dtype.
    out: NDArray[np.float64] = pd.to_numeric(values).to_numpy(
        dtype=np.float64, na_value=np.nan
    )

    return out


def _topo_links(net: pd.DataFrame, agg: NDArray[np.object_]) -> NDArray[np.int64]:
    # hy_topo: f's toid, where that is an id in the table carrying f's
    # aggregate_id; otherwise f has no link.
    n = len(net)
    target = pd.Index(net["id"]).get_indexer(net["toid"]).astype(np.int64)
    link = np.full(n, -1, dtype=np.int64)
    found = np.flatnonzero((target >= 0) & (agg != None))  # noqa: E711
    same = agg[target[found]] == agg[found]
    link[found[same]] = target[found[same]]

    return link


def _node_links(
    net: pd.DataFrame, agg: NDArray[np.object_]
) -> tuple[NDArray[np.int64], NDArray[np.bool_]]:
    # hy_node: the flowline g carrying f's aggregate_id whose fromnode is f's
    # tonode; a missing node links nothing. The second result marks the
    # flowlines with more than one such g.
    n = len(net)
    from_node = _text(net["fromnode"])
    to_node = _text(net["tonode"])
    has = agg != None  # noqa: E711
    down = np.flatnonzero(has & (to_node != None))  # noqa: E711
    start = np.flatnonzero(has & (from_node != None))  # noqa: E711
    left = pd.DataFrame({"f": down, "agg": agg[down], "node": to_node[down]})
    right = pd.DataFrame({"g": start, "agg": agg[start], "node": from_node[start]})
    joined = left.merge(right, on=["agg", "node"], how="inner")

    link = np.full(n, -1, dtype=np.int64)
    first = joined.drop_duplicates("f")
    link[first["f"].to_numpy(dtype=np.int64)] = first["g"].to_numpy(dtype=np.int64)
    split = np.bincount(joined["f"].to_numpy(dtype=np.int64), minlength=n) > 1

    return link, split


def _aggregate_flowpath_axis(net: pd.DataFrame, fun: str, *, node: bool) -> _Axis:
    """Build the aggregate flowpath axis, or stop (get_confluences.md Definition).

    ``net`` is a ``hy_topo`` frame, or a ``hy_node`` frame where ``node`` is
    true; ``fun`` is the name of the public function, for the messages. Four
    functions build the axis, so the checks of the Preconditions that belong to
    it are here: the columns, a missing ``length_km`` on a flowline with an
    ``aggregate_id``, and an aggregate flowpath that is not one chain.
    """
    if "aggregate_id" not in net.columns:
        raise HydroloomError(
            msg("aggregate_flowpath_aggregate_id_required", function=fun)
        )
    if "length_km" not in net.columns:
        raise HydroloomError(msg("aggregate_flowpath_length_required", function=fun))

    n = len(net)
    agg = _text(net["aggregate_id"])
    has = agg != None  # noqa: E711
    length = _floats(net["length_km"])

    absent = has & np.isnan(length)
    if absent.any():
        rows = _join(net["id"].to_numpy(dtype=object)[absent].tolist())
        raise HydroloomError(
            msg("aggregate_flowpath_length_missing", rows=rows, function=fun)
        )

    codes_raw, uniques = pd.factorize(pd.Series(agg, dtype=object))
    codes = np.asarray(codes_raw, dtype=np.int64)
    groups = len(uniques)
    bad = np.zeros(groups, dtype=bool)

    # Links, and the three ways a link breaks the chain: a flowline with two
    # candidates to link to, two flowlines linking to one, and not exactly one
    # flowline with no link.
    if node:
        link, split = _node_links(net, agg)
        bad[np.unique(codes[split & has])] = True
    else:
        link = _topo_links(net, agg)
    linked = np.flatnonzero(link >= 0)
    indegree = np.bincount(link[linked], minlength=n)
    bad[np.unique(codes[(indegree > 1) & has])] = True
    bottom = has & (link < 0)
    bad[np.bincount(codes[bottom], minlength=groups) != 1] = True

    # Walk up from each bottom, summing length_km; a flowline the walk does
    # not reach is on a cycle, or on a run of its own.
    up = np.full(n, -1, dtype=np.int64)
    up[link[linked]] = linked
    rank = np.full(n, -1, dtype=np.int64)
    from_km = np.full(n, np.nan, dtype=np.float64)
    to_km = np.full(n, np.nan, dtype=np.float64)
    # Padded so that code -1, a flowline on no aggregate flowpath, reads False.
    frontier = np.flatnonzero(bottom & ~np.append(bad, False)[codes])
    from_km[frontier] = 0.0
    step = 0
    while len(frontier) and step <= n:
        rank[frontier] = step
        to_km[frontier] = from_km[frontier] + length[frontier]
        above = up[frontier]
        keep = above >= 0
        from_km[above[keep]] = to_km[frontier[keep]]
        frontier = above[keep]
        step += 1
    bad[np.unique(codes[has & (rank < 0)])] = True

    # topo_sort, where the table has it, must be the chain order: it increases
    # upstream, and a tie or a missing value tells no order.
    if "topo_sort" in net.columns:
        topo_sort = _floats(net["topo_sort"])
        chained = np.flatnonzero(has & ~np.append(bad, False)[codes])
        order = chained[np.lexsort((rank[chained], codes[chained]))]
        same = codes[order][1:] == codes[order][:-1]
        step_up = topo_sort[order][1:] - topo_sort[order][:-1]
        with np.errstate(invalid="ignore"):
            wrong = same & ~(step_up > 0)
        bad[np.unique(codes[order[1:][wrong]])] = True
        bad[np.unique(codes[order[np.isnan(topo_sort[order])]])] = True

    if bad.any():
        raise HydroloomError(
            msg(
                "aggregate_flowpath_not_continuous",
                aggregates=_join(uniques[np.flatnonzero(bad)].tolist()),
            )
        )

    return _Axis(agg, codes, link, rank, from_km, to_km)


def _topo_receivers(
    net: pd.DataFrame, axis: _Axis, bottoms: NDArray[np.int64]
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.int64]]:
    # The receiver of each bottom is its toid, where that is a flowline
    # carrying another aggregate_id; one on a minor path (divergence 2) gives
    # no row. Returns the bottoms with a receiver, the receivers, and the
    # bottoms dropped on divergence.
    agg = axis.agg
    target = pd.Index(net["id"]).get_indexer(net["toid"].iloc[bottoms])
    target = np.asarray(target, dtype=np.int64)
    inside = target >= 0
    safe = np.where(inside, target, 0)
    other = inside & (agg[safe] != None) & (agg[safe] != agg[bottoms])  # noqa: E711
    dropped = np.zeros(len(bottoms), dtype=bool)
    if "divergence" in net.columns:
        divergence = _floats(net["divergence"])
        with np.errstate(invalid="ignore"):
            dropped = other & (divergence[safe] == 2)

    keep = other & ~dropped

    return bottoms[keep], target[keep], bottoms[dropped]


def _node_receivers(
    net: pd.DataFrame, axis: _Axis, bottoms: NDArray[np.int64]
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.int64]]:
    # The candidates of a bottom are the flowlines of other aggregate flowpaths
    # that start at its tonode. One that passes through the node (a flowline of
    # its aggregate flowpath ends there) is the receiver where it is the only
    # one; a lone candidate is the receiver; otherwise the receiver cannot be
    # told. Returns the bottoms with a receiver, the receivers, and the
    # bottoms whose receiver cannot be told.
    agg = axis.agg
    from_node = _text(net["fromnode"])
    to_node = _text(net["tonode"])
    has = agg != None  # noqa: E711

    tops = np.flatnonzero(has & (from_node != None))  # noqa: E711
    ends = np.flatnonzero(has & (to_node != None))  # noqa: E711
    through = (
        pd.DataFrame({"agg": agg[ends], "node": to_node[ends]})
        .drop_duplicates()
        .assign(through=1.0)
    )
    candidates = pd.DataFrame(
        {"c": tops, "agg": agg[tops], "node": from_node[tops]}
    ).merge(through, on=["agg", "node"], how="left")
    candidates["through"] = candidates["through"].notna()

    ask = bottoms[to_node[bottoms] != None]  # noqa: E711
    joined = pd.DataFrame({"b": ask, "bagg": agg[ask], "node": to_node[ask]}).merge(
        candidates, on="node", how="inner"
    )
    joined = joined[joined["agg"] != joined["bagg"]]
    grouped = joined.groupby("b", sort=False)
    joined["n"] = grouped["c"].transform("size")
    joined["n_through"] = grouped["through"].transform("sum")

    pick = joined[
        ((joined["n_through"] == 1) & joined["through"])
        | ((joined["n_through"] != 1) & (joined["n"] == 1))
    ]
    told = pick.sort_values("b")
    unsure = joined[(joined["n"] > 1) & (joined["n_through"] != 1)]
    unsure_bottoms = np.unique(unsure["b"].to_numpy(dtype=np.int64))

    return (
        told["b"].to_numpy(dtype=np.int64),
        told["c"].to_numpy(dtype=np.int64),
        unsure_bottoms,
    )


def _get_confluences_impl(net: pd.DataFrame, *, node: bool) -> pd.DataFrame:
    """Return the confluences of the aggregate flowpaths (get_confluences.md).

    One row per tributary bottom flowline with a receiver, in the input order
    of the bottoms. The columns are hydroloom names.
    """
    axis = _aggregate_flowpath_axis(net, "get_confluences", node=node)

    # Step 4: the bottoms, in input row order.
    bottoms = np.flatnonzero((axis.agg != None) & (axis.link < 0))  # noqa: E711

    # Step 5: the receiver of each, and the warnings.
    if node:
        rows, receivers, dropped = _node_receivers(net, axis, bottoms)
        key = "confluences_receiver_ambiguous"
    else:
        rows, receivers, dropped = _topo_receivers(net, axis, bottoms)
        key = "confluences_divergence_dropped"
    if len(dropped):
        warnings.warn(
            msg(key, rows=_join(net["id"].to_numpy(dtype=object)[dropped].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    aggregate = net["aggregate_id"]
    out = pd.DataFrame(
        {
            "aggregate_id": aggregate.iloc[receivers].reset_index(drop=True),
            "hydro_location_id": aggregate.iloc[rows].reset_index(drop=True),
            "id": net["id"].iloc[receivers].reset_index(drop=True),
            "id_measure": np.full(len(rows), 100.0, dtype=np.float64),
        }
    )

    return out


def _confluences_topo(net: pd.DataFrame) -> pd.DataFrame:
    return _get_confluences_impl(net, node=False)


def _confluences_node(net: pd.DataFrame) -> pd.DataFrame:
    return _get_confluences_impl(net, node=True)


@requires(
    Representation.TOPO,
    Representation.NODE,
    columns=["aggregate_id", "length_km"],
)
@doc("get_confluences")
def get_confluences(network: pd.DataFrame) -> pd.DataFrame:
    """Get confluences.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_confluences
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [0, 1, 2],
    ...         "aggregate_id": ["A", "A", "B"],
    ...         "length_km": [1.0, 2.0, 1.0],
    ...     }
    ... )
    >>> get_confluences(net).values.tolist()
    [['A', 'B', '2', 100.0]]
    """
    df, names = _as_hy(network)
    native: dict[Representation, Any] = {
        Representation.TOPO: _confluences_topo,
        Representation.NODE: _confluences_node,
    }
    out: pd.DataFrame = _route(df, get_confluences, native)

    return _hy_reverse(out, names)
