"""Placing a km on the flowlines of an aggregate flowpath axis.

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["place_on_axis"]


def place_on_axis(
    codes: NDArray[np.int64],
    rank: NDArray[np.int64],
    from_km: NDArray[np.float64],
    to_km: NDArray[np.float64],
    length: NDArray[np.float64],
    group: NDArray[np.int64],
    target: NDArray[np.float64],
) -> tuple[
    NDArray[np.int64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.int64],
]:
    """Place each target km on the flowlines of its aggregate flowpath.

    A target below 0 is on the bottom flowline at measure 0, and one above the
    top km (the largest ``to_km`` of the group) is on the top flowline at
    measure 100; both are past an end. Any other target is on the flowline
    with the largest ``from_km`` at most the target less 1e-9 (the subtraction
    in float64), or on the bottom flowline where none qualifies. Among
    flowlines with one ``from_km``, which only a flowline of length 0 gives,
    the last in chain order (the highest ``rank``) takes it; the top flowline
    is the first in chain order (the lowest ``rank``) of those with the largest
    ``to_km``. The measure is ``((target - from_km) / length) * 100``, in that
    order and not clamped.

    Parameters
    ----------
    codes : NDArray[np.int64]
        Length n, the group of each flowline, -1 for a flowline on no group.
    rank : NDArray[np.int64]
        Length n, flowlines counted up from the bottom of the group (0 at the
        bottom), -1 where the flowline is on no chain.
    from_km, to_km, length : NDArray[np.float64]
        Length n, the distance along the group to the downstream and upstream
        end of each flowline, and its length; read only where ``rank`` is not
        -1.
    group : NDArray[np.int64]
        Length m, the group of each target, -1 for a target with no group.
        Every non-negative value is the group of some flowline with a rank.
    target : NDArray[np.float64]
        Length m, the km of each target along its group, NaN where missing.

    Returns
    -------
    position : NDArray[np.int64]
        Length m, the flowline of each target, -1 where it has none (no group
        or a missing target).
    measure, past_km : NDArray[np.float64]
        Length m, the measure on that flowline, and how far the target lies
        past an end of its group (0 where it is inside). NaN where there is
        no position.
    outcome : NDArray[np.int64]
        Length m, 0 for a target inside the group, 1 for one past an end, -1
        for one with no position.
    """
    codes = np.asarray(codes, dtype=np.int64)
    rank = np.asarray(rank, dtype=np.int64)
    from_km = np.asarray(from_km, dtype=np.float64)
    to_km = np.asarray(to_km, dtype=np.float64)
    length = np.asarray(length, dtype=np.float64)
    group = np.asarray(group, dtype=np.int64)
    target = np.asarray(target, dtype=np.float64)
    m = len(group)

    position = np.full(m, -1, dtype=np.int64)
    measure = np.full(m, np.nan, dtype=np.float64)
    past_km = np.full(m, np.nan, dtype=np.float64)
    outcome = np.full(m, -1, dtype=np.int64)

    on = np.flatnonzero((codes >= 0) & (rank >= 0))
    ask = np.flatnonzero((group >= 0) & ~np.isnan(target))
    if len(on) == 0 or len(ask) == 0:
        return position, measure, past_km, outcome

    n_groups = int(np.max(codes[on])) + 1

    # The bottom flowline, the top km, and the top flowline of each group.
    bottom = np.full(n_groups, -1, dtype=np.int64)
    base = on[rank[on] == 0]
    bottom[codes[base]] = base
    top_km = np.full(n_groups, -np.inf, dtype=np.float64)
    np.maximum.at(top_km, codes[on], to_km[on])
    highest = on[to_km[on] == top_km[codes[on]]]
    highest = highest[np.lexsort((rank[highest], codes[highest]))]
    first = np.unique(codes[highest], return_index=True)[1]
    top = np.full(n_groups, -1, dtype=np.int64)
    top[codes[highest[first]]] = highest[first]

    # The flowlines of each group by from_km, ties in chain order.
    order = on[np.lexsort((rank[on], from_km[on], codes[on]))]
    sorted_from = from_km[order]
    groups = np.arange(n_groups)
    start = np.searchsorted(codes[order], groups, side="left")
    stop = np.searchsorted(codes[order], groups, side="right")

    g = group[ask]
    t = target[ask]
    below = t < 0
    above = t > top_km[g]
    inside = ~below & ~above

    where = np.full(len(ask), -1, dtype=np.int64)
    where[below] = bottom[g[below]]
    where[above] = top[g[above]]
    past = np.zeros(len(ask), dtype=np.float64)
    past[below] = 0 - t[below]
    past[above] = t[above] - top_km[g[above]]
    share = np.zeros(len(ask), dtype=np.float64)
    share[above] = 100.0

    # Inside: the last flowline whose from_km is at most t - 1e-9, by an upper
    # bound search over the group's range; the bottom where none qualifies.
    at = np.flatnonzero(inside)
    if len(at):
        key = t[at] - 1e-9
        lo = start[g[at]].copy()
        hi = stop[g[at]].copy()
        while True:
            active = lo < hi
            if not active.any():
                break
            mid = (lo + hi) // 2
            le = sorted_from[np.minimum(mid, len(sorted_from) - 1)] <= key
            lo = np.where(active & le, mid + 1, lo)
            hi = np.where(active & ~le, mid, hi)
        last = lo - 1
        found = last >= start[g[at]]
        f = np.where(found, order[np.maximum(last, 0)], bottom[g[at]])
        where[at] = f
        with np.errstate(divide="ignore", invalid="ignore"):
            share[at] = ((t[at] - from_km[f]) / length[f]) * 100

    position[ask] = where
    measure[ask] = share
    past_km[ask] = past
    outcome[ask] = np.where(inside, 0, 1)

    return position, measure, past_km, outcome
