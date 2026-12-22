"""The aggregate flowpath axis over dense arrays (get_confluences.md Definition).

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["chain_axis"]


def chain_axis(
    link: NDArray[np.int64],
    codes: NDArray[np.int64],
    length: NDArray[np.float64],
    split: NDArray[np.bool_],
    topo_sort: NDArray[np.float64] | None,
    n_groups: int,
) -> tuple[
    NDArray[np.int64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.bool_],
]:
    """Walk each aggregate flowpath up from its bottom and flag those not one chain.

    A group is one chain when it has exactly one bottom (a flowline with no
    link), no flowline that two others link to, no flowline flagged in
    ``split``, every flowline reached by the walk up from the bottom, and,
    where ``topo_sort`` is given, values that strictly increase up the chain
    with none missing. The walk starts at the bottom of each group that has
    passed the first three checks. At the bottom ``from_km`` is 0 and ``rank``
    is 0; ``from_km`` of each flowline is ``from_km`` of the flowline below it
    plus that flowline's ``length``, one float64 addition per flowline taken
    in chain order from the bottom up, the same float64 values a sequential
    ``numpy.cumsum`` along each chain gives (the code does not call it, since
    one cumsum over all groups would carry a sum across a group boundary; it
    adds one rank at a time across every group), and ``to_km`` is ``from_km``
    plus ``length`` (one float64 addition).

    Parameters
    ----------
    link : NDArray[np.int64]
        Length n, the position of the next flowline down the group, -1 for a
        bottom and for a flowline on no group.
    codes : NDArray[np.int64]
        Length n, the group of each position, ``0 .. n_groups - 1``, -1 for a
        flowline on no group.
    length : NDArray[np.float64]
        Length n, the length of each flowline; read only where ``codes`` is
        not -1.
    split : NDArray[np.bool_]
        Length n, true where a flowline has more than one candidate to link
        to; its group is not one chain.
    topo_sort : NDArray[np.float64] or None
        Length n, the sort order of each flowline, NaN where missing, or
        ``None`` where there is none to check.
    n_groups : int
        Number of groups.

    Returns
    -------
    rank : NDArray[np.int64]
        Length n, flowlines counted up from the bottom (0 at the bottom), -1
        where the walk did not reach.
    from_km, to_km : NDArray[np.float64]
        Length n, the distance along the group to the downstream and upstream
        end of each flowline, NaN where the walk did not reach.
    bad : NDArray[np.bool_]
        Length ``n_groups``, true for a group that is not one chain.
    """
    link = np.asarray(link, dtype=np.int64)
    codes = np.asarray(codes, dtype=np.int64)
    length = np.asarray(length, dtype=np.float64)
    split = np.asarray(split, dtype=np.bool_)
    n = len(link)

    has = codes >= 0
    bad = np.zeros(n_groups, dtype=bool)

    # The three ways a link breaks the chain: a flowline with two candidates
    # to link to, two flowlines linking to one, and not exactly one flowline
    # with no link.
    bad[np.unique(codes[split & has])] = True
    linked = np.flatnonzero(link >= 0)
    indegree = np.bincount(link[linked], minlength=n)
    bad[np.unique(codes[(indegree > 1) & has])] = True
    bottom = has & (link < 0)
    bad[np.bincount(codes[bottom], minlength=n_groups) != 1] = True

    # Walk up from each bottom, counting rank; a flowline the walk does not
    # reach is on a cycle, or on a run of its own.
    up = np.full(n, -1, dtype=np.int64)
    up[link[linked]] = linked
    rank = np.full(n, -1, dtype=np.int64)
    # Padded so that code -1, a flowline on no group, reads False.
    frontier = np.flatnonzero(bottom & ~np.append(bad, False)[codes])
    step = 0
    while len(frontier) and step <= n:
        rank[frontier] = step
        above = up[frontier]
        frontier = above[above >= 0]
        step += 1
    bad[np.unique(codes[has & (rank < 0)])] = True

    # from_km of a flowline is from_km of the one below plus that one's
    # length: one float64 addition per flowline, taken in chain order from the
    # bottom up. Each rank is one vectorized step, so no group's sum passes
    # through another's. to_km is the same addition with the flowline's own
    # length, so it equals the from_km of the flowline above.
    from_km = np.where(rank >= 0, 0.0, np.nan)
    reached = np.flatnonzero(rank > 0)
    by_rank = reached[np.argsort(rank[reached], kind="stable")]
    counts = np.bincount(rank[reached]) if len(reached) else np.zeros(0, np.int64)
    start = 0
    for step in range(1, len(counts)):
        here = by_rank[start : start + counts[step]]
        start += counts[step]
        below = link[here]
        from_km[here] = from_km[below] + length[below]
    to_km: NDArray[np.float64] = np.where(rank >= 0, from_km + length, np.nan)

    # topo_sort, where given, must be the chain order: it increases upstream,
    # and a tie or a missing value tells no order.
    if topo_sort is not None:
        values = np.asarray(topo_sort, dtype=np.float64)
        chained = np.flatnonzero(has & ~np.append(bad, False)[codes])
        order = chained[np.lexsort((rank[chained], codes[chained]))]
        same = codes[order][1:] == codes[order][:-1]
        step_up = values[order][1:] - values[order][:-1]
        with np.errstate(invalid="ignore"):
            wrong = same & ~(step_up > 0)
        bad[np.unique(codes[order[1:][wrong]])] = True
        bad[np.unique(codes[order[np.isnan(values[order])]])] = True

    return rank, from_km, to_km, bad
