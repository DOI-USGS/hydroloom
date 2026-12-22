"""Chains of flowlines and the measures along them (add_measures.md Algorithm).

Language-local kernel below the frame boundary (K-1, K-9). Flowlines are dense
positions ``0 .. n - 1``; a group is one aggregate feature, numbered
``0 .. n_groups - 1``, and a flowline with no group carries ``-1``. Identifiers
never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["chain_depth", "chain_measures"]


def chain_depth(
    source: NDArray[np.int64],
    target: NDArray[np.int64],
    group: NDArray[np.int64],
    n_groups: int,
) -> tuple[NDArray[np.int64], NDArray[np.bool_]]:
    """Walk up each group from its bottom through the links.

    ``source[k]`` drains to ``target[k]``; every link joins two flowlines of
    one group, and no link is repeated. A group is one unbroken line when none
    of its flowlines drains to two others or receives two, exactly one of its
    flowlines drains to none (its bottom), and the walk up from the bottom
    reaches every flowline.

    Parameters
    ----------
    source, target : NDArray[np.int64]
        The links, length m, dense positions.
    group : NDArray[np.int64]
        Group of each flowline, length n; ``-1`` for none.
    n_groups : int
        Number of groups.

    Returns
    -------
    depth : NDArray[np.int64]
        Length n; the steps up from the bottom of the flowline's group, 0 for
        the bottom, and ``-1`` for a flowline the walk did not reach or that
        has no group. Defined only where the flowline's group is linear.
    broken : NDArray[np.bool_]
        Length n_groups; ``True`` for a group that is not one unbroken line.
    """
    n = len(group)
    depth = np.full(n, -1, dtype=np.int64)
    broken = np.zeros(n_groups, dtype=bool)
    if n == 0 or n_groups == 0:
        return depth, broken

    grouped = group >= 0
    down = np.bincount(source, minlength=n)
    up_count = np.bincount(target, minlength=n)

    # Two links down or two up break the group.
    split = grouped & ((down > 1) | (up_count > 1))
    broken[group[split]] = True

    # Exactly one bottom: none is a cycle, two or more a gap.
    bottom = grouped & (down == 0)
    bottoms = np.bincount(group[bottom], minlength=n_groups)
    broken |= bottoms != 1

    # The walk runs on the groups that so far have one bottom and no split;
    # on those the links up from a flowline are unique and cannot loop.
    up = np.full(n, -1, dtype=np.int64)
    up[target] = source
    current = np.flatnonzero(bottom & ~broken[np.where(grouped, group, 0)])
    step = 0
    while len(current):
        depth[current] = step
        ahead = up[current]
        current = ahead[ahead >= 0]
        step += 1

    # A flowline of a group that has no split and one bottom, and the walk
    # missed, lies on a cycle.
    safe = grouped & ~broken[np.where(grouped, group, 0)]
    missed = safe & (depth < 0)
    broken[group[missed]] = True

    return depth, broken


def chain_measures(
    length: NDArray[np.float64],
    group: NDArray[np.int64],
    depth: NDArray[np.int64],
) -> tuple[NDArray[np.float64], NDArray[np.float64]]:
    """Return the from and to measure of each flowline along its group.

    From the bottom of a group, B(1) = 0 and B(j + 1) = B(j) + L(j), and T is
    the sum of the lengths. The flowline j gets 100 * B(j) / T and
    100 * B(j + 1) / T, where one value of B is read for the boundary two
    flowlines share. A group with T equal to 0 gets 0 and 0, the bottom gets
    exactly 0 and the top exactly 100.

    Parameters
    ----------
    length : NDArray[np.float64]
        Length of each flowline, length n.
    group : NDArray[np.int64]
        Group of each flowline, length n; ``-1`` for none.
    depth : NDArray[np.int64]
        The steps up from the bottom, from `chain_depth`; read only where the
        flowline has a group.

    Returns
    -------
    from_measure, to_measure : NDArray[np.float64]
        Length n; NaN where the flowline has no group.
    """
    n = len(length)
    low = np.full(n, np.nan, dtype=np.float64)
    high = np.full(n, np.nan, dtype=np.float64)
    members = np.flatnonzero(group >= 0)
    if len(members) == 0:
        return low, high

    order = members[np.lexsort((depth[members], group[members]))]
    g = group[order]
    first = np.ones(len(order), dtype=bool)
    first[1:] = g[1:] != g[:-1]
    last = np.ones(len(order), dtype=bool)
    last[:-1] = first[1:]
    size = np.diff(np.flatnonzero(np.append(first, True)))

    # B(j + 1) = B(j) + L(j), one level at a time: each group is summed from
    # its own bottom, so no value depends on the groups beside it.
    d = depth[order]
    above = length[order].copy()
    by_level = np.argsort(d, kind="stable")
    levels = np.bincount(d)
    at = int(levels[0])
    for count in levels[1:].tolist():
        here = by_level[at : at + count]
        above[here] = above[here - 1] + above[here]
        at += count
    below = np.zeros(len(order), dtype=np.float64)
    below[1:] = above[:-1]
    below[first] = 0.0
    total = np.repeat(above[last], size)

    positive = total > 0
    safe_total = np.where(positive, total, 1.0)
    start = np.where(positive, 100.0 * below / safe_total, 0.0)
    end = np.where(positive, 100.0 * above / safe_total, 0.0)
    end[last & positive] = 100.0
    start[first] = 0.0

    low[order] = start
    high[order] = end

    return low, high
