"""The nearest point on a line of one group, over dense arrays.

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter, so the caller passes the order of the
tie-break key as an integer rank.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["nearest_in_group"]


def _neighbor(
    group_q: NDArray[np.int64],
    k_q: NDArray[np.float64],
    group_c: NDArray[np.int64],
    k_c: NDArray[np.float64],
    *,
    below: bool,
) -> NDArray[np.int64]:
    # For each query, the candidate of its group with the largest k at or below
    # k_q (below), or the smallest k at or above it. Candidates sort by (group,
    # k) with the queries merged in: a candidate at the query's k comes before
    # it when looking below and after it when looking above, so the nearest
    # candidate on the side is the neighbor in the merged order.
    nc = len(group_c)
    nq = len(group_q)
    found = np.full(nq, -1, dtype=np.int64)
    if nc == 0 or nq == 0:
        return found

    group = np.concatenate([group_c, group_q])
    k = np.concatenate([k_c, k_q])
    kind = np.concatenate(
        [
            np.full(nc, 0 if below else 1, dtype=np.int64),
            np.full(nq, 1 if below else 0, dtype=np.int64),
        ]
    )
    order = np.lexsort((kind, k, group))
    is_candidate = order < nc
    slots = np.arange(len(order), dtype=np.int64)
    if below:
        reach = np.maximum.accumulate(np.where(is_candidate, slots, -1))
    else:
        reach = np.minimum.accumulate(np.where(is_candidate, slots, len(order))[::-1])[
            ::-1
        ]

    query_slot = np.flatnonzero(~is_candidate)
    query = order[query_slot] - nc
    slot = reach[query_slot]
    inside = (slot >= 0) & (slot < len(order))
    candidate = np.where(inside, order[np.where(inside, slot, 0)], 0)
    same = inside & (group_c[candidate] == group_q[query])
    found[query[same]] = candidate[same]

    return found


def nearest_in_group(
    group_q: NDArray[np.int64],
    k_q: NDArray[np.float64],
    group_c: NDArray[np.int64],
    k_c: NDArray[np.float64],
    rank_c: NDArray[np.int64],
) -> NDArray[np.int64]:
    """Find the candidate nearest each query among those of its group.

    Candidates at one k and group are reduced to the one with the smallest
    ``rank_c``. Of the candidate at or below a query and the one at or above
    it, the nearer by ``|k_q - k_c|`` is taken, and on equal distances, compared
    exactly, the smaller ``rank_c``. A query or candidate with group -1 or a
    NaN k takes no part.

    Parameters
    ----------
    group_q : NDArray[np.int64]
        Length nq, the group of each query, -1 for none.
    k_q : NDArray[np.float64]
        Length nq, the position of each query along its group, NaN for none.
    group_c : NDArray[np.int64]
        Length nc, the group of each candidate, -1 for none.
    k_c : NDArray[np.float64]
        Length nc, the position of each candidate along its group, NaN for none.
    rank_c : NDArray[np.int64]
        Length nc, the tie-break order of each candidate, smaller first.

    Returns
    -------
    NDArray[np.int64]
        Length nq, the position in the candidate arrays of the nearest
        candidate, -1 where the query has none.
    """
    group_q = np.asarray(group_q, dtype=np.int64)
    k_q = np.asarray(k_q, dtype=np.float64)
    group_c = np.asarray(group_c, dtype=np.int64)
    k_c = np.asarray(k_c, dtype=np.float64)
    rank_c = np.asarray(rank_c, dtype=np.int64)

    # Candidates in play, reduced to the first of each (group, k) by rank.
    live = np.flatnonzero((group_c >= 0) & ~np.isnan(k_c))
    order = live[np.lexsort((rank_c[live], k_c[live], group_c[live]))]
    first = np.ones(len(order), dtype=bool)
    first[1:] = (group_c[order][1:] != group_c[order][:-1]) | (
        k_c[order][1:] != k_c[order][:-1]
    )
    kept = order[first]

    result = np.full(len(group_q), -1, dtype=np.int64)
    asking = np.flatnonzero((group_q >= 0) & ~np.isnan(k_q))
    if len(kept) == 0 or len(asking) == 0:
        return result
    low = _neighbor(group_q[asking], k_q[asking], group_c[kept], k_c[kept], below=True)
    high = _neighbor(
        group_q[asking], k_q[asking], group_c[kept], k_c[kept], below=False
    )

    # Choose between the two sides.
    has_low = low >= 0
    has_high = high >= 0
    safe_low = np.where(has_low, low, 0)
    safe_high = np.where(has_high, high, 0)
    with np.errstate(invalid="ignore"):
        d_low = np.abs(k_q[asking] - k_c[kept][safe_low])
        d_high = np.abs(k_q[asking] - k_c[kept][safe_high])
        high_wins = has_high & (
            ~has_low
            | (d_high < d_low)
            | ((d_high == d_low) & (rank_c[kept][safe_high] < rank_c[kept][safe_low]))
        )
    choice = np.where(high_wins, high, low)

    result[asking] = np.where(choice >= 0, kept[np.where(choice >= 0, choice, 0)], -1)

    return result
