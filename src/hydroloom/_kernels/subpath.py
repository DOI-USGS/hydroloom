"""The pieces of subpaths along aggregate flowpaths (get_subpath.md Definition).

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["subpath_pieces"]


def _name_position(
    on: NDArray[np.int64],
    measure: NDArray[np.float64],
    rank: NDArray[np.int64],
    link: NDArray[np.int64],
    length: NDArray[np.float64],
    snap_km: float,
) -> tuple[NDArray[np.int64], NDArray[np.float64]]:
    # Snap, then give each position its one name (G-9, get_subpath.md
    # Definition, "Positions on an aggregate flowpath"). ``on`` is -1 where an
    # end is missing; such an end is left as it is.
    on = on.copy()
    m = measure.copy()
    live = on >= 0

    if snap_km > 0:
        at = np.where(live, on, 0)
        with np.errstate(invalid="ignore"):
            d_down = (length[at] * m) / 100
            d_up = (length[at] * (100 - m)) / 100
            bottom = live & (d_down <= snap_km) & (d_down <= d_up)
            top = live & ~bottom & (d_up <= snap_km)
        m = np.where(bottom, 0.0, np.where(top, 100.0, m))

    # A zero-length flowline is its downstream end; a position at 0 above the
    # bottom is the flowline below at 100. Each move lowers the rank.
    while True:
        at = np.where(live, on, 0)
        m = np.where(live & (length[at] == 0), 0.0, m)
        move = live & (m == 0) & (rank[at] > 0)
        if not move.any():
            break
        on = np.where(move, link[at], on)
        m = np.where(move, 100.0, m)

    return on, m


def subpath_pieces(
    codes: NDArray[np.int64],
    rank: NDArray[np.int64],
    link: NDArray[np.int64],
    length: NDArray[np.float64],
    on_from: NDArray[np.int64],
    m_from: NDArray[np.float64],
    on_to: NDArray[np.int64],
    m_to: NDArray[np.float64],
    snap_km: float,
) -> tuple[
    NDArray[np.int64],
    NDArray[np.int64],
    NDArray[np.int64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.int64],
]:
    """List the pieces of each subpath, in subpath order and walk order.

    Row ``i`` of the inputs is one subpath: its ``from`` end is flowline
    ``on_from[i]`` at measure ``m_from[i]`` and its ``to`` end is
    ``on_to[i]`` at ``m_to[i]``, both already clamped to 0 to 100 and on
    flowlines of one aggregate flowpath. ``-1`` in ``on_from`` or ``on_to``
    marks an end that is missing. Each end is snapped (``snap_km`` above 0)
    and named; the pieces are the flowlines from the lower end to the upper
    end in chain order, each from 0 to 100 except the two ends, with the
    pieces of no length dropped, and are listed from the ``from`` end.

    Parameters
    ----------
    codes : NDArray[np.int64]
        Length n, the aggregate flowpath of each flowline, -1 on none.
    rank : NDArray[np.int64]
        Length n, flowlines counted up from the bottom of their aggregate
        flowpath, 0 at the bottom, -1 on none.
    link : NDArray[np.int64]
        Length n, the next flowline down the aggregate flowpath, -1 at the
        bottom and on none.
    length : NDArray[np.float64]
        Length n, the length of each flowline, read where ``codes`` is not -1.
    on_from, on_to : NDArray[np.int64]
        Length m, the flowline of each end, -1 where it is missing.
    m_from, m_to : NDArray[np.float64]
        Length m, the measure of each end, 0 to 100.
    snap_km : float
        The distance within which an end moves to an end of its flowline; 0
        or below snaps nothing.

    Returns
    -------
    row : NDArray[np.int64]
        Length p, the subpath of each result row, in ascending order.
    segment : NDArray[np.int64]
        Length p, the place of the piece in its walk, 1 at the ``from`` end.
    flowline : NDArray[np.int64]
        Length p, the flowline of the piece, -1 on the one row of an empty or
        missing subpath.
    from_measure, to_measure : NDArray[np.float64]
        Length p, the downstream and upstream end of the piece, NaN on that
        one row.
    piece_length : NDArray[np.float64]
        Length p, ``length * (to - from) / 100``; 0 on the row of an empty
        subpath and NaN on that of a missing one.
    reversed_ : NDArray[np.int64]
        Length m, 1 where the ``from`` end lies above the ``to`` end and the
        subpath has pieces, 0 where it does not or the subpath is empty, -1
        where it is missing.
    """
    m_count = len(on_from)
    both = (on_from >= 0) & (on_to >= 0)
    one, a_from = _name_position(on_from, m_from, rank, link, length, snap_km)
    two, a_to = _name_position(on_to, m_to, rank, link, length, snap_km)

    at_one = np.where(both, one, 0)
    at_two = np.where(both, two, 0)
    rank_one, rank_two = rank[at_one], rank[at_two]
    from_up = both & (
        (rank_one > rank_two) | ((rank_one == rank_two) & (a_from > a_to))
    )
    same = both & (rank_one == rank_two) & (a_from == a_to)

    # The lower and the upper end of each subpath with pieces.
    rows = np.flatnonzero(both & ~same)
    lo_on = np.where(from_up, two, one)[rows]
    hi_on = np.where(from_up, one, two)[rows]
    lo_m = np.where(from_up, a_to, a_from)[rows]
    hi_m = np.where(from_up, a_from, a_to)[rows]
    low, high = rank[lo_on], rank[hi_on]
    count = high - low + 1

    # The flowline of each (aggregate flowpath, rank): sorted by both, with the
    # first of each aggregate flowpath marked.
    members = np.flatnonzero(rank >= 0)
    by_rank = members[np.lexsort((rank[members], codes[members]))]
    sizes = np.bincount(codes[members], minlength=1)
    first = np.cumsum(sizes) - sizes

    # One candidate per flowline from the lower end to the upper end, in walk
    # order: up the chain from the lower end, down it from the upper end where
    # the from end is the upper.
    owner = np.repeat(np.arange(len(rows)), count)
    start = np.cumsum(count) - count
    step = np.arange(int(count.sum())) - start[owner]
    walking_down = from_up[rows][owner]
    at_rank = low[owner] + np.where(walking_down, count[owner] - 1 - step, step)
    flowline = by_rank[first[codes[lo_on]][owner] + at_rank]
    a = np.where(at_rank == low[owner], lo_m[owner], 0.0)
    b = np.where(at_rank == high[owner], hi_m[owner], 100.0)
    piece_km = (length[flowline] * (b - a)) / 100
    keep = (b != a) & (length[flowline] != 0)

    piece_row = rows[owner][keep]
    flowline, a, b, piece_km = flowline[keep], a[keep], b[keep], piece_km[keep]
    n_pieces = np.bincount(piece_row, minlength=m_count)

    # The place of each piece in its walk.
    heads = np.flatnonzero(np.r_[True, piece_row[1:] != piece_row[:-1]])
    run = np.diff(np.r_[heads, len(piece_row)])
    segment = np.arange(len(piece_row)) - np.repeat(heads, run) + 1

    # The one row of a subpath with no pieces: empty (0 km) or missing (NaN).
    bare = np.flatnonzero(n_pieces == 0)
    row = np.concatenate([piece_row, bare])
    order = np.lexsort((np.concatenate([segment, np.ones(len(bare), np.int64)]), row))
    nothing = np.full(len(bare), np.nan)

    reversed_ = np.where(both, (from_up & (n_pieces > 0)).astype(np.int64), -1)

    return (
        row[order],
        np.concatenate([segment, np.ones(len(bare), dtype=np.int64)])[order],
        np.concatenate([flowline, np.full(len(bare), -1, dtype=np.int64)])[order],
        np.concatenate([a, nothing])[order],
        np.concatenate([b, nothing])[order],
        np.concatenate([piece_km, np.where(both[bare], 0.0, np.nan)])[order],
        reversed_.astype(np.int64),
    )
