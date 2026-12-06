"""Named geometry kernel: project each point onto its line (SPEC G-6, K-6).

The signature is the cross-language one of ``index_points_to_lines.md``. The
kernel works in CRS units on the original vertices and knows nothing of
identifiers or the CRS (K-5).
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray


def project_point_to_line(
    point_xy: NDArray[np.float64],
    line_xy: NDArray[np.float64],
    line_start: NDArray[np.int64],
) -> tuple[NDArray[np.float64], NDArray[np.float64]]:
    """Project each point onto its line and return the distance and fraction.

    For pair i, each segment a to b of its line, in digitized order, gives
    ``t = ((p - a) . (b - a)) / |b - a|**2``, 0 where ``|b - a| = 0``, clamped
    to [0, 1], and the projected point ``q = a + t (b - a)``. The segment with
    the smallest squared distance ``|p - q|**2`` wins, the first in digitized
    order on an exact tie. ``distance`` is the square root of that squared
    distance. ``fraction`` is the length of the line from its first vertex to
    ``q`` over the length of the whole line: exactly 0 where ``q`` is the first
    vertex and exactly 1 where ``q`` is the last. A line of zero length, or of
    one vertex, has ``fraction`` NaN.

    Parameters
    ----------
    point_xy : NDArray[np.float64]
        Shape (n, 2), x and y of the point of each of n point-line pairs.
    line_xy : NDArray[np.float64]
        Shape (m, 2), x and y of the vertices of each pair's line, in
        digitized order, the n lines one after another.
    line_start : NDArray[np.int64]
        Shape (n + 1), 0-based offsets into ``line_xy``: pair i's line is rows
        ``line_start[i]`` to ``line_start[i + 1] - 1``, and ``line_start[n]``
        is m.

    Returns
    -------
    distance : NDArray[np.float64]
        Length n, in CRS units.
    fraction : NDArray[np.float64]
        Length n, in [0, 1], NaN for a line of no length.
    """
    point_xy = np.asarray(point_xy, dtype=np.float64).reshape(-1, 2)
    line_xy = np.asarray(line_xy, dtype=np.float64).reshape(-1, 2)
    line_start = np.asarray(line_start, dtype=np.int64)
    n = len(point_xy)

    distance = np.full(n, np.nan, dtype=np.float64)
    fraction = np.full(n, np.nan, dtype=np.float64)
    if n == 0:
        return distance, fraction

    counts = np.diff(line_start)
    owner = np.repeat(np.arange(n, dtype=np.int64), counts)

    # A line of one vertex has no segment: the distance is to the vertex and
    # the fraction stays NaN. (A line of no vertex would stay NaN throughout.)
    single = counts == 1
    if single.any():
        vertex = line_xy[line_start[:-1][single]]
        gap = point_xy[single] - vertex
        distance[single] = np.sqrt(gap[:, 0] * gap[:, 0] + gap[:, 1] * gap[:, 1])

    # Segments: consecutive vertices of one line.
    inside = owner[:-1] == owner[1:]
    first = np.flatnonzero(inside)
    if len(first) == 0:
        return distance, fraction
    seg_owner = owner[first]
    a = line_xy[first]
    b = line_xy[first + 1]
    p = point_xy[seg_owner]
    d = b - a
    length2 = d[:, 0] * d[:, 0] + d[:, 1] * d[:, 1]
    seg_length = np.sqrt(length2)

    with np.errstate(divide="ignore", invalid="ignore"):
        dot = (p[:, 0] - a[:, 0]) * d[:, 0] + (p[:, 1] - a[:, 1]) * d[:, 1]
        t = np.where(length2 > 0, dot / length2, 0.0)
    t = np.clip(t, 0.0, 1.0)

    # The ends are the vertices, not a + t (b - a), which can miss b by rounding.
    q = a + t[:, None] * d
    q = np.where((t == 0.0)[:, None], a, q)
    q = np.where((t == 1.0)[:, None], b, q)
    gap = p - q
    dist2 = gap[:, 0] * gap[:, 0] + gap[:, 1] * gap[:, 1]

    # Smallest squared distance per pair, the first segment on a tie (K-8).
    order = np.lexsort((np.arange(len(first)), dist2, seg_owner))
    head = np.ones(len(order), dtype=bool)
    head[1:] = seg_owner[order][1:] != seg_owner[order][:-1]
    win = order[head]
    pair = seg_owner[win]
    distance[pair] = np.sqrt(dist2[win])

    # Running length of each pair's line, one sequential sum per pair that no
    # other pair enters, so a pair's fraction does not depend on which pairs
    # come before it (D-7). The segments of one pair are consecutive and in
    # digitized order, so step k adds the k-th segment of every pair that has
    # one.
    low = np.searchsorted(seg_owner, np.arange(n), side="left")
    high = np.searchsorted(seg_owner, np.arange(n), side="right")
    place = np.arange(len(seg_owner)) - low[seg_owner]
    by_place = np.argsort(place, kind="stable")
    steps = np.cumsum(np.bincount(place))
    running = np.zeros(len(seg_owner), dtype=np.float64)
    start = 0
    for k, stop in enumerate(steps.tolist()):
        rows = by_place[start:stop]
        if k == 0:
            running[rows] = seg_length[rows]
        else:
            running[rows] = running[rows - 1] + seg_length[rows]
        start = stop

    # Length before the winner, through it, and of the whole line.
    through = running[win]
    before = np.where(place[win] == 0, 0.0, running[np.maximum(win - 1, 0)])
    total = running[high[pair] - 1]
    with np.errstate(divide="ignore", invalid="ignore"):
        fraction[pair] = np.clip((before + t[win] * seg_length[win]) / total, 0.0, 1.0)
        # Where q is the end of the winner's segment, the length through it.
        at_end = t[win] == 1.0
        fraction[pair[at_end]] = np.clip(through[at_end] / total[at_end], 0.0, 1.0)

    return distance, fraction
