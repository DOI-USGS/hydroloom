"""Distance up a chain of flowlines, summed without intermediate rounding.

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["running_sum"]


def running_sum(
    link: NDArray[np.int64],
    rank: NDArray[np.int64],
    length: NDArray[np.float64],
) -> NDArray[np.float64]:
    """Sum the lengths below each flowline of a chain, rounded once at the end.

    The sum below a flowline is the sum of the lengths of the flowlines from
    the bottom of its chain up to, and not including, it. Each sum is carried
    as an unevaluated pair of float64 values (about 106 bits), so the one
    rounding to float64 is of the exact sum of the float64 lengths, and the
    result does not depend on how many flowlines lie below.

    Parameters
    ----------
    link : NDArray[np.int64]
        Length n, the position of the next flowline down the chain, -1 for a
        bottom.
    rank : NDArray[np.int64]
        Length n, flowlines counted up from the bottom (0 at the bottom), -1
        for a flowline on no chain.
    length : NDArray[np.float64]
        Length n, the length of each flowline; read only where ``rank`` is
        not -1.

    Returns
    -------
    NDArray[np.float64]
        Length n, the sum of the lengths below each flowline, 0 at a bottom,
        NaN where ``rank`` is -1.
    """
    link = np.asarray(link, dtype=np.int64)
    rank = np.asarray(rank, dtype=np.int64)
    length = np.asarray(length, dtype=np.float64)
    n = len(link)

    high = np.zeros(n, dtype=np.float64)
    low = np.zeros(n, dtype=np.float64)

    on = np.flatnonzero(rank > 0)
    by_rank = on[np.argsort(rank[on], kind="stable")]
    counts = np.bincount(rank[on]) if len(on) else np.zeros(0, dtype=np.int64)
    start = 0
    for step in range(1, len(counts)):
        here = by_rank[start : start + counts[step]]
        start += counts[step]
        below = link[here]

        # Knuth's two-sum of the sum below and the length of the flowline
        # below, then the carried low parts, then one renormalization.
        a = high[below]
        b = length[below]
        total = a + b
        virtual = total - a
        error = (a - (total - virtual)) + (b - virtual)
        error = error + low[below]
        top = total + error
        high[here] = top
        low[here] = error - (top - total)

    out: NDArray[np.float64] = np.where(rank >= 0, high, np.nan)

    return out
