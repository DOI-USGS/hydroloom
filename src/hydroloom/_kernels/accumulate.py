"""Downstream accumulation: one sorted pass (SPEC D-12).

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["downstream_sum"]


def downstream_sum(
    down: NDArray[np.int64],
    weight: NDArray[np.float64],
    order: NDArray[np.int64],
) -> NDArray[np.float64]:
    """Sum the weights downstream of each position, not counting its own.

    Visiting positions in ``order``, a position with no downstream neighbor
    gets 0.0 and every other gets the value of its downstream neighbor plus
    that neighbor's weight, in that order of operands (D-12): one float64
    addition per position. A missing weight (NaN) makes the value of every
    position that drains to it NaN, and its own value is unaffected.

    Parameters
    ----------
    down : NDArray[np.int64]
        Length n, the downstream position of each position, -1 where there is
        none.
    weight : NDArray[np.float64]
        Length n, the weight of each position.
    order : NDArray[np.int64]
        Every position once, each after the position it drains to.

    Returns
    -------
    NDArray[np.float64]
        Length n, the summed weight downstream of each position.
    """
    downstream = np.asarray(down, dtype=np.int64).tolist()
    weights = np.asarray(weight, dtype=np.float64).tolist()
    total = [0.0] * len(downstream)

    for node in np.asarray(order, dtype=np.int64).tolist():
        below = downstream[node]
        if below >= 0:
            total[node] = total[below] + weights[below]

    return np.asarray(total, dtype=np.float64)
