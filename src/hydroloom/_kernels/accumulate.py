"""Downstream accumulation: one sorted pass (SPEC D-12).

Language-local kernel below the frame boundary (K-1, K-9). Positions are dense
``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = [
    "downstream_sum",
    "stream_level",
    "stream_order",
    "upstream_sum",
    "upstream_total",
]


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


def upstream_sum(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    value: NDArray[np.float64],
    factor: NDArray[np.float64],
    order: NDArray[np.int64],
) -> NDArray[np.float64]:
    """Accumulate each position's value and a fraction of its upstream totals.

    Visiting positions in ``order``, a position with no upstream neighbor
    keeps its ``value``. Any other takes ``value[i] + factor[i] * s``, where
    ``s`` adds the totals of its upstream neighbors in CSR order, starting
    from 0.0 (D-12).

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream CSR: the neighbors that drain into position i are
        ``indices[indptr[i]:indptr[i + 1]]``, each once.
    value : NDArray[np.float64]
        Length n, the value of each position.
    factor : NDArray[np.float64]
        Length n, the share of its upstream totals each position takes.
    order : NDArray[np.int64]
        Every position once, each after all its upstream neighbors.

    Returns
    -------
    NDArray[np.float64]
        Length n, the accumulated value of each position.
    """
    start = np.asarray(indptr, dtype=np.int64).tolist()
    upstream = np.asarray(indices, dtype=np.int64).tolist()
    own = np.asarray(value, dtype=np.float64).tolist()
    share = np.asarray(factor, dtype=np.float64).tolist()
    total = list(own)

    for node in np.asarray(order, dtype=np.int64).tolist():
        above = upstream[start[node] : start[node + 1]]
        if not above:
            continue

        carried = 0.0
        for u in above:
            carried += total[u]
        total[node] = own[node] + share[node] * carried

    return np.asarray(total, dtype=np.float64)


def upstream_total(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    value: NDArray[np.float64],
    bridge: NDArray[np.int64],
    order: NDArray[np.int64],
) -> NDArray[np.float64]:
    """Sum each position's value and every position upstream of it, once each.

    Visiting positions in ``order``, a position with no upstream neighbor
    keeps its ``value``. If every upstream neighbor is a bridge, it takes
    ``value[i]`` plus their totals. Otherwise it walks upstream through the
    neighbors that are not bridges, stopping at each bridge reached, and takes
    the values of the position and of every non-bridge reached, plus the total
    of every bridge reached, each counted once. The walk visits neighbors in
    CSR order, so the order of the additions is fixed (D-12).

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream CSR: the neighbors that drain into position i are
        ``indices[indptr[i]:indptr[i + 1]]``, each once.
    value : NDArray[np.float64]
        Length n, the value of each position.
    bridge : NDArray[np.int64]
        Length n, 1 where the position is a bridge and 0 elsewhere.
    order : NDArray[np.int64]
        Every position once, each after all its upstream neighbors.

    Returns
    -------
    NDArray[np.float64]
        Length n, the total of each position.
    """
    start = np.asarray(indptr, dtype=np.int64).tolist()
    upstream = np.asarray(indices, dtype=np.int64).tolist()
    own = np.asarray(value, dtype=np.float64).tolist()
    is_bridge = np.asarray(bridge, dtype=np.int64).tolist()
    total = list(own)

    for node in np.asarray(order, dtype=np.int64).tolist():
        above = upstream[start[node] : start[node + 1]]
        if not above:
            continue

        plain = own[node]
        carried = 0.0
        seen = {node}
        stack = [node]
        while stack:
            here = stack.pop()
            for u in upstream[start[here] : start[here + 1]]:
                if u in seen:
                    continue
                seen.add(u)
                if is_bridge[u]:
                    carried += total[u]
                else:
                    plain += own[u]
                    stack.append(u)
        total[node] = plain + carried

    return np.asarray(total, dtype=np.float64)


def stream_order(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    minor: NDArray[np.int64],
    order: NDArray[np.int64],
) -> tuple[NDArray[np.int64], NDArray[np.int64]]:
    """Give each position its stream order and stream calculator in one pass.

    Every position starts at order 1 and calculator 1, and a minor position at
    calculator 0. Visiting positions in ``order``, a position with upstream
    neighbors reads their orders ``o`` and calculators ``c``. If some but not
    all ``c`` are 0, the orders whose ``c`` is 0 are dropped, and ``m`` is the
    largest order left. Then:

    1. a minor position takes order ``m`` and keeps calculator 0;
    2. else, if not every ``c`` is 0 and two or more orders equal ``m``, it takes
       order ``m + 1`` and calculator ``m + 1``;
    3. else, if not every ``c`` is 0, it takes order ``m`` and calculator ``m``;
    4. else it takes order ``m`` and calculator 0.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream CSR: the neighbors of position i flow into it and are
        ``indices[indptr[i]:indptr[i + 1]]``, each once.
    minor : NDArray[np.int64]
        Length n, 1 where the position is a minor path and 0 elsewhere.
    order : NDArray[np.int64]
        Every position once, each after all its upstream neighbors.

    Returns
    -------
    stream_order, stream_calculator : NDArray[np.int64]
        Length n, the order and the calculator of each position.
    """
    start = np.asarray(indptr, dtype=np.int64).tolist()
    upstream = np.asarray(indices, dtype=np.int64).tolist()
    calculator = [0 if flag else 1 for flag in np.asarray(minor).tolist()]
    rank = [1] * len(calculator)

    for node in np.asarray(order, dtype=np.int64).tolist():
        above = upstream[start[node] : start[node + 1]]
        if not above:
            continue

        zeros = sum(1 for u in above if calculator[u] == 0)
        every = zeros == len(above)
        counted = [rank[u] for u in above if every or calculator[u] > 0]
        top = max(counted)
        if calculator[node] == 0:
            rank[node] = top
        elif not every and counted.count(top) >= 2:
            rank[node] = calculator[node] = top + 1
        elif not every:
            rank[node] = calculator[node] = top
        else:
            rank[node] = top
            calculator[node] = 0

    return np.asarray(rank, dtype=np.int64), np.asarray(calculator, dtype=np.int64)


def stream_level(
    down: NDArray[np.int64],
    start: NDArray[np.int64],
    order: NDArray[np.int64],
) -> NDArray[np.int64]:
    """Give each position the level of the position it drains to, plus 1.

    Visiting positions in ``order``, a position with no downstream neighbor
    takes its ``start`` value and every other takes the level of its
    downstream neighbor plus 1.

    Parameters
    ----------
    down : NDArray[np.int64]
        Length n, the downstream position of each position, -1 where there is
        none.
    start : NDArray[np.int64]
        Length n, the level of a position with no downstream neighbor.
    order : NDArray[np.int64]
        Every position once, each after the position it drains to.

    Returns
    -------
    NDArray[np.int64]
        Length n, the level of each position.
    """
    downstream = np.asarray(down, dtype=np.int64).tolist()
    first = np.asarray(start, dtype=np.int64).tolist()
    level = [0] * len(downstream)

    for node in np.asarray(order, dtype=np.int64).tolist():
        below = downstream[node]
        level[node] = first[node] if below < 0 else level[below] + 1

    return np.asarray(level, dtype=np.int64)
