"""Named sequential kernels (SPEC K-6, K-7): the many-start DFS and bridges.

Below the frame boundary (K-1, K-9). Each kernel here carries the signature
its algorithm description states, the same in both languages (K-6, K-10).
Nodes are dense positions ``0 .. n - 1``; identifiers never enter. Kernels are
plain loops over arrays (K-7), single-threaded and deterministic (K-8).
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["dfs_paths", "find_bridges"]

# The stack entry that marks a break (navigate_network_dfs.md Algorithm step 6,
# K-4: -1, never 0).
_BREAK = -1

# The arrival edge of a DFS root (get_bridge_flowlines.md Algorithm, K-4).
_NO_EDGE = -1


def dfs_paths(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    starts: NDArray[np.int64],
    main: NDArray[np.bool_] | None,
    reset: bool,
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.int64]]:
    """Walk depth first from each start, splitting each walk into paths.

    navigate_network_dfs.md Signature and Algorithm step 4. A node is
    visited the first time it is popped. Expanding a node with no neighbor
    pushes one break; expanding any other node pushes, for each neighbor slot
    in reverse CSR order, a break if the slot is already followed, else the
    neighbor, then marks every slot of the node followed. With ``main``, only
    unfollowed slots whose flag is true are pushed, and no break. A popped
    break ends the current path at the next popped node. With ``reset``,
    visited nodes and followed slots are cleared before each start.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The CSR graph in the walk direction, each neighbor list in the order
        siblings are taken (identifier byte order, D-5, D-6).
    starts : NDArray[np.int64]
        Dense positions, unique, in the order they are walked.
    main : NDArray[np.bool_] or None
        Length m, aligned with ``indices``; when given, only slots flagged
        true are followed.
    reset : bool
        Clear visited nodes and followed slots before each start.

    Returns
    -------
    visit : NDArray[np.int64]
        Dense positions in visit order, all starts concatenated.
    path : NDArray[np.int64]
        Aligned with ``visit``, the 0-based path within its start.
    start_ptr : NDArray[np.int64]
        Length k + 1; the visits of start j are
        ``visit[start_ptr[j]:start_ptr[j + 1]]``.
    """
    ptr = np.asarray(indptr, dtype=np.int64).tolist()
    nbr = np.asarray(indices, dtype=np.int64).tolist()
    flags = None if main is None else np.asarray(main, dtype=bool).tolist()
    n = len(ptr) - 1
    m = len(nbr)

    visited = [False] * n
    followed = [False] * m
    visit: list[int] = []
    path: list[int] = []
    start_ptr = [0]
    for start in np.asarray(starts, dtype=np.int64).tolist():
        if reset:
            visited = [False] * n
            followed = [False] * m

        # LIFO stack (K-8); the break flag and current path length decide
        # where a path closes.
        stack = [start]
        broken = False
        current = 0
        number = 0
        while stack:
            node = stack.pop()
            if node == _BREAK:
                broken = True
                continue
            if broken:
                if current:
                    number += 1
                    current = 0
                broken = False
            if not visited[node]:
                visited[node] = True
                visit.append(node)
                path.append(number)
                current += 1

            lo, hi = ptr[node], ptr[node + 1]
            if lo == hi:
                # A terminal pushes one break on every arrival (D3-156).
                if flags is None:
                    stack.append(_BREAK)
                continue
            for slot in range(hi - 1, lo - 1, -1):
                if flags is None:
                    stack.append(_BREAK if followed[slot] else nbr[slot])
                elif flags[slot] and not followed[slot]:
                    stack.append(nbr[slot])
                followed[slot] = True

        start_ptr.append(len(visit))

    return (
        np.asarray(visit, dtype=np.int64),
        np.asarray(path, dtype=np.int64),
        np.asarray(start_ptr, dtype=np.int64),
    )


def find_bridges(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    edge_id: NDArray[np.int64],
    n_edges: int | np.int64,
) -> NDArray[np.int64]:
    """Return the edges whose removal disconnects their two ends.

    get_bridge_flowlines.md Signature and Algorithm step 5: Tarjan's
    discovery-time and low-value walk, with an explicit stack so a long path
    does not exhaust the call stack. The walk skips only the entries of the
    edge it arrived by, compared by ``edge_id``, so of two parallel edges
    neither is a bridge; a self-loop's entries lead to the node itself and
    lower nothing. An edge is a bridge when ``low[v] > disc[u]``, strictly.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The undirected graph in CSR, two entries per edge (both in one range
        for a self-loop). Neighbor order does not change the result.
    edge_id : NDArray[np.int64]
        Aligned with ``indices``, the dense position of the edge each entry
        belongs to, ``0 .. n_edges - 1``.
    n_edges : int
        The number of edges.

    Returns
    -------
    bridges : NDArray[np.int64]
        Dense positions of the bridge edges, each once, ascending.
    """
    ptr = np.asarray(indptr, dtype=np.int64).tolist()
    nbr = np.asarray(indices, dtype=np.int64).tolist()
    eid = np.asarray(edge_id, dtype=np.int64).tolist()
    p = len(ptr) - 1

    disc = [-1] * p
    low = [0] * p
    bridge = [False] * int(n_edges)
    time = 0
    for root in range(p):
        if disc[root] != -1:
            continue
        disc[root] = low[root] = time
        time += 1

        # One frame per open node: the node, the edge it was reached by, and
        # its next unread slot.
        nodes = [root]
        arrivals = [_NO_EDGE]
        slots = [ptr[root]]
        while nodes:
            v = nodes[-1]
            slot = slots[-1]
            if slot < ptr[v + 1]:
                slots[-1] = slot + 1
                e = eid[slot]
                if e == arrivals[-1]:
                    continue
                w = nbr[slot]
                if disc[w] == -1:
                    disc[w] = low[w] = time
                    time += 1
                    nodes.append(w)
                    arrivals.append(e)
                    slots.append(ptr[w])
                elif disc[w] < low[v]:
                    low[v] = disc[w]
                continue

            # v is finished: pass its low value to its parent u.
            nodes.pop()
            e = arrivals.pop()
            slots.pop()
            if nodes:
                u = nodes[-1]
                if low[v] < low[u]:
                    low[u] = low[v]
                if low[v] > disc[u]:
                    bridge[e] = True

    return np.flatnonzero(np.asarray(bridge, dtype=bool)).astype(np.int64)
