"""Graph walks over CSR: strongly connected components (SPEC D-8), walks, paths.

Language-local kernel below the frame boundary (K-1, K-9). Nodes are dense
positions ``0 .. n - 1``; identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray
from scipy.sparse import csr_array  # type: ignore[import-untyped]
from scipy.sparse.csgraph import (  # type: ignore[import-untyped]
    connected_components,
)

__all__ = ["connected_paths", "has_cycle", "strong_components", "topo_walk"]


def strong_components(
    indptr: NDArray[np.int64], indices: NDArray[np.int64]
) -> NDArray[np.int64]:
    """Label the strongly connected components of a directed CSR graph.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The CSR graph.

    Returns
    -------
    NDArray[np.int64]
        Length n, the component label of each node, ``0 .. k - 1``.
    """
    n = len(indptr) - 1
    if n == 0:
        return np.zeros(0, dtype=np.int64)

    graph = csr_array(
        (np.ones(len(indices), dtype=np.int8), indices, indptr), shape=(n, n)
    )
    _, labels = connected_components(graph, directed=True, connection="strong")

    return np.asarray(labels, dtype=np.int64)


def has_cycle(indptr: NDArray[np.int64], indices: NDArray[np.int64]) -> bool:
    """Return whether a directed CSR graph holds a cycle.

    A cycle is a strongly connected component larger than one node or a
    self-loop (D-8).

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The CSR graph.

    Returns
    -------
    bool
        ``True`` when the graph holds a cycle.
    """
    indptr = np.asarray(indptr, dtype=np.int64)
    indices = np.asarray(indices, dtype=np.int64)
    n = len(indptr) - 1
    owner = np.repeat(np.arange(n, dtype=np.int64), np.diff(indptr))
    if bool(np.any(owner == indices)):
        return True

    sizes = np.bincount(strong_components(indptr, indices))

    return bool(np.any(sizes > 1))


def topo_walk(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    countdown: NDArray[np.int64],
    starts: NDArray[np.int64],
) -> tuple[NDArray[np.int64], NDArray[np.int64]]:
    """Walk upstream from each start, depth first (sort_network.md step 5).

    Each start is walked in two passes. The first finds the nodes the walk
    visits, each once, with the countdowns carried from earlier walks: a
    neighbor whose countdown is 1 is pushed, any other is decremented. The
    second visits those nodes depth first with each countdown set to the
    node's downstream connections among them, so a node an earlier walk
    visited comes once, after its downstream nodes in this walk. The graph
    must be acyclic.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream CSR: the neighbors of node i are the nodes that drain to
        it, in the order they are taken.
    countdown : NDArray[np.int64]
        Length n, each node's number of downstream connections; not modified.
    starts : NDArray[np.int64]
        Dense positions, in the order they are walked.

    Returns
    -------
    visits : NDArray[np.int64]
        Dense positions in visit order; a node visited from two walks appears
        twice, and never twice within one walk.
    walks : NDArray[np.int64]
        Aligned with ``visits``, the position in ``starts`` of the walk that
        made each visit.
    """
    ptr = np.asarray(indptr, dtype=np.int64).tolist()
    up = np.asarray(indices, dtype=np.int64).tolist()
    left = np.asarray(countdown, dtype=np.int64).tolist()
    member = [False] * len(left)
    local = [0] * len(left)

    visits: list[int] = []
    walks: list[int] = []
    for walk, start in enumerate(np.asarray(starts, dtype=np.int64).tolist()):
        # Pass 1: the nodes this walk visits, carrying the countdowns.
        # LIFO stacks throughout (K-8: sequential and deterministic).
        found: list[int] = []
        stack = [start]
        while stack:
            node = stack.pop()
            if member[node]:
                continue
            member[node] = True
            found.append(node)
            for neighbor in up[ptr[node] : ptr[node + 1]]:
                if left[neighbor] == 1:
                    stack.append(neighbor)
                else:
                    left[neighbor] -= 1

        # Pass 2: each found node's downstream connections among the found.
        for node in found:
            for neighbor in up[ptr[node] : ptr[node + 1]]:
                if member[neighbor]:
                    local[neighbor] += 1
        stack = [start]
        while stack:
            node = stack.pop()
            visits.append(node)
            walks.append(walk)
            for neighbor in up[ptr[node] : ptr[node + 1]]:
                if not member[neighbor]:
                    continue
                if local[neighbor] == 1:
                    stack.append(neighbor)
                else:
                    local[neighbor] -= 1

        for node in found:
            member[node] = False
            local[node] = 0

    return np.asarray(visits, dtype=np.int64), np.asarray(walks, dtype=np.int64)


def connected_paths(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    starts: NDArray[np.int64],
    left: NDArray[np.int64],
    right: NDArray[np.int64],
) -> tuple[NDArray[np.bool_], NDArray[np.int64], NDArray[np.int64]]:
    """Find the path between the outlets of each pair (navigate_connected_paths.md).

    The chain below a start is the node its one downstream neighbor is, that
    node's downstream neighbor, and so on to a terminal; the start is not in
    its chain, and a terminal's chain is empty. A pair is connected when the
    two terminals are the same node. Below the point where the two chains
    meet they are one sequence, so the path is the part of the first chain
    before that point, then the part of the second before it, reversed.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The downstream CSR, at most one neighbor per node, and acyclic.
    starts : NDArray[np.int64]
        Length k, the dense positions of the outlets.
    left, right : NDArray[np.int64]
        Length p, the pairs, as positions in ``starts``.

    Returns
    -------
    keep : NDArray[np.bool_]
        Length p, whether the pair is connected.
    path_indptr : NDArray[np.int64]
        Length q + 1 for the q connected pairs, in pair order.
    path_nodes : NDArray[np.int64]
        Dense positions; the path of the j-th connected pair is
        ``path_nodes[path_indptr[j]:path_indptr[j + 1]]``, in walk order from
        the first outlet to the second. Empty where the two meet at their
        outlets.
    """
    ptr = np.asarray(indptr, dtype=np.int64).tolist()
    down = np.asarray(indices, dtype=np.int64).tolist()

    chains: list[list[int]] = []
    terminals: list[int] = []
    for start in np.asarray(starts, dtype=np.int64).tolist():
        chain: list[int] = []
        node = start
        # A terminal is an empty range (K-4).
        while ptr[node + 1] > ptr[node]:
            node = down[ptr[node]]
            chain.append(node)
        chains.append(chain)
        terminals.append(node)

    first = np.asarray(left, dtype=np.int64).tolist()
    second = np.asarray(right, dtype=np.int64).tolist()
    keep = [False] * len(first)
    nodes: list[int] = []
    path_ptr = [0]
    for pair, (a, b) in enumerate(zip(first, second, strict=True)):
        if terminals[a] != terminals[b]:
            continue
        chain_a, chain_b = chains[a], chains[b]
        # The common end of the two chains: both are the one chain below the
        # point where they meet.
        shared = 0
        limit = min(len(chain_a), len(chain_b))
        while shared < limit and chain_a[-1 - shared] == chain_b[-1 - shared]:
            shared += 1
        nodes.extend(chain_a[: len(chain_a) - shared])
        nodes.extend(reversed(chain_b[: len(chain_b) - shared]))
        keep[pair] = True
        path_ptr.append(len(nodes))

    return (
        np.asarray(keep, dtype=np.bool_),
        np.asarray(path_ptr, dtype=np.int64),
        np.asarray(nodes, dtype=np.int64),
    )
