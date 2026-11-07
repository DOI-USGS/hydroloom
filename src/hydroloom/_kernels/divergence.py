"""Coastal reach and main-path choice at splits (add_divergence.md steps 3 to 6).

Language-local kernel below the frame boundary (K-1, K-9). Flowlines are dense
positions ``0 .. n - 1``; nodes are dense codes ``0 .. m - 1`` with -1 for a
missing node (K-4). Names are codes, equal where the names are equal, -1 for no
name. Identifiers never enter; ``rank`` carries their byte order (D-9).
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["coastal_reach", "divergence_codes"]


def _node_count(fromnode: NDArray[np.int64], tonode: NDArray[np.int64]) -> int:
    # The number of node codes in use; -1 (missing) is not one.
    codes = np.concatenate([fromnode, tonode, np.array([-1], dtype=np.int64)])

    return int(codes.max()) + 1


def _group(
    node: NDArray[np.int64], m: int
) -> tuple[NDArray[np.int64], NDArray[np.int64]]:
    # The positions carrying each node code, in position order: the node's
    # positions are members[pointer[node]:pointer[node + 1]].
    held = np.flatnonzero(node >= 0).astype(np.int64)
    members = held[np.argsort(node[held], kind="stable")]
    counts = np.bincount(node[held], minlength=m)
    pointer = np.zeros(m + 1, dtype=np.int64)
    np.cumsum(counts, out=pointer[1:])

    return pointer, members


def coastal_reach(
    fromnode: NDArray[np.int64],
    tonode: NDArray[np.int64],
    start: NDArray[np.bool_],
) -> NDArray[np.bool_]:
    """Mark the flowlines that reach a start flowline downstream.

    A flowline is marked where it is a start or where it ends at the node a
    marked flowline starts from. One walk upstream from every start at once
    gives the set, so it does not depend on the order of the starts (D-7).

    Parameters
    ----------
    fromnode, tonode : NDArray[np.int64]
        Length n, the node code at the start and the end of each flowline, -1
        where missing; a missing node connects to nothing.
    start : NDArray[np.bool_]
        Length n, the flowlines the walk starts from.

    Returns
    -------
    NDArray[np.bool_]
        Length n, true on a start and on every flowline upstream of one.
    """
    n = len(fromnode)
    m = _node_count(fromnode, tonode)
    pointer, members = _group(np.asarray(tonode, dtype=np.int64), m)
    ptr = pointer.tolist()
    ending = members.tolist()
    first = np.asarray(fromnode, dtype=np.int64).tolist()

    reached = np.asarray(start, dtype=np.bool_).tolist()
    stack = [i for i in range(n) if reached[i]]
    while stack:
        node = first[stack.pop()]
        if node < 0:
            continue
        for upstream in ending[ptr[node] : ptr[node + 1]]:
            if not reached[upstream]:
                reached[upstream] = True
                stack.append(upstream)

    return np.asarray(reached, dtype=np.bool_)


def _upstream_name(
    up: list[int],
    down: list[int],
    name: list[int],
    major: list[bool],
    count: list[int],
    rank: list[int],
) -> int:
    # Step 4: the name read from the flowlines that end at a split, -1 for none.
    if not up:
        return -1
    kept = up
    if len(kept) > 1:
        named = [u for u in kept if name[u] >= 0]
        if len(named) == 1:
            kept = named
    if len(kept) > 1:
        below = {name[d] for d in down if name[d] >= 0}
        matching = [u for u in kept if name[u] >= 0 and name[u] in below]
        if len(matching) == 1:
            kept = matching
    if len(kept) > 1:
        largest = [u for u in kept if major[u]]
        if len(largest) == 1:
            kept = largest
    if len(kept) > 1:
        names = {name[u] for u in kept if name[u] >= 0}
        carried = [u for u in kept if name[u] >= 0]
        if len(carried) >= 2:
            top = max(count[v] for v in names)
            best = [v for v in names if count[v] == top]
            if len(best) == 1:
                kept = [u for u in kept if name[u] == best[0]]
    if len(kept) > 1:
        kept = [min(kept, key=lambda u: rank[u])]

    return name[kept[0]]


def _main_path(
    down: list[int],
    upstream: int,
    name: list[int],
    major: list[bool],
    coastal: list[bool],
    rank: list[int],
) -> int:
    # Step 5: the tests in order; a test settles the split where exactly one
    # downstream flowline passes it.
    named = [name[d] >= 0 for d in down]
    big = [major[d] for d in down]
    coast = [coastal[d] for d in down]
    same = [upstream >= 0 and name[d] == upstream for d in down]
    some_named, some_major, some_coastal = any(named), any(big), any(coast)
    count = len(down)

    def both(*flags: list[bool]) -> list[int]:
        return [i for i in range(count) if all(f[i] for f in flags)]

    tests: list[tuple[bool, list[int]]] = []
    if upstream >= 0:
        tests += [
            (True, both(same, big, coast)),
            (True, both(same, big)),
            (True, both(same)),
        ]
    tests += [
        (some_named and some_major and some_coastal, both(named, big, coast)),
        (not some_named and some_major and some_coastal, both(big, coast)),
        (some_named and some_coastal, both(named, coast)),
        (some_coastal, both(coast)),
        (some_named and not some_coastal and some_major, both(named)),
        (some_major, both(big)),
        (some_named and not some_coastal, both(named)),
    ]
    for guard, passing in tests:
        if guard and len(passing) == 1:
            return down[passing[0]]

    return min(down, key=lambda d: rank[d])


def divergence_codes(
    fromnode: NDArray[np.int64],
    tonode: NDArray[np.int64],
    name: NDArray[np.int64],
    major: NDArray[np.bool_],
    coastal: NDArray[np.bool_],
    rank: NDArray[np.int64],
) -> NDArray[np.int32]:
    """Code each flowline 0, 1, or 2 by its place at a split.

    A split is a node that two or more flowlines start from. At each split the
    main path is chosen by the upstream name (the name read from the
    flowlines that end there), then by the downstream flowlines' names, types,
    and reach to the coast, and by identifier byte order where no test settles
    it (D-9). The main path is coded 1, every other flowline that starts at the
    split 2, and every flowline that starts at no split 0.

    Parameters
    ----------
    fromnode, tonode : NDArray[np.int64]
        Length n, the node code at the start and the end of each flowline, -1
        where missing.
    name : NDArray[np.int64]
        Length n, a code per distinct name, -1 where there is no name.
    major : NDArray[np.bool_]
        Length n, whether the flowline is of a major type.
    coastal : NDArray[np.bool_]
        Length n, whether the flowline reaches a coastal terminal.
    rank : NDArray[np.int64]
        Length n, the rank of each flowline's identifier in byte order.

    Returns
    -------
    NDArray[np.int32]
        Length n, the divergence code of each flowline.
    """
    n = len(fromnode)
    code = np.zeros(n, dtype=np.int32)
    if n == 0:
        return code

    m = _node_count(fromnode, tonode)
    out_ptr, leaving = _group(np.asarray(fromnode, dtype=np.int64), m)
    in_ptr, ending = _group(np.asarray(tonode, dtype=np.int64), m)
    leaves, arrives = leaving.tolist(), ending.tolist()
    ptr_out, ptr_in = out_ptr.tolist(), in_ptr.tolist()

    names = np.asarray(name, dtype=np.int64)
    counts = np.bincount(names[names >= 0]).tolist() if (names >= 0).any() else []
    name_list, rank_list = names.tolist(), np.asarray(rank, dtype=np.int64).tolist()
    major_list = np.asarray(major, dtype=np.bool_).tolist()
    coastal_list = np.asarray(coastal, dtype=np.bool_).tolist()
    codes = [0] * n

    for node in range(m):
        down = leaves[ptr_out[node] : ptr_out[node + 1]]
        if len(down) < 2:
            continue
        up = arrives[ptr_in[node] : ptr_in[node + 1]]
        read = _upstream_name(up, down, name_list, major_list, counts, rank_list)
        main = _main_path(down, read, name_list, major_list, coastal_list, rank_list)
        for d in down:
            codes[d] = 2
        codes[main] = 1

    return np.asarray(codes, dtype=np.int32)
