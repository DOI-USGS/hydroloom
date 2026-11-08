"""Named sequential kernels (SPEC K-6, K-7): the many-start DFS, bridges, level paths.

Below the frame boundary (K-1, K-9). Each kernel here carries the signature
its algorithm description states, the same in both languages (K-6, K-10).
Nodes are dense positions ``0 .. n - 1``; identifiers never enter. Kernels are
plain loops over arrays (K-7), single-threaded and deterministic (K-8).
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

__all__ = ["dfs_paths", "find_bridges", "level_paths", "navigate_hydro", "pfafstetter"]

# The most tributaries that split a unit (add_pfafstetter.md Algorithm step 6).
_SPLIT = 4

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


def level_paths(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    priority: NDArray[np.int64],
    weight: NDArray[np.float64],
    id_rank: NDArray[np.int64],
) -> NDArray[np.int64]:
    """Return the outlet of the level path each position is on.

    add_levelpaths.md Signature and Algorithm step 8. The main upstream
    flowline of position ``i`` is the member ``j`` of its range with the
    smallest ``priority[j]``; among those the largest ``weight[j]``, compared
    exactly; among those the smallest ``id_rank[j]``. The third key is
    distinct across positions, so the choice does not depend on the order
    within a range. A level path starts at a position that is no position's
    main upstream flowline and continues upstream through main upstream
    flowlines until a position with an empty range.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream graph in CSR: the range of position ``i`` holds the
        positions whose downstream flowline is ``i``. Each position is in at
        most one range.
    priority : NDArray[np.int64]
        Length n, the name tier of each position (1, 2 or 3; smaller wins).
    weight : NDArray[np.float64]
        Length n, no missing value (larger wins).
    id_rank : NDArray[np.int64]
        Length n, the 0-based rank of each identifier in byte order, all
        distinct (smaller wins).

    Returns
    -------
    outlet : NDArray[np.int64]
        Length n, the position of the most downstream flowline on each
        position's level path. A position on a cycle, which no start
        reaches, is its own outlet.
    """
    ptr = np.asarray(indptr, dtype=np.int64)
    members = np.asarray(indices, dtype=np.int64)
    n = len(ptr) - 1

    # Main upstream flowline of each position, -1 where the range is empty
    # (K-4). One stable sort on (owner, priority, -weight, id_rank).
    main = np.full(n, -1, dtype=np.int64)
    if len(members):
        owner = np.repeat(np.arange(n, dtype=np.int64), np.diff(ptr))
        order = np.lexsort(
            (
                np.asarray(id_rank, dtype=np.int64)[members],
                -np.asarray(weight, dtype=np.float64)[members],
                np.asarray(priority, dtype=np.int64)[members],
                owner,
            )
        )
        owner, members = owner[order], members[order]
        first = np.ones(len(owner), dtype=bool)
        first[1:] = owner[1:] != owner[:-1]
        main[owner[first]] = members[first]

    # A position is the start of its level path unless it is a main upstream
    # flowline; walk upstream from every start one step at a time.
    chosen = np.zeros(n, dtype=bool)
    chosen[main[main >= 0]] = True
    outlet = np.arange(n, dtype=np.int64)
    front = np.flatnonzero(~chosen).astype(np.int64)
    origin = front.copy()
    while len(front):
        up = main[front]
        reached = up >= 0
        front, origin = up[reached], origin[reached]
        outlet[front] = origin

    return outlet


def pfafstetter(
    indptr: NDArray[np.int64],
    indices: NDArray[np.int64],
    outlet: NDArray[np.int64],
    topo_sort: NDArray[np.int64],
    area: NDArray[np.float64],
    id_rank: NDArray[np.int64],
    max_level: int,
) -> NDArray[np.int64]:
    """Return the Pfafstetter codes of every position at every level.

    add_pfafstetter.md Signature and Algorithm steps 5 to 10. Each terminal
    position starts a level-1 unit whose main river is its level path. A unit
    is split at the four tributaries of its main river with the largest
    ``area`` (smallest ``id_rank`` first among equal areas, compared exactly),
    numbered upstream by the ``topo_sort`` of the flowline each enters, then
    by their own ``topo_sort``, then by ``id_rank``. The children are the
    tributary basins (digits 2, 4, 6, 8, the tributary's level path) and the
    interbasins of the main river between them (digits 1, 3, 5, 7, 9); a
    tributary that is a basin at a coarser level is no tributary. A unit with
    no tributary takes digit 1 at every finer level. A position the walk does
    not reach takes the codes of the first coded position downstream.

    Parameters
    ----------
    indptr, indices : NDArray[np.int64]
        The upstream graph in CSR: the range of position ``i`` holds the
        positions whose downstream flowline is ``i``. Order within a range
        does not bind.
    outlet : NDArray[np.int64]
        Length n, the position of the outlet of each position's level path
        (the shape ``level_paths`` returns).
    topo_sort : NDArray[np.int64]
        Length n, increasing upstream along a level path.
    area : NDArray[np.float64]
        Length n, no missing value.
    id_rank : NDArray[np.int64]
        Length n, the 0-based rank of each identifier in byte order, all
        distinct.
    max_level : int
        The number of levels, at least 1.

    Returns
    -------
    codes : NDArray[np.int64]
        Shape (n, ``max_level``); ``codes[i, k - 1]`` is the level-k code of
        position ``i``. A position on a cycle, which no terminal reaches,
        holds -1 (K-4).
    """
    ptr = np.asarray(indptr, dtype=np.int64)
    members_of = np.asarray(indices, dtype=np.int64)
    path_of = np.asarray(outlet, dtype=np.int64)
    topo = np.asarray(topo_sort, dtype=np.int64)
    size = np.asarray(area, dtype=np.float64)
    rank = np.asarray(id_rank, dtype=np.int64)
    n = len(ptr) - 1
    codes = np.full((n, max_level), -1, dtype=np.int64)
    if n == 0:
        return codes

    # Downstream position, -1 at a terminal (K-4).
    down = np.full(n, -1, dtype=np.int64)
    down[members_of] = np.repeat(np.arange(n, dtype=np.int64), np.diff(ptr))

    # The positions of each level path, found by the outlet they share.
    by_path = np.argsort(path_of, kind="stable")
    sorted_paths = path_of[by_path]

    def path(position: int) -> NDArray[np.int64]:
        key = path_of[position]
        lo = np.searchsorted(sorted_paths, key, side="left")
        hi = np.searchsorted(sorted_paths, key, side="right")
        found: NDArray[np.int64] = by_path[lo:hi]

        return found

    terminals = np.flatnonzero(down < 0)
    is_basin = np.zeros(n, dtype=bool)

    # Level by level; a unit is its code and the positions of its main river.
    units = [(0, path(int(o))) for o in terminals]
    for level in range(1, max_level + 1):
        children: list[tuple[int, NDArray[np.int64]]] = []
        for code, river in units:
            # Step 6: the level-path outlets entering the main river, other
            # than the basins of a coarser level.
            tributaries = [
                int(j)
                for i in river.tolist()
                for j in members_of[ptr[i] : ptr[i + 1]].tolist()
                if path_of[j] != path_of[i] and not is_basin[j]
            ]
            if not tributaries:
                # Step 8: not split; digit 1 at this and every finer level.
                for k in range(level, max_level + 1):
                    width = k - level + 1
                    codes[river, k - 1] = code * 10**width + (10**width - 1) // 9
                continue

            chosen = np.asarray(tributaries, dtype=np.int64)
            chosen = chosen[np.lexsort((rank[chosen], -size[chosen]))][:_SPLIT]
            chosen = chosen[
                np.lexsort((rank[chosen], topo[chosen], topo[down[chosen]]))
            ]
            bounds = topo[down[chosen]]

            # Step 7: interbasins by the entering flowline's topo_sort.
            digit = 2 * np.searchsorted(bounds, topo[river], side="left") + 1
            for d in np.unique(digit).tolist():
                part = river[digit == d]
                child = 10 * code + d
                codes[part, level - 1] = child
                children.append((child, part))

            # Step 7 and 9: a basin is the tributary's level path; it takes
            # the leading digits of its code at the coarser levels.
            for number, t in enumerate(chosen.tolist(), start=1):
                part = path(t)
                is_basin[part] = True
                child = 10 * code + 2 * number
                for j in range(level):
                    codes[part, level - 1 - j] = child // 10**j
                children.append((child, part))
        units = children if level < max_level else []

    # Step 10: a position the walk did not code takes the codes of the
    # position it drains to, filled downstream before upstream.
    queue = terminals.tolist()
    for i in queue:
        for j in members_of[ptr[i] : ptr[i + 1]].tolist():
            if codes[j, 0] < 0:
                codes[j] = codes[i]
            queue.append(j)

    return codes


def navigate_hydro(
    levelpath: NDArray[np.int64],
    topo_sort: NDArray[np.float64],
    dn: NDArray[np.int64],
    dn_levelpath: NDArray[np.int64],
    dn_minor: NDArray[np.int64],
    pathlength: NDArray[np.float64],
    length: NDArray[np.float64],
    start: int,
    mode: str,
    distance: float,
) -> NDArray[np.int64]:
    """Return the positions an attribute-guided walk reaches from ``start``.

    navigate_hydro_network.md Signature and Algorithm steps 4 to 9. Level
    paths are walked as ranges sorted on (``levelpath``, ``topo_sort``); no
    step chooses among equals, so no tie rank is passed. A comparison of
    ``topo_sort`` is at or above going upstream and at or below going
    downstream, and a distance boundary is inclusive. ``UM`` is the start's
    level path above the start. ``UT`` adds, until nothing grows, each level
    path whose outlet drains by its main connection into a position reached
    (whole), and each position not yet reached whose minor connection enters
    a position reached, with its level path above it; with a distance it adds
    single positions through either connection while ``pathlength`` is at or
    below the stop. ``DM`` is the start's level path at and below the start,
    then the level path of each main exit from the first position it can
    leave by, and ``DD`` also follows each minor connection the same way.

    An array the mode does not read may hold anything of length n.

    Parameters
    ----------
    levelpath : NDArray[np.int64]
        Length n, the dense code of each position's level path.
    topo_sort : NDArray[np.float64]
        Length n; only the comparisons at or above and at or below are read.
    dn : NDArray[np.int64]
        Length n, the position whose ``topo_sort`` is the row's downstream
        ``topo_sort``, or -1 for none (K-4). Unread for ``UM``.
    dn_levelpath : NDArray[np.int64]
        Length n, the level path code of the downstream flowline, or -1 where
        it is no level path of the table. Read for ``DM`` and ``DD``.
    dn_minor : NDArray[np.int64]
        Length n, the position of the minor downstream flowline, or -1 for
        none. Read for ``UT`` and ``DD``.
    pathlength, length : NDArray[np.float64]
        Length n, in the unit ``distance`` is in. Read only with a distance.
    start : int
        The start's position.
    mode : str
        ``"UT"``, ``"UM"``, ``"DM"``, or ``"DD"``.
    distance : float
        The distance, or NaN for none (K-4: 0 is a distance).

    Returns
    -------
    visit : NDArray[np.int64]
        The positions reached, each once, ascending.
    """
    if mode not in ("UT", "UM", "DM", "DD"):
        raise ValueError(f"unknown navigation mode {mode!r}")

    lp = np.asarray(levelpath, dtype=np.int64)
    ts = np.asarray(topo_sort, dtype=np.float64)
    pl = np.asarray(pathlength, dtype=np.float64)
    ln = np.asarray(length, dtype=np.float64)
    n = len(lp)
    s = int(start)
    limited = not bool(np.isnan(distance))

    # A distance shorter than the start's own length ends inside the start.
    if limited and distance < ln[s]:
        return np.asarray([s], dtype=np.int64)

    # Level-path ranges: positions sorted on (levelpath, topo_sort).
    order = np.lexsort((ts, lp)).astype(np.int64)
    sorted_lp = lp[order]
    sorted_ts = ts[order]

    def span(e: int) -> tuple[int, int]:
        lo = int(np.searchsorted(sorted_lp, lp[e], side="left"))
        hi = int(np.searchsorted(sorted_lp, lp[e], side="right"))

        return lo, hi

    def whole(e: int) -> NDArray[np.int64]:
        lo, hi = span(e)
        members: NDArray[np.int64] = order[lo:hi]

        return members

    def above(e: int) -> NDArray[np.int64]:
        # A(e): the level path of e with topo_sort at or above e's.
        lo, hi = span(e)
        k = lo + int(np.searchsorted(sorted_ts[lo:hi], ts[e], side="left"))
        members: NDArray[np.int64] = order[k:hi]

        return members

    def reverse(target: NDArray[np.int64]) -> tuple[list[int], list[int]]:
        # The positions pointing at each position, in CSR form as lists.
        has = np.flatnonzero(target >= 0)
        by = has[np.argsort(target[has], kind="stable")]
        counts = np.bincount(target[has], minlength=n)
        ptr: list[int] = np.concatenate(([0], np.cumsum(counts))).tolist()
        sources: list[int] = by.tolist()

        return ptr, sources

    inside = np.zeros(n, dtype=bool)

    if mode == "UM":
        inside[above(s)] = True
        if limited:
            inside &= pl <= pl[s] + distance
    elif mode == "UT":
        main_ptr, main_by = reverse(np.asarray(dn, dtype=np.int64))
        minor_ptr, minor_by = reverse(np.asarray(dn_minor, dtype=np.int64))
        stack: list[int] = []
        if limited:
            # Single positions through either connection, never past the stop.
            upstream_stop = pl[s] + distance
            inside[s] = True
            stack.append(s)
            while stack:
                u = stack.pop()
                for g in main_by[main_ptr[u] : main_ptr[u + 1]]:
                    if not inside[g] and pl[g] <= upstream_stop:
                        inside[g] = True
                        stack.append(g)
                for g in minor_by[minor_ptr[u] : minor_ptr[u + 1]]:
                    if not inside[g] and pl[g] <= upstream_stop:
                        inside[g] = True
                        stack.append(g)
        else:
            lp_of: list[int] = lp.tolist()

            def grow(members: NDArray[np.int64]) -> None:
                fresh = members[~inside[members]]
                inside[fresh] = True
                stack.extend(fresh.tolist())

            grow(above(s))
            while stack:
                u = stack.pop()
                for g in main_by[main_ptr[u] : main_ptr[u + 1]]:
                    # A tributary level path enters whole, by its outlet.
                    if not inside[g] and lp_of[g] != lp_of[u]:
                        grow(whole(g))
                for g in minor_by[minor_ptr[u] : minor_ptr[u + 1]]:
                    if not inside[g]:
                        grow(above(g))
    else:
        dn_of: list[int] = np.asarray(dn, dtype=np.int64).tolist()
        dn_lp_of: list[int] = np.asarray(dn_levelpath, dtype=np.int64).tolist()
        minor_of: list[int] = np.asarray(dn_minor, dtype=np.int64).tolist()
        lp_of = lp.tolist()
        pl_of: list[float] = pl.tolist()
        stop: float = float(pl[s] + ln[s] - distance) if limited else -np.inf

        # B(e) is a prefix of e's level path range, so the prefix already
        # reached, by range start, says which positions are new.
        reached: dict[int, int] = {}
        entries = [s]
        while entries:
            e = entries.pop()
            lo, hi = span(e)
            k = lo + int(np.searchsorted(sorted_ts[lo:hi], ts[e], side="right"))
            done = reached.get(lo, lo)
            if k <= done:
                continue
            reached[lo] = k
            for p in order[done:k].tolist():
                inside[p] = True
                # With a distance the walk goes on only from positions whose
                # downstream end is at or above the stop.
                if limited and pl_of[p] < stop:
                    continue
                if dn_lp_of[p] != lp_of[p] and dn_of[p] != -1:
                    entries.append(dn_of[p])
                if mode == "DD" and minor_of[p] != -1:
                    entries.append(minor_of[p])
        if limited:
            inside &= pl + ln >= stop

    visit: NDArray[np.int64] = np.flatnonzero(inside).astype(np.int64)

    return visit
