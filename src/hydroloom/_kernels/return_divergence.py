"""Return junctions below splits (add_return_divergence.md Algorithm step 4).

Language-local kernel below the frame boundary (K-1, K-9). Flowlines are dense
positions ``0 .. n - 1``; nodes are dense codes with -1 for a missing node
(K-4). Identifiers never enter; ``topo_sort`` carries the order of the sort of
every connection.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

from hydroloom._kernels import csr

__all__ = ["return_flags"]


def return_flags(
    fromnode: NDArray[np.int64],
    tonode: NDArray[np.int64],
    minor: NDArray[np.bool_],
    topo_sort: NDArray[np.int64],
) -> NDArray[np.bool_]:
    """Mark the flowlines that leave a return junction.

    A split is a node that two or more flowlines start from. At each split,
    independently of every other, the main set holds the flowlines that do
    not belong to ``minor`` and every flowline a chain of connections reaches
    from them. The diverted set holds the minor flowlines and every flowline
    reached from them, less the main set. A candidate is a flowline of the main
    set that a connection from the diverted set reaches. The return junction
    is the start of the candidate with the largest ``topo_sort``, and every
    flowline that starts there is marked. A split with no candidate marks
    nothing. A connection joins a flowline to every flowline that starts at
    its end node; a missing node joins nothing.

    Parameters
    ----------
    fromnode, tonode : NDArray[np.int64]
        Length n, the node code at the start and the end of each flowline, -1
        where missing.
    minor : NDArray[np.bool_]
        Length n, whether the flowline is a minor path at the split it
        starts from; read only where two or more flowlines start at its
        ``fromnode``.
    topo_sort : NDArray[np.int64]
        Length n, the position of each flowline in the sort of every
        connection, larger upstream and distinct for each flowline.

    Returns
    -------
    NDArray[np.bool_]
        Length n, true on every flowline that starts at the return junction
        of some split.
    """
    n = len(fromnode)
    marked = np.zeros(n, dtype=np.bool_)
    if n == 0:
        return marked

    first = np.asarray(fromnode, dtype=np.int64)
    last = np.asarray(tonode, dtype=np.int64)
    m = max(int(np.max(first)), int(np.max(last))) + 1

    # Flowlines starting at each node, in position order (D-3); a missing
    # node (-1) joins none.
    held = np.flatnonzero(first >= 0).astype(np.int64)
    pointer, members, _ = csr.from_edges(
        first[held], held, m, np.zeros(n, dtype=np.int64)
    )
    ptr: list[int] = pointer.tolist()
    starting: list[int] = members.tolist()
    ends: list[int] = last.tolist()
    begins: list[int] = first.tolist()
    is_minor: list[bool] = np.asarray(minor, dtype=np.bool_).tolist()
    order: list[int] = np.asarray(topo_sort, dtype=np.int64).tolist()

    def below(line: int) -> list[int]:
        node = ends[line]

        return starting[ptr[node] : ptr[node + 1]] if node >= 0 else []

    def reached(seeds: list[int], blocked: list[bool] | None) -> list[bool]:
        # The seeds and every flowline a chain of connections reaches from
        # them; a blocked flowline is neither entered nor walked past.
        seen = [False] * n
        stack: list[int] = []
        for seed in seeds:
            if not seen[seed] and (blocked is None or not blocked[seed]):
                seen[seed] = True
                stack.append(seed)
        while stack:
            for onward in below(stack.pop()):
                if not seen[onward] and (blocked is None or not blocked[onward]):
                    seen[onward] = True
                    stack.append(onward)

        return seen

    for node in np.flatnonzero(np.diff(pointer) >= 2).tolist():
        leaving = starting[ptr[node] : ptr[node + 1]]
        main = reached([u for u in leaving if not is_minor[u]], None)
        diverted = reached([u for u in leaving if is_minor[u]], main)

        best = -1
        for line in range(n):
            if not diverted[line]:
                continue
            for onward in below(line):
                if main[onward] and (best < 0 or order[onward] > order[best]):
                    best = onward
        if best < 0:
            continue

        junction = begins[best]
        for line in starting[ptr[junction] : ptr[junction + 1]]:
            marked[line] = True

    return marked
