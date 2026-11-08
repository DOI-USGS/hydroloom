"""Return junctions below splits (add_return_divergence.md Algorithm step 4).

Language-local kernel below the frame boundary (K-1, K-9). Flowlines are dense
positions ``0 .. n - 1``; nodes are dense codes with -1 for a missing node
(K-4). Identifiers never enter.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray

from hydroloom._kernels.divergence import _flowlines_at, _node_count

__all__ = ["return_flags"]


def return_flags(
    fromnode: NDArray[np.int64],
    tonode: NDArray[np.int64],
    minor: NDArray[np.bool_],
) -> NDArray[np.bool_]:
    """Mark the flowlines that leave a return junction.

    A split is a node that two or more flowlines start from. At each split,
    independently of every other, the main set holds the flowlines that do
    not belong to ``minor`` and every flowline a chain of connections reaches
    from them. The diverted set holds the minor flowlines and every flowline
    reached from them, less the main set. A return junction is a node at
    which two or more flowlines of the two sets together end, at least one of
    them in the diverted set, and every flowline that starts at a return
    junction is marked. A split with no return junction marks nothing. A
    connection joins a flowline to every flowline that starts at its end
    node; a missing node joins nothing and is never a junction.

    Parameters
    ----------
    fromnode, tonode : NDArray[np.int64]
        Length n, the node code at the start and the end of each flowline, -1
        where missing.
    minor : NDArray[np.bool_]
        Length n, whether the flowline is a minor path at the split it
        starts from; read only where two or more flowlines start at its
        ``fromnode``.

    Returns
    -------
    NDArray[np.bool_]
        Length n, true on every flowline that starts at a return junction of
        some split.
    """
    n = len(fromnode)
    marked = np.zeros(n, dtype=np.bool_)
    if n == 0:
        return marked

    first = np.asarray(fromnode, dtype=np.int64)
    last = np.asarray(tonode, dtype=np.int64)
    m = _node_count(first, last)

    pointer, members = _flowlines_at(first, m)
    ptr: list[int] = pointer.tolist()
    starting: list[int] = members.tolist()
    ends: list[int] = last.tolist()
    is_minor: list[bool] = np.asarray(minor, dtype=np.bool_).tolist()
    ends_held = last >= 0
    starts_held = first >= 0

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
        main = np.array(
            reached([u for u in leaving if not is_minor[u]], None), dtype=np.bool_
        )
        diverted = np.array(
            reached([u for u in leaving if is_minor[u]], main.tolist()),
            dtype=np.bool_,
        )

        # Flowlines of either set that end at each node, and those diverted.
        both = (main | diverted) & ends_held
        ending = np.bincount(last[both], minlength=m)
        ending_diverted = np.bincount(last[diverted & ends_held], minlength=m)
        junction = (ending >= 2) & (ending_diverted >= 1)
        marked |= starts_held & junction[np.maximum(first, 0)]

    return marked
