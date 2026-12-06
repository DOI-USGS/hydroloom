"""Endpoint matching: each flowline's end to the starts it drains to (D-10).

Language-local kernel below the frame boundary (K-1, K-9). Flowlines are dense
positions ``0 .. n - 1``; identifiers never enter. The end and start of each
flowline arrive as coordinate arrays, the search radius in the units of those
coordinates, and the meters in one coordinate unit; the identifier byte-order
rank of each flowline orders every neighbor list, as in `csr.from_edges`.
"""

from __future__ import annotations

import numpy as np
from numpy.typing import NDArray
from scipy.spatial import cKDTree  # type: ignore[import-untyped]

from hydroloom._kernels import csr

__all__ = ["match_endpoints"]


def match_endpoints(
    end_x: NDArray[np.float64],
    end_y: NDArray[np.float64],
    start_x: NDArray[np.float64],
    start_y: NDArray[np.float64],
    radius: float,
    scale: float,
    tie_tol: float | None,
    rank: NDArray[np.int64],
) -> tuple[NDArray[np.int64], NDArray[np.int64]]:
    """Match the end of each flowline to the starts within a radius.

    A start is a candidate of flowline i when it belongs to another flowline
    and lies no farther than ``radius`` from the end of i. Each candidate is
    ranked by its distance in meters rounded to ``tie_tol``, halves to even,
    or by its distance as it is when ``tie_tol`` is ``None``; flowline i
    drains to every candidate with the smallest rank.

    Parameters
    ----------
    end_x, end_y : NDArray[np.float64]
        Coordinates of the end of each flowline, length n.
    start_x, start_y : NDArray[np.float64]
        Coordinates of the start of each flowline, length n.
    radius : float
        Search radius, in coordinate units; the boundary is a candidate.
    scale : float
        Meters in one coordinate unit.
    tie_tol : float or None
        Distance, in meters, that candidates are rounded to before they are
        compared; ``None`` compares the distances unrounded.
    rank : NDArray[np.int64]
        Sort key per flowline, length n; each neighbor list is in ``rank``
        order.

    Returns
    -------
    indptr : NDArray[np.int64]
        Length n + 1; the flowlines that flowline i drains to are
        ``indices[indptr[i]:indptr[i + 1]]``. An outlet has an empty range.
    indices : NDArray[np.int64]
        Length m, dense positions.
    """
    n = len(end_x)
    if n == 0:
        return np.zeros(1, dtype=np.int64), np.zeros(0, dtype=np.int64)

    # The tree gives candidates only; the padded radius keeps every start the
    # exact test below accepts, whatever the tree's own rounding.
    ends = cKDTree(np.column_stack([end_x, end_y]))
    starts = cKDTree(np.column_stack([start_x, start_y]))
    found = ends.sparse_distance_matrix(
        starts, radius + radius * 1e-9 + 1e-9, output_type="ndarray"
    )
    source = np.asarray(found["i"], dtype=np.int64)
    target = np.asarray(found["j"], dtype=np.int64)

    dx = end_x[source] - start_x[target]
    dy = end_y[source] - start_y[target]
    distance = np.sqrt(dx * dx + dy * dy)
    near = (source != target) & (distance <= radius)
    source, target, distance = source[near], target[near], distance[near]

    # D-10: the rank is the rounded distance in meters; keep every tie.
    ranked = distance * scale
    if tie_tol is not None:
        ranked = np.round(ranked / tie_tol)
    smallest = np.full(n, np.inf, dtype=np.float64)
    np.minimum.at(smallest, source, ranked)
    kept = ranked == smallest[source]

    indptr, indices, _ = csr.from_edges(source[kept], target[kept], n, rank)

    return indptr, indices
