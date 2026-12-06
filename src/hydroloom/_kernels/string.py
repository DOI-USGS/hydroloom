"""Named string kernel: the Levenshtein name score (SPEC G-16, K-6).

The signature is the cross-language one of ``disambiguate_indexes.md``. The
names arrive already normalized; the kernel knows nothing of identifiers, the
abbreviation table, or missing values (K-5).
"""

from __future__ import annotations

from collections.abc import Sequence

import numpy as np
from numpy.typing import NDArray


def _distance(a: str, b: str) -> int:
    # Wagner-Fischer with unit costs, two rows; a character is a code point.
    if len(a) < len(b):
        a, b = b, a
    previous = list(range(len(b) + 1))
    for i, ca in enumerate(a, start=1):
        current = [i]
        for j, cb in enumerate(b, start=1):
            current.append(
                min(
                    previous[j] + 1,
                    current[j - 1] + 1,
                    previous[j - 1] + (ca != cb),
                )
            )
        previous = current

    return previous[-1]


def string_score(
    a: Sequence[str] | NDArray[np.object_], b: Sequence[str] | NDArray[np.object_]
) -> NDArray[np.float64]:
    """Score the similarity of each pair of normalized names.

    For pair i the score is ``1 - d / max(len(a[i]), len(b[i]))``, where ``d``
    is the unit-cost Levenshtein distance between ``a[i]`` and ``b[i]``: each
    insertion, deletion, and substitution of one character costs 1, and a
    character is a code point. The score is 0 where either name is empty, two
    empty names included. ``difflib``'s ratio is a different score and is not
    used (G-16).

    Parameters
    ----------
    a : Sequence[str] or NDArray[np.object_]
        Length n, one name of each pair, already normalized.
    b : Sequence[str] or NDArray[np.object_]
        Length n, the other name of each pair; pair i is ``a[i]`` with
        ``b[i]``.

    Returns
    -------
    NDArray[np.float64]
        Length n, in pair order.
    """
    names_a = [str(x) for x in a]
    names_b = [str(x) for x in b]
    if len(names_a) != len(names_b):
        raise ValueError("a and b must have the same length")

    score = np.zeros(len(names_a), dtype=np.float64)
    for i, (x, y) in enumerate(zip(names_a, names_b, strict=True)):
        if x and y:
            score[i] = 1.0 - _distance(x, y) / max(len(x), len(y))

    return score
