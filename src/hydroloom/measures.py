"""Measures along a flowline (SPEC G-9, I-7, I-11)."""

from __future__ import annotations

import numpy as np
from numpy.typing import ArrayLike, NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import _join
from hydroloom.errors import HydroloomError, msg

__all__ = ["rescale_measures"]

# rescale_measures.md Definition: a measure less than this far outside the
# flowline's range reads as the nearer end; this far or more stops the call.
_TOLERANCE = 0.1


def _numbers(values: ArrayLike) -> NDArray[np.float64]:
    # Preconditions: each argument is read as float64, None as NaN (I-7); a
    # value numpy cannot read raises numpy's own error, with no catalog key.
    return np.atleast_1d(np.asarray(values, dtype=np.float64)).ravel()


def _positions(mask: NDArray[np.bool_]) -> str:
    # Positions in the messages count from 1, after recycling.
    return _join((np.flatnonzero(mask) + 1).tolist())


@doc("rescale_measures", from_="from")
def rescale_measures(
    measure: ArrayLike, from_: ArrayLike, to: ArrayLike
) -> NDArray[np.float64]:
    """Rescale measures.

    Examples
    --------
    >>> from hydroloom import rescale_measures
    >>> rescale_measures([40, 60], [0, 50], [50, 100]).tolist()
    [80.0, 20.0]
    """
    values = [_numbers(measure), _numbers(from_), _numbers(to)]

    # Step 1: n is the longest length, or 0 when any argument is empty; each
    # argument has length 1 or n, and a length 1 is used for every element.
    lengths = [len(v) for v in values]
    n = 0 if 0 in lengths else max(lengths)
    if any(length not in (1, n) for length in lengths):
        raise HydroloomError(msg("measure_lengths_differ", lengths=_join(lengths)))
    m, f, t = (np.broadcast_to(v, (n,)) for v in values)

    # Steps 2 and 3: the stops read the elements where nothing is missing, the
    # range check on every element before the outside check.
    with np.errstate(invalid="ignore", divide="ignore"):
        present = ~(np.isnan(m) | np.isnan(f) | np.isnan(t))
        reversed_range = present & (f >= t)
        if reversed_range.any():
            raise HydroloomError(
                msg("measure_range_invalid", rows=_positions(reversed_range))
            )
        outside = present & ((f - m >= _TOLERANCE) | (m - t >= _TOLERANCE))
        if outside.any():
            raise HydroloomError(msg("measure_outside_range", rows=_positions(outside)))

        # Steps 4 and 5: 100 * (measure - from) / (to - from), in that order of
        # operations, then clamped to [0, 100]; NaN stays NaN.
        rescaled = 100 * (m - f) / (t - f)
        result: NDArray[np.float64] = np.clip(rescaled, 0, 100)

    return result
