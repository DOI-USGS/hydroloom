"""rescale_measures: Postconditions as properties, and the interface.

Properties follow the Postconditions of rescale_measures.md. The manifest cases
hold the computed values the description gives (SPEC S-7); these tests state what
holds for any argument, and the interface (argument reading, the stop order, what
an infinite bound returns), which no case compares.
"""

from __future__ import annotations

import numpy as np
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

from conformance import remedy_pattern
from hydroloom import rescale_measures
from hydroloom.errors import HydroloomError

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

# A flowline from `start` to `start + width`, and a measure on it or at most
# 0.05 outside either end: inside the 0.1 tolerance, away from its float64
# boundary.
FLOWLINE = st.tuples(
    st.floats(-1000, 1000),
    st.floats(0.5, 1000),
    st.one_of(st.just(0.0), st.just(1.0), st.floats(0, 1)),
    st.floats(0, 0.05),
)


@st.composite
def _arrays(draw):
    rows = draw(st.lists(FLOWLINE, min_size=0, max_size=12))
    start = np.array([r[0] for r in rows], dtype=np.float64)
    end = start + np.array([r[1] for r in rows], dtype=np.float64)
    share = np.array([r[2] for r in rows], dtype=np.float64)
    nudge = np.array([r[3] for r in rows], dtype=np.float64)
    measure = start + share * (end - start)
    measure = np.where(share == 0, start - nudge, measure)
    measure = np.where(share == 1, end + nudge, measure)

    return measure, start, end


def _formula(m, f, t):
    return np.clip(100 * (m - f) / (t - f), 0, 100)


@PROPERTY
@given(_arrays())
def test_result_matches_formula_and_stays_in_range(arrays):
    """One value per element, in [0, 100], by the Algorithm step 4 expression."""
    m, f, t = arrays
    result = rescale_measures(m, f, t)

    assert result.dtype == np.float64
    assert result.shape == m.shape
    assert ((result >= 0) & (result <= 100)).all()
    assert np.array_equal(result, _formula(m, f, t))


@PROPERTY
@given(_arrays())
def test_ends_and_outside_values(arrays):
    """`measure == from` gives exactly 0; below `from` gives 0; above `to` gives 100."""
    m, f, t = arrays
    result = rescale_measures(m, f, t)

    assert (result[m <= f] == 0).all()
    assert (result[m >= t] >= 100 - 1e-9).all()
    assert (result[m > t + 1e-6] == 100).all()
    assert (rescale_measures(f, f, t) == 0).all()


@PROPERTY
@given(_arrays(), st.data())
def test_permutation_invariance(arrays, data):
    """Permuting the elements of all three arguments permutes the result (D-7)."""
    m, f, t = arrays
    perm = data.draw(st.permutations(range(len(m))), label="permutation")
    perm = np.array(perm, dtype=np.int64)
    result = rescale_measures(m, f, t)

    assert np.array_equal(rescale_measures(m[perm], f[perm], t[perm]), result[perm])


@PROPERTY
@given(_arrays(), st.data())
def test_missing_exactly_where_an_input_is_missing(arrays, data):
    """A result is NaN exactly where one of its three inputs is NaN."""
    m, f, t = arrays
    mask = [
        np.array(
            data.draw(st.lists(st.booleans(), min_size=len(m), max_size=len(m))),
            dtype=bool,
        )
        for _ in range(3)
    ]
    cols = [np.where(k, np.nan, v) for k, v in zip(mask, (m, f, t), strict=True)]
    result = rescale_measures(*cols)

    assert np.array_equal(np.isnan(result), mask[0] | mask[1] | mask[2])


@PROPERTY
@given(_arrays())
def test_inputs_are_not_modified(arrays):
    """The arguments are the same after the call (A-8)."""
    m, f, t = arrays
    before = [m.copy(), f.copy(), t.copy()]
    rescale_measures(m, f, t)

    for after, kept in zip((m, f, t), before, strict=True):
        assert np.array_equal(after, kept)


def test_scalar_call_gives_a_length_one_array():
    """Edge cases: one element returns a length-1 float64 array."""
    result = rescale_measures(40, 0, 50)

    assert isinstance(result, np.ndarray)
    assert result.dtype == np.float64
    assert result.tolist() == [80.0]


def test_none_reads_as_missing():
    """Preconditions: `None` converts to NaN (I-7)."""
    result = rescale_measures([None, 10], [0, 0], [50, 50])

    assert np.isnan(result[0])
    assert result[1] == 20.0


def test_tolerance_float64_kept_side():
    """`100.1 - 100` is 0.09999999999999432 in float64, so the element is kept.

    The float64 difference decides, not the decimal reading (Algorithm,
    tolerance paragraph). The stopping side, `50.1 - 50` and 0.10000000000000142,
    is the case `rescale_measures_outside_range_boundary`.
    """
    assert rescale_measures(100.1, 50, 100).tolist() == [100.0]
    assert rescale_measures(100, 100.1, 200).tolist() == [0.0]
    with pytest.raises(HydroloomError, match="0.1 or more outside"):
        rescale_measures(50, 50.1, 100)


def test_measure_at_to_is_the_step_four_value():
    """`measure == to` is 100 up to one rounding, not set to 100 (step 5).

    The bound expression is `100 * (measure - from) / (to - from)`, multiplied
    before it is divided, so 1/3 on 0 to 1/3 is 99.999999999999986.
    """
    third = 1 / 3
    result = rescale_measures(third, 0, third)

    assert result[0] == 99.999999999999986
    assert result[0] != 100.0
    assert result[0] == 100 * (third - 0) / (third - 0)


def test_infinite_values():
    """An infinite bound gives the IEEE result of step 4, as the description says.

    A NaN difference in the tolerance test does not stop (the test stops on a
    difference of 0.1 or more), so these present elements return NaN where
    step 4 evaluates to Inf / Inf. That is outside the Postconditions' [0, 100]
    and missing-only-where-an-input-is-missing, which the description leaves
    unreconciled for an infinite bound.
    """
    # An infinite measure with finite bounds is outside by more than 0.1.
    with pytest.raises(HydroloomError, match="0.1 or more outside"):
        rescale_measures(np.inf, 0, 50)
    # An infinite upper bound: any finite share of it is 0.
    assert rescale_measures(10, 0, np.inf).tolist() == [0.0]
    # An infinite lower bound: Inf / Inf.
    assert np.isnan(rescale_measures(10, -np.inf, 50)[0])
    # A measure at an infinite upper bound: Inf - Inf.
    assert np.isnan(rescale_measures(np.inf, 0, np.inf)[0])
    # Equal infinite bounds are not a range.
    with pytest.raises(HydroloomError, match="not less than"):
        rescale_measures(1, np.inf, np.inf)


def _message(key, call):
    with pytest.raises(HydroloomError) as info:
        call()
    assert remedy_pattern(key).fullmatch(str(info.value)), str(info.value)

    return str(info.value)


def test_lengths_differ_names_the_lengths():
    """A length that is neither 1 nor the common length stops (Preconditions)."""
    text = _message(
        "measure_lengths_differ", lambda: rescale_measures([1, 2], [0, 0, 0], [50])
    )

    assert text.startswith("measure, from_, and to have 2, 3, 1 values.")


def test_zero_length_with_another_length_differs():
    """An empty argument sets n to 0, so a length-3 argument does not fit."""
    _message("measure_lengths_differ", lambda: rescale_measures([], [0, 0, 0], [50]))
    assert rescale_measures([], [0], [50]).tolist() == []
    assert rescale_measures([], [], []).dtype == np.float64


def test_lengths_stop_comes_first():
    """The length check precedes every value check (Preconditions)."""
    _message(
        "measure_lengths_differ", lambda: rescale_measures([70, 1], [60, 0, 0], [50])
    )


def test_range_stop_precedes_outside_stop_and_names_positions():
    """`from >= to` is reported before `outside`, by 1-based position."""
    text = _message(
        "measure_range_invalid",
        lambda: rescale_measures([5, 70, 70], [0, 60, 5], [10, 50, 5]),
    )

    assert "elements have from_ not less than to: 2, 3," in text


def test_outside_stop_names_every_position():
    """Every element 0.1 or more outside is named, counting from 1."""
    text = _message(
        "measure_outside_range",
        lambda: rescale_measures([40, 70, -1, 20], [0], [50]),
    )

    assert (
        "lie 0.1 or more outside their flowline's range, from `from_` to `to`: 2, 3,"
        in text
    )


def test_stops_skip_missing_elements():
    """A missing value in any argument exempts the element from the stops."""
    result = rescale_measures([np.nan, 20], [60, 0], [50, 50])

    assert np.isnan(result[0])
    assert result[1] == 40.0
