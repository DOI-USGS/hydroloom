"""get_partial_length: Postconditions as properties, and the interface.

Properties follow the Postconditions of get_partial_length.md. The manifest
cases hold the computed values the description gives (SPEC S-7); these tests
state what holds for any flowlines and locations, and the interface (argument
reading, the index of the result), which no case compares.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

from conformance import remedy_pattern
from hydroloom import get_partial_length
from hydroloom.errors import HydroloomError

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

LENGTHS = st.lists(st.floats(0.1, 100), min_size=1, max_size=5)
SHARE = st.one_of(st.just(0.0), st.just(1.0), st.floats(0, 1))


def _feature(lengths):
    """One aggregate feature of flowlines that meet end to end, measures by length."""
    length = np.array(lengths, dtype=np.float64)
    edge = np.concatenate([[0.0], np.cumsum(length)]) / length.sum() * 100
    return pd.DataFrame(
        {
            "id": [str(i + 1) for i in range(len(length))],
            "aggregate_id": "a",
            "aggregate_id_from_measure": edge[:-1],
            "aggregate_id_to_measure": edge[1:],
            "length_km": length,
        }
    )


def _locations(flow, picks):
    """Locations at a share of each picked flowline's range; the id names it."""
    rows = [(j % len(flow), s) for j, s in picks]
    low = flow["aggregate_id_from_measure"].to_numpy()
    high = flow["aggregate_id_to_measure"].to_numpy()
    measure = [low[j] + s * (high[j] - low[j]) for j, s in rows]
    return pd.DataFrame(
        {
            "id": [flow["id"].iloc[j] for j, _ in rows],
            "aggregate_id": "a",
            "aggregate_id_measure": measure,
        }
    )


PICKS = st.lists(st.tuples(st.integers(0, 10), SHARE), min_size=0, max_size=8)


@PROPERTY
@given(LENGTHS, PICKS)
def test_lengths_split_the_named_flowline(lengths, picks):
    """With an id, dn + up is that flowline's length and both lie in [0, L]."""
    flow = _feature(lengths)
    loc = _locations(flow, picks)
    result = get_partial_length(loc, flow)

    assert list(result.columns) == ["dn", "up"]
    assert (result.dtypes == np.float64).all()
    assert len(result) == len(loc)
    if len(loc):
        total = flow.set_index("id").loc[loc["id"], "length_km"].to_numpy()
        assert (result["dn"] >= 0).all() and (result["up"] >= 0).all()
        assert (result["dn"].to_numpy() <= total + 1e-9).all()
        assert (result["up"].to_numpy() <= total + 1e-9).all()
        assert np.allclose(result["dn"] + result["up"], total, rtol=0, atol=1e-9)


@PROPERTY
@given(LENGTHS, PICKS)
def test_dn_is_the_share_of_the_length_below(lengths, picks):
    """The dn of a row is L times the share of the range below the position."""
    flow = _feature(lengths)
    loc = _locations(flow, picks)
    result = get_partial_length(loc, flow)
    row = flow.set_index("id").loc[loc["id"]]
    share = (
        loc["aggregate_id_measure"].to_numpy()
        - row["aggregate_id_from_measure"].to_numpy()
    ) / (
        row["aggregate_id_to_measure"].to_numpy()
        - row["aggregate_id_from_measure"].to_numpy()
    )
    share = np.clip(share, 0, 1)

    assert np.allclose(
        result["dn"].to_numpy(), row["length_km"].to_numpy() * share, rtol=0, atol=1e-9
    )


@PROPERTY
@given(LENGTHS, PICKS)
def test_no_id_gives_a_flowline_of_the_feature(lengths, picks):
    """Found by position, a row has dn + up of the flowline that holds it."""
    flow = _feature(lengths)
    loc = _locations(flow, picks).drop(columns="id")
    result = get_partial_length(loc, flow)

    if len(loc):
        total = (result["dn"] + result["up"]).to_numpy()
        gaps = np.abs(total[:, None] - flow["length_km"].to_numpy()[None, :])
        assert (gaps.min(axis=1) <= 1e-9).all()


@PROPERTY
@given(LENGTHS, st.integers(0, 4))
def test_boundary_is_the_lower_flowline_at_100(lengths, at):
    """Without an id, a shared end belongs to the lower flowline at its end."""
    flow = _feature(lengths)
    j = at % len(flow)
    loc = pd.DataFrame(
        {
            "aggregate_id": ["a"],
            "aggregate_id_measure": [flow["aggregate_id_to_measure"].iloc[j]],
        }
    )
    result = get_partial_length(loc, flow)

    assert result["dn"].iloc[0] == pytest.approx(flow["length_km"].iloc[j], abs=1e-9)
    assert result["up"].iloc[0] == pytest.approx(0, abs=1e-9)


@PROPERTY
@given(LENGTHS, PICKS, st.data())
def test_permutation_invariance(lengths, picks, data):
    """Permuting the locations permutes the result; permuting flowlines does not (D-7)."""
    flow = _feature(lengths)
    loc = _locations(flow, picks)
    result = get_partial_length(loc, flow)

    perm = np.array(data.draw(st.permutations(range(len(loc)))), dtype=np.int64)
    shuffled = get_partial_length(loc.iloc[perm].reset_index(drop=True), flow)
    assert np.array_equal(shuffled.to_numpy(), result.to_numpy()[perm])

    order = np.array(data.draw(st.permutations(range(len(flow)))), dtype=np.int64)
    again = get_partial_length(loc, flow.iloc[order].reset_index(drop=True))
    assert np.array_equal(again.to_numpy(), result.to_numpy())


@PROPERTY
@given(LENGTHS, PICKS, st.data())
def test_missing_where_the_position_is_missing(lengths, picks, data):
    """The result is NaN exactly where aggregate_id or its measure is missing."""
    flow = _feature(lengths)
    loc = _locations(flow, picks)
    n = len(loc)
    no_measure = np.array(
        data.draw(st.lists(st.booleans(), min_size=n, max_size=n)), dtype=bool
    )
    no_aggregate = np.array(
        data.draw(st.lists(st.booleans(), min_size=n, max_size=n)), dtype=bool
    )
    loc["aggregate_id_measure"] = loc["aggregate_id_measure"].where(~no_measure)
    loc["aggregate_id"] = loc["aggregate_id"].where(~no_aggregate, None)
    result = get_partial_length(loc, flow)

    expected = no_measure | no_aggregate
    assert np.array_equal(result["dn"].isna().to_numpy(), expected)
    assert np.array_equal(result["up"].isna().to_numpy(), expected)


@PROPERTY
@given(LENGTHS, PICKS)
def test_inputs_are_not_modified_and_flowpath_wins(lengths, picks):
    """The tables are the same after the call (A-8); network is not read with flowpath."""
    flow = _feature(lengths)
    loc = _locations(flow, picks)
    other = flow.assign(length_km=flow["length_km"] * 3)
    loc_before, flow_before = loc.copy(), flow.copy()
    result = get_partial_length(loc, network=other, flowpath=flow)

    pd.testing.assert_frame_equal(loc, loc_before)
    pd.testing.assert_frame_equal(flow, flow_before)
    pd.testing.assert_frame_equal(result, get_partial_length(loc, flow))


def test_zero_rows_give_an_empty_float_frame():
    """Zero locations give zero rows with dn and up present (I-11)."""
    flow = _feature([1.0, 2.0])
    loc = pd.DataFrame(
        {"aggregate_id": pd.Series([], dtype=object), "aggregate_id_measure": []}
    )
    result = get_partial_length(loc, flow)

    assert list(result.columns) == ["dn", "up"]
    assert len(result) == 0
    assert (result.dtypes == np.float64).all()


def _no_flowlines():
    return _feature([1.0]).iloc[:0]


def test_zero_flowlines_leave_a_present_position_not_found():
    """No flowline holds a present position, so the call stops (step 3)."""
    loc = pd.DataFrame(
        {"aggregate_id": ["a", None], "aggregate_id_measure": [5.0, 5.0]}
    )

    text = _message(
        "partial_length_location_not_found",
        lambda: get_partial_length(loc, _no_flowlines()),
    )
    assert "1, by position" in text


def test_zero_flowlines_give_missing_for_a_missing_position():
    """A location with no position is missing, whatever the flowlines (step 3)."""
    loc = pd.DataFrame(
        {"aggregate_id": ["a", None], "aggregate_id_measure": [np.nan, 5.0]}
    )
    result = get_partial_length(loc, _no_flowlines())

    assert list(result.columns) == ["dn", "up"]
    assert result["dn"].isna().all() and result["up"].isna().all()
    assert len(result) == 2


def test_mapping_of_scalars_is_one_row():
    """A mapping of one scalar per name is one row, on a RangeIndex of length 1."""
    flow = _feature([2.0, 2.0])
    result = get_partial_length({"aggregate_id": "a", "aggregate_id_measure": 25}, flow)

    assert result.index.equals(pd.RangeIndex(1))
    assert result["dn"].tolist() == [1.0]
    assert result["up"].tolist() == [1.0]


def test_mapping_of_sequences_is_read_as_a_table():
    """Any other mapping is read with pd.DataFrame."""
    flow = _feature([2.0, 2.0])
    loc = {"aggregate_id": ["a", "a"], "aggregate_id_measure": [25, 75]}
    result = get_partial_length(loc, flow)

    assert result["dn"].tolist() == [1.0, 1.0]


def test_result_keeps_the_index_of_the_locations():
    """The result has the index of hydro_location (Signature)."""
    flow = _feature([2.0, 2.0])
    loc = pd.DataFrame(
        {"aggregate_id": ["a", "a"], "aggregate_id_measure": [25, 75]},
        index=["x", "y"],
    )

    assert get_partial_length(loc, flow).index.tolist() == ["x", "y"]


def test_nhdplus_names_are_aligned():
    """Both tables are read through align_names: REACHCODE, FromMeas, COMID."""
    flow = pd.DataFrame(
        {
            "COMID": [1, 2],
            "REACHCODE": ["a", "a"],
            "FromMeas": [50.0, 0.0],
            "ToMeas": [100.0, 50.0],
            "LENGTHKM": [2.0, 1.0],
        }
    )
    loc = pd.DataFrame({"REACHCODE": ["a"], "REACHCODE_measure": [75.0], "COMID": [1]})
    result = get_partial_length(loc, flow)

    assert result["dn"].tolist() == [1.0]
    assert result["up"].tolist() == [1.0]


def _message(key, call):
    with pytest.raises(HydroloomError) as info:
        call()
    assert remedy_pattern(key).fullmatch(str(info.value)), str(info.value)

    return str(info.value)


def test_columns_missing_are_named():
    """The stops name the argument and the missing columns (A-10)."""
    flow = _feature([1.0])
    loc = pd.DataFrame({"aggregate_id": ["a"], "aggregate_id_measure": [5.0]})

    text = _message(
        "partial_length_location_columns_missing",
        lambda: get_partial_length(loc[["aggregate_id"]], flow),
    )
    assert "lacks aggregate_id_measure." in text
    text = _message(
        "partial_length_flowlines_columns_missing",
        lambda: get_partial_length(loc, flowpath=flow.drop(columns="length_km")),
    )
    assert text.startswith("flowpath must carry")
    assert "lacks length_km." in text


def test_flowlines_without_id_stop_only_when_locations_carry_id():
    """The id column is read only to find a named location's flowline."""
    flow = _feature([1.0]).drop(columns="id")
    loc = pd.DataFrame({"aggregate_id": ["a"], "aggregate_id_measure": [50.0]})

    assert get_partial_length(loc, flow)["dn"].tolist() == [0.5]
    _message(
        "partial_length_flowlines_columns_missing",
        lambda: get_partial_length(loc.assign(id="1"), flow),
    )


def test_stops_name_rows_by_position_and_ids_once():
    """Not found names positions counting from 1; unknown names ids once."""
    flow = _feature([1.0, 1.0])
    loc = pd.DataFrame(
        {"aggregate_id": ["a", "b", "a", "b"], "aggregate_id_measure": [5.0] * 4}
    )

    text = _message(
        "partial_length_location_not_found", lambda: get_partial_length(loc, flow)
    )
    assert "2, 4, by position" in text
    named = loc.assign(id=["9", "9", "1", "7"])
    text = _message(
        "partial_length_id_unknown", lambda: get_partial_length(named, flow)
    )
    assert "flowpath" not in text and "9, 7" in text
