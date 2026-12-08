"""index_hydro_location_distance: columns, stops, and the Postconditions as properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the columns written and where, the full text of each stop, and the
Postconditions of index_hydro_location_distance.md as properties against a
reference written from the Definition alone. Lengths and distances in the
properties are dyadic, so every km on the axis is exact in float64 and ties are
real ties.
"""

from __future__ import annotations

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import Point

from conformance import run_doctest
from hydroloom import add_hydro_location_distance, index_hydro_location_distance
from hydroloom._hy import _join
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

WRITTEN = ["id", "id_measure", "past_end_km", "status"]
NAME = "index_hydro_location_distance"


def _net() -> pd.DataFrame:
    """Return A (a1, a2, a3), B (b1), and a flowline with no aggregate_id."""
    return pd.DataFrame(
        {
            "id": ["a1", "a2", "a3", "b1", "u1"],
            "toid": ["", "a1", "a2", "a2", "a3"],
            "aggregate_id": ["A", "A", "A", "B", None],
            "length_km": [1.0, 2.0, 3.0, 2.0, 1.0],
        }
    )


def _hydro() -> pd.DataFrame:
    # B joins A at the top of a1, 3 km up A (a1 1 km, a2 2 km).
    return pd.DataFrame(
        {"hydro_location_id": ["B"], "id": ["a1"], "id_measure": [100.0]}
    )


def _records(aggs, names, distances) -> pd.DataFrame:
    return pd.DataFrame(
        {
            "aggregate_id": aggs,
            "hydro_location_id": names,
            "distance_km": distances,
            "record": range(len(aggs)),
        }
    )


def _node_form(net: pd.DataFrame) -> pd.DataFrame:
    """Return the table with fromnode and tonode in place of toid."""
    start = {i: f"n_{i}" for i in net["id"]}
    end = [
        start.get(t, f"end_{i}") if t != "" else f"end_{i}"
        for i, t in zip(net["id"], net["toid"], strict=True)
    ]
    out = net.drop(columns="toid").copy()
    out["fromnode"] = [start[i] for i in net["id"]]
    out["tonode"] = end

    return out


def _texts(values: pd.Series) -> list:
    """Return the values with every missing one as None (pandas may store NaN)."""
    return [None if pd.isna(v) else v for v in values]


# Columns and types ---------------------------------------------------------


def test_columns_types_and_index_of_the_result():
    """Four columns appended in order after the record's own, on its index."""
    records = _records(
        ["A", "A", "A", "A", "B", None],
        ["B"] * 4 + ["X", "B"],
        [-1.5, 0.0, 1.0, 2.5, 0, 0],
    )
    records.loc[3, "distance_km"] = np.nan
    records.index = [10, 11, 12, 13, 14, 15]
    out = index_hydro_location_distance(records, _hydro(), _net())

    assert list(out.columns) == [*records.columns, *WRITTEN]
    assert out.index.tolist() == [10, 11, 12, 13, 14, 15]
    assert out["id_measure"].dtype == np.float64
    assert out["past_end_km"].dtype == np.float64
    # B is at k = 1 km on A: -1.5 is 0.5 km below the bottom, 0 is its k on
    # a1 at 100 (the boundary takes the lower flowline), 1 is 2 km up.
    assert _texts(out["id"]) == ["a1", "a1", "a2", None, None, None]
    assert out["id_measure"].iloc[:3].tolist() == [0.0, 100.0, 50.0]
    assert out["past_end_km"].iloc[:3].tolist() == [0.5, 0.0, 0.0]
    assert _texts(out["status"]) == [
        "past_end",
        "placed",
        "placed",
        None,
        "hydro_location_not_in_x",
        "hydro_location_not_in_x",
    ]
    assert out[["id_measure", "past_end_km"]].iloc[3:].isna().all().all()


def test_the_inputs_are_not_modified():
    """No argument is changed (A-8)."""
    net, hydro = _net(), _hydro()
    records = _records(["A"], ["B"], [0.5])
    before = [net.copy(), hydro.copy(), records.copy()]
    index_hydro_location_distance(records, hydro, net)

    for frame, kept in zip([net, hydro, records], before, strict=True):
        pd.testing.assert_frame_equal(frame, kept)


def test_source_names_are_written_where_they_stand_and_a_second_call_agrees():
    """COMID takes id and mainstemid is read as aggregate_id; the rest are appended."""
    records = pd.DataFrame(
        {
            "COMID": ["x", "y"],
            "mainstemid": ["A", "A"],
            "hydro_location_id": ["B", "B"],
            "distance_km": [0.5, 9.0],
        }
    )
    out = index_hydro_location_distance(records, _hydro(), _net())

    assert list(out.columns) == [
        "COMID",
        "mainstemid",
        "hydro_location_id",
        "distance_km",
        "id_measure",
        "past_end_km",
        "status",
    ]
    assert out["COMID"].tolist() == ["a2", "a3"]
    assert out["mainstemid"].tolist() == ["A", "A"]
    pd.testing.assert_frame_equal(
        index_hydro_location_distance(out, _hydro(), _net()), out
    )


def test_geometry_of_positions_is_kept_and_not_read():
    """A GeoDataFrame comes back as one, with its geometry."""
    records = gpd.GeoDataFrame(
        _records(["A", "A"], ["B", "B"], [0.5, -0.5]),
        geometry=[Point(0, 0), Point(1, 1)],
    )
    out = index_hydro_location_distance(records, _hydro(), _net())

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.tolist() == records.geometry.tolist()
    assert out["id"].tolist() == ["a2", "a1"]


def test_zero_rows_and_no_hydro_locations_are_typed():
    """Zero records give zero typed rows; no hydro locations give not_in_x (I-11)."""
    records = _records([], [], []).astype({"distance_km": float})
    out = index_hydro_location_distance(records, _hydro(), _net())
    assert list(out.columns) == [*records.columns, *WRITTEN]
    assert len(out) == 0
    assert out["id_measure"].dtype == np.float64
    assert out["past_end_km"].dtype == np.float64

    none = index_hydro_location_distance(
        _records(["A", "B"], ["B", "B"], [0.5, 0.5]), _hydro().iloc[0:0], _net()
    )
    assert none["status"].tolist() == ["hydro_location_not_in_x"] * 2
    assert none[["id_measure", "past_end_km"]].isna().all().all()
    assert none["id"].isna().all()


def test_numeric_identifiers_are_read_as_text():
    """An integer hydro_location_id 10 is named by "10"; the id is written as text."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [0, 1, 2],
            "aggregate_id": [7, 7, 7],
            "length_km": [2.0, 2.0, 2.0],
        }
    )
    hydro = pd.DataFrame({"hydro_location_id": [10], "id": [1], "id_measure": [100.0]})
    records = pd.DataFrame(
        {"aggregate_id": [7], "hydro_location_id": [10], "distance_km": [1.0]}
    )
    out = index_hydro_location_distance(records, hydro, net)

    assert out["id"].tolist() == ["2"]
    assert out["id_measure"].tolist() == [50.0]
    assert out["status"].tolist() == ["placed"]


def test_a_measure_less_than_the_tolerance_outside_is_the_nearer_end():
    """100.05 and 100.1 read as 100 and -0.05 as 0 on a hydro location."""
    for measure, same in ((100.05, 100.0), (100.1, 100.0), (-0.05, 0.0)):
        out = index_hydro_location_distance(
            _records(["A"], ["B"], [0.5]), _hydro().assign(id_measure=measure), _net()
        )
        expected = index_hydro_location_distance(
            _records(["A"], ["B"], [0.5]), _hydro().assign(id_measure=same), _net()
        )

        pd.testing.assert_frame_equal(out, expected)


def test_the_flowline_of_a_boundary_target_is_the_lower_one():
    """A target on or less than 1e-9 km above a boundary takes the lower flowline."""
    # B is at 1 km, the a1/a2 boundary.
    boundary = [5e-10, 2e-9, 0.0, -2e-9]
    out = index_hydro_location_distance(
        _records(["A"] * 4, ["B"] * 4, boundary), _hydro(), _net()
    )

    assert out["id"].tolist() == ["a1", "a2", "a1", "a1"]
    assert out["id_measure"].iloc[2] == 100.0
    assert out["id_measure"].iloc[0] > 100.0
    assert out["id_measure"].iloc[1] == pytest.approx(1e-7, abs=1e-12)


# Stops ---------------------------------------------------------------------


def test_stops_carry_their_text():
    """Each stop names the table and the values, from remedies.json (A-10)."""
    net, hydro = _net(), _hydro()
    good = _records(["A"], ["B"], [0.5])

    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(good.drop(columns="distance_km"), hydro, net)
    assert str(info.value) == msg(
        "distance_placement_columns_missing",
        argument="positions",
        columns="distance_km",
    )

    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(
            good, hydro.drop(columns=["id", "id_measure"]), net
        )
    assert str(info.value) == msg(
        "distance_placement_columns_missing",
        argument="hydro_locations",
        columns=_join(["id", "id_measure"]),
    )

    two = hydro.assign(id="zz")
    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(good, two, net)
    assert str(info.value) == msg("distance_placement_id_unknown", rows="zz")

    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(good, hydro.assign(id_measure=100.2), net)
    assert str(info.value) == msg(
        "hydro_location_distance_measure_outside",
        argument="hydro_locations",
        rows="1",
    )

    missing = pd.DataFrame(
        {
            "hydro_location_id": ["B", None, "C"],
            "id": ["a2", "a2", "a1"],
            "id_measure": [100.0, 0.0, np.nan],
        }
    )
    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(good, missing, net)
    assert str(info.value) == msg(
        "distance_placement_value_missing", rows=_join([2, 3])
    )

    repeated = pd.DataFrame(
        {
            "hydro_location_id": ["B", "C", "B"],
            "id": ["a1", "a2", "a3"],
            "id_measure": [100.0, 0.0, 50.0],
        }
    )
    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(good, repeated, net)
    assert str(info.value) == msg(
        "distance_placement_pair_repeated", rows=_join([1, 3])
    )


def test_one_name_on_flowlines_with_no_aggregate_id_does_not_stop():
    """Two rows with one hydro_location_id on no aggregate flowpath are not compared."""
    net = _net()
    net.loc[3, "aggregate_id"] = None
    hydro = pd.DataFrame(
        {
            "hydro_location_id": ["U", "U"],
            "id": ["b1", "u1"],
            "id_measure": [50.0, 50.0],
        }
    )
    out = index_hydro_location_distance(_records(["A"], ["U"], [0.0]), hydro, net)

    assert out["status"].tolist() == ["hydro_location_not_in_x"]


def test_a_missing_value_of_a_record_stops_nothing():
    """A gap in a record gives missing values on its row, and no stop."""
    out = index_hydro_location_distance(
        _records(["A", None, "A", "A"], ["B", "B", None, "B"], [0.5, 0.5, 0.5, np.nan]),
        _hydro(),
        _net(),
    )

    assert _texts(out["status"]) == [
        "placed",
        "hydro_location_not_in_x",
        "hydro_location_not_in_x",
        None,
    ]
    assert _texts(out["id"]) == ["a2", None, None, None]


def test_representation_and_axis_stops_name_this_function():
    """The stops of x and of the axis name index_hydro_location_distance."""
    records, hydro = _records(["A"], ["B"], [0.5]), _hydro()

    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(records, hydro, _net().drop(columns="length_km"))
    assert str(info.value) == msg("aggregate_flowpath_length_required", function=NAME)

    with pytest.raises(HydroloomError) as info:
        index_hydro_location_distance(
            records, hydro, _net().drop(columns="aggregate_id")
        )
    assert str(info.value) == msg(
        "aggregate_flowpath_aggregate_id_required", function=NAME
    )

    with pytest.raises(RepresentationError) as info:
        index_hydro_location_distance(records, hydro, _net().drop(columns="toid"))
    assert str(info.value) == msg("needs_topo", function=NAME)

    flow = pd.DataFrame(
        {
            "id": ["z", "z", "x"],
            "toid": ["x", "y", ""],
            "aggregate_id": ["A"] * 3,
            "length_km": [1.0] * 3,
        }
    )
    with pytest.raises(RepresentationError) as info:
        index_hydro_location_distance(records.iloc[0:0], hydro.iloc[0:0], flow)
    assert str(info.value) == msg("needs_one_toid", function=NAME, rows="z")


def test_geodataframe_x_without_length_km_stops():
    """Python reads length_km only and does not measure the lines (B-5)."""
    net = gpd.GeoDataFrame(
        _net().drop(columns="length_km"),
        geometry=gpd.points_from_xy(range(5), range(5)),
    )

    with pytest.raises(HydroloomError):
        index_hydro_location_distance(_records(["A"], ["B"], [0.5]), _hydro(), net)


# Properties ----------------------------------------------------------------

LENGTHS = [0.5, 1.0, 2.0, 4.0]
MEASURES = [0.0, 12.5, 50.0, 100.0]
NAMES = ["10", "9", "B", "a", "c"]
DISTANCES = [-9.0, -2.5, -1.0, -0.5, 0.0, 0.5, 1.0, 2.0, 3.5, 9.0, 5e-10, 2e-9, -2e-9]


@st.composite
def cases(draw):
    """Draw chains of flowlines, hydro locations on them, and records."""
    sizes = draw(st.lists(st.integers(1, 4), min_size=1, max_size=4))
    ids, toids, aggs, lengths = [], [], [], []
    for c, size in enumerate(sizes):
        agg = f"agg{c}" if draw(st.sampled_from([True, True, False])) else None
        for j in range(size):
            ids.append(f"c{c}_{j}")
            toids.append("" if j == 0 else f"c{c}_{j - 1}")
            aggs.append(agg)
            # The bottom has length: a measure on a bottom of length 0 is 0/0.
            lengths.append(
                draw(st.sampled_from(LENGTHS if j == 0 else [0.0, *LENGTHS]))
            )
    net = pd.DataFrame(
        {"id": ids, "toid": toids, "aggregate_id": aggs, "length_km": lengths}
    )

    names = draw(st.lists(st.sampled_from(NAMES), unique=True, max_size=5))
    places = draw(
        st.lists(
            st.tuples(st.sampled_from(ids), st.sampled_from(MEASURES)),
            min_size=len(names),
            max_size=len(names),
        )
    )
    hydro = pd.DataFrame(
        {
            "hydro_location_id": names,
            "id": [p[0] for p in places],
            "id_measure": [p[1] for p in places],
        }
    )
    present = sorted({a for a in aggs if a is not None})
    record = st.tuples(
        st.sampled_from([None, "zz", *present]),
        st.sampled_from([None, "zz", *NAMES]),
        st.sampled_from([*DISTANCES, np.nan]),
    )
    rows = draw(st.lists(record, min_size=0, max_size=10))
    records = pd.DataFrame(
        {
            "aggregate_id": pd.Series([r[0] for r in rows], dtype=object),
            "hydro_location_id": pd.Series([r[1] for r in rows], dtype=object),
            "distance_km": pd.Series([r[2] for r in rows], dtype=np.float64),
            "record": range(len(rows)),
        }
    )

    return net, hydro, records


def _chains(net: pd.DataFrame) -> dict:
    """Return each aggregate flowpath's flowlines in chain order, with their km."""
    out: dict = {}
    for agg, group in net[net["aggregate_id"].notna()].groupby("aggregate_id"):
        km, rows = 0.0, []
        for i, length in zip(group["id"], group["length_km"], strict=True):
            rows.append((i, km, km + length, length))
            km += length
        out[agg] = rows

    return out


def _reference(net, hydro, records) -> pd.DataFrame:
    """Return the four columns by the Definition, one flowline at a time."""
    chains = _chains(net)
    where = {
        i: (agg, f, length) for agg, rows in chains.items() for i, f, _, length in rows
    }
    held = {}
    for name, i, m in zip(
        hydro["hydro_location_id"], hydro["id"], hydro["id_measure"], strict=True
    ):
        if i in where:
            agg, start, length = where[i]
            held[(agg, name)] = start + (length * m) / 100

    out = []
    for agg, name, d in zip(
        records["aggregate_id"],
        records["hydro_location_id"],
        records["distance_km"],
        strict=True,
    ):
        if (agg, name) not in held:
            out.append((None, np.nan, np.nan, "hydro_location_not_in_x"))
            continue
        t = held[(agg, name)] + d
        if np.isnan(t):
            out.append((None, np.nan, np.nan, None))
            continue
        rows = chains[agg]
        top = max(r[2] for r in rows)
        if t < 0:
            out.append((rows[0][0], 0.0, 0 - t, "past_end"))
        elif t > top:
            first = next(r for r in rows if r[2] == top)
            out.append((first[0], 100.0, t - top, "past_end"))
        else:
            near = [r for r in rows if r[1] <= t - 1e-9]
            if near:
                best = max(r[1] for r in near)
                f = [r for r in near if r[1] == best][-1]
            else:
                f = rows[0]
            out.append((f[0], ((t - f[1]) / f[3]) * 100, 0.0, "placed"))

    return pd.DataFrame(out, columns=WRITTEN)


def _same(out: pd.DataFrame, expected: pd.DataFrame) -> None:
    assert _texts(out["id"]) == _texts(expected["id"])
    assert _texts(out["status"]) == _texts(expected["status"])
    for column in ("id_measure", "past_end_km"):
        np.testing.assert_array_equal(
            out[column].to_numpy(dtype=float), expected[column].to_numpy(dtype=float)
        )


@PROPERTY
@given(cases())
def test_result_matches_the_definition(case):
    """Each record is placed as the Definition says, in the columns and order given."""
    net, hydro, records = case
    out = index_hydro_location_distance(records, hydro, net)

    assert len(out) == len(records)
    pd.testing.assert_frame_equal(out[list(records.columns)], records)
    _same(out, _reference(net, hydro, records))

    missing = out["status"].isna() | (out["status"] == "hydro_location_not_in_x")
    assert (out["id"].isna() == missing).all()
    assert (out["id_measure"].isna() == missing).all()
    assert (out["past_end_km"].isna() == missing).all()
    placed = out["status"] == "placed"
    assert (out.loc[placed, "past_end_km"] == 0).all()
    assert (out.loc[out["status"] == "past_end", "past_end_km"] > 0).all()


@PROPERTY
@given(cases())
def test_topo_and_node_forms_agree_and_a_second_call_is_unchanged(case):
    """Equal results for the two forms (Postconditions), and idempotence (B-4)."""
    net, hydro, records = case
    out = index_hydro_location_distance(records, hydro, net)

    pd.testing.assert_frame_equal(
        index_hydro_location_distance(records, hydro, _node_form(net)), out
    )
    pd.testing.assert_frame_equal(index_hydro_location_distance(out, hydro, net), out)


@PROPERTY
@given(cases(), st.randoms(use_true_random=False))
def test_permutation_invariance(case, random):
    """Rows of positions permute the result; rows of hydro_locations and x do not (D-7)."""
    net, hydro, records = case
    out = index_hydro_location_distance(records, hydro, net)

    def shuffled(frame: pd.DataFrame) -> pd.DataFrame:
        order = list(range(len(frame)))
        random.shuffle(order)

        return frame.iloc[order]

    moved = shuffled(records)
    other = index_hydro_location_distance(moved, shuffled(hydro), shuffled(net))
    pd.testing.assert_frame_equal(other, out.loc[moved.index])


@PROPERTY
@given(cases())
def test_an_aggregate_id_column_of_hydro_locations_is_not_read(case):
    """A column of hydro_locations named aggregate_id does not change the result."""
    net, hydro, records = case
    out = index_hydro_location_distance(records, hydro, net)
    other = index_hydro_location_distance(
        records, hydro.assign(aggregate_id="elsewhere"), net
    )

    pd.testing.assert_frame_equal(other, out)


@PROPERTY
@given(cases())
def test_a_larger_distance_never_places_a_record_lower(case):
    """The (chain position of id, id_measure) of a placed record does not decrease."""
    net, hydro, _ = case
    if hydro.empty:
        return
    name = hydro["hydro_location_id"].iloc[0]
    aggs = net.set_index("id")["aggregate_id"]
    agg = aggs[hydro["id"].iloc[0]]
    if pd.isna(agg):
        return
    distances = sorted(d for d in DISTANCES if abs(d) > 1e-6)
    records = pd.DataFrame(
        {
            "aggregate_id": agg,
            "hydro_location_id": name,
            "distance_km": distances,
        }
    )
    out = index_hydro_location_distance(records, hydro, net)
    chain = [i for i in net["id"] if aggs[i] == agg]
    keys = [
        (chain.index(i), m) for i, m in zip(out["id"], out["id_measure"], strict=True)
    ]

    assert keys == sorted(keys)


@PROPERTY
@given(cases())
def test_round_trip_of_add_hydro_location_distance(case):
    """A position comes back on a flowline at the same km on its aggregate flowpath."""
    net, hydro, _ = case
    lengths = net.set_index("id")["length_km"]
    flowlines = net[net["length_km"] > 0]
    points = pd.DataFrame(
        {
            "id": flowlines["id"].tolist() * len(MEASURES),
            "id_measure": np.repeat(MEASURES, len(flowlines)),
        }
    )
    added = add_hydro_location_distance(points, hydro, net)
    out = index_hydro_location_distance(added, hydro, net)

    chains = _chains(net)
    start = {i: f for rows in chains.values() for i, f, _, _ in rows}
    has = added["hydro_location_id"].notna()
    back = out[has]
    assert back["status"].isin(["placed", "past_end"]).all()
    assert (back["past_end_km"] <= 1e-9).all()
    km_before = [
        start[i] + (lengths[i] * m) / 100
        for i, m in zip(points["id"][has], points["id_measure"][has], strict=True)
    ]
    km_after = [
        start[i] + (lengths[i] * m) / 100
        for i, m in zip(back["id"], back["id_measure"], strict=True)
    ]
    np.testing.assert_allclose(km_after, km_before, atol=1e-9, rtol=0)
    assert out.loc[~has, "status"].eq("hydro_location_not_in_x").all()


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(index_hydro_location_distance))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(index_hydro_location_distance, NAME).failed == 0
