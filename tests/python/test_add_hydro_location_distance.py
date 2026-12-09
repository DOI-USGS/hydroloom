"""add_hydro_location_distance: columns, stops, and the Postconditions as properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the columns written and where, the full text of each stop, and the
Postconditions of add_hydro_location_distance.md as properties against a
reference written from the Definition alone. Lengths and measures in the
properties are dyadic, so every km is exact in float64 and ties are real ties.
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
from hydroloom import add_hydro_location_distance
from hydroloom._hy import _join
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

WRITTEN = ["aggregate_id", "hydro_location_id", "distance_km"]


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
    return pd.DataFrame(
        {"hydro_location_id": ["B"], "id": ["a2"], "id_measure": [100.0]}
    )


def _points(ids, measures) -> pd.DataFrame:
    return pd.DataFrame(
        {"id": ids, "id_measure": measures, "point_id": range(len(ids))}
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


# Columns and types ---------------------------------------------------------


def test_columns_types_and_index_of_the_result():
    """Three columns appended in order, text identifiers, the caller's index."""
    points = _points(["a1", "a3", "b1", "u1"], [50.0, 0.0, 50.0, 50.0])
    points.index = [10, 11, 12, 13]
    out = add_hydro_location_distance(points, _hydro(), _net())

    assert list(out.columns) == ["id", "id_measure", "point_id", *WRITTEN]
    assert out.index.tolist() == [10, 11, 12, 13]
    assert out["distance_km"].dtype == np.float64
    assert _texts(out["aggregate_id"]) == ["A", "A", "B", None]
    assert _texts(out["hydro_location_id"]) == ["B", "B", None, None]
    # a2 ends 3 km up A; a1's midpoint is at 0.5 km and a3's lower end at 3 km.
    assert out["distance_km"].iloc[:2].tolist() == [-2.5, 0.0]
    assert out["distance_km"].iloc[2:].isna().all()


def test_the_inputs_are_not_modified():
    """No argument is changed (A-8)."""
    net, hydro = _net(), _hydro()
    points = _points(["a1", "a3"], [50.0, 50.0])
    before = [net.copy(), hydro.copy(), points.copy()]
    add_hydro_location_distance(points, hydro, net)

    for frame, kept in zip([net, hydro, points], before, strict=True):
        pd.testing.assert_frame_equal(frame, kept)


def test_source_names_are_written_where_they_stand_and_a_second_call_agrees():
    """COMID is id; mainstemid takes aggregate_id; the others are appended (B-1, B-4)."""
    points = pd.DataFrame(
        {
            "COMID": ["a1", "a3", "b1"],
            "mainstemid": ["x", "y", "z"],
            "id_measure": [50.0, 50.0, 50.0],
        }
    )
    out = add_hydro_location_distance(points, _hydro(), _net())

    assert list(out.columns) == [
        "COMID",
        "mainstemid",
        "id_measure",
        "hydro_location_id",
        "distance_km",
    ]
    assert out["mainstemid"].tolist() == ["A", "A", "B"]
    pd.testing.assert_frame_equal(
        add_hydro_location_distance(out, _hydro(), _net()), out
    )


def test_geometry_of_indexes_is_kept_and_not_read():
    """A GeoDataFrame comes back as one, with its geometry."""
    points = gpd.GeoDataFrame(
        _points(["a1", "a3"], [50.0, 50.0]),
        geometry=[Point(0, 0), Point(1, 1)],
    )
    out = add_hydro_location_distance(points, _hydro(), _net())

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.tolist() == points.geometry.tolist()
    assert out["hydro_location_id"].tolist() == ["B", "B"]


def test_zero_rows_and_no_hydro_locations_are_typed():
    """Zero positions give zero typed rows; no hydro locations give missing values (I-11)."""
    out = add_hydro_location_distance(_points([], []), _hydro(), _net())
    assert list(out.columns) == ["id", "id_measure", "point_id", *WRITTEN]
    assert len(out) == 0
    assert out["distance_km"].dtype == np.float64

    none = add_hydro_location_distance(
        _points(["a1", "b1"], [50.0, 50.0]), _hydro().iloc[0:0], _net()
    )
    assert none["aggregate_id"].tolist() == ["A", "B"]
    assert none["hydro_location_id"].isna().all()
    assert none["distance_km"].isna().all()


def test_numeric_identifiers_and_a_tie_in_byte_order():
    """An integer hydro_location_id is text, and 10 comes before 9 at one distance."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [0, 1, 2],
            "aggregate_id": [7, 7, 7],
            "length_km": [2.0, 2.0, 2.0],
        }
    )
    hydro = pd.DataFrame(
        {"hydro_location_id": [9, 10], "id": [1, 3], "id_measure": [100.0, 0.0]}
    )
    # Both are 1 km from the middle of flowline 2 (at 3 km): 9 at 2, 10 at 4.
    out = add_hydro_location_distance(
        pd.DataFrame({"id": [2], "id_measure": [50.0]}), hydro, net
    )

    assert out["aggregate_id"].tolist() == ["7"]
    assert out["hydro_location_id"].tolist() == ["10"]
    assert out["distance_km"].tolist() == [-1.0]


def test_a_measure_less_than_the_tolerance_outside_is_the_nearer_end():
    """-0.05 reads as 0 and 100.1 as 100; 100.2 stops."""
    points = _points(["a1", "a3"], [-0.05, 100.1])
    out = add_hydro_location_distance(points, _hydro(), _net())
    same = add_hydro_location_distance(
        _points(["a1", "a3"], [0.0, 100.0]), _hydro(), _net()
    )

    pd.testing.assert_frame_equal(out[WRITTEN], same[WRITTEN])


# Stops ---------------------------------------------------------------------


def test_stops_carry_their_text():
    """Each stop names the table and the values, from remedies.json (A-10)."""
    net, hydro = _net(), _hydro()
    good = _points(["a1"], [50.0])

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(good.drop(columns="id_measure"), hydro, net)
    assert str(info.value) == msg(
        "hydro_location_distance_columns_missing",
        argument="indexes",
        columns="id_measure",
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(good, hydro.drop(columns=["id", "id_measure"]), net)
    assert str(info.value) == msg(
        "hydro_location_distance_columns_missing",
        argument="hydro_locations",
        columns=_join(["id", "id_measure"]),
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(
            _points(["a1", "zz", "yy", "zz"], [1.0] * 4), hydro, net
        )
    assert str(info.value) == msg(
        "hydro_location_distance_id_unknown",
        argument="indexes",
        rows=_join(["zz", "yy"]),
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(good, hydro.assign(id="nowhere"), net)
    assert str(info.value) == msg(
        "hydro_location_distance_id_unknown",
        argument="hydro_locations",
        rows="nowhere",
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(
            _points(["a1", "a1", "a1"], [100.2, 50.0, -0.1]), hydro, net
        )
    assert str(info.value) == msg(
        "hydro_location_distance_measure_outside",
        argument="indexes",
        rows=_join([1, 3]),
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(good, hydro.assign(id_measure=100.1 + 0.1), net)
    assert str(info.value) == msg(
        "hydro_location_distance_measure_outside",
        argument="hydro_locations",
        rows="1",
    )

    two = pd.DataFrame(
        {
            "hydro_location_id": ["B", None, "C"],
            "id": ["a2", "a2", "a1"],
            "id_measure": [100.0, 0.0, np.nan],
        }
    )
    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(good, two, net)
    assert str(info.value) == msg(
        "hydro_location_distance_value_missing", rows=_join([2, 3])
    )


def test_a_missing_id_or_measure_of_indexes_stops_nothing():
    """The row comes back with missing values, and aggregate_id where its flowline has one."""
    points = _points(["a1", None, "a2"], [np.nan, 50.0, 50.0])
    out = add_hydro_location_distance(points, _hydro(), _net())

    assert _texts(out["aggregate_id"]) == ["A", None, "A"]
    assert _texts(out["hydro_location_id"]) == [None, None, "B"]
    assert out["distance_km"].isna().tolist() == [True, True, False]


def test_representation_and_axis_stops_name_this_function():
    """The stops of x and of the axis name add_hydro_location_distance."""
    points, hydro = _points(["a1"], [50.0]), _hydro()

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(points, hydro, _net().drop(columns="length_km"))
    assert str(info.value) == msg(
        "aggregate_flowpath_length_required", function="add_hydro_location_distance"
    )

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(points, hydro, _net().drop(columns="aggregate_id"))
    assert str(info.value) == msg(
        "aggregate_flowpath_aggregate_id_required",
        function="add_hydro_location_distance",
    )

    with pytest.raises(RepresentationError) as info:
        add_hydro_location_distance(points, hydro, _net().drop(columns="toid"))
    assert str(info.value) == msg("needs_topo", function="add_hydro_location_distance")

    flow = pd.DataFrame(
        {
            "id": ["z", "z", "x"],
            "toid": ["x", "y", ""],
            "aggregate_id": ["A"] * 3,
            "length_km": [1.0] * 3,
        }
    )
    with pytest.raises(RepresentationError) as info:
        add_hydro_location_distance(_points([], []), hydro.iloc[0:0], flow)
    assert str(info.value) == msg(
        "needs_one_toid", function="add_hydro_location_distance", rows="z"
    )


def test_geodataframe_x_without_length_km_stops():
    """Python reads length_km only and does not measure the lines (B-5)."""
    net = gpd.GeoDataFrame(
        _net().drop(columns="length_km"),
        geometry=gpd.points_from_xy(range(5), range(5)),
    )

    with pytest.raises(HydroloomError):
        add_hydro_location_distance(_points(["a1"], [50.0]), _hydro(), net)


def test_a_length_that_is_not_a_number_stops_with_the_catalog_text():
    """A text length_km reads as missing: it stops on a flowline with an aggregate_id."""
    net = _net()
    net["length_km"] = net["length_km"].astype(object)
    net.loc[1, "length_km"] = "two"
    points, hydro = _points(["a1"], [50.0]), _hydro()

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(points, hydro, net)
    assert str(info.value) == msg(
        "aggregate_flowpath_length_missing",
        rows="a2",
        function="add_hydro_location_distance",
    )

    # On the flowline with no aggregate_id the length is not read.
    net = _net()
    net["length_km"] = net["length_km"].astype(object)
    net.loc[4, "length_km"] = "two"
    out = add_hydro_location_distance(points, hydro, net)
    assert out["hydro_location_id"].tolist() == ["B"]


def test_a_topo_sort_that_is_not_a_number_is_missing():
    """A text topo_sort stops as the chain check does."""
    points, hydro = _points(["a1"], [50.0]), _hydro()

    net = _net()
    net["topo_sort"] = ["1", "2", "x", "1", "1"]
    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(points, hydro, net)
    assert str(info.value) == msg("aggregate_flowpath_not_continuous", aggregates="A")


def test_a_text_id_measure_of_indexes_stops_unless_it_reads_as_a_number():
    """Text with no numeric reading stops, naming each id once; "50" is 50 (B-2)."""
    net, hydro = _net(), _hydro()
    points = _points(["a1", "a2", "a1", "a3"], ["x", "50", "minor", None])

    with pytest.raises(HydroloomError) as info:
        add_hydro_location_distance(points, hydro, net)
    assert str(info.value) == msg(
        "hydro_location_distance_number_invalid",
        argument="indexes",
        column="id_measure",
        identifier="id",
        rows=_join(["a1"]),
    )

    read = add_hydro_location_distance(_points(["a1"], ["50"]), hydro, net)
    same = add_hydro_location_distance(_points(["a1"], [50.0]), hydro, net)
    pd.testing.assert_frame_equal(read[WRITTEN], same[WRITTEN])
    assert read["id_measure"].tolist() == ["50"]


# Properties ----------------------------------------------------------------

LENGTHS = [0.5, 1.0, 2.0, 4.0]
MEASURES = [0.0, 12.5, 50.0, 100.0]
NAMES = ["10", "9", "B", "a", "A", "c"]


@st.composite
def cases(draw):
    """Draw chains of flowlines, positions on them, and hydro locations."""
    sizes = draw(st.lists(st.integers(1, 4), min_size=1, max_size=5))
    ids, toids, aggs, lengths = [], [], [], []
    for c, size in enumerate(sizes):
        agg = f"agg{c}" if draw(st.sampled_from([True, True, False])) else None
        for j in range(size):
            ids.append(f"c{c}_{j}")
            toids.append("" if j == 0 else f"c{c}_{j - 1}")
            aggs.append(agg)
            lengths.append(draw(st.sampled_from(LENGTHS)))
    net = pd.DataFrame(
        {"id": ids, "toid": toids, "aggregate_id": aggs, "length_km": lengths}
    )

    at = st.sampled_from(ids)
    positions = draw(
        st.lists(
            st.tuples(at, st.sampled_from([*MEASURES, np.nan])), min_size=0, max_size=8
        )
    )
    names = draw(st.lists(st.sampled_from(NAMES), unique=True, max_size=6))
    places = draw(
        st.lists(
            st.tuples(at, st.sampled_from(MEASURES)),
            min_size=len(names),
            max_size=len(names),
        )
    )
    indexes = pd.DataFrame(
        {
            "id": [p[0] for p in positions],
            "id_measure": [p[1] for p in positions],
            "point_id": range(len(positions)),
        }
    )
    hydro = pd.DataFrame(
        {
            "hydro_location_id": names,
            "id": [p[0] for p in places],
            "id_measure": [p[1] for p in places],
        }
    )

    return net, indexes, hydro


def _km(net: pd.DataFrame, flowline: str, measure: float) -> float:
    """Return k from the Definition: the lengths below, plus the share of this one."""
    row = net[net["id"] == flowline].iloc[0]
    chain = flowline.split("_")[0]
    below = net[
        net["id"].str.startswith(chain + "_")
        & (net["id"].str.split("_").str[1].astype(int) < int(flowline.split("_")[1]))
    ]

    return float(below["length_km"].sum()) + (row["length_km"] * measure) / 100


def _reference(net, indexes, hydro) -> pd.DataFrame:
    """Return the three columns by testing every hydro location of the aggregate flowpath."""
    agg = dict(zip(net["id"], net["aggregate_id"], strict=True))
    held = [
        (name, agg[i], _km(net, i, m))
        for name, i, m in zip(
            hydro["hydro_location_id"], hydro["id"], hydro["id_measure"], strict=True
        )
        if agg[i] is not None
    ]
    rows = []
    for i, m in zip(indexes["id"], indexes["id_measure"], strict=True):
        a = agg[i]
        if np.isnan(m) or a is None:
            rows.append((a, None, np.nan))
            continue
        k = _km(net, i, m)
        near = [
            (abs(k - kh), name.encode(), k - kh) for name, ah, kh in held if ah == a
        ]
        if not near:
            rows.append((a, None, np.nan))
            continue
        _, name, distance = min(near, key=lambda t: (t[0], t[1]))
        rows.append((a, name.decode(), distance))

    return pd.DataFrame(rows, columns=WRITTEN)


def _texts(values: pd.Series) -> list:
    """Return the values with every missing one as None (pandas may store NaN)."""
    return [None if pd.isna(v) else v for v in values]


def _same(out: pd.DataFrame, expected: pd.DataFrame) -> None:
    assert _texts(out["aggregate_id"]) == _texts(expected["aggregate_id"])
    assert _texts(out["hydro_location_id"]) == _texts(expected["hydro_location_id"])
    np.testing.assert_array_equal(
        out["distance_km"].to_numpy(), expected["distance_km"].to_numpy()
    )


@PROPERTY
@given(cases())
def test_result_matches_the_definition(case):
    """Nearest on the same aggregate flowpath, ties in byte order, sign k(p) - k(h)."""
    net, indexes, hydro = case
    out = add_hydro_location_distance(indexes, hydro, net)

    assert len(out) == len(indexes)
    pd.testing.assert_frame_equal(out[["id", "id_measure", "point_id"]], indexes)
    _same(out, _reference(net, indexes, hydro))

    present = out["hydro_location_id"].notna()
    assert (present == out["distance_km"].notna()).all()
    assert (out["aggregate_id"].isna() <= ~present).all()


@PROPERTY
@given(cases())
def test_topo_and_node_forms_agree_and_a_second_call_is_unchanged(case):
    """Equal results for the two forms (Postconditions), and idempotence (B-1, B-4)."""
    net, indexes, hydro = case
    out = add_hydro_location_distance(indexes, hydro, net)

    pd.testing.assert_frame_equal(
        add_hydro_location_distance(indexes, hydro, _node_form(net)), out
    )
    pd.testing.assert_frame_equal(add_hydro_location_distance(out, hydro, net), out)


@PROPERTY
@given(cases(), st.randoms(use_true_random=False))
def test_permutation_invariance(case, random):
    """Rows of indexes permute the result; rows of hydro_locations and x do not (D-7)."""
    net, indexes, hydro = case
    out = add_hydro_location_distance(indexes, hydro, net)

    def shuffled(frame: pd.DataFrame) -> pd.DataFrame:
        order = list(range(len(frame)))
        random.shuffle(order)

        return frame.iloc[order]

    moved = shuffled(indexes)
    other = add_hydro_location_distance(moved, shuffled(hydro), shuffled(net))
    pd.testing.assert_frame_equal(other, out.loc[moved.index])


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_hydro_location_distance))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert (
        run_doctest(add_hydro_location_distance, "add_hydro_location_distance").failed
        == 0
    )
