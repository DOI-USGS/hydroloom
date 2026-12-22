"""get_confluences: the aggregate flowpath axis, stops, warnings, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the km of the axis, the full text of each stop and warning, the columns
and types the function returns, and the Postconditions of get_confluences.md as
properties against a reference written from the Definition alone.
"""

from __future__ import annotations

import warnings

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import LineString

from conformance import run_doctest
from hydroloom import get_confluences
from hydroloom._hy import _as_hy, _join
from hydroloom.errors import HydroloomError, HydroloomWarning, RepresentationError, msg
from hydroloom.hydro_location_distance import _aggregate_flowpath_axis

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

COLUMNS = ["aggregate_id", "hydro_location_id", "id", "id_measure"]


def _worked() -> pd.DataFrame:
    """Return the worked example of get_confluences.md."""
    return pd.DataFrame(
        {
            "id": ["a1", "a2", "a3", "g1", "f1", "b1", "b2", "c1", "u1", "e1", "u2", "h1"],
            "toid": ["", "a1", "a2", "a1", "a2", "a2", "b1", "b2", "a3", "u2", "a1", ""],
            "aggregate_id": [
                "A", "A", "A", "G", "F", "B", "B", "C", None, "E", None, "H",
            ],
            "length_km": [1.0, 2.0, 3.0, 1.0, 1.0, 2.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0],
        }
    )  # fmt: skip


def _rows(out: pd.DataFrame) -> list[tuple]:
    return list(
        zip(out["aggregate_id"], out["hydro_location_id"], out["id"], strict=True)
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


def test_worked_example_rows_columns_and_types():
    """The four columns in order, identifiers as text, a RangeIndex."""
    out = get_confluences(_worked())

    assert list(out.columns) == COLUMNS
    assert out["id_measure"].dtype == np.float64
    assert isinstance(out.index, pd.RangeIndex)
    assert all(isinstance(v, str) for c in COLUMNS[:3] for v in out[c])


def test_zero_rows_have_the_four_typed_columns():
    """No confluence gives zero rows, four columns, id_measure float64 (I-11)."""
    net = _worked()
    for out in (
        get_confluences(net.iloc[0:0]),
        get_confluences(net[net["aggregate_id"] == "H"]),
    ):
        assert list(out.columns) == COLUMNS
        assert len(out) == 0
        assert out["id_measure"].dtype == np.float64


def test_source_names_come_back_under_the_callers_names():
    """Check that id and aggregate_id keep the caller's names; the others are ours."""
    net = _worked().rename(
        columns={"id": "COMID", "aggregate_id": "mainstemid", "length_km": "LENGTHKM"}
    )
    out = get_confluences(net)

    assert list(out.columns) == [
        "mainstemid",
        "hydro_location_id",
        "COMID",
        "id_measure",
    ]
    assert out["COMID"].tolist() == get_confluences(_worked())["id"].tolist()


def test_numeric_identifiers_come_back_as_text():
    """Identifiers are text whatever arrives (I-1)."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [0, 1, 2],
            "aggregate_id": [10, 10, 20],
            "length_km": [1.0, 1.0, 1.0],
        }
    )
    out = get_confluences(net)

    assert out[["aggregate_id", "hydro_location_id", "id"]].to_numpy().tolist() == [
        ["10", "20", "2"]
    ]


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked()
    before = net.copy()
    get_confluences(net)
    get_confluences(_node_form(net))

    pd.testing.assert_frame_equal(net, before)


def test_geodataframe_in_plain_frame_out():
    """Lines are not read; the result is a plain table."""
    net = _worked()
    lines = gpd.GeoDataFrame(
        net, geometry=[LineString([(0, i), (1, i)]) for i in range(len(net))]
    )
    out = get_confluences(lines)

    assert not isinstance(out, gpd.GeoDataFrame)
    pd.testing.assert_frame_equal(out, get_confluences(net))


def test_geodataframe_without_length_km_stops():
    """Python reads length_km only, and does not measure the lines (B-5)."""
    net = _worked().drop(columns="length_km")
    lines = gpd.GeoDataFrame(
        net, geometry=[LineString([(0, i), (1, i)]) for i in range(len(net))]
    )

    with pytest.raises(HydroloomError, match="has no length_km"):
        get_confluences(lines)


# The axis ------------------------------------------------------------------


def test_axis_km_of_the_worked_example():
    """A's flowlines a1, a2, a3 are at 0 to 1, 1 to 3, and 3 to 6 km."""
    df, _ = _as_hy(_worked())
    axis = _aggregate_flowpath_axis(df, "get_confluences", node=False)
    at = {i: k for k, i in enumerate(df["id"])}

    for flowline, low, high, rank in [
        ("a1", 0, 1, 0),
        ("a2", 1, 3, 1),
        ("a3", 3, 6, 2),
        ("b1", 0, 2, 0),
        ("b2", 2, 3, 1),
    ]:
        assert axis.from_km[at[flowline]] == low
        assert axis.to_km[at[flowline]] == high
        assert axis.rank[at[flowline]] == rank
    assert np.isnan(axis.from_km[at["u1"]])
    assert axis.rank[at["u1"]] == -1
    assert axis.link[at["a2"]] == at["a1"]
    assert axis.link[at["a1"]] == -1


def test_axis_km_is_the_same_on_the_node_form():
    """The two representations give one axis."""
    net = _worked()
    top, _ = _as_hy(net)
    node, _ = _as_hy(_node_form(net))
    a = _aggregate_flowpath_axis(top, "get_confluences", node=False)
    b = _aggregate_flowpath_axis(node, "get_confluences", node=True)

    np.testing.assert_array_equal(a.link, b.link)
    np.testing.assert_array_equal(a.from_km, b.from_km)
    np.testing.assert_array_equal(a.to_km, b.to_km)


def test_axis_stop_names_the_function_called():
    """The stops of the axis name the function that called it."""
    df, _ = _as_hy(_worked().drop(columns="length_km"))

    with pytest.raises(HydroloomError, match=r"^add_hydro_location_distance\(\)"):
        _aggregate_flowpath_axis(df, "add_hydro_location_distance", node=False)


# Stops ---------------------------------------------------------------------


def test_flownetwork_stops_naming_ids_once_in_first_row_order():
    """An id on more than one row stops with needs_one_toid."""
    net = pd.DataFrame(
        {
            "id": ["z", "y", "z", "y", "x"],
            "toid": ["x", "x", "y", "z", ""],
            "aggregate_id": ["A"] * 5,
            "length_km": [1.0] * 5,
        }
    )

    with pytest.raises(RepresentationError) as info:
        get_confluences(net)

    assert str(info.value) == msg(
        "needs_one_toid", function="get_confluences", rows="z, y"
    )


def test_no_topology_stops():
    """No toid and no nodes stops with needs_topo."""
    net = _worked().drop(columns="toid")

    with pytest.raises(RepresentationError) as info:
        get_confluences(net)

    assert str(info.value) == msg("needs_topo", function="get_confluences")


def test_no_aggregate_id_and_no_length_stop_with_their_keys():
    """Each missing column has its own stop, a HydroloomError."""
    with pytest.raises(HydroloomError) as info:
        get_confluences(_worked().drop(columns="aggregate_id"))
    assert str(info.value) == msg(
        "aggregate_flowpath_aggregate_id_required", function="get_confluences"
    )

    with pytest.raises(HydroloomError) as info:
        get_confluences(_worked().drop(columns="length_km"))
    assert str(info.value) == msg(
        "aggregate_flowpath_length_required", function="get_confluences"
    )


def test_missing_length_names_flowlines_in_row_order():
    """A missing length_km on a flowline with an aggregate_id stops, by id."""
    net = _worked()
    net.loc[net["id"].isin(["c1", "a2"]), "length_km"] = np.nan
    # u1 has no aggregate_id: not read.
    net.loc[net["id"] == "u1", "length_km"] = np.nan

    with pytest.raises(HydroloomError) as info:
        get_confluences(net)

    assert str(info.value) == msg(
        "aggregate_flowpath_length_missing", rows="a2, c1", function="get_confluences"
    )


def test_missing_length_off_the_axis_is_not_read():
    """A flowline with no aggregate_id and no length_km is not on the axis."""
    net = _worked()
    net.loc[net["id"].isin(["u1", "u2"]), "length_km"] = np.nan

    pd.testing.assert_frame_equal(get_confluences(net), get_confluences(_worked()))


def test_not_continuous_names_aggregates_once_in_first_row_order():
    """Two runs of one aggregate_id, and a confluence within one."""
    net = _worked()
    net.loc[net["id"] == "c1", "aggregate_id"] = "A"
    net.loc[net["id"] == "h1", "aggregate_id"] = "G"

    with pytest.raises(HydroloomError) as info:
        get_confluences(net)

    assert str(info.value) == msg(
        "aggregate_flowpath_not_continuous", aggregates="A, G"
    )


def test_a_gap_stops():
    """A flowline missing from the run leaves two bottoms."""
    net = _worked()
    net = net[net["id"] != "a2"]

    with pytest.raises(HydroloomError, match="do not link one to the next"):
        get_confluences(net)


def test_a_cycle_stops():
    """Flowlines of one aggregate_id that drain in a circle are not a run."""
    net = pd.DataFrame(
        {
            "id": ["a", "b", "c", "d"],
            "toid": ["b", "c", "b", ""],
            "aggregate_id": ["A", "A", "A", "D"],
            "length_km": [1.0] * 4,
        }
    )

    with pytest.raises(HydroloomError) as info:
        get_confluences(net)

    assert str(info.value) == msg("aggregate_flowpath_not_continuous", aggregates="A")


def test_topo_sort_in_chain_order_is_accepted_and_otherwise_stops():
    """topo_sort increases upstream; a tie, a reversal, or a gap in values stop."""
    net = _worked()
    expected = get_confluences(net)
    net["topo_sort"] = [1, 2, 3, 1, 1, 1, 2, 1, 1, 1, 1, 1]
    pd.testing.assert_frame_equal(get_confluences(net), expected)

    # Values need only increase, not be consecutive.
    net["topo_sort"] = [10, 20, 35, 1, 1, 1, 2, 1, 1, 1, 1, 1]
    pd.testing.assert_frame_equal(get_confluences(net), expected)

    for values in ([3, 2, 1], [1, 2, 2], [1, np.nan, 3]):
        stopped = _worked()
        stopped["topo_sort"] = values + [1, 1, 1, 2, 1, 1, 1, 1, 1]
        with pytest.raises(HydroloomError) as info:
            get_confluences(stopped)
        assert str(info.value) == msg(
            "aggregate_flowpath_not_continuous", aggregates="A"
        )


def test_node_missing_nodes_join_nothing():
    """A missing tonode and a missing fromnode are no node at all."""
    net = pd.DataFrame(
        {
            "id": ["a", "b", "c"],
            "aggregate_id": ["A", "B", "C"],
            "length_km": [1.0] * 3,
            "fromnode": [None, None, None],
            "tonode": [None, None, None],
        }
    )

    assert len(get_confluences(net)) == 0


# Warnings ------------------------------------------------------------------


def test_divergence_warning_names_bottoms_in_row_order():
    """Tributaries draining to a minor path warn, naming their bottoms."""
    net = pd.DataFrame(
        {
            "id": ["a1", "a2", "b1", "d1", "c1", "e1"],
            "toid": ["", "a1", "c1", "c1", "a1", "a2"],
            "aggregate_id": ["A", "A", "B", "D", "C", "E"],
            "length_km": [1.0] * 6,
            "divergence": [1, 1, 1, 1, 2, 1],
        }
    )

    with pytest.warns(HydroloomWarning) as record:
        out = get_confluences(net)

    texts = [str(w.message) for w in record]
    assert texts == [msg("confluences_divergence_dropped", rows="b1, d1")]
    # The rows are those of the same network with no minor path, less the two
    # tributaries that drain to it.
    plain = get_confluences(net.assign(divergence=1))
    kept = plain[~plain["hydro_location_id"].isin(["B", "D"])]
    pd.testing.assert_frame_equal(out, kept.reset_index(drop=True))


def test_ambiguous_warning_points_at_the_caller_and_names_bottoms():
    """The warning is issued once, and its stack points at this file."""
    net = pd.DataFrame(
        {
            "id": ["b1", "c1", "d1"],
            "aggregate_id": ["B", "C", "D"],
            "length_km": [1.0] * 3,
            "fromnode": ["n0", "n1", "n1"],
            "tonode": ["n1", "n2", "n3"],
        }
    )

    with pytest.warns(HydroloomWarning) as record:
        out = get_confluences(net)

    assert len(record) == 1
    assert record[0].filename == __file__
    assert str(record[0].message) == msg("confluences_receiver_ambiguous", rows="b1")
    assert len(out) == 0


def test_no_warning_without_a_dropped_tributary():
    """A clean call is silent."""
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        get_confluences(_worked())
        get_confluences(_node_form(_worked()))


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Draw a forest of aggregate flowpaths, each draining to an earlier one or out."""
    sizes = draw(st.lists(st.integers(1, 4), min_size=1, max_size=7))
    ids, toids, aggs = [], [], []
    chains: list[list[str]] = []
    for c, size in enumerate(sizes):
        chain = [f"c{c}_{j}" for j in range(size)]
        chains.append(chain)
        flat = [f for earlier in chains[:c] for f in earlier]
        drains = draw(st.booleans()) and bool(flat)
        bottom = draw(st.sampled_from(flat)) if drains else ""
        for j, flowline in enumerate(chain):
            ids.append(flowline)
            toids.append(bottom if j == 0 else chain[j - 1])
            aggs.append(f"agg{c}")

    net = pd.DataFrame(
        {"id": ids, "toid": toids, "aggregate_id": aggs, "length_km": 1.0}
    )

    return net


def _reference(net: pd.DataFrame) -> list[tuple]:
    """Return the rows from the Definition: each bottom with a receiver of another run."""
    agg = dict(zip(net["id"], net["aggregate_id"], strict=True))
    rows = []
    for _flowline, toid, own in zip(
        net["id"], net["toid"], net["aggregate_id"], strict=True
    ):
        down = agg.get(toid)
        # A bottom: its toid is no flowline of its own run.
        if own is None or down == own:
            continue
        if down is not None:
            rows.append((down, own, toid))

    return rows


@st.composite
def broken_networks(draw):
    """Draw a forest, then break it in up to three places.

    A break moves a flowline to another aggregate_id, to a new one, or to none;
    deletes a flowline; or leaves a length_km missing.
    """
    net = draw(networks())
    names = [*sorted(set(net["aggregate_id"])), "new", None]
    for _ in range(draw(st.integers(0, 3))):
        row = draw(st.integers(0, len(net) - 1))
        kind = draw(st.sampled_from(["move", "delete", "missing"]))
        if kind == "move":
            net.loc[net.index[row], "aggregate_id"] = draw(st.sampled_from(names))
        elif kind == "delete" and len(net) > 1:
            net = net.drop(index=net.index[row])
        elif kind == "missing":
            net.loc[net.index[row], "length_km"] = np.nan

    return net.reset_index(drop=True)


def _not_one_chain(net: pd.DataFrame) -> list[str]:
    """Return the aggregate_ids that are not one chain, in first-row order.

    Written from the Definition: one flowline whose toid is in no other row of
    the aggregate flowpath, no flowline that two others drain to, and every
    flowline reaching the bottom.
    """
    found = []
    for run in dict.fromkeys(a for a in net["aggregate_id"] if pd.notna(a)):
        rows = net[net["aggregate_id"] == run]
        inside = set(rows["id"])
        down = {
            i: t for i, t in zip(rows["id"], rows["toid"], strict=True) if t in inside
        }
        bottoms = [i for i in rows["id"] if i not in down]
        targets = list(down.values())
        one = len(bottoms) == 1 and len(targets) == len(set(targets))
        if one:
            for start in rows["id"]:
                at = start
                for _ in range(len(rows)):
                    at = down.get(at, at)
                one = one and at == bottoms[0]
        if not one:
            found.append(run)

    return found


def _expected_stop(net: pd.DataFrame) -> str | None:
    """Return the text of the stop the Preconditions call for, or None."""
    on = net["aggregate_id"].notna()
    absent = net["id"][on & net["length_km"].isna()].tolist()
    if absent:
        return msg(
            "aggregate_flowpath_length_missing",
            rows=_join(absent),
            function="get_confluences",
        )
    bad = _not_one_chain(net)
    if bad:
        return msg("aggregate_flowpath_not_continuous", aggregates=_join(bad))

    return None


@PROPERTY
@given(broken_networks())
def test_stops_exactly_where_an_aggregate_flowpath_is_not_one_chain(net):
    """A stop names every offending aggregate_id, and a valid table does not stop."""
    expected = _expected_stop(net)

    for given_net in (net, _node_form(net)):
        if expected is None:
            out = get_confluences(given_net)
            assert out["id_measure"].dtype == np.float64
        else:
            with pytest.raises(HydroloomError) as info:
                get_confluences(given_net)
            assert str(info.value) == expected


@PROPERTY
@given(networks())
def test_rows_match_the_definition_and_postconditions(net):
    """One row per tributary bottom with a receiver, in bottom order (D-14)."""
    out = get_confluences(net)

    assert _rows(out) == [(a, b, c) for a, b, c in _reference(net)]
    assert out["hydro_location_id"].is_unique
    assert (out["aggregate_id"] != out["hydro_location_id"]).all()
    assert (out["id_measure"] == 100.0).all()

    agg = dict(zip(net["id"], net["aggregate_id"], strict=True))
    toid = dict(zip(net["id"], net["toid"], strict=True))
    for receiver, tributary, flowline in _rows(out):
        assert agg[flowline] == receiver
        bottoms = [
            i
            for i in net["id"]
            if agg[i] == tributary and agg.get(toid[i]) != tributary
        ]
        assert len(bottoms) == 1
        assert toid[bottoms[0]] == flowline


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_permutation_invariance(net, random):
    """Shuffled rows give the same rows in the shuffled order of the bottoms (D-7)."""
    order = list(range(len(net)))
    random.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    first = get_confluences(net).sort_values("hydro_location_id", ignore_index=True)
    second = get_confluences(shuffled).sort_values(
        "hydro_location_id", ignore_index=True
    )
    pd.testing.assert_frame_equal(first, second)

    # The rows come in the input order of each tributary's bottom flowline.
    run = dict(zip(shuffled["id"], shuffled["aggregate_id"], strict=True))
    bottom_row = {
        own: k
        for k, (own, toid) in enumerate(
            zip(shuffled["aggregate_id"], shuffled["toid"], strict=True)
        )
        if run.get(toid) != own
    }
    rows = get_confluences(shuffled)["hydro_location_id"].tolist()
    assert rows == sorted(rows, key=bottom_row.__getitem__)


@PROPERTY
@given(networks())
def test_topo_and_node_forms_agree(net):
    """With no node leaving twice, the two forms give equal rows in equal order."""
    pd.testing.assert_frame_equal(
        get_confluences(net), get_confluences(_node_form(net))
    )


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(get_confluences))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(get_confluences, "get_confluences").failed == 0
