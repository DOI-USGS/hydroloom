"""subset_network: interface tests, the ids each stop names, and properties.

Semantics live in the manifest cases. These tests check what the harness cannot:
the full text of each stop (the harness matches ``{outlets}``, ``{function}``,
and ``{current}`` as wildcards), the argument and representation interface, and
the Postconditions of subset_network.md as properties.
"""

from __future__ import annotations

import geopandas as gpd
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

from conformance import case_args, load_manifest, read_fixture, run_doctest
from hydroloom import as_hy, subset_network
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

MANIFEST = load_manifest()
CASES = {c["id"]: c for c in MANIFEST["cases"] if c["function"] == "subset_network"}


def _worked_example():
    return read_fixture("subset_network_worked_example.gpkg")


# The outlets each outlet_not_in_network stop names: the manifest comment of
# each case (99, NA or None, 1).
OUTLETS = [
    ("subset_network_outlet_not_in_network", "99"),
    ("subset_network_outlet_missing", "None"),
    ("subset_network_zero_rows_outlet", "1"),
]


@pytest.mark.parametrize(("case_id", "outlets"), OUTLETS, ids=[c for c, _ in OUTLETS])
def test_outlet_stop_names_outlets(case_id, outlets):
    """The stop names each outlet that is not an id (Preconditions)."""
    case = CASES[case_id]

    with pytest.raises(HydroloomError) as info:
        subset_network(read_fixture(case["fixture"]), **case_args(case))

    assert not isinstance(info.value, RepresentationError)
    assert str(info.value) == msg("outlet_not_in_network", outlets=outlets)


def test_outlet_stop_names_each_once_in_order():
    """Each value not an id is named once, in the order given (Preconditions)."""
    with pytest.raises(HydroloomError) as info:
        subset_network(_worked_example(), ["99", "5", "98", "99"])

    assert str(info.value) == msg("outlet_not_in_network", outlets="99, 98")


@pytest.mark.parametrize("missing", [None, pd.NA], ids=["None", "NA"])
def test_missing_scalar_outlet_stops(missing):
    """A missing outlet stops alike alone or in a list (Preconditions)."""
    net = _worked_example()
    text = msg("outlet_not_in_network", outlets="None")

    for outlet in (missing, [missing]):
        with pytest.raises(HydroloomError) as info:
            subset_network(net, outlet)
        assert not isinstance(info.value, RepresentationError)
        assert str(info.value) == text


def test_cycle_stop_on_node_table():
    """A cycle in the node connections stops with the catalog text (D-8)."""
    case = CASES["subset_network_cycle"]

    with pytest.raises(HydroloomError) as info:
        subset_network(read_fixture(case["fixture"]), **case_args(case))

    assert not isinstance(info.value, RepresentationError)
    assert str(info.value) == msg("network_cycle", rows="1, 2")


# The representation each needs_node_topology stop names (manifest comments).
CURRENT = [
    ("subset_network_topo_no_nodes", "hy_topo"),
    ("subset_network_zero_length", "hy_topo"),
    ("subset_network_flownetwork_no_nodes", "hy_flownetwork"),
    ("subset_network_no_topology", "hy"),
]


@pytest.mark.parametrize(("case_id", "current"), CURRENT, ids=[c for c, _ in CURRENT])
def test_needs_node_topology_names_representation(case_id, current):
    """A table without nodes stops (Preconditions)."""
    case = CASES[case_id]
    text = msg("needs_node_topology", function="subset_network")

    with pytest.raises(RepresentationError) as info:
        subset_network(read_fixture(case["fixture"]), **case_args(case))

    assert str(info.value) == text


def test_repeated_node_row_stops_listing_the_id():
    """A node table repeating the row of 1 stops with node_rows_repeated."""
    case = CASES["subset_network_repeated_row"]
    text = msg("node_rows_repeated", function="subset_network", rows="1")

    with pytest.raises(RepresentationError) as info:
        subset_network(read_fixture(case["fixture"]), **case_args(case))

    assert str(info.value) == text


def test_leveled_without_nodes_stops():
    """A leveled table without nodes stops, naming its representation."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "toid": [2, 0],
            "topo_sort": [2, 1],
            "levelpath": [2, 2],
            "levelpath_outlet_id": [2, 2],
        }
    )
    text = msg("needs_node_topology", function="subset_network", current="hy_leveled")

    with pytest.raises(RepresentationError) as info:
        subset_network(net, 2)

    assert str(info.value) == text


# Interface -----------------------------------------------------------------


def test_outlet_number_or_text():
    """An outlet compares with id as an identifier: 5, "5", and [5.0] agree (I-1)."""
    net = _worked_example()
    text = subset_network(net, "5")

    pd.testing.assert_frame_equal(subset_network(net, 5), text)
    pd.testing.assert_frame_equal(subset_network(net, [5.0]), text)


def test_empty_outlet_zero_rows_typed():
    """An empty outlet returns zero rows with the input's columns (I-11)."""
    net = _worked_example()
    out = subset_network(net, [])

    assert len(out) == 0
    assert out.columns.tolist() == net.columns.tolist()


def test_node_table_returns_no_toid():
    """On a node table the internal toid is not returned (Signature)."""
    out = subset_network(_worked_example(), "5")

    assert "toid" not in out.columns
    assert out["id"].is_unique


def test_input_names_restored():
    """A source-named input returns with its input names (Signature)."""
    net = _worked_example().rename(
        columns={"id": "COMID", "fromnode": "FromNode", "tonode": "ToNode"}
    )
    out = subset_network(net, "5", only_up=True)
    kept = subset_network(_worked_example(), "5", only_up=True)["id"].tolist()

    assert out.columns.tolist() == net.columns.tolist()
    assert out["COMID"].tolist() == kept


def test_geodataframe_returns_geodataframe():
    """Geometry passes through with its column name and CRS (G-14)."""
    lines = read_fixture("subset_network_lines.gpkg")
    out = subset_network(lines, "5")

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.name == lines.geometry.name
    assert out.crs == lines.crs


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = read_fixture("subset_network_flownetwork_lines.gpkg")
    before = net.copy()
    subset_network(net, "5")

    pd.testing.assert_frame_equal(net, before)


def test_divergence_not_read():
    """A node table with or without divergence gives the same rows (Preconditions)."""
    net = _worked_example()
    with_div = subset_network(net, "5")
    without = subset_network(net.drop(columns="divergence"), "5")

    pd.testing.assert_frame_equal(with_div.drop(columns="divergence"), without)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(subset_network, "subset_network").failed == 0


# Properties ----------------------------------------------------------------


@st.composite
def node_tables(draw):
    """Acyclic node tables: each flowline ends at a node above where it starts.

    A connection u -> d needs tonode(u) = fromnode(d) > fromnode(u), so no path
    returns to its start. A node is missing now and then.
    """
    n = draw(st.integers(1, 10))
    node = st.integers(1, 8)
    rows = []
    for i in range(n):
        start = draw(node)
        end = start + draw(st.integers(1, 3))
        fromnode = None if draw(st.integers(0, 9)) == 0 else str(start)
        tonode = None if draw(st.integers(0, 9)) == 0 else str(end)
        rows.append((str(i + 1), fromnode, tonode))

    return pd.DataFrame(rows, columns=["id", "fromnode", "tonode"], dtype=object)


def _connections(net):
    """Flowline -> the flowlines starting where it ends (Definition)."""
    out = {i: set() for i in net["id"]}
    for u, t in zip(net["id"], net["tonode"], strict=True):
        for d, f in zip(net["id"], net["fromnode"], strict=True):
            if t is not None and f is not None and t == f:
                out[u].add(d)

    return out


def _closure(start, edges):
    seen = set(start)
    stack = list(start)
    while stack:
        for nxt in edges[stack.pop()]:
            if nxt not in seen:
                seen.add(nxt)
                stack.append(nxt)

    return seen


def _expected(net, o, only_up):
    """K(o) by the recurrence of Postconditions, with plain sets."""
    down = _connections(net)
    up = {i: {u for u, ds in down.items() if i in ds} for i in down}
    terminal = {i for i, ds in down.items() if not ds}
    fromnode = dict(zip(net["id"], net["fromnode"], strict=True))
    tonode = dict(zip(net["id"], net["tonode"], strict=True))
    kept = _closure({o}, up)
    while not only_up:
        ends = {tonode[k] for k in kept if tonode[k] is not None}
        missed = {
            i
            for i in down
            if i not in kept
            and fromnode[i] is not None
            and fromnode[i] in ends
            and fromnode[i] != tonode[o]
        }
        if not missed:
            break
        kept |= _closure(_closure(missed, down) & terminal, up)

    return kept


def _with_toid(net):
    """Add toid from the node connections, "" at a terminal.

    The result is a toid table carrying nodes, or a flownetwork where a
    flowline has two connections.
    """
    down = _connections(net)
    rows = [
        (i, f, t, d)
        for i, f, t in zip(net["id"], net["fromnode"], net["tonode"], strict=True)
        for d in (sorted(down[i]) or [""])
    ]

    return pd.DataFrame(
        rows, columns=["id", "fromnode", "tonode", "toid"], dtype=object
    )


def _check_kept(net, outlets, only_up):
    out = subset_network(net, outlets, only_up=only_up)

    kept = set().union(*(_expected(net, o, only_up) for o in outlets))
    ids = net["id"].tolist()
    assert out["id"].tolist() == [i for i in ids if i in kept]
    pd.testing.assert_frame_equal(
        out, as_hy(net)[net["id"].isin(kept)].reset_index(drop=True)
    )

    # Every outlet kept; every flowline upstream of a kept one kept.
    down = _connections(net)
    assert set(outlets) <= kept
    assert all(u in kept for u, ds in down.items() for d in ds if d in kept)

    # Without only_up, no flowline left out starts where a kept one ends,
    # other than an outlet's end.
    if not only_up:
        ends = set(out["tonode"].dropna())
        outlet_ends = set(net.loc[net["id"].isin(outlets), "tonode"].dropna())
        left = net[~net["id"].isin(kept)]
        starts = set(left["fromnode"].dropna())
        assert not (starts & ends) - outlet_ends


def _check_union(net, outlets):
    together = set(subset_network(net, outlets)["id"])
    alone = set().union(*(set(subset_network(net, o)["id"]) for o in outlets))

    assert together == alone


@PROPERTY
@given(node_tables(), st.data(), st.booleans())
def test_kept_set_postconditions(net, data, only_up):
    """The kept set is the union of K(o); rows in input order (Postconditions)."""
    ids = net["id"].tolist()
    outlets = data.draw(st.lists(st.sampled_from(ids), min_size=1, max_size=3))
    _check_kept(net, outlets, only_up)


@PROPERTY
@given(node_tables().map(_with_toid), st.data(), st.booleans())
def test_kept_set_postconditions_toid(net, data, only_up):
    """The same on a toid table or flownetwork carrying nodes (Algorithm step 1)."""
    ids = list(dict.fromkeys(net["id"]))
    outlets = data.draw(st.lists(st.sampled_from(ids), min_size=1, max_size=3))
    _check_kept(net, outlets, only_up)


@PROPERTY
@given(node_tables(), st.data())
def test_union_of_single_outlets(net, data):
    """Several outlets give the union of the single-outlet results."""
    ids = net["id"].tolist()
    outlets = data.draw(st.lists(st.sampled_from(ids), min_size=2, max_size=3))
    _check_union(net, outlets)


@PROPERTY
@given(node_tables().map(_with_toid), st.data())
def test_union_of_single_outlets_toid(net, data):
    """The same on a toid table or flownetwork carrying nodes."""
    ids = list(dict.fromkeys(net["id"]))
    outlets = data.draw(st.lists(st.sampled_from(ids), min_size=2, max_size=3))
    _check_union(net, outlets)


@PROPERTY
@given(node_tables(), st.data(), st.randoms(use_true_random=False))
def test_permutation(net, data, rng):
    """Row-permuted input gives the same rows sorted by id (D-7)."""
    outlet = data.draw(st.sampled_from(net["id"].tolist()))
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    def _by_id(frame):
        return frame.sort_values("id", kind="stable").reset_index(drop=True)

    pd.testing.assert_frame_equal(
        _by_id(subset_network(shuffled, outlet)), _by_id(subset_network(net, outlet))
    )
