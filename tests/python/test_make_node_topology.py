"""make_node_topology: interface tests, the ids each stop names, and properties.

Semantics live in the manifest cases. These tests check what the harness cannot:
the full text of each naming stop (the harness matches ``{rows}`` as a
wildcard), the argument and representation interface, and the Postconditions
of make_node_topology.md as properties.
"""

from __future__ import annotations

import re

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import LineString

from conformance import case_args, load_manifest, read_fixture, run_doctest
from hydroloom import add_toids, make_node_topology, representation, sort_network
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

MANIFEST = load_manifest()
CASES = {c["id"]: c for c in MANIFEST["cases"] if c["function"] == "make_node_topology"}


def _rows_differ(net):
    """Flowlines whose rows disagree outside toid, upmain, downmain (Preconditions).

    In output row order: each id's first input row.
    """
    drop = [c for c in ("toid", "upmain", "downmain", "geometry") if c in net.columns]
    attrs = pd.DataFrame(net.drop(columns=drop)).drop_duplicates()

    return pd.unique(attrs.loc[attrs["id"].duplicated(keep=False), "id"]).tolist()


def _differing_column(net):
    """Return the first column other than id whose rows disagree within an id."""
    drop = [c for c in ("toid", "upmain", "downmain", "geometry") if c in net.columns]
    attrs = pd.DataFrame(net.drop(columns=drop)).drop_duplicates()
    for column in attrs.columns.drop("id"):
        if attrs.groupby("id")[column].nunique(dropna=False).gt(1).any():
            return column

    return None


def _unrepresentable(net):
    """Flowlines whose upstream flowlines drain to different sets (Preconditions).

    In output row order: each id's first input row.
    """
    ids = set(net["id"])
    inside = net[net["toid"].isin(ids)]
    sets = inside.groupby("id")["toid"].agg(frozenset)
    upstream = inside.groupby("toid")["id"].agg(list)
    bad = {d for d, us in upstream.items() if len({sets[u] for u in us}) > 1}

    return [i for i in pd.unique(net["id"]) if i in bad]


# The flowlines each naming stop names. The manifest has no field for them and
# the harness matches {rows} as a wildcard, so they come from make_node_topology.md
# §Edge cases ("naming 3"); rows_differ, which Edge cases does not list, from the
# Preconditions predicate on its fixture.
NAMED = [
    ("make_node_topology_unrepresentable", "3"),
    ("make_node_topology_add_div_conflict", "3"),
    ("make_node_topology_add_div_confluence", "3"),
    ("make_node_topology_rows_differ", None),
]


@pytest.mark.parametrize(("case_id", "rows"), NAMED, ids=[c for c, _ in NAMED])
def test_stop_names_flowlines(case_id, rows):
    """Each naming stop's full text names the Edge cases flowlines (Preconditions)."""
    case = CASES[case_id]
    network = read_fixture(case["fixture"])
    column = None
    if rows is None:
        rows = ", ".join(str(i) for i in _rows_differ(network))
        column = _differing_column(network)
    text = msg(case["raises_key"], rows=rows, column=column)

    with pytest.raises(HydroloomError) as info:
        make_node_topology(network, **case_args(case))

    assert str(info.value) == text


def test_rows_differ_names_in_output_row_order():
    """Two flowlines whose rows differ are named in output row order."""
    net = pd.DataFrame(
        {
            "id": ["b", "a", "a", "b"],
            "toid": ["c", "c", "d", "d"],
            "value": [1, 1, 2, 2],
        }
    )
    named = _rows_differ(net)
    text = msg("node_topology_rows_differ", column="value", rows=", ".join(named))

    with pytest.raises(HydroloomError) as info:
        make_node_topology(net, add_div=True)

    assert named != sorted(named)
    assert str(info.value) == text


def test_unrepresentable_names_in_output_row_order():
    """Flowlines no node can start are named in output row order, not sorted."""
    net = pd.DataFrame(
        {
            "id": ["9", "8", "8", "7", "7", "6", "5", "4"],
            "toid": ["6", "6", "5", "5", "4", "", "", ""],
        }
    )
    named = _unrepresentable(net)
    text = msg("node_topology_unrepresentable", rows=", ".join(named))

    with pytest.raises(HydroloomError) as info:
        make_node_topology(net, add_div=True)

    assert named != sorted(named)
    assert str(info.value) == text


# Interface -----------------------------------------------------------------


def _worked_example():
    return read_fixture("make_node_topology_worked_example.gpkg")


def test_types_and_columns():
    """Text id and node numbers; three columns with add=False (Postconditions)."""
    out = make_node_topology(_worked_example(), add=False)

    assert out.columns.tolist() == ["id", "fromnode", "tonode"]
    for col in out.columns:
        assert out[col].map(type).eq(str).all()


def test_add_div_table_divergence_int32():
    """The divergence column is int32 with an add_div table (I-9)."""
    add_div = read_fixture("make_node_topology_add_div.gpkg")
    out = make_node_topology(_worked_example(), add_div=add_div)

    assert out["divergence"].dtype == np.int32


def test_add_div_read_by_position():
    """The add_div table's columns are read by position, whatever their names."""
    named = make_node_topology(
        _worked_example(), add_div=pd.DataFrame({"id": [1], "toid": [3]})
    )
    other = make_node_topology(
        _worked_example(),
        add_div=pd.DataFrame({"from": ["1"], "to": ["3"], "extra": [0]}),
    )

    pd.testing.assert_frame_equal(named, other)


def test_add_div_false_is_absent():
    """add_div=False is read as absent (Algorithm step 2)."""
    pd.testing.assert_frame_equal(
        make_node_topology(_worked_example(), add_div=False),
        make_node_topology(_worked_example()),
    )


def test_representation_of_result():
    """hy_topo when toid is kept, hy_node otherwise (Signature)."""
    edges = read_fixture("to_flownetwork_edge_list.gpkg")

    assert representation(make_node_topology(_worked_example())) == "hy_topo"
    assert representation(make_node_topology(edges, add_div=True)) == "hy_node"
    nodes = make_node_topology(_worked_example(), add=False)
    assert representation(nodes) == "hy_node"


def test_input_names_restored():
    """A source-named input returns with its input names (Signature)."""
    net = _worked_example().rename(columns={"id": "COMID", "toid": "ToCOMID"})
    out = make_node_topology(net)

    assert out.columns.tolist() == ["COMID", "ToCOMID", "fromnode", "tonode"]


def test_geodataframe_add_true_and_false():
    """A GeoDataFrame returns one with add=True and a DataFrame with add=False."""
    lines = read_fixture("make_node_topology_worked_example_lines.gpkg")

    assert isinstance(make_node_topology(lines), gpd.GeoDataFrame)
    assert type(make_node_topology(lines, add=False)) is pd.DataFrame


def test_edge_list_geometry_first_row():
    """On the add_div=True route each flowline keeps its first row's line."""
    net = gpd.GeoDataFrame(
        {"id": [1, 1, 2, 3], "toid": [2, 3, 0, 0]},
        geometry=[LineString([(i, 0), (i, 1)]) for i in range(4)],
        crs=5070,
    )
    out = make_node_topology(net, add_div=True)

    assert out.crs == net.crs
    assert out.geometry.iloc[0].equals(net.geometry.iloc[0])


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked_example()
    before = net.copy()
    make_node_topology(net, add_div=True)

    pd.testing.assert_frame_equal(net, before)


def test_node_table_raises_representation_error():
    """A node table stops with node_topology_present (Preconditions)."""
    net = read_fixture("to_flownetwork_worked_example.gpkg")
    text = msg("node_topology_present", current="hy_node")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        make_node_topology(net)


def test_toid_with_one_node_column_raises():
    """A toid table with fromnode alone stops (Preconditions)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "fromnode": [1, 2]})
    text = msg("node_topology_present", current="hy_topo")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        make_node_topology(net, add_div=True)


def test_hy_needs_topo():
    """A table with no topology raises the topo guidance (Preconditions)."""
    text = msg("needs_topo", function="make_node_topology", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        make_node_topology(pd.DataFrame({"id": [1, 2]}))


def test_flownetwork_stops_are_hydroloom_errors():
    """add_div_true_required is HydroloomError, not RepresentationError."""
    edges = read_fixture("to_flownetwork_edge_list.gpkg")

    with pytest.raises(HydroloomError) as info:
        make_node_topology(edges)

    assert not isinstance(info.value, RepresentationError)
    assert str(info.value) == msg("add_div_true_required")


@pytest.mark.parametrize("add_div", [None, True, "table"])
def test_zero_rows_typed(add_div):
    """Zero rows return the node columns typed on every route (I-11)."""
    net = pd.DataFrame(
        {"id": pd.Series([], dtype=object), "toid": pd.Series([], dtype=object)}
    )
    if add_div == "table":
        add_div = net
    out = make_node_topology(net, add_div=add_div)

    assert len(out) == 0
    assert {"id", "fromnode", "tonode"} <= set(out.columns)
    assert out["fromnode"].map(type).eq(str).all()
    assert out["fromnode"].dtype == object and out["tonode"].dtype == object
    if isinstance(add_div, pd.DataFrame):
        assert out["divergence"].dtype == np.int32


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(make_node_topology, "make_node_topology").failed == 0


# Properties ----------------------------------------------------------------


@st.composite
def dendritic(draw):
    """Acyclic unique-id toid tables: each flowline drains to a later one or out."""
    n = draw(st.integers(0, 10))
    toids = []
    for i in range(n):
        later = [str(j + 1) for j in range(i + 1, n)]
        toids.append(draw(st.sampled_from([*later, "", "99"])))
    ids = [str(i + 1) for i in range(n)]

    return pd.DataFrame({"id": ids, "toid": toids})


@st.composite
def edge_lists(draw):
    """Edge lists, cycles allowed: each flowline drains to up to three flowlines."""
    n = draw(st.integers(1, 8))
    rows = []
    for i in range(n):
        targets = draw(
            st.lists(st.integers(1, n + 2), unique=True, min_size=1, max_size=3)
        )
        rows += [(str(i + 1), str(t)) for t in targets]

    return pd.DataFrame(rows, columns=["id", "toid"])


def _connections(out):
    ends = out.groupby("tonode")["id"].agg(list).to_dict()
    starts = out.groupby("fromnode")["id"].agg(list).to_dict()

    return {
        (u, d) for node, us in ends.items() for u in us for d in starts.get(node, [])
    }


def _input_connections(net):
    ids = set(net["id"])
    return {(u, d) for u, d in zip(net["id"], net["toid"], strict=True) if d in ids}


def _check_common(net, out):
    """One row per id; connections exactly the input's; outlets apart."""
    assert out["id"].tolist() == list(dict.fromkeys(out["id"]))
    assert set(out["id"]) == set(net["id"])
    for col in ("id", "fromnode", "tonode"):
        assert out[col].notna().all()
    numbers = pd.concat([out["fromnode"], out["tonode"]]).astype(int)
    assert (numbers >= 1).all()
    assert _connections(out) == _input_connections(net)

    connected = {u for u, _ in _input_connections(net)}
    outlets = out[~out["id"].isin(connected)]
    assert not outlets["tonode"].duplicated().any()
    assert not out["fromnode"].isin(outlets["tonode"]).any()


@PROPERTY
@given(dendritic())
def test_dendritic_postconditions(net):
    """Dendritic route: sort_network order, fromnode by position (Postconditions)."""
    out = make_node_topology(net, add=False)
    _check_common(net, out)

    n = len(out)
    assert out["id"].tolist() == sort_network(net)["id"].tolist()
    assert out["fromnode"].tolist() == [str(i) for i in range(1, n + 1)]
    outlet = ~net.set_index("id").loc[out["id"], "toid"].isin(set(net["id"]))
    outlet_nodes = out.loc[outlet.to_numpy(), "tonode"].astype(int).tolist()
    assert outlet_nodes == list(range(n + 1, n + 1 + len(outlet_nodes)))


def _try(net, **kwargs):
    """Return the result, or None where the stop names the Preconditions flowlines."""
    named = _unrepresentable(net)
    if not named:
        return make_node_topology(net, **kwargs)
    with pytest.raises(HydroloomError) as info:
        make_node_topology(net, **kwargs)
    assert str(info.value) == msg(
        "node_topology_unrepresentable", rows=", ".join(named)
    )

    return None


@PROPERTY
@given(edge_lists())
def test_edge_list_postconditions(net):
    """add_div=True route: first-row order, numbers without gaps (Postconditions)."""
    out = _try(net, add_div=True, add=False)

    if out is None:
        return
    _check_common(net, out)
    assert out["id"].tolist() == list(pd.unique(net["id"]))
    used = set(out["fromnode"].astype(int)) | set(out["tonode"].astype(int))
    heads = (~out["id"].isin(net["toid"])).sum()
    assert used == set(range(1, out["tonode"].nunique() + heads + 1))


@PROPERTY
@given(edge_lists(), st.randoms(use_true_random=False))
def test_edge_list_permutation(net, rng):
    """Row-permuted input gives the same rows by id, nodes included (D-7)."""
    out = _try(net, add_div=True, add=False)
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = _try(net.iloc[order].reset_index(drop=True), add_div=True, add=False)
    if out is None:
        assert shuffled is None
        return

    def _by_id(frame):
        return frame.sort_values("id").reset_index(drop=True)

    pd.testing.assert_frame_equal(_by_id(shuffled), _by_id(out))


@PROPERTY
@given(dendritic(), st.randoms(use_true_random=False))
def test_dendritic_permutation(net, rng):
    """Row-permuted input gives the same rows in the same order (D-7)."""
    out = make_node_topology(net, add=False)
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = make_node_topology(net.iloc[order].reset_index(drop=True), add=False)

    pd.testing.assert_frame_equal(shuffled, out)


def _add_div_unrepresentable(net, pairs):
    """Diverted flowlines no fromnode can start (Preconditions), output row order.

    Node numbers are the ones toid gives (Postconditions, checked above).
    """
    base = make_node_topology(net, add=False)
    tonode = dict(zip(base["id"], base["tonode"], strict=True))
    toid = dict(zip(net["id"], net["toid"], strict=True))
    upstream = {}
    for u, d in pairs:
        if u in tonode and d in tonode:
            upstream.setdefault(d, set()).add(u)
    for d, us in upstream.items():
        us |= {f for f, t in toid.items() if t == d}
    bad = set()
    for d, us in upstream.items():
        ends = {tonode[u] for u in us}
        others = {f for f, t in tonode.items() if f not in us and t in ends}
        if len(ends) > 1 or others:
            bad.add(d)

    return [i for i in base["id"] if i in bad], upstream, base


@PROPERTY
@given(dendritic(), st.data())
def test_add_div_divergence(net, data):
    """Diverted flowlines get 2, the main path below the divergence 1, others 0."""
    ids = net["id"].tolist()
    pool = [*ids, "99"]
    pairs = data.draw(
        st.lists(st.tuples(st.sampled_from(pool), st.sampled_from(pool)), max_size=4)
    )
    add_div = pd.DataFrame(pairs, columns=["u", "d"], dtype=object)
    named, upstream, base = _add_div_unrepresentable(net, pairs)
    if named:
        with pytest.raises(HydroloomError) as info:
            make_node_topology(net, add_div=add_div)
        text = msg("add_div_unrepresentable", rows=", ".join(named))
        assert str(info.value) == text
        return
    out = make_node_topology(net, add_div=add_div)

    toid = dict(zip(net["id"], net["toid"], strict=True))
    diverted = [(u, d) for u, d in pairs if toid.get(u) != d]
    two = {d for _, d in diverted if d in toid}
    one = {toid[u] for u, _ in diverted if u in toid and toid[u] in toid} - two
    expected = [2 if i in two else 1 if i in one else 0 for i in out["id"]]

    assert out["divergence"].tolist() == expected
    assert out.columns.tolist()[:4] == ["id", "toid", "fromnode", "tonode"]
    inside = [(u, d) for u, d in pairs if u in toid and d in toid]
    nodes = out[["id", "fromnode", "tonode"]]
    assert _connections(nodes) == _input_connections(net) | set(inside)

    # fromnode on row i is i unless the table moves it to its upstream tonode.
    ends = dict(zip(base["id"], base["tonode"], strict=True))
    for i, (f, start) in enumerate(zip(out["id"], out["fromnode"], strict=True)):
        if f in upstream:
            assert {ends[u] for u in upstream[f]} == {start}
        else:
            assert start == str(i + 1)


@PROPERTY
@given(edge_lists())
def test_edge_list_round_trip(net):
    """add_toids(return_dendritic=False) returns the input connections."""
    out = _try(net, add_div=True, add=False)
    if out is None:
        return
    with pytest.warns(FutureWarning):
        edges = add_toids(out, return_dendritic=False)
    ids = set(edges["id"])
    back = {(u, d) for u, d in zip(edges["id"], edges["toid"], strict=True) if d in ids}

    assert back == _input_connections(net)
