"""get_bridge_flowlines: the find_bridges kernel, the ids each stop names, properties.

Semantics live in the manifest cases. These tests check what the harness cannot:
the full text of each naming stop (the harness matches ``{rows}`` as a
wildcard), the return type, the kernel's Signature tie rules on small graphs,
and the Postconditions of get_bridge_flowlines.md as properties.
"""

from __future__ import annotations

import re

import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate

from conformance import load_manifest, read_expected, read_fixture
from hydroloom import get_bridge_flowlines
from hydroloom._kernels import csr
from hydroloom._kernels.sequential import find_bridges
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)

MANIFEST = load_manifest()
CASES = {
    c["id"]: c for c in MANIFEST["cases"] if c["function"] == "get_bridge_flowlines"
}


# Kernel --------------------------------------------------------------------


def _graph(n, edges, rank=None):
    """Undirected CSR with two entries per edge (Signature), and edge_id."""
    a = np.asarray([u for u, _ in edges], dtype=np.int64)
    b = np.asarray([v for _, v in edges], dtype=np.int64)
    if rank is None:
        rank = np.zeros(n, dtype=np.int64)
    ids = np.arange(len(edges), dtype=np.int64)
    indptr, indices, order = csr.from_edges(
        np.concatenate([a, b]), np.concatenate([b, a]), n, rank
    )

    return indptr, indices, np.concatenate([ids, ids])[order]


def _bridges(n, edges, rank=None):
    indptr, indices, edge_id = _graph(n, edges, rank)

    return find_bridges(indptr, indices, edge_id, np.int64(len(edges))).tolist()


def _connected(n, edges, a, b):
    parent = list(range(n))

    def find(x):
        while parent[x] != x:
            parent[x] = parent[parent[x]]
            x = parent[x]
        return x

    for u, v in edges:
        parent[find(u)] = find(v)

    return find(a) == find(b)


def _brute_force(n, edges):
    """List the edges whose removal separates their ends (Postconditions)."""
    return [
        e
        for e, (u, v) in enumerate(edges)
        if not _connected(n, edges[:e] + edges[e + 1 :], u, v)
    ]


def test_kernel_chain():
    """Every edge of a path is a bridge."""
    assert _bridges(4, [(0, 1), (1, 2), (2, 3)]) == [0, 1, 2]


def test_kernel_parallel_edges():
    """Of two edges between one pair of nodes, neither is a bridge (tie rule)."""
    assert _bridges(4, [(0, 1), (1, 2), (1, 2), (2, 3)]) == [0, 3]


def test_kernel_self_loop():
    """A self-loop is never a bridge and changes no other edge (tie rule)."""
    assert _bridges(3, [(0, 1), (1, 1), (1, 2)]) == [0, 2]
    assert _bridges(1, [(0, 0)]) == []


def test_kernel_cycle():
    """The edges of a cycle are not bridges; the tails are."""
    edges = [(0, 1), (1, 2), (2, 3), (3, 1), (3, 4)]

    assert _bridges(5, edges) == [0, 4]


def test_kernel_disconnected_components():
    """Each component's bridges, all ascending; isolated nodes add nothing."""
    edges = [(0, 1), (2, 3), (3, 4), (4, 2), (4, 5)]

    assert _bridges(8, edges) == [0, 4]


def test_kernel_empty():
    """No nodes and no edges give no bridge."""
    empty = np.zeros(0, dtype=np.int64)
    out = find_bridges(np.zeros(1, dtype=np.int64), empty, empty, np.int64(0))

    assert out.dtype == np.int64
    assert out.tolist() == []


def test_kernel_long_chain_no_recursion_limit():
    """A path far longer than the recursion limit is walked (Algorithm step 5)."""
    n = 50_000
    edges = [(i, i + 1) for i in range(n - 1)]

    assert _bridges(n, edges) == list(range(n - 1))


@st.composite
def small_graphs(draw):
    """Undirected multigraphs on up to seven nodes, loops and parallels allowed."""
    n = draw(st.integers(1, 7))
    node = st.integers(0, n - 1)
    edges = draw(st.lists(st.tuples(node, node), max_size=12))
    rank = draw(st.lists(st.integers(-3, 3), min_size=n, max_size=n))

    return n, edges, np.asarray(rank, dtype=np.int64)


@PROPERTY
@given(small_graphs())
def test_kernel_matches_brute_force(graph):
    """The kernel's set is the edges whose removal separates their ends.

    ``rank`` reorders each neighbor list; the result does not change (tie rule).
    """
    n, edges, rank = graph

    assert _bridges(n, edges, rank) == _brute_force(n, edges)


# Stops ---------------------------------------------------------------------


def _unrepresentable(net):
    """Flowlines whose upstream flowlines drain to different sets (Preconditions).

    In the order of each one's first row in the input.
    """
    ids = set(net["id"])
    inside = net[net["toid"].isin(ids)]
    sets = inside.groupby("id")["toid"].agg(frozenset)
    upstream = inside.groupby("toid")["id"].agg(list)
    bad = {d for d, us in upstream.items() if len({sets[u] for u in us}) > 1}

    return [i for i in pd.unique(net["id"]) if i in bad]


def test_unrepresentable_names_3():
    """1 and 2 drain to 3, and 2 also to 4: the stop names 3 (Edge cases).

    The manifest has no field for the named flowlines and the harness matches
    ``{rows}`` as a wildcard, so "3" comes from get_bridge_flowlines.md
    §Edge cases ("naming 3").
    """
    case = CASES["get_bridge_flowlines_unrepresentable"]
    network = read_fixture(case["fixture"])
    text = msg(case["raises_key"], function="get_bridge_flowlines", rows="3")

    with pytest.raises(HydroloomError) as info:
        get_bridge_flowlines(network)

    assert str(info.value) == text


def test_unrepresentable_names_in_first_row_order():
    """Flowlines no junction can start are named in first-row order, not sorted."""
    net = pd.DataFrame(
        {
            "id": ["9", "8", "8", "7", "7", "6", "5", "4"],
            "toid": ["6", "6", "5", "5", "4", "", "", ""],
        }
    )
    named = _unrepresentable(net)
    text = msg(
        "bridge_junctions_unrepresentable",
        function="get_bridge_flowlines",
        rows=", ".join(named),
    )

    with pytest.raises(HydroloomError) as info:
        get_bridge_flowlines(net)

    assert len(named) > 1
    assert named != sorted(named)
    assert str(info.value) == text


def test_duplicated_edge_names_1():
    """The repeated 1 -> 2 row stops at ingest naming 1 (D3-57)."""
    network = read_fixture(CASES["get_bridge_flowlines_duplicated_edge"]["fixture"])
    text = msg("id_toid_pair_repeated", rows="1")

    with pytest.raises(HydroloomError) as info:
        get_bridge_flowlines(network)

    assert str(info.value) == text


def test_no_topology_needs_topo():
    """An id with no topology raises the topo guidance (Preconditions)."""
    network = read_fixture(CASES["get_bridge_flowlines_no_topology"]["fixture"])
    text = msg("needs_topo", function="get_bridge_flowlines", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        get_bridge_flowlines(network)


def test_node_table_warns_once():
    """A node table without divergence or levelpath warns once per call (B-2)."""
    network = read_fixture(CASES["get_bridge_flowlines_nodes_warning"]["fixture"])

    with pytest.warns(HydroloomWarning) as record:
        get_bridge_flowlines(network)

    texts = [str(w.message) for w in record]
    assert texts.count(msg("node_to_flownetwork_no_main")) == 1


# Interface -----------------------------------------------------------------


def test_returns_text_index():
    """The return is a pandas Index of str named id (Signature, I-1, B-4)."""
    case = CASES["get_bridge_flowlines_dendritic"]
    out = get_bridge_flowlines(read_fixture(case["fixture"]))

    assert isinstance(out, pd.Index)
    assert out.dtype == object
    assert len(out) == len(read_expected(case))
    assert all(type(v) is str for v in out)
    assert out.name == "id"


def test_zero_rows_empty_index():
    """Zero rows return an empty Index (I-11)."""
    net = pd.DataFrame(
        {"id": pd.Series([], dtype=object), "toid": pd.Series([], dtype=object)}
    )
    out = get_bridge_flowlines(net)

    assert isinstance(out, pd.Index)
    assert out.dtype == object
    assert out.name == "id"
    assert len(out) == 0


def test_no_quiet_argument():
    """Python takes no ``quiet`` argument (Signature, B-5)."""
    with pytest.raises(TypeError):
        get_bridge_flowlines(pd.DataFrame({"id": [1], "toid": [0]}), quiet=True)


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = read_fixture("get_bridge_flowlines_worked_example.gpkg")
    before = net.copy()
    get_bridge_flowlines(net)

    pd.testing.assert_frame_equal(net, before)


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(get_bridge_flowlines))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def edge_lists(draw):
    """Edge lists, cycles and self-loops allowed: up to three toids per flowline."""
    n = draw(st.integers(1, 8))
    rows = []
    for i in range(n):
        targets = draw(
            st.lists(st.integers(1, n + 2), unique=True, min_size=1, max_size=3)
        )
        rows += [(str(i + 1), str(t)) for t in targets]

    return pd.DataFrame(rows, columns=["id", "toid"])


@st.composite
def dendritic(draw):
    """Acyclic unique-id toid tables: each flowline drains to a later one or out."""
    n = draw(st.integers(0, 10))
    toids = [
        draw(st.sampled_from([*[str(j + 1) for j in range(i + 1, n)], "", "99"]))
        for i in range(n)
    ]

    return pd.DataFrame({"id": [str(i + 1) for i in range(n)], "toid": toids})


def _expected(net):
    """Bridges of the Definition's junction graph, by brute force, first-row order.

    The junctions are placed from the Definition alone, without the package's
    junction code: flowlines with the same downstream set in the table end at
    one junction, a flowline with none ends at its own, a flowline starts where
    its upstream flowlines end, and a headwater starts at its own. None where
    the upstream flowlines of one flowline end apart (Preconditions), as
    get_bridge_flowlines must then stop.
    """
    if _unrepresentable(net):
        return None
    ids = list(pd.unique(net["id"]))
    inside = net[net["toid"].isin(set(ids))]
    sets = inside.groupby("id")["toid"].agg(frozenset).to_dict()
    end = {i: ("set", sets[i]) if i in sets else ("own end", i) for i in ids}
    start = {i: ("own start", i) for i in ids}
    for u, d in zip(inside["id"], inside["toid"], strict=True):
        start[d] = end[u]
    junction = {}
    for i in ids:
        junction.setdefault(start[i], len(junction))
        junction.setdefault(end[i], len(junction))
    edges = [(junction[start[i]], junction[end[i]]) for i in ids]

    return [ids[e] for e in _brute_force(len(junction), edges)]


@PROPERTY
@given(edge_lists())
def test_bridge_set_and_order(net):
    """The returned ids are the brute-force bridges, in first-row order."""
    expected = _expected(net)
    if expected is None:
        with pytest.raises(HydroloomError):
            get_bridge_flowlines(net)
        return
    out = get_bridge_flowlines(net).tolist()

    assert out == expected
    assert len(out) == len(set(out))
    assert set(out) <= set(net["id"])
    firsts = list(pd.unique(net["id"]))
    assert out == [i for i in firsts if i in set(out)]


@PROPERTY
@given(edge_lists(), st.randoms(use_true_random=False))
def test_permutation(net, rng):
    """Row-permuted input: the same set, in the permuted first-row order (D-7)."""
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)
    try:
        out = get_bridge_flowlines(net).tolist()
    except HydroloomError:
        with pytest.raises(HydroloomError):
            get_bridge_flowlines(shuffled)
        return
    again = get_bridge_flowlines(shuffled).tolist()

    assert set(again) == set(out)
    assert again == [i for i in pd.unique(shuffled["id"]) if i in set(out)]


@PROPERTY
@given(dendritic())
def test_dendritic_every_flowline(net):
    """Unique id and no cycle: every flowline is a bridge (Postconditions)."""
    assert get_bridge_flowlines(net).tolist() == net["id"].tolist()
