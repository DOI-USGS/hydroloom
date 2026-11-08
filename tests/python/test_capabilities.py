"""capabilities: Postconditions of hy_capabilities.md as properties and interface tests.

R's layers have one row per entry of R's 24-entry code table; Python's code table
is the ``@requires`` registry in function-name order, and its answers are the
``_python`` manifest cases (hy_capabilities.md Postconditions, B-4). These tests
check the Postconditions against the registry; no computed value is written
inline (S-7).
"""

from __future__ import annotations

import geopandas as gpd
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import Point

import hydroloom._hy
from conformance import load_requires, run_doctest
from hydroloom import representation
from hydroloom._hy import _REGISTRY, capabilities, requires

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

COLUMNS = (
    "id",
    "toid",
    "fromnode",
    "tonode",
    "topo_sort",
    "levelpath",
    "levelpath_outlet_id",
    "divergence",
    "aggregate_id",
    "length_km",
    "notes",
)

# hy_capabilities.md Postconditions: the rows available on a flownetwork.
FLOWNETWORK_AVAILABLE = {
    "accumulate_downstream",
    "add_levelpaths",
    "add_streamorder",
    "sort_network",
    "add_topo_sort",
    "check_hy_graph",
    "navigate_network_dfs",
    "make_index_ids",
    "get_bridge_flowlines",
}

# hy_capabilities.md Postconditions: the calls a via may name.
VIA_CALLS = {"add_toids", "make_node_topology", "to_flownetwork"}

values = st.one_of(st.integers(0, 4), st.none())


@st.composite
def tables(draw, *, columns=COLUMNS, geometry=None):
    """Any table over the network columns, ids small so they repeat."""
    names = draw(st.lists(st.sampled_from(columns), unique=True, max_size=6))
    n = draw(st.integers(0, 6))
    data = {c: draw(st.lists(values, min_size=n, max_size=n)) for c in names}
    table = pd.DataFrame(data, index=range(n))
    if geometry is None:
        geometry = draw(st.booleans())
    if geometry:
        return gpd.GeoDataFrame(table, geometry=[Point(i, 0) for i in range(n)])

    return table


@st.composite
def odd_tables(draw):
    """Draw a table with duplicated names, MultiIndex columns, or no active geometry."""
    table = draw(tables(geometry=False))
    shape = draw(st.sampled_from(["duplicated", "multiindex", "inactive"]))
    if shape == "duplicated":
        return pd.concat([table, table], axis=1)
    if shape == "multiindex":
        table.columns = pd.MultiIndex.from_arrays([table.columns, table.columns])
        return table

    return gpd.GeoDataFrame(table)


def _any(name):
    return not _REGISTRY[name].needs


def _needs(name):
    return {need.value for need in _REGISTRY[name].needs}


def _assert_no_representation(out):
    """Only ``any`` rows are available and no via is named (D3-167)."""
    assert all(_any(f) for f in out.loc[out["available"], "function"])
    assert (out["via"] == "").all()


def _assert_answer(value):
    """``capabilities`` answers; where `representation` fails, with none (B-1)."""
    out = capabilities(value)

    assert out.columns.tolist() == ["function", "available", "via"]
    assert out["function"].tolist() == sorted(_REGISTRY)
    assert out["available"].dtype == bool
    assert not (out["available"] & (out["via"] != "")).any()
    try:
        representation(value)
    except Exception:
        _assert_no_representation(out)


# Rows and columns ----------------------------------------------------------


@PROPERTY
@given(tables())
def test_one_row_per_registry_entry(table):
    """The rows are the registry's entries, each once, by name (A-4)."""
    out = capabilities(table)

    assert out.columns.tolist() == ["function", "available", "via"]
    assert out["function"].is_unique
    assert out["function"].tolist() == sorted(_REGISTRY)


@PROPERTY
@given(tables())
def test_available_and_via_never_missing(table):
    """``available`` is bool and ``via`` is text, neither missing."""
    out = capabilities(table)

    assert out["available"].dtype == bool
    assert out["via"].map(type).eq(str).all()
    assert out["function"].map(type).eq(str).all()


@PROPERTY
@given(tables())
def test_via_only_where_unavailable(table):
    """A non-empty ``via`` implies ``available`` is false."""
    out = capabilities(table)

    assert not (out["available"] & (out["via"] != "")).any()


@PROPERTY
@given(tables())
def test_via_names_a_conversion(table):
    """Every non-empty ``via`` is ``add_toids`` or ``make_node_topology``."""
    via = capabilities(table)["via"]

    assert set(via[via != ""]) <= VIA_CALLS


@PROPERTY
@given(tables(columns=tuple(c for c in COLUMNS if c != "id")))
def test_no_representation_answers(table):
    """With no ``id``, only ``any`` rows can be available; no via (D3-167)."""
    out = capabilities(table)

    _assert_no_representation(out)


@st.composite
def flownetworks(draw):
    """Draw a table with a repeated id and distinct toids, plus other columns."""
    extra = draw(tables(columns=COLUMNS[2:], geometry=False))
    n = len(extra)
    ids = [1, 1, *draw(st.lists(st.integers(1, 4), min_size=n, max_size=n))]
    toids = [2, 3, *draw(st.lists(st.integers(0, 4), min_size=n, max_size=n))]
    table = pd.DataFrame({"id": ids, "toid": toids})
    for column in extra.columns:
        table[column] = [*extra[column], None, None]

    return table


@PROPERTY
@given(flownetworks())
def test_flownetwork_answer(table):
    """On a flownetwork the five named rows are available, no via (D3-42).

    subset_network's and add_divergence's via is make_node_topology (their
    code-table rows).
    to_flownetwork is available too where divergence and levelpath are present.
    A table with a repeated (id, toid) pair returns the same answer and does not
    raise (D3-196).
    """
    assert representation(table) == "hy_flownetwork"
    out = capabilities(table)
    available = set(out.loc[out["available"], "function"])
    patterned = {f for f in out["function"] if not _any(f)}
    # to_flownetwork also reads divergence and levelpath (to_flownetwork.md
    # front matter, the hy_capabilities.md code-table row); make_node_topology
    # takes a flownetwork with add_div = TRUE (its code-table row).
    expected = set(FLOWNETWORK_AVAILABLE) | {"make_node_topology"}
    if {"divergence", "levelpath"} <= set(table.columns):
        expected.add("to_flownetwork")
    # add_streamlevel reads levelpath (hy_capabilities.md Postconditions).
    if "levelpath" in table.columns:
        expected.add("add_streamlevel")

    assert available & patterned == expected & set(_REGISTRY)
    # subset_network, add_divergence and add_return_divergence reach a
    # flownetwork through make_node_topology (their code-table rows,
    # hy_capabilities.md); every other row has no via.
    via = dict(zip(out["function"], out["via"], strict=True))
    assert via.pop("subset_network") == "make_node_topology"
    assert via.pop("add_divergence") == "make_node_topology"
    assert via.pop("add_return_divergence") == "make_node_topology"
    assert all(v == "" for v in via.values())


@PROPERTY
@given(tables(), st.randoms(use_true_random=False))
def test_row_permutation_invariant(table, rng):
    """The output is unchanged by any permutation of the input rows (D-7)."""
    order = list(range(len(table)))
    rng.shuffle(order)

    pd.testing.assert_frame_equal(capabilities(table.iloc[order]), capabilities(table))


@PROPERTY
@given(tables())
def test_input_not_modified(table):
    """The input is not modified (A-8)."""
    before = table.copy()
    capabilities(table)

    pd.testing.assert_frame_equal(table, before)


# Interface -----------------------------------------------------------------


def test_repeated_pair_returns_the_flownetwork_answer():
    """A repeated (id, toid) pair is a flownetwork answer, not a raise (D3-196)."""
    divergence = pd.DataFrame({"id": [1, 1, 2, 3], "toid": [2, 3, 0, 0]})
    repeated = pd.concat([divergence, divergence.iloc[[0]]], ignore_index=True)

    pd.testing.assert_frame_equal(capabilities(repeated), capabilities(divergence))


def test_leveled_satisfies_topo():
    """A leveled table answers every hy_topo row as a topo table does (A-3)."""
    topo = pd.DataFrame({"id": [1, 2, 3], "toid": [2, 3, 0]})
    leveled = topo.assign(topo_sort=[3, 2, 1], levelpath=1, levelpath_outlet_id=3)
    a, b = capabilities(leveled), capabilities(topo)
    # A function that reads levelpath answers differently: the leveled table
    # has the column and the topo table does not.
    reads_levelpath = {"add_streamlevel", "navigate_hydro_network"}
    rows = [
        f for f in b["function"] if "hy_topo" in _needs(f) and f not in reads_levelpath
    ]

    assert rows
    a, b = a.set_index("function").loc[rows], b.set_index("function").loc[rows]
    pd.testing.assert_frame_equal(a, b)


OBJECTS = (None, [1, 2], "id", pd.Series([1, 2]))


@PROPERTY
@given(st.one_of(st.sampled_from(OBJECTS), odd_tables()))
def test_answers_on_anything(value):
    """Any object gets an answer, with no pattern where none is read (B-1)."""
    _assert_answer(value)


@pytest.mark.parametrize(
    "columns", [["id", "id", "toid"], ["id", "toid", "toid"], ["notes", "notes"]]
)
def test_duplicated_names_answer(columns):
    """Duplicated column names get an answer (Preconditions, B-1)."""
    _assert_answer(pd.DataFrame([range(len(columns))], columns=columns))


def test_multiindex_columns_answer():
    """MultiIndex column names get an answer (Preconditions, B-1)."""
    table = pd.DataFrame([[1, 0]])
    table.columns = pd.MultiIndex.from_arrays([["id", "toid"], ["a", "b"]])

    _assert_answer(table)


def test_no_active_geometry_answers():
    """A GeoDataFrame with no active geometry gets no pattern (B-1)."""
    table = gpd.GeoDataFrame({"id": [1, 2], "toid": [2, 0]})

    _assert_no_representation(capabilities(table))


def test_no_include_conversions():
    """Python takes no ``include_conversions`` argument (B-5, D3-31)."""
    with pytest.raises(TypeError):
        capabilities(pd.DataFrame({"id": [1]}), include_conversions=True)


def test_geometry_column_gate(monkeypatch):
    """A ``geom`` column need is met by an active geometry, with no id (G-14)."""
    # Register geom_fn in a copy of the registry, restored after the test.
    monkeypatch.setattr(hydroloom._hy, "_REGISTRY", dict(_REGISTRY))

    @requires(columns=["geom"])
    def geom_fn(network):
        pass

    plain = pd.DataFrame({"notes": [1, 2]})
    spatial = gpd.GeoDataFrame(plain, geometry=[Point(0, 0), Point(1, 0)])
    plain_out = capabilities(plain).set_index("function")
    spatial_out = capabilities(spatial).set_index("function")

    assert not plain_out.loc["geom_fn", "available"]
    assert spatial_out.loc["geom_fn", "available"]


def test_registry_entry_matches_requires():
    """The capabilities entry equals its description's front matter (A-4)."""
    requires_ = load_requires("hy_capabilities")
    entry = _REGISTRY["capabilities"]

    assert requires_["pattern"] == ["any"]
    assert entry.needs == ()
    assert list(entry.columns) == list(requires_["columns"])
    assert dict(entry.via) == (requires_["via"] or {})


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(capabilities, "capabilities").failed == 0


def test_docstring_validates():
    """The composed docstring validates; the R title is a question (A-13)."""
    result = validate(get_doc_object(capabilities))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01", "SS03"}, result["errors"]
