"""add_divergence: the kernel, the stops, interface, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, the full text and listing order of each
stop (the harness matches ``{rows}`` as a wildcard), the order the stops run
in, the names, dtypes and column positions the function returns, and the
Postconditions of add_divergence.md as properties.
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
from hydroloom import add_divergence
from hydroloom._kernels.divergence import coastal_reach, divergence_codes
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)

OUTLETS = {
    "coastal_outlet_ids": ["5"],
    "inland_outlet_ids": ["6"],
    "name_attr": "name",
    "type_attr": "type",
    "major_types": ["river"],
}


def _call(net, **changes):
    return add_divergence(net, **{**OUTLETS, **changes})


def _worked(**extra):
    """Return the worked example of add_divergence.md: 0, 0, 1, 2, 0, 2, 1."""
    data = {
        "id": ["1", "2", "3", "4", "5", "6", "7"],
        "fromnode": ["1", "3", "2", "2", "4", "5", "5"],
        "tonode": ["2", "2", "4", "5", "6", "7", "4"],
        "name": ["Main", "Trib", "Main", None, "Main", None, None],
        "type": ["river", "river", "river", "canal", "river", "canal", "canal"],
    }
    data.update(extra)

    return pd.DataFrame(data)


WORKED = [0, 0, 1, 2, 0, 2, 1]


def _arrays(values, dtype=np.int64):
    return np.asarray(values, dtype=dtype)


# Kernel --------------------------------------------------------------------


def test_kernel_coastal_reach_walks_upstream_from_every_start():
    """A flowline is coastal where it ends at the node a coastal one starts from."""
    # 0 -> 1 -> 2 and 3 -> 2; 4 is apart.
    fromnode = _arrays([0, 1, 2, 3, 4])
    tonode = _arrays([1, 2, 5, 2, 6])
    reached = coastal_reach(fromnode, tonode, _arrays([0, 0, 1, 0, 0], bool))

    assert reached.tolist() == [True, True, True, True, False]


def test_kernel_coastal_reach_missing_nodes_connect_to_nothing():
    """A missing node (-1) joins no flowline to another."""
    fromnode = _arrays([-1, -1])
    tonode = _arrays([-1, -1])
    reached = coastal_reach(fromnode, tonode, _arrays([1, 0], bool))

    assert reached.tolist() == [True, False]


def test_kernel_coastal_reach_does_not_depend_on_start_order():
    """Many starts at once give the union of the walks from each."""
    # 0 -> 1 and 2 -> 3, with 1 and 3 the starts.
    fromnode = _arrays([0, 1, 2, 3])
    tonode = _arrays([1, 9, 3, 9])
    one = coastal_reach(fromnode, tonode, _arrays([0, 1, 0, 0], bool))
    other = coastal_reach(fromnode, tonode, _arrays([0, 0, 0, 1], bool))
    both = coastal_reach(fromnode, tonode, _arrays([0, 1, 0, 1], bool))

    assert one.tolist() == [True, True, False, False]
    assert other.tolist() == [False, False, True, True]
    assert both.tolist() == [True, True, True, True]


def test_kernel_empty():
    """No flowlines give an empty int32 array."""
    empty = np.zeros(0, dtype=np.int64)
    out = divergence_codes(
        empty, empty, empty, empty.astype(bool), empty.astype(bool), empty
    )

    assert out.dtype == np.int32
    assert out.tolist() == []


def _codes(fromnode, tonode, name, major, coastal, rank=None):
    n = len(fromnode)
    rank = list(range(n)) if rank is None else rank

    return divergence_codes(
        _arrays(fromnode),
        _arrays(tonode),
        _arrays(name),
        _arrays(major, bool),
        _arrays(coastal, bool),
        _arrays(rank),
    ).tolist()


def test_kernel_no_split_is_zero():
    """Flowlines that start at distinct nodes are all 0."""
    assert _codes([0, 1], [1, 2], [-1, -1], [0, 0], [0, 0]) == [0, 0]


def test_kernel_lowest_rank_settles_a_tie():
    """With no name, type, or coast to read, the lowest rank is the main path."""
    codes = _codes([0, 0, 0], [1, 2, 3], [-1] * 3, [0] * 3, [0] * 3, rank=[2, 0, 1])

    assert codes == [2, 1, 2]


def test_kernel_coast_settles_before_name_alone():
    """Test 7 (coastal) runs before test 10 (named)."""
    codes = _codes([0, 0], [1, 2], [0, -1], [0, 0], [0, 1])

    assert codes == [2, 1]


def test_kernel_upstream_name_runs_first():
    """A major downstream flowline with the upstream name wins over a coastal one."""
    # Flowline 0 ends at node 1 and is named 7; 1 (named 7) and 2 leave node 1.
    codes = _codes([5, 1, 1], [1, 2, 3], [7, 7, -1], [0, 1, 0], [0, 0, 1])

    assert codes == [0, 1, 2]


def test_kernel_same_name_alone_is_not_a_test():
    """Test 3 is not run: a same-name flowline that is not major loses to the coast."""
    codes = _codes([5, 1, 1], [1, 2, 3], [7, 7, -1], [0, 0, 0], [0, 0, 1])

    assert codes == [0, 2, 1]


def test_kernel_first_passing_test_takes_lowest_rank_among_passers():
    """Two flowlines pass the first test passed; the lower rank wins."""
    # All three named and major: 0 and 1 are coastal (test 4), 2 is not and has
    # the lowest rank. Only settling among the passers makes 0 the main path;
    # a tie passed to a later test falls through to 2.
    codes = _codes(
        [0, 0, 0], [1, 2, 3], [4, 5, 6], [1, 1, 1], [1, 1, 0], rank=[1, 2, 0]
    )

    assert codes == [1, 2, 2]


def test_kernel_unnamed_major_coastal_is_test_five():
    """An unnamed major coastal flowline beats a named coastal one that is not major."""
    codes = _codes([0, 0], [1, 2], [3, -1], [0, 1], [1, 1])

    assert codes == [2, 1]


def test_kernel_named_major_beats_major_alone():
    """Test 8 (named and major) runs before test 9 (major) with no coast."""
    codes = _codes([0, 0, 0], [1, 2, 3], [-1, 3, 4], [1, 0, 1], [0, 0, 0])

    assert codes == [2, 2, 1]


# Stops ---------------------------------------------------------------------


def test_no_nodes_needs_node_topology():
    """A table with an identifier and no topology stops with the representation."""
    net = _worked().drop(columns=["fromnode", "tonode"])
    text = msg("needs_node_topology", function="add_divergence", current="hy")

    with pytest.raises(RepresentationError) as info:
        _call(net)

    assert str(info.value) == text


def test_toid_without_nodes_names_the_representation():
    """A toid table or flownetwork without node columns names its pattern."""
    topo = pd.DataFrame({"id": ["1", "2"], "toid": ["2", ""], "name": "a", "type": "b"})
    flow = pd.DataFrame(
        {"id": ["1", "1", "2"], "toid": ["2", "3", ""], "name": "a", "type": "b"}
    )

    for net, current in ((topo, "hy_topo"), (flow, "hy_flownetwork")):
        with pytest.raises(RepresentationError) as info:
            _call(net)

        assert str(info.value) == msg(
            "needs_node_topology", function="add_divergence", current=current
        )


def test_repeated_id_with_nodes_and_no_toid_needs_node_topology():
    """A node table whose id repeats, with no toid, is hy (A-2)."""
    net = pd.concat([_worked(), _worked().iloc[[0]]], ignore_index=True)

    with pytest.raises(RepresentationError) as info:
        _call(net)

    assert str(info.value) == msg(
        "node_rows_repeated", function="add_divergence", rows="1"
    )


def test_representation_is_checked_before_the_columns():
    """The representation stop comes before the KeyError for name_attr."""
    net = _worked().drop(columns=["fromnode", "tonode"])

    with pytest.raises(RepresentationError):
        _call(net, name_attr="nope")


@pytest.mark.parametrize("which", ["name_attr", "type_attr"])
def test_attribute_absent_is_a_key_error_naming_the_column(which):
    """An argument that names no column raises KeyError carrying the name."""
    with pytest.raises(KeyError) as info:
        _call(_worked(), **{which: "nope"})

    assert info.value.args == ("nope",)


def test_name_attr_is_checked_before_type_attr():
    """name_attr is checked first."""
    with pytest.raises(KeyError) as info:
        _call(_worked(), name_attr="a", type_attr="b")

    assert info.value.args == ("a",)


def _flownetwork():
    """Return the worked example with a toid beside its nodes, a flownetwork."""
    net = _worked()
    rows = [(0, "3"), (0, "4"), (1, "3"), (1, "4")]
    rows += [(2, "5"), (3, "6"), (3, "7"), (4, ""), (5, ""), (6, "5")]
    out = pd.DataFrame(
        [net.iloc[i].tolist() + [t] for i, t in rows],
        columns=[*net.columns, "toid"],
    )

    return out


def test_flownetwork_values_repeat_on_every_row():
    """Each row of a flowline carries the flowline's value and toid is kept."""
    net = _flownetwork()
    out = _call(net)
    expected = {i: v for i, v in zip(_worked()["id"], WORKED, strict=True)}

    assert out["divergence"].tolist() == [expected[i] for i in net["id"]]
    assert out["toid"].tolist() == net["toid"].tolist()


def test_flownetwork_nodes_differ_stops_with_node_id_repeated():
    """Rows of one flowline with two pairs of nodes stop."""
    net = _flownetwork()
    net.loc[1, "tonode"] = "9"

    with pytest.raises(RepresentationError) as info:
        _call(net)

    assert str(info.value) == msg("node_id_repeated", rows="1")


def test_flownetwork_attribute_inconsistent_lists_ids_once_in_first_row_order():
    """Flowlines with rows that disagree are listed once, by first row."""
    net = _flownetwork()
    # Row 1 is the second row of 1, row 6 the second row of 4; reversed, 4
    # comes first.
    net.loc[1, "type"] = "canal"
    net.loc[6, "name"] = "Other"
    net = net.iloc[::-1].reset_index(drop=True)

    with pytest.raises(HydroloomError) as info:
        _call(net)

    assert str(info.value) == msg(
        "divergence_attribute_inconsistent", columns="name, type", rows="4, 1"
    )


def test_flownetwork_missing_value_counts_as_a_value():
    """A missing name on one row of a flowline and a name on another disagree."""
    net = _flownetwork()
    net.loc[0, "name"] = None
    net.loc[1, "name"] = "x"

    with pytest.raises(HydroloomError) as info:
        _call(net)

    assert str(info.value) == msg(
        "divergence_attribute_inconsistent", columns="name", rows="1"
    )


def test_nodes_are_checked_before_attributes():
    """node_id_repeated comes before divergence_attribute_inconsistent."""
    net = _flownetwork()
    net.loc[1, "tonode"] = "9"
    net.loc[1, "type"] = "canal"

    with pytest.raises(RepresentationError) as info:
        _call(net)

    assert str(info.value) == msg("node_id_repeated", rows="1")


def test_columns_are_checked_before_flownetwork_stops():
    """The KeyError comes before node_id_repeated."""
    net = _flownetwork()
    net.loc[1, "tonode"] = "9"

    with pytest.raises(KeyError):
        _call(net, type_attr="nope")


def _terminals_net():
    """Terminals 9, 3, 5 in this row order, each ending at a node nothing leaves."""
    return pd.DataFrame(
        {
            "id": ["9", "3", "5", "7"],
            "fromnode": ["1", "2", "3", "4"],
            "tonode": ["10", "11", "12", "1"],
            "name": None,
            "type": None,
        }
    )


def test_unlisted_terminals_are_listed_in_input_row_order():
    """Terminals in neither argument are listed by id, in row order."""
    with pytest.raises(HydroloomError) as info:
        _call(_terminals_net(), coastal_outlet_ids=["3"], inland_outlet_ids=[])

    assert str(info.value) == msg("divergence_outlets_unlisted", rows="9, 5")


def test_overlapping_terminals_are_listed_in_input_row_order():
    """Terminals in both arguments are listed by id, in row order."""
    ids = ["5", "9", "3"]
    with pytest.raises(HydroloomError) as info:
        _call(_terminals_net(), coastal_outlet_ids=ids, inland_outlet_ids=ids)

    assert str(info.value) == msg("divergence_outlets_overlap", rows="9, 3, 5")


def test_unlisted_is_checked_before_overlap():
    """A terminal in neither argument stops before one in both."""
    with pytest.raises(HydroloomError) as info:
        _call(
            _terminals_net(),
            coastal_outlet_ids=["9", "3"],
            inland_outlet_ids=["9", "3"],
        )

    assert str(info.value) == msg("divergence_outlets_unlisted", rows="5")


def test_overlap_is_checked_before_a_cycle():
    """The outlet stops come before network_cycle."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3"],
            "fromnode": ["1", "2", "3"],
            "tonode": ["2", "1", "9"],
            "name": None,
            "type": None,
        }
    )
    with pytest.raises(HydroloomError) as info:
        _call(net, coastal_outlet_ids=["3"], inland_outlet_ids=["3"])

    assert str(info.value) == msg("divergence_outlets_overlap", rows="3")


def test_cycle_through_the_nodes_stops():
    """A cycle in the node connections stops with the catalog text (D-8)."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3"],
            "fromnode": ["1", "2", "2"],
            "tonode": ["2", "1", "9"],
            "name": None,
            "type": None,
        }
    )
    with pytest.raises(HydroloomError) as info:
        _call(net, coastal_outlet_ids=["3"], inland_outlet_ids=[])

    assert str(info.value) == msg("network_cycle", rows="1, 2")


def test_a_flowline_that_ends_where_it_starts_is_a_cycle():
    """A flowline whose tonode is its own fromnode drains into itself."""
    net = pd.DataFrame(
        {
            "id": ["1", "2"],
            "fromnode": ["1", "2"],
            "tonode": ["1", "5"],
            "name": None,
            "type": None,
        }
    )
    with pytest.raises(HydroloomError) as info:
        _call(net, coastal_outlet_ids=["2"], inland_outlet_ids=[])

    assert str(info.value) == msg("network_cycle", rows="1")


def test_outlet_that_is_not_a_terminal_is_not_read():
    """A listed identifier that is no terminal, or no id, changes nothing."""
    out = _call(_worked(), inland_outlet_ids=["6", "1", "404"])

    assert out["divergence"].tolist() == WORKED


def test_outlets_compare_with_id_as_text():
    """Numbers and text name the same terminal (I-1)."""
    out = _call(_worked(), coastal_outlet_ids=[5], inland_outlet_ids=(6.0,))

    assert out["divergence"].tolist() == WORKED


def test_missing_tonode_is_a_terminal():
    """A flowline with no tonode must be listed."""
    net = _worked()
    net.loc[0, "tonode"] = None

    with pytest.raises(HydroloomError) as info:
        _call(net)

    assert str(info.value) == msg("divergence_outlets_unlisted", rows="1")


def test_repeated_pair_stops_at_ingest():
    """A repeated (id, toid) pair stops before the function runs."""
    net = pd.DataFrame(
        {
            "id": [1, 1],
            "toid": [2, 2],
            "fromnode": [1, 1],
            "tonode": [2, 2],
            "name": "a",
            "type": "b",
        }
    )

    with pytest.raises(HydroloomError) as info:
        _call(net)

    assert str(info.value) == msg("id_toid_pair_repeated", rows="1")


# Interface -----------------------------------------------------------------


def test_worked_example():
    """The worked example is coded as the description gives."""
    out = _call(_worked())

    assert out["divergence"].tolist() == WORKED
    assert out["divergence"].dtype == np.int32


def test_new_column_is_appended_after_the_inputs():
    """A table without divergence gets it last."""
    net = _worked()

    assert _call(net).columns.tolist() == [*net.columns, "divergence"]


def test_source_names_are_read_and_returned():
    """An aliased input reads as hydroloom names and comes back as given."""
    net = _worked().rename(
        columns={
            "id": "COMID",
            "fromnode": "FromNode",
            "tonode": "ToNode",
            "type": "FTYPE",
        }
    )
    net.insert(1, "Divergence", 9)
    out = _call(net, type_attr="FTYPE")

    assert out.columns.tolist() == net.columns.tolist()
    assert out["Divergence"].tolist() == WORKED
    assert out["Divergence"].dtype == np.int32
    # The hydroloom name reads the same column.
    assert _call(net, type_attr="feature_type")["Divergence"].tolist() == WORKED


def test_input_divergence_is_replaced_not_read():
    """A supplied divergence, even text, is replaced in place."""
    net = _worked()
    net.insert(1, "divergence", ["x", None, 3, 2, 2, 2, "y"])
    out = _call(net)

    assert out.columns.tolist() == net.columns.tolist()
    assert out["divergence"].tolist() == WORKED


def test_name_and_type_come_back_unchanged():
    """The attribute columns are not rewritten, white space included."""
    net = _worked(name=["Main", " ", "Main", "", "Main", None, "  "])
    out = _call(net)

    assert out["name"].tolist() == net["name"].tolist()
    assert out["type"].tolist() == net["type"].tolist()


def test_blank_and_missing_names_are_no_name():
    """A name of white space only reads as missing; so does a missing one."""
    blank = _worked(name=["Main", "Trib", "Main", "  ", "Main", "", " "])
    missing = _worked()

    assert _call(blank)["divergence"].tolist() == _call(missing)["divergence"].tolist()


def test_missing_type_is_not_major():
    """A missing type is not major."""
    net = _worked(type=[None] * 7)

    assert _call(net, major_types=["river"])["divergence"].tolist() == WORKED


def test_toid_dropped_from_a_topo_table_carrying_nodes():
    """The toid of a table with one row per flowline is not returned."""
    net = _worked(toid=["3", "3", "5", "6", "", "", "5"])
    out = _call(net)

    assert "toid" not in out.columns
    assert out.columns.tolist() == [c for c in net.columns if c != "toid"] + [
        "divergence"
    ]
    assert out["divergence"].tolist() == WORKED


def test_leveled_table_is_read_as_topo():
    """A leveled table carrying nodes is read through them, toid dropped."""
    net = _worked(
        toid=["3", "3", "5", "6", "", "", "5"],
        topo_sort=[3, 3, 2, 2, 1, 1, 2],
        levelpath=["1"] * 7,
        levelpath_outlet_id=["5"] * 7,
    )
    out = _call(net)

    assert "toid" not in out.columns
    assert out["divergence"].tolist() == WORKED


def test_zero_rows_typed():
    """Zero rows return zero rows with divergence int32 (I-11)."""
    net = _worked().iloc[:0]
    out = _call(net, coastal_outlet_ids=[], inland_outlet_ids=[])

    assert len(out) == 0
    assert out["divergence"].dtype == np.int32
    assert out.columns.tolist() == [*net.columns, "divergence"]


def test_zero_rows_checks_columns_first():
    """The column stops run before the early return."""
    with pytest.raises(KeyError):
        _call(_worked().iloc[:0], name_attr="nope")


def test_rows_in_input_order():
    """Rows come back in input order, not sorted (D-14)."""
    net = _worked().iloc[[4, 2, 6, 0, 3, 1, 5]].reset_index(drop=True)
    out = _call(net)

    assert out["id"].tolist() == net["id"].tolist()


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame with its geometry last."""
    net = gpd.GeoDataFrame(_worked(), geometry=[Point(i, 0) for i in range(7)])
    out = _call(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist()[-2:] == ["divergence", "geometry"]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_class_or_attributes():
    """Python returns no hydroloom class and no attribute."""
    out = _call(_worked())

    assert type(out) is pd.DataFrame
    assert out.attrs == {}


def test_arguments_are_keyword_only_and_required():
    """Everything but the network is a required keyword (A-9)."""
    with pytest.raises(TypeError):
        add_divergence(_worked(), ["5"], ["6"], "name", "type", ["river"])
    with pytest.raises(TypeError):
        add_divergence(_worked(), coastal_outlet_ids=["5"])


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked(divergence=9)
    before = net.copy()
    _call(net)

    pd.testing.assert_frame_equal(net, before)


def test_names_compare_as_text():
    """A name that is a number compares by its decimal text."""
    as_text = _worked(name=["1", "2", "1", None, "1", None, None])
    as_number = _worked(name=[1, 2, 1.0, None, 1, None, None])

    assert (
        _call(as_number)["divergence"].tolist() == _call(as_text)["divergence"].tolist()
    )


def test_headwater_split_has_no_upstream_name():
    """A split no flowline reaches is settled by the downstream tests alone."""
    net = pd.DataFrame(
        {
            "id": ["2", "1", "3"],
            "fromnode": ["1", "1", "2"],
            "tonode": ["2", "2", "4"],
            "name": None,
            "type": None,
        }
    )
    out = _call(net, coastal_outlet_ids=["3"], inland_outlet_ids=[])

    assert out["divergence"].tolist() == [2, 1, 0]


def test_byte_order_settles_ties():
    """Identifiers compare as text: 10 before 9, B before b."""
    for ids, main in ((["9", "10"], "10"), (["b", "B"], "B")):
        net = pd.DataFrame(
            {
                "id": ids,
                "fromnode": ["1", "1"],
                "tonode": ["2", "3"],
                "name": None,
                "type": None,
            }
        )
        out = _call(net, coastal_outlet_ids=[], inland_outlet_ids=ids)

        assert dict(zip(out["id"], out["divergence"], strict=True))[main] == 1


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_divergence, "add_divergence").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_divergence))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Acyclic node tables with names, types, and missing nodes.

    A flowline ends at a node above where it starts, so no path returns.
    Returns the table and the coastal terminals; every other terminal is
    inland.
    """
    n = draw(st.integers(1, 12))
    node = st.integers(1, 7)
    names = st.sampled_from(["A", "B", "C", " ", None])
    types = st.sampled_from(["river", "canal", None])
    ids = draw(st.lists(st.integers(1, 150), min_size=n, max_size=n, unique=True))
    rows = []
    for i in range(n):
        start = draw(node)
        end = start + draw(st.integers(1, 3))
        fromnode = None if draw(st.integers(0, 9)) == 0 else str(start)
        tonode = None if draw(st.integers(0, 9)) == 0 else str(end)
        rows.append((str(ids[i]), fromnode, tonode, draw(names), draw(types)))
    net = pd.DataFrame(rows, columns=["id", "fromnode", "tonode", "name", "type"])
    coastal = draw(st.lists(st.booleans(), min_size=n, max_size=n))

    return net, coastal


def _terminal_ids(net):
    starts = set(net["fromnode"].dropna())

    return [
        i
        for i, t in zip(net["id"], net["tonode"], strict=True)
        if t is None or t not in starts
    ]


def _run(net, coastal, **changes):
    terminals = _terminal_ids(net)
    flags = dict(zip(net["id"], coastal, strict=True))
    wet = [i for i in terminals if flags[i]]
    dry = [i for i in terminals if not flags[i]]

    return _call(net, coastal_outlet_ids=wet, inland_outlet_ids=dry, **changes)


def _by_id(out):
    return dict(zip(out["id"], out["divergence"], strict=True))


@PROPERTY
@given(networks())
def test_codes_follow_the_splits(case):
    """Each split has one main path and minor paths; elsewhere 0 (Postconditions)."""
    net, coastal = case
    out = _run(net, coastal)
    values = _by_id(out)

    assert out["id"].tolist() == net["id"].tolist()
    assert out["divergence"].dtype == np.int32
    assert set(values.values()) <= {0, 1, 2}
    leaving = net.dropna(subset=["fromnode"]).groupby("fromnode")["id"].apply(list)
    at_split = set()
    for ids in leaving:
        if len(ids) < 2:
            continue
        at_split.update(ids)
        codes = sorted(values[i] for i in ids)
        assert codes == [1, *[2] * (len(ids) - 1)]
    assert all(values[i] == 0 for i in set(net["id"]) - at_split)


@PROPERTY
@given(networks())
def test_ties_without_attributes_go_to_byte_order(case):
    """With no names, types, or coast, the first identifier in byte order is main."""
    net, _ = case
    bare = net.assign(name=None, type=None)
    out = _call(
        bare,
        coastal_outlet_ids=[],
        inland_outlet_ids=_terminal_ids(bare),
    )
    values = _by_id(out)
    leaving = bare.dropna(subset=["fromnode"]).groupby("fromnode")["id"].apply(list)
    for ids in leaving:
        if len(ids) >= 2:
            assert values[min(ids)] == 1


def _coastal_ids(net, coastal):
    # Read from the description's step 3: the coastal terminals, then every
    # flowline that ends at the node a coastal flowline starts from.
    flags = dict(zip(net["id"], coastal, strict=True))
    reached = {i for i in _terminal_ids(net) if flags[i]}
    starting = net.dropna(subset=["fromnode"]).groupby("fromnode")["id"].apply(list)
    grew = True
    while grew:
        grew = False
        for i, end in zip(net["id"], net["tonode"], strict=True):
            onward = [] if pd.isna(end) else starting.get(end, [])
            if i not in reached and any(j in reached for j in onward):
                reached.add(i)
                grew = True

    return reached


def _tests_in_order(name, major, coast, up):
    # Step 5 tests 1, 2, 4 to 10 as predicates on a flowline id; tests 1 and 2
    # run only with an upstream name.
    def named(i):
        return name[i] is not None

    tests = []
    if up is not None:
        tests += [
            lambda i: name[i] == up and major[i] and coast[i],
            lambda i: name[i] == up and major[i],
        ]
    tests += [
        lambda i: named(i) and major[i] and coast[i],
        lambda i: not named(i) and major[i] and coast[i],
        lambda i: named(i) and coast[i],
        lambda i: coast[i],
        lambda i: named(i) and major[i],
        lambda i: major[i],
        named,
    ]

    return tests


@PROPERTY
@given(networks())
def test_main_path_is_first_in_byte_order_of_the_first_test_passed(case):
    """The 1 at a split is the lowest byte order among the first test's passers.

    Checked at splits with at most one flowline ending there, where step 4
    reads that flowline's name or none (Postconditions).
    """
    net, coastal = case
    values = _by_id(_run(net, coastal))
    coast = _coastal_ids(net, coastal)
    rows = zip(net["id"], net["name"], net["type"], strict=True)
    name = {i: None if pd.isna(n) or not str(n).strip() else n for i, n, _ in rows}
    major = {i: t == "river" for i, t in zip(net["id"], net["type"], strict=True)}
    leaving = net.dropna(subset=["fromnode"]).groupby("fromnode")["id"].apply(list)
    ending = net.dropna(subset=["tonode"]).groupby("tonode")["id"].apply(list)
    for node, down in leaving.items():
        up_ids = ending.get(node, [])
        if len(down) < 2 or len(up_ids) > 1:
            continue
        up = name[up_ids[0]] if up_ids else None
        tests = _tests_in_order(name, major, {i: i in coast for i in name}, up)
        passers = down
        for test in tests:
            if any(test(i) for i in down):
                passers = [i for i in down if test(i)]
                break

        assert values[min(passers)] == 1


@PROPERTY
@given(networks())
def test_input_divergence_is_not_read(case):
    """A supplied divergence does not change the values."""
    net, coastal = case
    junk = net.assign(divergence=np.arange(len(net)) % 3)

    assert _by_id(_run(junk, coastal)) == _by_id(_run(net, coastal))


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_permutation(case, rng):
    """Row-permuted input: every flowline's divergence is equal (D-7)."""
    net, coastal = case
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)
    flags = [coastal[o] for o in order]

    assert _by_id(_run(shuffled, flags)) == _by_id(_run(net, coastal))


def _with_toid(net, kind):
    # A toid beside the nodes: one row per flowline for "toid", one row per
    # flowline leaving the tonode for "flownetwork"; "" where none leaves.
    starts = {}
    for i, f in zip(net["id"], net["fromnode"], strict=True):
        if not pd.isna(f):
            starts.setdefault(f, []).append(i)
    rows = []
    for pos, t in enumerate(net["tonode"]):
        onward = [] if pd.isna(t) else starts.get(t, [])
        if kind == "toid":
            onward = onward[:1]
        rows += [(pos, target) for target in onward or [""]]
    out = net.iloc[[pos for pos, _ in rows]].reset_index(drop=True)
    out["toid"] = [target for _, target in rows]

    return out


@PROPERTY
@given(networks(), st.sampled_from(["nodes", "toid", "flownetwork"]))
def test_columns_are_carried_and_rows_of_an_id_agree(case, kind):
    """Input columns come back unchanged and rows of one id share a value."""
    net, coastal = case
    table = net if kind == "nodes" else _with_toid(net, kind)
    flags = dict(zip(net["id"], coastal, strict=True))
    terminals = _terminal_ids(net)
    out = _call(
        table,
        coastal_outlet_ids=[i for i in terminals if flags[i]],
        inland_outlet_ids=[i for i in terminals if not flags[i]],
    )
    # toid stays only on a flownetwork, a table with a repeated id.
    kept = [c for c in table.columns if c != "toid" or table["id"].duplicated().any()]

    assert out.columns.tolist() == [*kept, "divergence"]
    for column in kept:
        assert out[column].tolist() == table[column].tolist()
    by_id = {}
    for i, value in zip(out["id"], out["divergence"], strict=True):
        assert by_id.setdefault(i, value) == value
    assert by_id == _by_id(_run(net, coastal))
