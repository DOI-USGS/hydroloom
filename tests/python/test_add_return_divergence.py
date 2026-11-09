"""add_return_divergence: the kernel, the stops, interface, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, the full text and listing order of each
stop (the harness matches ``{rows}`` as a wildcard), the order the stops run
in, the names, dtypes and column positions the function returns, and the
Postconditions of add_return_divergence.md as properties against a reference
written from the Definition alone.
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
from shapely.geometry import Point

from conformance import run_doctest
from hydroloom import add_return_divergence
from hydroloom._kernels.return_divergence import return_flags
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)

IDS = [str(i) for i in range(1, 11)]
FROM = ["101", "102", "103", "104", "105", "102", "106", "106", "108", "109"]
TO = ["102", "103", "104", "105", "109", "106", "104", "108", "105", "110"]
DIVERGENCE = [0, 1, 0, 0, 0, 2, 1, 2, 0, 0]


def _worked(**extra):
    """Return the worked example of add_return_divergence.md."""
    data = {"id": IDS, "fromnode": FROM, "tonode": TO, "divergence": DIVERGENCE}
    data.update(extra)

    return pd.DataFrame(data)


def _only(*rows):
    # The ten values of the worked example's rows, true on the rows given.
    return [i in rows for i in range(10)]


# Flowlines 4 and 5 (rows 3 and 4) are the returns of the worked example.
WORKED = _only(3, 4)


def _arrays(values, dtype=np.int64):
    return np.asarray(values, dtype=dtype)


def _flags(fromnode, tonode, minor):
    return return_flags(_arrays(fromnode), _arrays(tonode), _arrays(minor, bool))


# Kernel --------------------------------------------------------------------

# The worked example as node codes (node - 101), with the minor flowlines, by
# row.
W_FROM = [0, 1, 2, 3, 4, 1, 5, 5, 7, 8]
W_TO = [1, 2, 3, 4, 8, 5, 3, 7, 4, 9]
W_MINOR = [0, 0, 0, 0, 0, 1, 0, 1, 0, 0]


def test_kernel_worked_example():
    """The worked example marks 4 and 5."""
    assert _flags(W_FROM, W_TO, W_MINOR).tolist() == WORKED


def test_kernel_every_return_junction_is_marked():
    """A minor path that rejoins the main set at two junctions marks both."""
    # Split at node 0: main 0 -> 1 -> 2 -> 3 -> 4 (rows 0 to 3), minor row 4
    # to node 5, which splits again: row 5 ends at node 2 and row 6 at node 3.
    out = _flags(
        [0, 1, 2, 3, 0, 5, 5],
        [1, 2, 3, 4, 5, 2, 3],
        [0, 0, 0, 0, 1, 0, 1],
    )

    # Node 2 is left by row 2 and node 3 by row 3.
    assert out.tolist() == [False, False, True, True, False, False, False]


def test_kernel_minor_paths_meeting_each_other_return():
    """Two minor paths of one split that meet before the main set mark below."""
    # Split at node 0: main 0 (to 1), minors 1 and 2 (to 2); both end at node
    # 2 and 3 leaves it.
    out = _flags([0, 0, 0, 2], [1, 2, 2, 3], [0, 1, 1, 0])

    assert out.tolist() == [False, False, False, True]


def test_kernel_tributary_junction_is_not_a_return():
    """A flowline outside both sets meeting a minor path marks nothing."""
    # Split at node 0: main 0 (to 1), minor 1 (to 2); tributary 2 (node 3 to
    # node 2) meets 1; 3 leaves node 2.
    out = _flags([0, 0, 3, 2], [1, 2, 2, 4], [0, 1, 0, 0])

    assert out.tolist() == [False, False, False, False]


def test_kernel_empty():
    """No flowlines give an empty bool array."""
    out = _flags([], [], [])

    assert out.dtype == np.bool_
    assert out.tolist() == []


def test_kernel_minor_path_to_a_terminal_returns_nowhere():
    """A minor path no connection joins to the main set marks nothing."""
    assert _flags([0, 0], [1, 2], [0, 1]).tolist() == [False, False]


def test_kernel_every_flowline_leaving_the_junction_is_marked():
    """A return at a junction that is itself a split marks both flowlines."""
    # Minor 1 joins main 0 at node 1, which 2 (main) and 3 (minor) leave.
    out = _flags([0, 0, 1, 1], [1, 1, 3, 4], [0, 1, 0, 1])

    assert out.tolist() == [False, False, True, True]


def test_kernel_missing_nodes_join_nothing():
    """A missing node (-1) is no split and no connection."""
    out = _flags([-1, -1, -1], [-1, -1, -1], [0, 1, 0])

    assert out.tolist() == [False, False, False]


def test_kernel_does_not_depend_on_flowline_order():
    """Reversing the flowlines reverses the result."""
    out = _flags(W_FROM[::-1], W_TO[::-1], W_MINOR[::-1])

    assert out.tolist() == WORKED[::-1]


# Stops ---------------------------------------------------------------------


def test_no_nodes_needs_node_topology():
    """An identifier and no topology stops with the representation."""
    net = pd.DataFrame({"id": ["1", "2"], "divergence": [0, 0]})
    text = msg("needs_node_topology", function="add_return_divergence", current="hy")

    with pytest.raises(RepresentationError) as info:
        add_return_divergence(net)

    assert str(info.value) == text


def test_toid_without_nodes_names_the_representation():
    """A toid table or flownetwork without node columns names its pattern."""
    topo = pd.DataFrame(
        {
            "id": ["1", "2"],
            "toid": ["2", ""],
            "divergence": 0,
        }
    )
    flow = pd.DataFrame(
        {
            "id": ["1", "1", "2"],
            "toid": ["2", "3", ""],
            "divergence": 0,
        }
    )

    for net, current in ((topo, "hy_topo"), (flow, "hy_flownetwork")):
        text = msg(
            "needs_node_topology",
            function="add_return_divergence",
            current=current,
        )
        with pytest.raises(RepresentationError) as info:
            add_return_divergence(net)

        assert str(info.value) == text


def test_repeated_id_with_nodes_and_no_toid_needs_node_topology():
    """A node table whose id repeats, with no toid, is hy (A-2)."""
    net = pd.concat([_worked(), _worked().iloc[[0]]], ignore_index=True)
    text = msg("node_rows_repeated", function="add_return_divergence", rows="1")

    with pytest.raises(RepresentationError) as info:
        add_return_divergence(net)

    assert str(info.value) == text


def test_representation_is_checked_before_divergence():
    """The representation stop comes before the KeyError for divergence."""
    net = _worked().drop(columns=["fromnode", "tonode", "divergence"])

    with pytest.raises(RepresentationError):
        add_return_divergence(net)


def test_divergence_absent_is_a_key_error_naming_the_column():
    """No divergence column raises KeyError carrying divergence (RULES B-2)."""
    with pytest.raises(KeyError) as info:
        add_return_divergence(_worked().drop(columns="divergence"))

    assert info.value.args == ("divergence",)


def test_divergence_absent_stops_with_zero_rows():
    """The column check runs before the zero-row return."""
    with pytest.raises(KeyError):
        add_return_divergence(_worked().drop(columns="divergence").iloc[:0])


def test_unreadable_divergence_lists_flowlines_in_input_row_order():
    """A missing value and a 9 on flowlines leaving a split are listed."""
    net = _worked(divergence=[0, 1, 0, 0, 0, None, 1, 9, 0, 0])

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("divergence_split_unreadable", rows="6, 8")

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net.iloc[::-1].reset_index(drop=True))

    assert str(info.value) == msg("divergence_split_unreadable", rows="8, 6")


@pytest.mark.parametrize("bad", [None, 3, -1, 9, 1.5])
def test_unreadable_values(bad):
    """Only 0, 1, and 2 read at a split."""
    net = _worked(divergence=[0, 1, 0, 0, 0, bad, 1, 2, 0, 0])

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("divergence_split_unreadable", rows="6")


def test_unreadable_is_checked_before_coding():
    """A split with no main path and an unreadable value stops on the value."""
    net = _worked(divergence=[0, 2, 0, 0, 0, 2, 1, 9, 0, 0])

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("divergence_split_unreadable", rows="8")


def test_coding_invalid_lists_the_flowlines_leaving_each_split():
    """Two main paths at one split and none at another are both listed."""
    net = _worked(divergence=[0, 1, 0, 0, 0, 1, 2, 2, 0, 0])

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("divergence_coding_invalid", rows="2, 6, 7, 8")


def test_coding_is_checked_before_a_cycle():
    """The coding stop comes before network_cycle."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3"],
            "fromnode": ["1", "1", "2"],
            "tonode": ["2", "3", "1"],
            "divergence": [1, 1, 0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("divergence_coding_invalid", rows="1, 2")


def test_cycle_through_the_nodes_stops():
    """A cycle in the node connections stops with the catalog text (D-8)."""
    net = pd.DataFrame(
        {
            "id": ["1", "2"],
            "fromnode": ["1", "2"],
            "tonode": ["2", "1"],
            "divergence": [0, 0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("network_cycle", rows="1, 2")


def test_a_flowline_that_ends_where_it_starts_is_a_cycle():
    """A flowline whose tonode is its own fromnode drains into itself."""
    net = pd.DataFrame(
        {
            "id": ["1"],
            "fromnode": ["1"],
            "tonode": ["1"],
            "divergence": [0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("network_cycle", rows="1")


def _hydroloom_warnings(record):
    return [w for w in record if issubclass(w.category, HydroloomWarning)]


def test_zero_main_path_warns_once_and_is_read_as_main():
    """A main path coded 0 warns, lists the flowlines, and returns the values."""
    net = _worked(divergence=[0, 0, 0, 0, 0, 2, 0, 2, 0, 0])

    with warnings.catch_warnings(record=True) as record:
        warnings.simplefilter("always")
        out = add_return_divergence(net)

    texts = [str(w.message) for w in _hydroloom_warnings(record)]
    assert texts == [msg("divergence_zero_main_path", rows="2, 7")]
    assert out["return_divergence"].tolist() == WORKED


def test_no_warning_when_a_stop_follows():
    """The warning comes after every stop has been checked."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3", "4"],
            "fromnode": ["1", "1", "2", "3"],
            "tonode": ["2", "3", "3", "2"],
            "divergence": [0, 2, 0, 0],
        }
    )

    with warnings.catch_warnings(record=True) as record:
        warnings.simplefilter("always")
        with pytest.raises(HydroloomError):
            add_return_divergence(net)

    assert _hydroloom_warnings(record) == []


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


def _flownetwork():
    return _with_toid(_worked(), "flownetwork")


def test_flownetwork_values_repeat_on_every_row():
    """Each row takes its flowline's value and toid is kept."""
    net = _flownetwork()
    out = add_return_divergence(net)
    expected = dict(zip(IDS, WORKED, strict=True))

    assert len(net) > len(IDS)
    assert out["return_divergence"].tolist() == [expected[i] for i in net["id"]]
    assert out["toid"].tolist() == net["toid"].tolist()


def test_flownetwork_nodes_differ_stops_with_node_id_repeated():
    """Rows of one flowline with two pairs of nodes stop."""
    net = _flownetwork()
    net.loc[1, "tonode"] = "999"

    with pytest.raises(RepresentationError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("node_id_repeated", rows="1")


def test_flownetwork_divergence_inconsistent_lists_ids_once_in_first_row_order():
    """Flowlines whose rows disagree are listed once, by first row."""
    net = _flownetwork()
    # Flowlines 1 and 6 each have two rows; a missing value is a value.
    net.loc[net.index[net["id"] == "1"][1], "divergence"] = 2
    net.loc[net.index[net["id"] == "6"][1], "divergence"] = None
    backwards = net.iloc[::-1].reset_index(drop=True)

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg(
        "flownetwork_attribute_inconsistent", column="divergence", rows="1, 6"
    )

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(backwards)

    assert str(info.value) == msg(
        "flownetwork_attribute_inconsistent", column="divergence", rows="6, 1"
    )


def test_nodes_are_checked_before_divergence_rows():
    """node_id_repeated comes before flownetwork_attribute_inconsistent."""
    net = _flownetwork()
    net.loc[1, "tonode"] = "999"
    net.loc[1, "divergence"] = 2

    with pytest.raises(RepresentationError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("node_id_repeated", rows="1")


def test_column_is_checked_before_flownetwork_stops():
    """The KeyError comes before node_id_repeated."""
    net = _flownetwork().drop(columns="divergence")
    net.loc[1, "tonode"] = "999"

    with pytest.raises(KeyError):
        add_return_divergence(net)


def test_repeated_pair_stops_at_ingest():
    """A repeated (id, toid) pair stops before the function runs."""
    net = pd.DataFrame(
        {
            "id": [1, 1],
            "toid": [2, 2],
            "fromnode": [1, 1],
            "tonode": [2, 2],
            "divergence": 0,
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_return_divergence(net)

    assert str(info.value) == msg("id_toid_pair_repeated", rows="1")


# Interface -----------------------------------------------------------------


def test_worked_example():
    """The worked example returns the values the description gives, as flags."""
    out = add_return_divergence(_worked())

    assert out["return_divergence"].tolist() == WORKED
    assert out["return_divergence"].dtype == bool


def test_new_column_is_appended_after_the_inputs():
    """A table without return_divergence gets it last."""
    net = _worked()
    out = add_return_divergence(net)

    assert out.columns.tolist() == [*net.columns, "return_divergence"]


def test_source_names_are_read_and_returned():
    """An aliased input reads as hydroloom names and comes back as given."""
    net = _worked().rename(
        columns={
            "id": "COMID",
            "fromnode": "FromNode",
            "tonode": "ToNode",
            "divergence": "Divergence",
        }
    )
    out = add_return_divergence(net)

    assert out.columns.tolist() == [*net.columns, "return_divergence"]
    assert out["return_divergence"].tolist() == WORKED


def test_input_return_divergence_is_replaced_in_place_not_read():
    """A supplied return_divergence is replaced where it stands."""
    net = _worked()
    net.insert(1, "return_divergence", 1)
    out = add_return_divergence(net)

    assert out.columns.tolist() == net.columns.tolist()
    assert out["return_divergence"].tolist() == WORKED
    assert out["return_divergence"].dtype == bool


def test_other_columns_come_back_unchanged():
    """A column the function does not read, RtnDiv included, is returned as given."""
    net = _worked(RtnDiv=[9, 8, 7, 6, 5, 4, 3, 2, 1, 0])
    out = add_return_divergence(net)

    assert out["RtnDiv"].tolist() == net["RtnDiv"].tolist()
    assert out["divergence"].tolist() == net["divergence"].tolist()


def test_toid_table_carrying_nodes_is_read_through_them():
    """A toid table keeps its toid, which is not read."""
    net = _with_toid(_worked(), "toid")
    out = add_return_divergence(net)

    assert out["toid"].tolist() == net["toid"].tolist()
    assert out["return_divergence"].tolist() == WORKED


def test_toid_is_not_read():
    """A toid that disagrees with the nodes changes nothing."""
    net = _worked(toid=["10"] * 9 + [""])
    out = add_return_divergence(net)

    assert out["toid"].tolist() == net["toid"].tolist()
    assert out["return_divergence"].tolist() == WORKED


def test_leveled_table_is_read_as_topo():
    """A leveled table carrying nodes is read through them."""
    net = _with_toid(_worked(), "toid").assign(
        topo_sort=1,
        levelpath="1",
        levelpath_outlet_id="10",
    )
    out = add_return_divergence(net)

    assert out["toid"].tolist() == net["toid"].tolist()
    assert out["return_divergence"].tolist() == WORKED


def test_zero_rows_typed():
    """Zero rows return zero rows with return_divergence a flag (I-11)."""
    net = _worked().iloc[:0]
    out = add_return_divergence(net)

    assert len(out) == 0
    assert out["return_divergence"].dtype == bool
    assert out.columns.tolist() == [*net.columns, "return_divergence"]


def test_rows_in_input_order():
    """Rows come back in input order, not sorted (D-14)."""
    order = [4, 2, 9, 0, 3, 1, 5, 8, 6, 7]
    net = _worked().iloc[order].reset_index(drop=True)
    out = add_return_divergence(net)

    assert out["id"].tolist() == net["id"].tolist()
    assert out["return_divergence"].tolist() == [WORKED[i] for i in order]


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame with its geometry last."""
    net = gpd.GeoDataFrame(_worked(), geometry=[Point(i, 0) for i in range(10)])
    out = add_return_divergence(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist()[-2:] == ["return_divergence", "geometry"]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_class_or_attributes():
    """Python returns no hydroloom class and no attribute."""
    out = add_return_divergence(_worked())

    assert type(out) is pd.DataFrame
    assert out.attrs == {}


def test_status_is_not_an_argument():
    """R's status is not in the Python signature (RULES B-5)."""
    with pytest.raises(TypeError):
        add_return_divergence(_worked(), status=False)


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked(return_divergence=True)
    before = net.copy()
    add_return_divergence(net)

    pd.testing.assert_frame_equal(net, before)


def test_missing_fromnode_is_no_node():
    """Flowlines with no fromnode are not a split, whatever their divergence."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3"],
            "fromnode": [None, None, "2"],
            "tonode": ["2", "2", "3"],
            "divergence": [1, 2, 0],
        }
    )
    out = add_return_divergence(net)

    assert out["return_divergence"].tolist() == [False, False, False]


def test_missing_tonode_is_a_terminal():
    """A flowline with no tonode connects to nothing below it."""
    net = _worked()
    # Flowline 9 no longer joins 5, so the split at node 106 has no return.
    net.loc[8, "tonode"] = None
    out = add_return_divergence(net)

    assert out["return_divergence"].tolist() == _only(3)


def test_divergence_off_a_split_is_not_read():
    """A missing value or a 9 on a flowline that leaves no split is not read."""
    net = _worked(divergence=[None, 1, 9, 0, 0, 2, 1, 2, None, 5])
    out = add_return_divergence(net)

    assert out["return_divergence"].tolist() == WORKED


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_return_divergence, "add_return_divergence").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_return_divergence))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------

JUNK = st.sampled_from([0, 1, 2, 9, None])


@st.composite
def networks(draw):
    """Acyclic node tables with a divergence coded as the function reads it.

    A flowline ends at a node above where it starts, so no path returns.
    Each split has one flowline coded 1 and the others 2; a flowline that
    leaves no split, or has no fromnode, gets any value.
    """
    n = draw(st.integers(1, 12))
    ids = draw(st.lists(st.integers(1, 150), min_size=n, max_size=n, unique=True))
    rows = []
    for i in range(n):
        start = draw(st.integers(1, 7))
        end = start + draw(st.integers(1, 3))
        fromnode = None if draw(st.integers(0, 9)) == 0 else str(start)
        tonode = None if draw(st.integers(0, 9)) == 0 else str(end)
        rows.append((str(ids[i]), fromnode, tonode))

    groups = {}
    for position, row in enumerate(rows):
        if row[1] is not None:
            groups.setdefault(row[1], []).append(position)
    code = [None] * n
    for members in groups.values():
        if len(members) >= 2:
            main = draw(st.sampled_from(members))
            for position in members:
                code[position] = 1 if position == main else 2
        else:
            code[members[0]] = draw(JUNK)
    for position, row in enumerate(rows):
        if row[1] is None:
            code[position] = draw(JUNK)

    net = pd.DataFrame(rows, columns=["id", "fromnode", "tonode"])
    net["divergence"] = pd.Series(code, dtype="float64")

    return net


def _by_id(out):
    return dict(zip(out["id"], out["return_divergence"], strict=True))


def _junctions(net):
    # The return junctions of each split, read from the Definition: a node at
    # which two or more flowlines of the main and diverted sets end, at least
    # one of them diverted. Also the flowlines starting at each node.
    from_of = dict(zip(net["id"], net["fromnode"], strict=True))
    to_of = dict(zip(net["id"], net["tonode"], strict=True))
    div = dict(zip(net["id"], net["divergence"], strict=True))
    starting = {}
    for i, f in from_of.items():
        if not pd.isna(f):
            starting.setdefault(f, []).append(i)

    def below(i):
        t = to_of[i]

        return [] if pd.isna(t) else starting.get(t, [])

    def reach(seeds, blocked):
        seen = set()
        stack = [s for s in seeds if s not in blocked]
        while stack:
            i = stack.pop()
            if i in seen:
                continue
            seen.add(i)
            stack += [j for j in below(i) if j not in blocked]

        return seen

    found = {}
    for node, leaving in starting.items():
        if len(leaving) < 2:
            continue
        main = reach([i for i in leaving if div[i] != 2], set())
        diverted = reach([i for i in leaving if div[i] == 2], main)
        junctions = set()
        for d in diverted:
            t = to_of[d]
            if pd.isna(t):
                continue
            enders = [i for i in main | diverted if to_of[i] == t]
            if len(enders) >= 2:
                junctions.add(t)
        found[node] = junctions

    return found, starting


@PROPERTY
@given(networks())
def test_marked_flowlines_are_those_leaving_a_return_junction(net):
    """A flowline is marked exactly when it leaves a return junction of a split."""
    out = add_return_divergence(net)
    found, starting = _junctions(net)
    expected = {
        i
        for junctions in found.values()
        for t in junctions
        for i in starting.get(t, [])
    }

    assert out["id"].tolist() == net["id"].tolist()
    assert out["return_divergence"].dtype == bool
    assert {i for i, flag in _by_id(out).items() if flag} == expected


@PROPERTY
@given(networks())
def test_divergence_off_a_split_is_not_read_for_any_value(net):
    """Changing divergence on flowlines that leave no split changes nothing."""
    _, starting = _junctions(net)
    leaving = {i for ids in starting.values() if len(ids) >= 2 for i in ids}
    changed = net.copy()
    changed.loc[~changed["id"].isin(leaving), "divergence"] = 9

    assert _by_id(add_return_divergence(changed)) == _by_id(add_return_divergence(net))


@PROPERTY
@given(networks())
def test_input_return_divergence_is_not_read(net):
    """A supplied return_divergence does not change the values."""
    junk = net.assign(return_divergence=np.arange(len(net)) % 2 == 0)

    assert _by_id(add_return_divergence(junk)) == _by_id(add_return_divergence(net))


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_permutation(net, rng):
    """Row-permuted input: every flowline's return_divergence is equal (D-7)."""
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)
    out = add_return_divergence(shuffled)

    assert out["id"].tolist() == shuffled["id"].tolist()
    assert _by_id(out) == _by_id(add_return_divergence(net))


@PROPERTY
@given(networks(), st.sampled_from(["toid", "flownetwork"]))
def test_columns_are_carried_and_rows_of_an_id_agree(net, kind):
    """Input columns come back unchanged and rows of one id share a value."""
    table = _with_toid(net, kind)
    out = add_return_divergence(table)

    assert out.columns.tolist() == [*table.columns, "return_divergence"]
    for column in table.columns:
        pd.testing.assert_series_equal(out[column], table[column], check_dtype=False)
    by_id = {}
    for i, value in zip(out["id"], out["return_divergence"], strict=True):
        assert by_id.setdefault(i, value) == value
    assert by_id == _by_id(add_return_divergence(net))
