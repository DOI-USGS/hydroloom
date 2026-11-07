"""add_streamorder: the stream_order kernel, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel's four branches on small arrays, the full text and listing
order of each stop (the harness matches ``{rows}`` as a wildcard), the names,
dtypes and column positions the function returns, and the Postconditions of
add_streamorder.md as properties against a reference written from the
Definition alone.
"""

from __future__ import annotations

import re
from collections import defaultdict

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
from hydroloom import add_streamorder
from hydroloom._kernels import csr
from hydroloom._kernels.accumulate import stream_order
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)
COLUMNS = ["stream_order", "stream_calculator"]


# Kernel --------------------------------------------------------------------


def _walk(above, minor=None, order=None):
    """Run the kernel on ``above[i]``, the positions flowing into position i."""
    n = len(above)
    source = np.asarray([u for i in range(n) for u in above[i]], dtype=np.int64)
    target = np.asarray([i for i in range(n) for _ in above[i]], dtype=np.int64)
    indptr, indices, _ = csr.from_edges(target, source, n, np.zeros(n, np.int64))
    flags = np.zeros(n, dtype=np.int64)
    for i in minor or []:
        flags[i] = 1
    visit = np.arange(n, dtype=np.int64) if order is None else np.asarray(order)
    rank, calculator = stream_order(indptr, indices, flags, visit)

    return rank.tolist(), calculator.tolist()


def test_kernel_headwater_is_one():
    """A position with nothing upstream starts at 1 and 1; a minor one at 0."""
    assert _walk([[], []], minor=[1]) == ([1, 1], [1, 0])


def test_kernel_equal_orders_raise_the_order():
    """Two upstream positions of the top order give one more."""
    assert _walk([[], [], [0, 1]]) == ([1, 1, 2], [1, 1, 2])


def test_kernel_one_of_the_top_order_does_not():
    """One position of the top order beside a lower one gives the top order."""
    rank, _ = _walk([[], [], [0, 1], [], [2, 3]])

    assert rank[2] == 2
    assert rank[4] == 2


def test_kernel_minor_upstream_blocks_the_increment():
    """A minor position upstream is not counted, so two orders of 1 plus it stay 1."""
    assert _walk([[], [], [0, 1]], minor=[1]) == ([1, 1, 1], [1, 0, 1])


def test_kernel_minor_beside_two_of_the_top_order():
    """Two main paths of the top order beside a minor path do not raise the order."""
    above = [[], [], [0, 1], [], [], [3, 4], [], [2, 5, 6]]
    rank, calculator = _walk(above, minor=[6])

    assert rank[2] == rank[5] == 2
    assert rank[7] == 2
    assert calculator[7] == 2


def test_kernel_minor_position_takes_the_top_counted_order():
    """A minor position takes the highest order upstream and keeps calculator 0."""
    assert _walk([[], [], [0, 1]], minor=[2]) == ([1, 1, 1], [1, 1, 0])


def test_kernel_every_upstream_minor():
    """Where every position above is minor, the order is theirs and the calculator 0."""
    rank, calculator = _walk([[], [], [0, 1]], minor=[0, 1])

    assert rank[2] == 1
    assert calculator[2] == 0


def test_kernel_dropped_orders_are_the_minor_ones():
    """A high order on a minor path does not carry down beside a counted lower one."""
    above = [[], [], [0, 1], [2], [], [3, 4]]
    rank, calculator = _walk(above, minor=[3])

    assert (rank[3], calculator[3]) == (2, 0)
    assert (rank[5], calculator[5]) == (1, 1)


def test_kernel_calculator_zero_carries_down_a_chain():
    """A position below only calculator-0 positions has calculator 0, and so on down."""
    _, calculator = _walk([[], [0], [1]], minor=[0])

    assert calculator == [0, 0, 0]


def test_kernel_visit_order_is_free():
    """Any order that visits a position after those above it gives the same values."""
    above = [[], [], [0, 1], [], [2, 3]]

    assert _walk(above, order=[3, 1, 0, 2, 4]) == _walk(above)


def test_kernel_empty():
    """No positions give two empty int64 arrays."""
    empty = np.zeros(0, dtype=np.int64)
    rank, calculator = stream_order(np.zeros(1, dtype=np.int64), empty, empty, empty)

    assert rank.dtype == calculator.dtype == np.int64
    assert rank.tolist() == calculator.tolist() == []


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    above = [[], *[[i] for i in range(n - 1)]]
    rank, _ = _walk(above)

    assert set(rank) == {1}


# Stops ---------------------------------------------------------------------


def _split(divergence, extra=None):
    """Build 1 splitting to 2 and 3, which rejoin at 4, as a flownetwork."""
    data = {
        "id": ["1", "1", "2", "3", "4"],
        "toid": ["2", "3", "4", "4", ""],
        "divergence": [divergence[i] for i in (0, 0, 1, 2, 3)],
    }
    data.update(extra or {})

    return pd.DataFrame(data)


def _nodes(rows):
    """Build a node table from (id, fromnode, tonode, divergence) tuples."""
    return pd.DataFrame(rows, columns=["id", "fromnode", "tonode", "divergence"])


def test_no_topology_needs_topo():
    """An id with no topology raises the topo guidance (Preconditions)."""
    net = pd.DataFrame({"id": [1, 2]})
    text = msg("needs_topo", function="add_streamorder", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_streamorder(net)


def test_split_without_divergence_column():
    """A split with no divergence column stops (stream_order_divergence_required)."""
    net = _split([0, 1, 2, 0]).drop(columns="divergence")

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("stream_order_divergence_required")


def test_node_split_without_divergence_column():
    """The node table's split is a split too."""
    net = pd.DataFrame(
        {"id": [1, 2, 3], "fromnode": [10, 20, 20], "tonode": [20, 30, 40]}
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("stream_order_divergence_required")


def test_dendritic_needs_no_divergence_column():
    """A table with no split needs no divergence, and stream calculator equals order."""
    out = add_streamorder(pd.DataFrame({"id": [1, 2, 3], "toid": [3, 3, 0]}))

    assert out["stream_order"].tolist() == out["stream_calculator"].tolist()


def test_inconsistent_divergence_lists_flowlines_once():
    """A flowline whose rows disagree is listed once, in first-row order."""
    net = pd.DataFrame(
        {
            "id": ["9", "7", "9", "7", "5", "6"],
            "toid": ["5", "5", "6", "6", "", ""],
            "divergence": [0, 1, 1, 0, 0, 0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("flownetwork_attribute_inconsistent", rows="9, 7")


def test_missing_value_counts_as_a_different_value():
    """A missing divergence on one row and a value on another disagree."""
    net = _split([0, 1, 2, 0])
    net["divergence"] = net["divergence"].astype(float)
    net.loc[1, "divergence"] = np.nan

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("flownetwork_attribute_inconsistent", rows="1")


def test_value_invalid_lists_flowlines_once_in_first_row_order():
    """A value other than 0, 1, 2 stops on any flowline, even a headwater."""
    net = pd.DataFrame({"id": [9, 8, 7], "toid": [8, 7, 0], "divergence": [3, 0, -1]})
    text = msg("divergence_value_invalid", rows="9, 7")

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == text


def test_value_invalid_is_checked_before_missing():
    """A bad value and a missing one on a split raise the value stop."""
    net = _split([0, 1, 2, 0])
    net["divergence"] = net["divergence"].astype(float)
    net.loc[2, "divergence"] = np.nan
    net.loc[3, "divergence"] = 7

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("divergence_value_invalid", rows="3")


@pytest.mark.parametrize("missing", [np.nan, None])
def test_missing_on_a_flowline_leaving_a_split(missing):
    """Missing on a flowline that leaves a split stops; NaN and None alike."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "2", "3", "4"],
            "toid": ["2", "3", "4", "4", ""],
            "divergence": [0, 0, 1, missing, 0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("stream_order_divergence_missing", rows="3")


def test_missing_lists_flowlines_in_first_row_order():
    """Two flowlines leaving splits are listed once each in first-row order."""
    net = _nodes(
        [
            (1, 10, 20, 0),
            (7, 20, 30, np.nan),
            (5, 20, 30, np.nan),
            (2, 40, 50, 0),
        ]
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("stream_order_divergence_missing", rows="7, 5")


@pytest.mark.parametrize("missing", [np.nan, None])
def test_missing_where_no_split_is_not_minor(missing):
    """A missing divergence on a flowline that leaves no split is not 2 (B-1)."""
    net = pd.DataFrame(
        {"id": [1, 2, 3], "toid": [3, 3, 0], "divergence": [missing, 0, missing]}
    )
    out = add_streamorder(net)
    bare = add_streamorder(net.drop(columns="divergence"))

    assert out[COLUMNS].equals(bare[COLUMNS])


def test_coding_invalid_on_a_flownetwork_lists_the_rows_in_order():
    """The flowlines leaving a bad split are listed once, in the order of the rows."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "3", "2"],
            "toid": ["3", "2", "", ""],
            "divergence": [0, 0, 0, 0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("divergence_coding_invalid", rows="3, 2")


def test_coding_invalid_no_main_path():
    """A split whose flowlines are all minor, none leaving the table, stops."""
    with pytest.raises(HydroloomError) as info:
        add_streamorder(_split([0, 2, 2, 0]))

    assert str(info.value) == msg("divergence_coding_invalid", rows="2, 3")


def test_coding_invalid_on_a_node_table_lists_by_flowline_above_then_below():
    """Node tables list the leaving flowlines by input row of the one above."""
    net = _nodes(
        [
            (8, 10, 20, 0),
            (3, 20, 30, 0),
            (1, 20, 30, 0),
            (6, 5, 6, 0),
            (4, 6, 7, 1),
            (2, 6, 7, 1),
        ]
    )

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("divergence_coding_invalid", rows="3, 1, 4, 2")


def test_connection_leaving_the_table_is_the_main_path():
    """With every flowline inside coded 2 and one connection out, there is no stop."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "2"],
            "toid": ["2", "999", ""],
            "divergence": [0, 0, 2],
        }
    )
    out = add_streamorder(net)

    assert out["stream_calculator"].tolist() == [1, 1, 0]


def test_two_connections_leaving_the_table_and_none_inside_stop():
    """With no main path inside and two connections out, neither is the main path."""
    net = pd.DataFrame({"id": ["1", "1"], "toid": ["998", "999"], "divergence": [0, 0]})

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("divergence_coding_invalid", rows="998, 999")


def test_main_inside_and_a_connection_out_is_valid():
    """One main path inside and a connection out is a valid split."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "2"],
            "toid": ["2", "999", ""],
            "divergence": [0, 0, 1],
        }
    )

    assert len(add_streamorder(net)) == 3


def test_cycle_raises_network_cycle():
    """A cycle stops with network_cycle."""
    net = pd.DataFrame({"id": [1, 2, 3], "toid": [2, 3, 2]})

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("network_cycle")


def test_cycle_comes_after_the_divergence_checks():
    """A bad divergence value is raised before the cycle."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 1], "divergence": [5, 0]})

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("divergence_value_invalid", rows="1")


def test_repeated_pair_stops_at_ingest():
    """A repeated (id, toid) pair stops before the function runs."""
    net = pd.DataFrame({"id": [1, 1], "toid": [2, 2]})

    with pytest.raises(HydroloomError) as info:
        add_streamorder(net)

    assert str(info.value) == msg("id_toid_pair_repeated", rows="1")


# Interface -----------------------------------------------------------------


def test_returns_input_names_and_replaces_in_place():
    """The input's names come back; NHDPlus StreamOrde and StreamCalc are replaced."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2, 3],
            "StreamOrde": [9, 9, 9],
            "FromNode": [10, 20, 30],
            "StreamCalc": [9, 9, 9],
            "ToNode": [20, 30, 40],
        }
    )
    out = add_streamorder(net)

    assert out.columns.tolist() == net.columns.tolist()
    assert out["StreamOrde"].dtype == np.int32
    assert out["StreamCalc"].dtype == np.int32
    assert not (out["StreamOrde"] == 9).any()


def test_new_columns_appended_in_order_after_the_inputs():
    """A table without the columns gets stream_order, then stream_calculator, last."""
    net = pd.DataFrame({"toid": [2, 0], "id": [1, 2]})
    out = add_streamorder(net)

    assert out.columns.tolist() == ["toid", "id", *COLUMNS]
    assert out[COLUMNS].dtypes.tolist() == [np.int32, np.int32]


def test_input_values_are_not_read():
    """A supplied stream_order or stream_calculator, even missing, is not read."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [3, 3, 0],
            "stream_order": [np.nan, "x", None],
            "stream_calculator": [-1, -1, -1],
        }
    )
    bare = net[["id", "toid"]]

    assert add_streamorder(net)[COLUMNS].equals(add_streamorder(bare)[COLUMNS])


def test_rows_in_input_order():
    """Rows come back in input order, not sorted order (D-14)."""
    net = pd.DataFrame({"id": [3, 1, 2], "toid": [0, 2, 3]})
    out = add_streamorder(net)

    assert out["id"].tolist() == ["3", "1", "2"]
    assert out["toid"].tolist() == ["0", "2", "3"]


def test_flownetwork_rows_share_their_flowline_values():
    """Every row of a flowline carries the flowline's values; every row returns."""
    out = add_streamorder(_split([0, 1, 2, 0]))
    values = out.groupby("id")[COLUMNS].nunique()

    assert len(out) == 5
    assert (values == 1).all().all()


def test_leveled_frame_takes_the_same_body():
    """A table with topo_sort, levelpath and levelpath_outlet_id is computed."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [3, 3, 0],
            "topo_sort": [3, 2, 1],
            "levelpath": [1, 2, 1],
            "levelpath_outlet_id": [3, 2, 3],
        }
    )
    out = add_streamorder(net)
    bare = add_streamorder(net[["id", "toid"]])

    assert out[COLUMNS].equals(bare[COLUMNS])
    assert {"topo_sort", "levelpath", "levelpath_outlet_id"} <= set(out.columns)


def test_topo_with_nodes_is_read_through_its_nodes():
    """With fromnode and tonode present, toid is not read and comes back unchanged."""
    nodes = _nodes([(1, 10, 30, 0), (2, 20, 30, 0), (3, 30, 40, 0)])
    wrong = nodes.assign(toid=["", "", ""])
    out = add_streamorder(wrong)
    expected = add_streamorder(nodes)

    assert out["toid"].tolist() == ["", "", ""]
    assert out[COLUMNS].equals(expected[COLUMNS])
    # The nodes join 1 and 2 above 3; the empty toids alone would not.
    assert out["stream_order"].max() > 1


def test_node_table_adds_no_toid():
    """A node table comes back with its node columns and no toid."""
    net = _nodes([(1, 10, 20, 0), (2, 20, 30, 0)])
    out = add_streamorder(net)

    assert "toid" not in out.columns
    assert out.columns.tolist() == [*net.columns, *COLUMNS]


def test_node_table_missing_nodes_are_terminal():
    """A missing tonode ends a flowline, and a missing fromnode is reached by none."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, None],
            "tonode": [20, None, 20],
        }
    )
    out = add_streamorder(net)

    # 1 and 3 both reach 2; nothing reaches 3, and 2 reaches nothing.
    assert out["stream_order"].tolist() == [1, 2, 1]


def test_zero_rows_typed():
    """Zero rows return zero rows with both columns typed int32 (I-11)."""
    net = pd.DataFrame(
        {"id": pd.Series([], dtype=object), "toid": pd.Series([], dtype=object)}
    )
    out = add_streamorder(net)

    assert len(out) == 0
    assert out[COLUMNS].dtypes.tolist() == [np.int32, np.int32]


def test_zero_rows_replace_existing_columns():
    """Zero rows with the columns present returns them typed int32."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "stream_order": pd.Series([], dtype=np.float64),
        }
    )
    out = add_streamorder(net)

    assert out.columns.tolist() == ["id", "toid", *COLUMNS]
    assert out[COLUMNS].dtypes.tolist() == [np.int32, np.int32]


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame, its geometry last."""
    net = gpd.GeoDataFrame(
        {"id": [1, 2], "toid": [2, 0]}, geometry=[Point(0, 0), Point(1, 0)]
    )
    out = add_streamorder(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist() == ["id", "toid", *COLUMNS, "geometry"]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_class_or_attributes():
    """Python returns no hydroloom class and no attribute."""
    out = add_streamorder(pd.DataFrame({"id": [1, 2], "toid": [2, 0]}))

    assert type(out) is pd.DataFrame
    assert out.attrs == {}


def test_only_network_is_accepted():
    """The function takes the network and nothing else (Signature, B-5)."""
    net = pd.DataFrame({"id": [1], "toid": [0]})

    with pytest.raises(TypeError):
        add_streamorder(net, True)
    with pytest.raises(TypeError):
        add_streamorder(net, status=True)


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _split([0, 1, 2, 0])
    before = net.copy()
    add_streamorder(net)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_streamorder, "add_streamorder").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_streamorder))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------

DIVERGENCE = [0.0, 1.0, 2.0, np.nan]


@st.composite
def dendritic(draw):
    """Draw a table with unique ids: each flowline drains to a later one, or out.

    Some tables carry a divergence column with any coding, missing included;
    there is no split, so none of it stops the call.
    """
    n = draw(st.integers(1, 10))
    numbers = draw(st.lists(st.integers(1, 120), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    toids = [draw(st.sampled_from([*ids[i + 1 :], "", "999999"])) for i in range(n)]
    net = pd.DataFrame({"id": ids, "toid": toids})
    if draw(st.booleans()):
        net["divergence"] = draw(
            st.lists(st.sampled_from(DIVERGENCE), min_size=n, max_size=n)
        )

    return net


@st.composite
def flownetworks(draw):
    """Draw a flownetwork whose splits each have one main path and the rest minor.

    A split flowline has two rows into later flowlines, one not coded 2 and
    one coded 2; the code belongs to the flowline below, so it holds on every
    row that reaches it. Other flowlines are coded 2 at random where no split
    needs them as the main path.
    """
    n = draw(st.integers(2, 9))
    numbers = draw(st.lists(st.integers(1, 120), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    mains, minors, pairs = set(), set(), []
    for i in range(n - 1):
        later = list(range(i + 1, n))
        if len(later) >= 2 and draw(st.booleans()):
            main, minor = draw(
                st.lists(st.sampled_from(later), min_size=2, max_size=2, unique=True)
            )
            if main not in minors and minor not in mains:
                mains.add(main)
                minors.add(minor)
                pairs += [(i, main), (i, minor)]
                continue
        pairs.append((i, draw(st.sampled_from([*later, None]))))
    pairs.append((n - 1, None))
    minors |= set(draw(st.sets(st.sampled_from(range(n))))) - mains
    plain = draw(st.lists(st.sampled_from([0.0, 1.0]), min_size=n, max_size=n))
    outside = draw(st.sampled_from(["", "0", "999999"]))

    rows = [
        (
            ids[i],
            ids[j] if j is not None else outside,
            2.0 if i in minors else plain[i],
        )
        for i, j in pairs
    ]
    order = draw(st.permutations(range(len(rows))))
    net = pd.DataFrame([rows[k] for k in order], columns=["id", "toid", "divergence"])

    return net


def _upstream(net):
    """Return {id: [ids flowing into it]} from the toid of each row."""
    known = set(net["id"])
    above = defaultdict(list)
    for id_, toid in zip(net["id"], net["toid"], strict=True):
        if toid in known:
            above[toid].append(id_)

    return above


def _minor(net):
    if "divergence" not in net.columns:
        return set()

    return {i for i, d in zip(net["id"], net["divergence"], strict=True) if d == 2}


def _reference(net):
    """Return {id: (order, calculator)} by recursion on the Definition."""
    above = _upstream(net)
    minor = _minor(net)
    memo = {}

    def walk(i):
        if i in memo:
            return memo[i]
        if not above[i]:
            result = (1, 0 if i in minor else 1)
        else:
            found = [walk(u) for u in above[i]]
            counted = [o for o, c in found if c > 0]
            if not counted:
                result = (max(o for o, _ in found), 0)
            else:
                top = max(counted)
                if i in minor:
                    result = (top, 0)
                elif len(counted) == len(found) and counted.count(top) >= 2:
                    result = (top + 1, top + 1)
                else:
                    result = (top, top)
        memo[i] = result

        return result

    return {i: walk(i) for i in dict.fromkeys(net["id"])}


def _strahler(net):
    """Return {id: Strahler order} with no divergence in play."""
    above = _upstream(net)
    memo = {}

    def walk(i):
        if i not in memo:
            orders = [walk(u) for u in above[i]]
            top = max(orders, default=1)
            memo[i] = top + 1 if orders.count(top) >= 2 else top

        return memo[i]

    return {i: walk(i) for i in dict.fromkeys(net["id"])}


def _by_id(out):
    return {
        i: (o, c)
        for i, o, c in zip(
            out["id"], out["stream_order"], out["stream_calculator"], strict=True
        )
    }


def _check_postconditions(net, out):
    """Assert the Postconditions of add_streamorder.md on a returned table."""
    above = _upstream(net)
    minor = _minor(net)
    values = _by_id(out)

    # Every row once, in input order, with the input columns.
    assert out["id"].tolist() == net["id"].tolist()
    assert out["toid"].tolist() == net["toid"].tolist()
    assert out[COLUMNS].dtypes.tolist() == [np.int32, np.int32]
    # Rows of one id agree.
    assert out.groupby("id")[COLUMNS].nunique().le(1).all().all()

    for i, (order, calculator) in values.items():
        assert order >= 1
        assert calculator in (0, order)
        if i in minor:
            assert calculator == 0
        if not above[i]:
            assert order == 1
            assert calculator == (0 if i in minor else 1)
            continue
        found = [values[u] for u in above[i]]
        counted = [o for o, c in found if c > 0]
        if counted:
            assert max(counted) <= order <= max(counted) + 1
        else:
            assert order == max(o for o, _ in found)
            assert calculator == 0


@PROPERTY
@given(dendritic())
def test_dendritic_matches_the_reference(net):
    """The values are the reference ones, and the Postconditions hold."""
    out = add_streamorder(net)

    assert _by_id(out) == _reference(net)
    _check_postconditions(net, out)


@PROPERTY
@given(flownetworks())
def test_flownetwork_matches_the_reference(net):
    """A flownetwork gives the reference values on every row, in the input's order."""
    out = add_streamorder(net)

    assert _by_id(out) == _reference(net)
    _check_postconditions(net, out)


@PROPERTY
@given(dendritic())
def test_without_divergence_it_is_the_strahler_order(net):
    """With no divergence column, the calculator equals the order, Strahler's."""
    out = add_streamorder(net.drop(columns="divergence", errors="ignore"))
    strahler = _strahler(net)

    assert out["stream_calculator"].tolist() == out["stream_order"].tolist()
    assert dict(zip(out["id"], out["stream_order"], strict=True)) == strahler


@PROPERTY
@given(flownetworks())
def test_input_columns_are_replaced_not_read(net):
    """Supplied stream_order and stream_calculator do not change the result."""
    junk = net.assign(
        stream_order=np.arange(len(net)), stream_calculator=[None] * len(net)
    )
    out = add_streamorder(junk)

    assert out.columns.tolist() == [*net.columns, *COLUMNS]
    assert out[COLUMNS].equals(add_streamorder(net)[COLUMNS])


@PROPERTY
@given(st.one_of(dendritic(), flownetworks()), st.randoms(use_true_random=False))
def test_permutation(net, rng):
    """Row-permuted input: every flowline's values are equal (D-7)."""
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    assert _by_id(add_streamorder(net)) == _by_id(add_streamorder(shuffled))


@PROPERTY
@given(dendritic())
def test_node_table_equals_its_toid_table(net):
    """The nodes of a dendritic table give the values its toid gives."""
    position = {i: k for k, i in enumerate(net["id"])}
    fromnode = [100 + k for k in range(len(net))]
    tonode = [
        fromnode[position[t]] if t in position else 500 + k
        for k, t in enumerate(net["toid"])
    ]
    nodes = pd.DataFrame({"id": net["id"], "fromnode": fromnode, "tonode": tonode})
    if "divergence" in net.columns:
        nodes["divergence"] = net["divergence"]

    expected = add_streamorder(net)
    # The toid beside the nodes is not read; the nodes give the same values.
    with_toid = add_streamorder(nodes.assign(toid=net["toid"]))
    found = add_streamorder(nodes)

    assert _by_id(with_toid) == _by_id(expected)
    assert found[COLUMNS].equals(expected[COLUMNS])
