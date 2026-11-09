"""add_streamlevel: the stream_level kernel, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, the full text and listing order of each
stop (the harness matches ``{rows}`` as a wildcard), the names, dtypes and
column positions the function returns, and the Postconditions of
add_streamlevel.md as properties against a reference written from the
Definition alone.
"""

from __future__ import annotations

import re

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
from hydroloom import add_streamlevel
from hydroloom._kernels.accumulate import stream_level
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


# Kernel --------------------------------------------------------------------


def _walk(down, start=None, order=None):
    """Run the kernel on ``down[i]``, the position i drains to (-1 for none)."""
    n = len(down)
    first = np.ones(n, dtype=np.int64) if start is None else np.asarray(start)
    visit = np.arange(n) if order is None else np.asarray(order)

    return stream_level(np.asarray(down, dtype=np.int64), first, visit).tolist()


def test_kernel_terminal_takes_its_start_value():
    """A position with no downstream neighbor takes its start value."""
    assert _walk([-1, -1], start=[1, 4]) == [1, 4]


def test_kernel_adds_one_per_step():
    """Each position is one more than the position it drains to."""
    assert _walk([-1, 0, 1, 2]) == [1, 2, 3, 4]


def test_kernel_start_value_carries_down_the_basin():
    """A basin that starts at 4 counts up from 4."""
    assert _walk([-1, 0, 1], start=[4, 1, 1]) == [4, 5, 6]


def test_kernel_tributaries_share_a_level():
    """Two positions draining to one position take the same level."""
    level = _walk([-1, 0, 0])

    assert level[1] == level[2] == 2


def test_kernel_visit_order_is_free():
    """Any order that visits a position after the one it drains to is the same."""
    down = [-1, 0, 0, 1, 2]

    assert _walk(down, order=[0, 2, 1, 4, 3]) == _walk(down)


def test_kernel_empty():
    """No positions give an empty int64 array."""
    empty = np.zeros(0, dtype=np.int64)
    level = stream_level(empty, empty, empty)

    assert level.dtype == np.int64
    assert level.tolist() == []


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    level = _walk([-1, *range(n - 1)])

    assert level[-1] == n


# Stops ---------------------------------------------------------------------


def _tributary(**extra):
    """Level path 20 (ids 4, 5) drains to level path 10 (ids 1, 2, 3)."""
    data = {
        "id": ["1", "2", "3", "4", "5"],
        "toid": ["", "1", "2", "2", "4"],
        "levelpath": ["10", "10", "10", "20", "20"],
        "dn_levelpath": ["0", "10", "10", "10", "20"],
    }
    data.update(extra)

    return pd.DataFrame(data)


def test_no_levelpath_needs_leveled():
    """A table with no levelpath raises the representation guidance."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0]})
    text = msg(
        "needs_leveled",
        function="add_streamlevel",
        columns="levelpath",
        missing="levelpath",
    )

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_streamlevel(net)


def test_levelpath_without_topology_needs_leveled():
    """A table with levelpath and neither dn_levelpath nor toid has no downstream."""
    net = pd.DataFrame({"id": [1, 2], "levelpath": [1, 2]})
    text = msg("needs_one_row_per_id", function="add_streamlevel")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_streamlevel(net)


def test_flownetwork_without_dn_levelpath_or_downmain():
    """A flownetwork has no one downstream level path without either column."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "2", "3"],
            "toid": ["2", "3", "", ""],
            "levelpath": ["1", "1", "2", "3"],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("dn_levelpath_required")


def test_coastal_absent_is_a_key_error_naming_the_column():
    """A coastal that names no column raises KeyError carrying the name."""
    with pytest.raises(KeyError) as info:
        add_streamlevel(_tributary(), coastal="nope")

    assert info.value.args == ("nope",)


@pytest.mark.parametrize(
    ("values", "rows"),
    [
        ([1, 0, 1, 0, 2], "5"),
        ([1.0, np.nan, 1.0, 0.0, 1.0], "2"),
        ([1, 0, 1, 0, -1], "5"),
        (["yes", "no", "yes", "no", "yes"], "1, 2, 3, 4, 5"),
        ([True, None, False, True, False], "2"),
        (np.array([True, np.nan, False, 2, "x"], dtype=object), "2, 4, 5"),
    ],
)
def test_coastal_values_must_be_a_flag(values, rows):
    """A value other than 0, 1, True, False stops, text on every row."""
    net = _tributary(coastal=values)

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg("flag_value_not_binary", column="coastal", rows=rows)


def test_coastal_object_column_of_bools_is_a_flag():
    """Python bools held as objects are flags, read as the bool column is."""
    flags = [True, False, False, False, False]
    as_bool = add_streamlevel(_tributary(coastal=flags), coastal="coastal")
    as_object = _tributary(coastal=pd.Series(flags, dtype=object))

    assert as_object["coastal"].dtype == object
    assert add_streamlevel(as_object, coastal="coastal")["stream_level"].equals(
        as_bool["stream_level"]
    )


def test_coastal_stop_lists_flowlines_once_in_first_row_order():
    """Rows with a bad flag are listed by id, in the order of the input rows."""
    net = pd.DataFrame(
        {
            "id": ["9", "7", "5"],
            "toid": ["7", "5", ""],
            "levelpath": ["1", "1", "1"],
            "dn_levelpath": ["1", "1", "0"],
            "coastal": [np.nan, 1, np.nan],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg(
        "flag_value_not_binary", column="coastal", rows="9, 5"
    )


def test_coastal_is_checked_on_rows_that_are_not_read():
    """A bad flag on a row step 3 does not read still stops."""
    net = _tributary(coastal=[1.0, 0.0, 0.0, 0.0, np.nan])

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg("flag_value_not_binary", column="coastal", rows="5")


def test_missing_levelpath_lists_flowlines_in_first_row_order():
    """Flowlines with no levelpath are listed once, in input row order."""
    net = pd.DataFrame(
        {
            "id": ["5", "3", "8"],
            "toid": ["", "5", "3"],
            "levelpath": [None, "1", np.nan],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("stream_level_levelpath_missing", rows="5, 8")


def test_levelpath_missing_is_checked_after_the_coastal_flag():
    """The coastal stop comes before the missing levelpath stop."""
    net = _tributary(coastal=[1, 0, 1, 0, 2])
    net.loc[0, "levelpath"] = None

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg("flag_value_not_binary", column="coastal", rows="5")


def test_two_downstream_level_paths_list_the_leaving_flowlines():
    """The flowlines of the level path that leave it are listed, in row order."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3", "5", "4"],
            "toid": ["", "", "4", "1", "2"],
            "levelpath": ["10", "50", "20", "20", "20"],
            "dn_levelpath": ["0", "0", "20", "10", "50"],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("dn_levelpath_inconsistent", rows="5, 4")


def test_missing_dn_beside_a_joined_level_path_is_a_second_reading():
    """A missing dn partway along a level path that joins another stops."""
    net = _tributary()
    net.loc[4, "dn_levelpath"] = None

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("dn_levelpath_inconsistent", rows="4, 5")


def test_cycle_among_level_paths():
    """Level paths that drain into each other stop with network_cycle."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [0, 0, 0],
            "levelpath": [10, 20, 30],
            "dn_levelpath": [20, 30, 20],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("levelpath_cycle", levelpaths="20, 30")


def test_coastal_disagreement_is_checked_before_network_cycle():
    """The coastal flag stop comes before the check that raises levelpath_cycle."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3", "4", "5"],
            "toid": ["", "", "", "", ""],
            "levelpath": ["10", "20", "30", "40", "40"],
            "dn_levelpath": ["20", "30", "20", "0", "0"],
            "coastal": [True, True, True, True, False],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("levelpath_cycle", levelpaths="20, 30")

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg(
        "coastal_flag_inconsistent", column="coastal", levelpaths="40", rows="4, 5"
    )


def test_repeated_pair_stops_at_ingest():
    """A repeated (id, toid) pair stops before the function runs."""
    net = pd.DataFrame(
        {"id": [1, 1], "toid": [2, 2], "levelpath": [1, 1], "dn_levelpath": [1, 1]}
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net)

    assert str(info.value) == msg("id_toid_pair_repeated", rows="1")


# Interface -----------------------------------------------------------------


def test_returns_input_names_and_replaces_in_place():
    """The input's names come back; NHDPlus StreamLeve is replaced in place."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2, 3],
            "StreamLeve": [9, 9, 9],
            "LevelPathI": [10, 10, 20],
            "DnLevelPat": [0, 10, 10],
            "FromNode": [10, 20, 30],
            "ToNode": [20, 30, 20],
        }
    )
    out = add_streamlevel(net)

    assert out.columns.tolist() == net.columns.tolist()
    assert out["StreamLeve"].dtype == np.int32
    assert not (out["StreamLeve"] == 9).any()


def test_new_column_is_appended_after_the_inputs():
    """A table without stream_level gets it last, int32."""
    net = _tributary()
    out = add_streamlevel(net)

    assert out.columns.tolist() == [*net.columns, "stream_level"]
    assert out["stream_level"].dtype == np.int32


def test_input_values_are_not_read():
    """A supplied stream_level, even missing or text, does not change the result."""
    net = _tributary()
    junk = net.assign(stream_level=[np.nan, "x", None, -1, 7])

    assert add_streamlevel(junk)["stream_level"].equals(
        add_streamlevel(net)["stream_level"]
    )


def test_other_columns_come_back_unchanged():
    """dn_levelpath, toid and every other column are returned as they arrived."""
    net = _tributary(extra=[1.5, 2.5, 3.5, 4.5, 5.5])
    net.loc[0, "dn_levelpath"] = None
    out = add_streamlevel(net)

    assert out.drop(columns="stream_level").equals(net)


def test_rows_in_input_order():
    """Rows come back in input order, not sorted order (D-14)."""
    net = _tributary().iloc[[3, 0, 4, 2, 1]].reset_index(drop=True)
    out = add_streamlevel(net)

    assert out["id"].tolist() == net["id"].tolist()


def test_toid_gives_dn_levelpath_and_adds_no_column():
    """Without dn_levelpath the toid gives it, and no column is added (B-2)."""
    net = _tributary()
    bare = net.drop(columns="dn_levelpath")
    out = add_streamlevel(bare)

    assert out.columns.tolist() == [*bare.columns, "stream_level"]
    assert out["stream_level"].equals(add_streamlevel(net)["stream_level"])


def test_toid_outside_the_table_is_terminal():
    """A toid that is no id leaves the table, so its level path is terminal (I-4)."""
    toid = ["999", "1", "2", "2", "4"]
    bare = _tributary(toid=toid).drop(columns="dn_levelpath")
    given = _tributary(toid=toid)

    assert add_streamlevel(bare)["stream_level"].equals(
        add_streamlevel(given)["stream_level"]
    )


def test_node_table_adds_no_toid():
    """A node table with levelpath alone is converted, and comes back without toid."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, 30],
            "tonode": [20, 30, 40],
            "divergence": [0, 0, 0],
            "levelpath": [1, 1, 1],
        }
    )
    out = add_streamlevel(net)
    topo = net.assign(toid=[2, 3, 0]).drop(columns=["fromnode", "tonode"])

    assert out.columns.tolist() == [*net.columns, "stream_level"]
    assert out["stream_level"].equals(add_streamlevel(topo)["stream_level"])


def test_node_table_with_dn_levelpath_is_read_as_it_stands():
    """A node table carrying both columns needs no divergence and no conversion."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, 30],
            "tonode": [20, 30, 20],
            "levelpath": [1, 1, 2],
            "dn_levelpath": [0, 1, 1],
        }
    )
    topo = net.assign(toid=[0, 0, 0]).drop(columns=["fromnode", "tonode"])

    assert add_streamlevel(net)["stream_level"].equals(
        add_streamlevel(topo)["stream_level"]
    )


def _flownetwork(**extra):
    """5 splits into 4 (main, level path 20) and 9 (minor, level path 60)."""
    data = {
        "id": ["5", "5", "4", "9", "1"],
        "toid": ["4", "9", "1", "1", ""],
        "levelpath": ["20", "20", "20", "60", "10"],
    }
    data.update(extra)

    return pd.DataFrame(data)


def test_flownetwork_downmain_gives_dn_levelpath():
    """The downmain toid gives dn_levelpath, as a dn_levelpath column would."""
    given = _flownetwork(dn_levelpath=["20", "20", "10", "10", "0"])
    main = _flownetwork(downmain=[True, False, True, True, False])
    out = add_streamlevel(main)

    assert out["stream_level"].equals(add_streamlevel(given)["stream_level"])
    assert out.columns.tolist() == [*main.columns, "stream_level"]
    assert len(out) == 5


def test_topo_table_takes_dn_levelpath_from_toid_not_downmain():
    """A topo table takes dn_levelpath from toid, not downmain."""
    net = _tributary().drop(columns="dn_levelpath")
    plain = add_streamlevel(net)["stream_level"]
    with_main = net.assign(downmain=False)

    assert add_streamlevel(with_main)["stream_level"].equals(plain)


def test_flownetwork_rows_share_their_level_path_value():
    """Every row of a flowline carries the value of its level path."""
    out = add_streamlevel(_flownetwork(dn_levelpath=["20", "20", "10", "10", "0"]))

    assert out.groupby("levelpath")["stream_level"].nunique().eq(1).all()


def test_levelpath_may_be_numbers():
    """A numeric levelpath is typed as text on ingest and read the same."""
    net = _tributary()
    numbers = net.assign(
        levelpath=[10, 10, 10, 20, 20], dn_levelpath=[0, 10, 10, 10, 20]
    )

    assert add_streamlevel(numbers)["stream_level"].equals(
        add_streamlevel(net)["stream_level"]
    )


def test_coastal_false_everywhere_starts_every_basin_at_four():
    """With the flag false throughout, each stream level is 3 above its unflagged one."""
    net = _tributary(coastal=[False] * 5)
    flagged = add_streamlevel(net, coastal="coastal")["stream_level"]

    assert (flagged - add_streamlevel(net)["stream_level"]).eq(3).all()


def test_coastal_reads_the_terminal_rows():
    """A flag true on the terminal row starts the basin at 1; elsewhere it is not read."""
    plain = add_streamlevel(_tributary())["stream_level"]
    at_terminal = _tributary(coastal=[True, False, False, False, False])
    elsewhere = _tributary(coastal=[False, True, True, True, True])

    assert add_streamlevel(at_terminal, coastal="coastal")["stream_level"].equals(plain)
    assert (
        (add_streamlevel(elsewhere, coastal="coastal")["stream_level"] - plain)
        .eq(3)
        .all()
    )


def test_self_terminal_reads_every_row():
    """A level path that names only itself has no terminal row, so every row is read."""
    net = pd.DataFrame(
        {
            "id": ["1", "2"],
            "toid": ["2", ""],
            "levelpath": ["10", "10"],
            "dn_levelpath": ["10", "10"],
            "coastal": [True, True],
        }
    )
    plain = add_streamlevel(net)["stream_level"]
    inland = add_streamlevel(net.assign(coastal=False), coastal="coastal")

    assert add_streamlevel(net, coastal="coastal")["stream_level"].equals(plain)
    assert (inland["stream_level"] - plain).eq(3).all()


def test_self_terminal_rows_that_disagree_stop():
    """Every row of a self-only level path is read, so one true and one false stop."""
    net = pd.DataFrame(
        {
            "id": ["1", "2"],
            "toid": ["2", ""],
            "levelpath": ["10", "10"],
            "dn_levelpath": ["10", "10"],
            "coastal": [True, False],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg(
        "coastal_flag_inconsistent", column="coastal", levelpaths="10", rows="1, 2"
    )


def test_coastal_terminal_rows_that_disagree_stop_in_first_row_order():
    """Level paths are listed by value, once, in the order of their first rows."""
    net = pd.DataFrame(
        {
            "id": ["1", "2", "3", "4", "5", "6"],
            "toid": ["", "", "", "", "", ""],
            "levelpath": ["20", "10", "10", "20", "30", "30"],
            "dn_levelpath": ["0", "0", "0", "0", "0", "0"],
            "coastal": [True, True, False, False, True, True],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg(
        "coastal_flag_inconsistent",
        column="coastal",
        levelpaths="20, 10",
        rows="1, 2, 3, 4",
    )


def test_coastal_rows_that_are_not_read_do_not_stop():
    """A level path that is not terminal is not read, whatever its flags."""
    plain = add_streamlevel(_tributary())["stream_level"]
    net = _tributary(coastal=[True, True, True, True, False])

    assert add_streamlevel(net, coastal="coastal")["stream_level"].equals(plain)


def test_coastal_disagreement_is_checked_after_dn_levelpath():
    """The dn_levelpath stop comes before the coastal flag stop."""
    net = _tributary(coastal=[True, False, True, True, True])
    net.loc[4, "dn_levelpath"] = "0"

    with pytest.raises(HydroloomError) as info:
        add_streamlevel(net, coastal="coastal")

    assert str(info.value) == msg("dn_levelpath_inconsistent", rows="4, 5")


def test_zero_rows_typed():
    """Zero rows return zero rows with stream_level typed int32 (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "levelpath": pd.Series([], dtype=object),
            "dn_levelpath": pd.Series([], dtype=object),
        }
    )
    out = add_streamlevel(net)

    assert len(out) == 0
    assert out["stream_level"].dtype == np.int32


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame, its geometry last."""
    net = gpd.GeoDataFrame(_tributary(), geometry=[Point(i, 0) for i in range(5)])
    out = add_streamlevel(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist()[-2:] == ["stream_level", "geometry"]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_class_or_attributes():
    """Python returns no hydroloom class and no attribute."""
    out = add_streamlevel(_tributary())

    assert type(out) is pd.DataFrame
    assert out.attrs == {}


def test_coastal_is_keyword_only():
    """Coastal is a keyword; the network is the one positional argument (A-9)."""
    with pytest.raises(TypeError):
        add_streamlevel(_tributary(coastal=[True] * 5), "coastal")


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _tributary(stream_level=[0, 0, 0, 0, 0])
    before = net.copy()
    add_streamlevel(net)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_streamlevel, "add_streamlevel").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_streamlevel))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def basins(draw, selves=True):
    """Draw level paths, each a chain of flowlines draining to a later level path.

    A level path's last flowline either joins a row of a later level path, so
    its ``toid`` is that row's id, or ends: with a ``dn_levelpath`` that is
    outside the table, missing, or (when ``selves``) its own level path. When
    ``selves``, the flowlines partway along a level path that ends may also have
    a ``dn_levelpath`` that is outside the table or missing, so a terminal level
    path can have several terminal rows.
    """
    k = draw(st.integers(1, 6))
    names = [
        str(v)
        for v in draw(st.lists(st.integers(1, 50), min_size=k, max_size=k, unique=True))
    ]
    sizes = draw(st.lists(st.integers(1, 3), min_size=k, max_size=k))
    numbers = draw(
        st.lists(
            st.integers(100, 999),
            min_size=sum(sizes),
            max_size=sum(sizes),
            unique=True,
        )
    )
    ids = [str(v) for v in numbers]
    rows_of, at = [], 0
    for size in sizes:
        rows_of.append(ids[at : at + size])
        at += size
    ends = ["outside", "missing", *(["self"] if selves else [])]

    rows = []
    for i in range(k):
        own = names[i]
        flowlines = rows_of[i]
        joins = draw(st.sampled_from([*range(i + 1, k), None]))
        for j, id_ in enumerate(flowlines[:-1]):
            partway = own
            if joins is None and selves:
                partway = draw(st.sampled_from([own, "0", None]))
            rows.append((id_, flowlines[j + 1], own, partway))
        last = flowlines[-1]
        if joins is not None:
            rows.append(
                (last, draw(st.sampled_from(rows_of[joins])), own, names[joins])
            )
            continue
        end = draw(st.sampled_from(ends))
        dn = {"outside": "0", "missing": None, "self": own}[end]
        rows.append((last, "", own, dn))

    order = draw(st.permutations(range(len(rows))))
    net = pd.DataFrame(
        [rows[o] for o in order],
        columns=["id", "toid", "levelpath", "dn_levelpath"],
    )
    net["coastal"] = draw(st.lists(st.booleans(), min_size=len(net), max_size=len(net)))

    return net


def _reference(net, coastal=False):
    """Return {levelpath: stream level} by recursion on the Definition.

    With ``coastal``, a terminal level path whose rows read disagree raises
    ``ValueError`` carrying the level paths, in the order of their first rows,
    and the ids of the flowlines read on them, in the order of their first rows.
    """
    paths = set(net["levelpath"])
    down, terminal_rows, flags = {}, {}, {}
    terminal_ids, all_ids = {}, {}
    for id_, lp, dn, flag in zip(
        net["id"], net["levelpath"], net["dn_levelpath"], net["coastal"], strict=True
    ):
        flags.setdefault(lp, []).append(bool(flag))
        all_ids.setdefault(lp, []).append(id_)
        if dn is None or dn not in paths:
            terminal_rows.setdefault(lp, []).append(bool(flag))
            terminal_ids.setdefault(lp, []).append(id_)
        elif dn != lp:
            down[lp] = dn
    memo = {}

    def read_by(lp):
        return terminal_rows.get(lp) or flags[lp]

    if coastal:
        mixed = [
            lp
            for lp in dict.fromkeys(net["levelpath"])
            if lp not in down and len(set(read_by(lp))) > 1
        ]
        if mixed:
            read = {id_ for lp in mixed for id_ in terminal_ids.get(lp) or all_ids[lp]}
            rows = [i for i in dict.fromkeys(net["id"]) if i in read]
            raise ValueError(mixed, rows)

    def level(lp):
        if lp not in memo:
            if lp in down:
                memo[lp] = level(down[lp]) + 1
            elif not coastal:
                memo[lp] = 1
            else:
                memo[lp] = 1 if any(read_by(lp)) else 4
        return memo[lp]

    return {lp: level(lp) for lp in paths}


def _outcome(net, by, **kwargs):
    """Return ``by(add_streamlevel(net))``, or the text of the stop it raised."""
    try:
        return by(add_streamlevel(net, **kwargs))
    except HydroloomError as err:
        return str(err)


def _by_levelpath(out):
    return dict(zip(out["levelpath"], out["stream_level"], strict=True))


def _by_id(out):
    return dict(zip(out["id"], out["stream_level"], strict=True))


def _check_postconditions(net, out, coastal):
    """Assert the Postconditions of add_streamlevel.md on a returned table."""
    assert out["id"].tolist() == net["id"].tolist()
    assert out["stream_level"].dtype == np.int32
    assert (out["stream_level"] >= 1).all()
    assert out.groupby("levelpath")["stream_level"].nunique().eq(1).all()
    values = _by_levelpath(out)
    paths = set(net["levelpath"])
    down = {
        lp: dn
        for lp, dn in zip(net["levelpath"], net["dn_levelpath"], strict=True)
        if dn in paths and dn != lp
    }
    for lp in paths:
        if lp in down:
            assert values[lp] == values[down[lp]] + 1
        elif coastal:
            assert values[lp] in (1, 4)
        else:
            assert values[lp] == 1


@PROPERTY
@given(basins())
def test_matches_the_reference(net):
    """The values are the reference ones, and the Postconditions hold."""
    out = add_streamlevel(net)

    assert _by_levelpath(out) == _reference(net)
    _check_postconditions(net, out, coastal=False)


@PROPERTY
@given(basins())
def test_coastal_matches_the_reference(net):
    """With coastal, the start values follow the rows step 3 reads, or it stops."""
    try:
        reference = _reference(net, coastal=True)
    except ValueError as err:
        with pytest.raises(HydroloomError) as info:
            add_streamlevel(net, coastal="coastal")

        assert str(info.value) == msg(
            "coastal_flag_inconsistent",
            column="coastal",
            levelpaths=", ".join(err.args[0]),
            rows=", ".join(err.args[1]),
        )

        return
    out = add_streamlevel(net, coastal="coastal")

    assert _by_levelpath(out) == reference
    _check_postconditions(net, out, coastal=True)


@PROPERTY
@given(basins(selves=False))
def test_toid_gives_the_same_values_as_dn_levelpath(net):
    """Without dn_levelpath, the toid of each flowline gives the same values."""
    bare = net.drop(columns="dn_levelpath")

    assert _outcome(bare, _by_id) == _outcome(net, _by_id)
    assert _outcome(bare, _by_id, coastal="coastal") == _outcome(
        net, _by_id, coastal="coastal"
    )


@PROPERTY
@given(basins())
def test_input_stream_level_is_replaced_not_read(net):
    """A supplied stream_level does not change the result."""
    junk = net.assign(stream_level=np.arange(len(net)) - 5)
    out = add_streamlevel(junk)

    assert out.columns.tolist() == [*net.columns, "stream_level"]
    assert out["stream_level"].equals(add_streamlevel(net)["stream_level"])


@PROPERTY
@given(basins(), st.randoms(use_true_random=False))
def test_permutation(net, rng):
    """Row-permuted input: every flowline's stream level is equal (D-7)."""
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    assert _by_id(add_streamlevel(net)) == _by_id(add_streamlevel(shuffled))
    try:
        _reference(net, coastal=True)
    except ValueError:
        # The stop names the same level paths; only the order of the listing differs.
        listed = []
        for frame in (net, shuffled):
            with pytest.raises(ValueError) as expected:
                _reference(frame, coastal=True)
            with pytest.raises(HydroloomError) as info:
                add_streamlevel(frame, coastal="coastal")

            assert str(info.value) == msg(
                "coastal_flag_inconsistent",
                column="coastal",
                levelpaths=", ".join(expected.value.args[0]),
                rows=", ".join(expected.value.args[1]),
            )
            listed.append(set(expected.value.args[0]))

        assert listed[0] == listed[1]

        return
    assert _by_id(add_streamlevel(net, coastal="coastal")) == _by_id(
        add_streamlevel(shuffled, coastal="coastal")
    )
