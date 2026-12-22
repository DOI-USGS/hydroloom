"""add_levelpaths: the level_paths kernel, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the full text of each naming stop (the harness matches ``{rows}`` as a
wildcard), the kernel's Signature tie rules on small graphs, the names the
function returns, and the Postconditions of add_levelpaths.md as properties
against a reference written from the Definition alone.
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
from hydroloom import add_levelpaths
from hydroloom._kernels import csr
from hydroloom._kernels.sequential import level_paths
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


# Kernel --------------------------------------------------------------------


def _upstream(down):
    """Build the upstream CSR of a forest from each position's downstream one."""
    down = np.asarray(down, dtype=np.int64)
    n = len(down)
    inside = down >= 0
    indptr, indices, _ = csr.from_edges(
        down[inside], np.flatnonzero(inside).astype(np.int64), n, np.zeros(n, np.int64)
    )

    return indptr, indices


def _outlets(down, priority, weight, rank, *, reverse=False):
    indptr, indices = _upstream(down)
    if reverse:
        # Order within a range does not bind.
        ranges = zip(indptr[:-1], indptr[1:], strict=True)
        indices = np.concatenate([indices[lo:hi][::-1] for lo, hi in ranges])

    return level_paths(
        indptr,
        indices,
        np.asarray(priority, dtype=np.int64),
        np.asarray(weight, dtype=np.float64),
        np.asarray(rank, dtype=np.int64),
    ).tolist()


def test_kernel_priority_beats_weight():
    """The smaller priority continues the river, whatever the weights."""
    assert _outlets([2, 2, -1], [2, 1, 3], [9, 1, 0], [0, 1, 2]) == [0, 2, 2]


def test_kernel_weight_beats_rank():
    """Within a priority the larger weight continues."""
    assert _outlets([2, 2, -1], [1, 1, 1], [1, 5, 0], [0, 1, 2]) == [0, 2, 2]


def test_kernel_rank_breaks_a_full_tie():
    """On equal priority and weight the smaller id_rank continues."""
    assert _outlets([2, 2, -1], [1, 1, 1], [3, 3, 0], [1, 0, 2]) == [0, 2, 2]
    assert _outlets([2, 2, -1], [1, 1, 1], [3, 3, 0], [0, 1, 2]) == [2, 1, 2]


def test_kernel_weights_compare_exactly():
    """A difference in the last bit decides; there is no tolerance."""
    heavier = np.nextafter(1.0, 2.0)

    assert _outlets([2, 2, -1], [1, 1, 1], [1.0, heavier, 0], [0, 1, 2]) == [0, 2, 2]


def test_kernel_every_position_has_an_outlet():
    """A terminal is its own outlet; a chain shares its last position."""
    out = _outlets([1, 2, -1, -1], [3, 3, 3, 3], [0, 0, 0, 0], [0, 1, 2, 3])

    assert out == [2, 2, 2, 3]


def test_kernel_empty():
    """No positions give an empty int64 result."""
    empty = np.zeros(0, dtype=np.int64)
    out = level_paths(np.zeros(1, dtype=np.int64), empty, empty, np.zeros(0), empty)

    assert out.dtype == np.int64
    assert out.tolist() == []


def test_kernel_cycle_terminates():
    """A cycle, which no start reaches, leaves each position its own outlet."""
    assert _outlets([1, 0], [1, 1], [0, 0], [0, 1]) == [0, 1]


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    down = [*range(1, n), -1]

    assert set(_outlets(down, [1] * n, [0] * n, range(n))) == {n - 1}


@st.composite
def forests(draw):
    """Draw a forest on up to ten positions, each key from a small set."""
    n = draw(st.integers(1, 10))
    down = [draw(st.sampled_from([-1, *range(i + 1, n)])) for i in range(n)]
    priority = draw(st.lists(st.integers(1, 3), min_size=n, max_size=n))
    weight = draw(st.lists(st.sampled_from([0.0, 1.0, 2.0]), min_size=n, max_size=n))
    rank = draw(st.permutations(list(range(n))))

    return down, priority, weight, list(rank)


def _brute_force(down, priority, weight, rank):
    """Return the outlets from the Signature's tie rule, one confluence at a time."""
    members = defaultdict(list)
    for j, d in enumerate(down):
        if d >= 0:
            members[d].append(j)
    main = {
        i: min(js, key=lambda j: (priority[j], -weight[j], rank[j]))
        for i, js in members.items()
    }
    out = []
    for start in range(len(down)):
        k = start
        while down[k] >= 0 and main[down[k]] == k:
            k = down[k]
        out.append(k)

    return out


@PROPERTY
@given(forests())
def test_kernel_matches_brute_force(forest):
    """The kernel's outlets are the brute-force ones, whatever the range order."""
    down, priority, weight, rank = forest
    expected = _brute_force(down, priority, weight, rank)

    assert _outlets(down, priority, weight, rank) == expected
    assert _outlets(down, priority, weight, rank, reverse=True) == expected


# Stops ---------------------------------------------------------------------


def _net(ids, toids, names=None, weights=None, **columns):
    n = len(ids)
    data = {
        "id": ids,
        "toid": toids,
        "name": ["a"] * n if names is None else names,
        "weight": [1.0] * n if weights is None else weights,
    }
    data.update(columns)

    return pd.DataFrame(data)


def test_weight_missing_names_in_first_row_order():
    """Flowlines with no weight are named once each, in first-row order."""
    net = _net(["9", "8", "7"], ["8", "7", ""], weights=[np.nan, 1.0, np.nan])
    text = msg("weight_missing", column="weight", rows="9, 7")

    with pytest.raises(HydroloomError) as info:
        add_levelpaths(net, "name", "weight")

    assert str(info.value) == text


def test_weight_missing_names_the_column_as_called():
    """The stop gives the weight column as the caller named it."""
    net = _net(["1", "2"], ["2", ""]).rename(columns={"weight": "ArbolateSu"})
    net.loc[0, "ArbolateSu"] = np.nan
    text = msg("weight_missing", column="ArbolateSu", rows="1")

    with pytest.raises(HydroloomError) as info:
        add_levelpaths(net, "name", "ArbolateSu")

    assert str(info.value) == text


def test_weight_missing_raised_where_no_confluence():
    """The stop is raised whether or not the weight would decide (S-6)."""
    net = _net(["1"], [""], weights=[np.nan])

    with pytest.raises(HydroloomError):
        add_levelpaths(net, "name", "weight")


def test_missing_name_is_not_an_error():
    """A missing name reads as no name; it raises nothing."""
    net = _net(["1", "2"], ["2", ""], names=[None, None])

    assert len(add_levelpaths(net, "name", "weight")) == 2


@pytest.mark.parametrize("args", [("missing", "weight"), ("name", "missing")])
def test_attribute_not_a_column(args):
    """An attribute that is no column raises KeyError carrying it (B-2)."""
    net = _net(["1", "2"], ["2", ""])

    with pytest.raises(KeyError) as info:
        add_levelpaths(net, *args)

    assert info.value.args == ("missing",)


def test_no_topology_needs_topo():
    """An id with no topology raises the topo guidance (Preconditions)."""
    net = pd.DataFrame({"id": [1, 2], "name": ["a", "b"], "weight": [1.0, 2.0]})
    text = msg("needs_topo", function="add_levelpaths", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_levelpaths(net, "name", "weight")


def _flownetwork(divergence):
    """Build 1 splitting to 2 and 3, which rejoin at 4; divergence of ids 1 to 4."""
    return pd.DataFrame(
        {
            "id": ["1", "1", "2", "3", "4"],
            "toid": ["2", "3", "4", "4", ""],
            "name": ["x"] * 5,
            "weight": [1.0] * 5,
            "divergence": [divergence[i] for i in (0, 0, 1, 2, 3)],
        }
    )


def test_flownetwork_keeps_the_main_connection():
    """One row per flowline comes back, ids unique."""
    out = add_levelpaths(_flownetwork([0, 1, 2, 0]), "name", "weight")

    assert len(out) == 4
    assert out["id"].is_unique


def test_flownetwork_without_divergence():
    """A repeated id without divergence stops (divergence_required)."""
    net = _flownetwork([0, 1, 2, 0]).drop(columns="divergence")

    with pytest.raises(HydroloomError) as info:
        add_levelpaths(net, "name", "weight")

    assert str(info.value) == msg("divergence_required", function="add_levelpaths")


@pytest.mark.parametrize("divergence", [[0, 2, 2, 0], [0, 0, 1, 0]])
def test_flownetwork_coding_invalid_names_downstream(divergence):
    """No main path, or two, at a split stops naming the downstream flowlines."""
    net = _flownetwork(divergence)

    with pytest.raises(HydroloomError) as info:
        add_levelpaths(net, "name", "weight")

    assert str(info.value) == msg("divergence_coding_invalid", rows="2, 3")


def test_flownetwork_lone_minor_warns_once():
    """A lone connection into a flowline coded 2 is kept, with one warning."""
    net = pd.DataFrame(
        {
            "id": ["1", "1", "2", "3", "5", "6"],
            "toid": ["2", "3", "", "", "6", ""],
            "name": ["x"] * 6,
            "weight": [1.0] * 6,
            "divergence": [0, 0, 1, 2, 0, 2],
        }
    )

    with pytest.warns(HydroloomWarning) as record:
        out = add_levelpaths(net, "name", "weight")

    texts = [str(w.message) for w in record]
    assert texts.count(msg("divergence_minor_only_path", rows="6")) == 1
    assert len(out) == 5


def test_node_table_converted_with_add_toids():
    """A node table is converted; the topology columns come back."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, 30],
            "tonode": [30, 30, 40],
            "divergence": [0, 0, 0],
            "name": ["a", "b", "a"],
            "weight": [1.0, 5.0, 9.0],
        }
    )
    out = add_levelpaths(net, "name", "weight")

    assert "toid" in out.columns
    assert out["levelpath_outlet_id"].map(type).eq(str).all()
    assert out["topo_sort"].dtype == np.int32


def test_node_table_without_divergence():
    """The conversion raises what add_toids raises."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "fromnode": [10, 20],
            "tonode": [20, 30],
            "name": ["a", "b"],
            "weight": [1.0, 5.0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        add_levelpaths(net, "name", "weight")

    assert str(info.value) == msg("divergence_required", function="add_toids")


# Interface -----------------------------------------------------------------


def test_returns_input_names_and_replaces_levelpath():
    """The input's names come back; a supplied level path column is replaced."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2, 3],
            "ToCOMID": [3, 3, 0],
            "Hydroseq": [3.0, 2.0, 1.0],
            "ArbolateSu": [1.0, 5.0, 9.0],
            "GNIS_ID": ["A", "B", "A"],
            "LevelPathI": [9, 9, 9],
        }
    )
    out = add_levelpaths(net, "GNIS_ID", "ArbolateSu")

    assert out["COMID"].tolist() == ["1", "2", "3"]
    assert out["LevelPathI"].map(type).eq(str).all()
    assert out["Hydroseq"].dtype == np.int32
    assert "levelpath" not in out.columns
    assert "levelpath_outlet_id" in out.columns


def test_levelpath_is_the_decimal_string_of_a_float_topo_sort():
    """A float topo_sort gives 250010365, never 250010365.0 (Signature)."""
    net = _net(["1", "2"], ["2", ""], topo_sort=[250010366.0, 250010365.0])
    out = add_levelpaths(net, "name", "weight")

    assert out["levelpath"].map(lambda v: v.isdecimal()).all()


def test_rows_in_input_order():
    """The rows come back in input order, not in topo_sort order (D-14)."""
    net = _net(["3", "1", "2"], ["", "2", "3"])
    out = add_levelpaths(net, "name", "weight")

    assert out["id"].tolist() == ["3", "1", "2"]


def test_computed_columns_appended_in_order():
    """Missing columns are appended: levelpath_outlet_id, topo_sort, levelpath."""
    out = add_levelpaths(_net(["1", "2"], ["2", ""]), "name", "weight")

    assert out.columns.tolist() == [
        "id",
        "toid",
        "name",
        "weight",
        "levelpath_outlet_id",
        "topo_sort",
        "levelpath",
    ]
    assert out["topo_sort"].dtype == np.int32


def test_override_factor():
    """The keyword changes the level paths where the weight outweighs the name."""
    net = _net(["1", "2", "3"], ["3", "3", ""], ["a", "b", "a"], [1.0, 5.0, 9.0])

    default = add_levelpaths(net, "name", "weight")
    factor = add_levelpaths(net, "name", "weight", override_factor=2)

    assert default["levelpath"].tolist() != factor["levelpath"].tolist()


def test_override_factor_is_keyword_only():
    """The factor is not accepted by position (A-9)."""
    net = _net(["1", "2"], ["2", ""])

    with pytest.raises(TypeError):
        add_levelpaths(net, "name", "weight", 2)


def test_zero_rows_typed():
    """Zero rows return zero rows with the three columns typed (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "name": pd.Series([], dtype=object),
            "weight": pd.Series([], dtype=np.float64),
        }
    )
    out = add_levelpaths(net, "name", "weight")

    assert len(out) == 0
    assert out["levelpath_outlet_id"].dtype == object
    assert out["topo_sort"].dtype == np.int32
    assert out["levelpath"].dtype == object


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame, its geometry last."""
    net = gpd.GeoDataFrame(
        _net(["1", "2"], ["2", ""]), geometry=[Point(0, 0), Point(1, 0)]
    )
    out = add_levelpaths(net, "name", "weight")

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns[-1] == "geometry"
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_status_argument():
    """Python takes no ``status`` argument (Signature, B-5)."""
    with pytest.raises(TypeError):
        add_levelpaths(_net(["1"], [""]), "name", "weight", status=True)


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _net(["1", "2", "3"], ["3", "3", ""], ["a", "b", "a"], [1.0, 5.0, 9.0])
    before = net.copy()
    add_levelpaths(net, "name", "weight", override_factor=2)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_levelpaths, "add_levelpaths").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_levelpaths))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Draw a dendritic table: each flowline drains to a later one, or out."""
    n = draw(st.integers(1, 10))
    numbers = draw(st.lists(st.integers(1, 120), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    toids = [draw(st.sampled_from([*ids[i + 1 :], ""])) for i in range(n)]
    names = draw(
        st.lists(
            st.sampled_from(["a", "b", "c", "", " ", "-1", -1, None]),
            min_size=n,
            max_size=n,
        )
    )
    weights = draw(
        st.lists(st.sampled_from([0.0, 1.0, 2.0, 3.0]), min_size=n, max_size=n)
    )
    factor = draw(st.sampled_from([None, 1.5, 2.0]))
    extra = {}
    if draw(st.booleans()):
        # A supplied topo_sort decreases downstream, as NHDPlus Hydroseq does.
        sequence = draw(
            st.lists(st.integers(1, 10**6), min_size=n, max_size=n, unique=True)
        )
        values = sorted(sequence, reverse=True)
        extra["topo_sort"] = (
            [float(v) for v in values] if draw(st.booleans()) else values
        )

    return _net(ids, toids, names, weights, **extra), factor


@st.composite
def flownetworks(draw):
    """Draw a dendritic table and a flownetwork whose main paths are that table.

    Some headwaters are coded 2 (minor); some flowlines gain a second row into
    one of them, a later flowline, so the minor connection is the one dropped.
    """
    net, factor = draw(networks())
    ids = net["id"].tolist()
    toids = net["toid"].tolist()
    heads = [i for i in range(1, len(ids)) if ids[i] not in set(toids)]
    minor = sorted(set(draw(st.lists(st.sampled_from(heads))))) if heads else []
    rows = []
    for i in range(len(ids)):
        row = net.iloc[i].to_dict()
        row["divergence"] = 2 if i in minor else 0
        rows.append(row)
        later = [k for k in minor if k > i]
        if later and draw(st.booleans()):
            rows.append({**row, "toid": ids[draw(st.sampled_from(later))]})

    return pd.DataFrame(rows), net, factor


def _reference(net, factor):
    """Return the outlet of each flowline from the Definition: name, weight, id."""
    ids = net["id"].tolist()
    toid = dict(zip(ids, net["toid"], strict=True))
    name = {
        i: None if pd.isna(v) or v in ("", " ", "-1", -1) else v
        for i, v in zip(ids, net["name"], strict=True)
    }
    weight = dict(zip(ids, net["weight"], strict=True))

    def tier(i):
        if name[i] is None:
            return 3
        return 1 if toid[i] in name and name[toid[i]] == name[i] else 2

    def key(j):
        w = weight[j] * factor if factor is not None and tier(j) == 1 else weight[j]
        return (1 if factor is not None else tier(j), -w, j)

    members = defaultdict(list)
    for i in ids:
        if toid[i] in name:
            members[toid[i]].append(i)
    main = {i: min(js, key=key) for i, js in members.items()}

    def outlet(i):
        while toid[i] in name and main[toid[i]] == i:
            i = toid[i]
        return i

    return {i: outlet(i) for i in ids}


def _check_postconditions(out):
    """Assert the level path Postconditions directly on a returned table."""
    ids = out["id"].tolist()
    toid = dict(zip(ids, out["toid"], strict=True))
    path = dict(zip(ids, out["levelpath"], strict=True))
    outlet = dict(zip(ids, out["levelpath_outlet_id"], strict=True))
    topo = dict(zip(ids, out["topo_sort"], strict=True))
    upstream = defaultdict(list)
    for i in ids:
        if toid[i] in path:
            upstream[toid[i]].append(i)

    for i in ids:
        bottom = outlet[i]
        # The outlet is on the path, ends it, and carries the path's topo_sort.
        assert path[bottom] == path[i]
        assert path[i] == str(int(topo[bottom]))
        assert toid[bottom] not in path or path[toid[bottom]] != path[bottom]
        # Downstream from the flowline, along its path, reaches the outlet.
        j = i
        while j != bottom:
            assert path[j] == path[i]
            j = toid[j]
        if toid[i] not in path:
            assert outlet[i] == i
    # At a confluence exactly one upstream flowline continues the path.
    for down, above in upstream.items():
        assert sum(path[j] == path[down] for j in above) == 1


@PROPERTY
@given(networks())
def test_outlets_follow_the_tie_rule(case):
    """Each flowline's outlet is the reference one (Postconditions)."""
    net, factor = case
    out = add_levelpaths(net, "name", "weight", override_factor=factor)
    expected = _reference(net, factor)
    topo = dict(zip(out["id"], out["topo_sort"], strict=True))
    found = dict(zip(out["id"], out["levelpath_outlet_id"], strict=True))

    assert out["id"].tolist() == net["id"].tolist()
    assert found == expected
    assert out["levelpath"].tolist() == [str(topo[expected[i]]) for i in out["id"]]
    # Distinct level paths have distinct levelpath values.
    assert out["levelpath"].nunique() == len({expected[i] for i in expected})
    # A supplied topo_sort is carried unchanged.
    if "topo_sort" in net.columns:
        assert out["topo_sort"].tolist() == net["topo_sort"].astype(int).tolist()


@PROPERTY
@given(networks())
def test_outlet_postconditions(case):
    """The outlet, level path and confluence bullets hold on the output."""
    net, factor = case

    _check_postconditions(add_levelpaths(net, "name", "weight", override_factor=factor))


@PROPERTY
@given(flownetworks())
def test_flownetwork_returns_the_main_rows(case):
    """A flowline returns its one row not coded 2; the paths are the main ones."""
    flow, net, factor = case
    out = add_levelpaths(flow, "name", "weight", override_factor=factor)

    assert out["id"].tolist() == net["id"].tolist()
    assert out["toid"].tolist() == net["toid"].tolist()
    assert dict(zip(out["id"], out["levelpath_outlet_id"], strict=True)) == (
        _reference(net, factor)
    )
    _check_postconditions(out)


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_permutation(case, rng):
    """Row-permuted input: every computed value of every flowline is equal (D-7)."""
    net, factor = case
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)
    columns = ["levelpath_outlet_id", "topo_sort", "levelpath"]

    a = add_levelpaths(net, "name", "weight", override_factor=factor)
    b = add_levelpaths(shuffled, "name", "weight", override_factor=factor)

    pd.testing.assert_frame_equal(
        a.set_index("id")[columns].sort_index(),
        b.set_index("id")[columns].sort_index(),
    )
