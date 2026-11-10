"""add_pfafstetter: the pfafstetter kernel, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the full text of the naming stops (the harness matches ``{rows}`` as a
wildcard), the kernel's Signature tie rules on small graphs, the names and
types the function returns, and the Postconditions of add_pfafstetter.md as
properties against a reference written from the Definition alone.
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
from hydroloom import add_levelpaths, add_pfafstetter
from hydroloom._kernels import csr
from hydroloom._kernels.sequential import pfafstetter
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


# Kernel --------------------------------------------------------------------


def _codes(down, topo, area, rank, *, outlet=None, level=1, reverse=False):
    """Run the kernel on a forest given by each position's downstream position."""
    down = np.asarray(down, dtype=np.int64)
    n = len(down)
    inside = down >= 0
    indptr, indices, _ = csr.from_edges(
        down[inside], np.flatnonzero(inside).astype(np.int64), n, np.zeros(n, np.int64)
    )
    if reverse:
        # Order within a range does not bind.
        ranges = zip(indptr[:-1], indptr[1:], strict=True)
        indices = np.concatenate([indices[lo:hi][::-1] for lo, hi in ranges])
    if outlet is None:
        outlet = np.arange(n)

    return pfafstetter(
        indptr,
        indices,
        np.asarray(outlet, dtype=np.int64),
        np.asarray(topo, dtype=np.int64),
        np.asarray(area, dtype=np.float64),
        np.asarray(rank, dtype=np.int64),
        level,
    )


def test_kernel_fifth_tributary_by_rank():
    """Equal areas: the four smallest id_rank split the unit, upstream by topo_sort."""
    down = [-1, 0, 0, 0, 0, 0]
    topo = [1, 2, 3, 4, 5, 6]
    area = [9, 1, 1, 1, 1, 1]
    rank = [0, 5, 4, 3, 2, 1]
    expected = [[1], [1], [2], [4], [6], [8]]

    assert _codes(down, topo, area, rank).tolist() == expected
    assert _codes(down, topo, area, rank, reverse=True).tolist() == expected


def test_kernel_areas_compare_exactly():
    """A difference in the last bit decides which tributary is chosen."""
    bigger = np.nextafter(1.0, 2.0)
    down = [-1, 0, 0, 0, 0, 0]
    topo = [1, 2, 3, 4, 5, 6]
    rank = [0, 1, 2, 3, 4, 5]
    area = [9, bigger, 1, 1, 1, 1]

    # Position 1 has the largest area, so position 5, last by rank, is left out.
    assert _codes(down, topo, area, rank).tolist() == [[1], [2], [4], [6], [8], [1]]


def test_kernel_tributaries_of_one_flowline_by_own_topo_sort():
    """Tributaries entering one flowline are numbered by their own topo_sort."""
    down = [-1, 0, 0]
    # Position 2 has the smaller topo_sort, though the larger id_rank.
    out = _codes(down, [1, 3, 2], [9, 5, 5], [0, 1, 2]).tolist()

    assert out == [[1], [4], [2]]


def test_kernel_no_tributary_takes_digit_one_at_each_level():
    """A unit with no tributary is not split: 1, 11, 111."""
    down = [-1, 0, 1]
    out = _codes(down, [1, 2, 3], [3, 2, 1], [0, 1, 2], outlet=[0, 0, 0], level=3)

    assert out.tolist() == [[1, 11, 111]] * 3


def test_kernel_each_terminal_is_coded_on_its_own():
    """Two terminals give the same codes in each basin."""
    down = [-1, 0, -1, 2]
    out = _codes(
        down, [1, 2, 1, 2], [2, 1, 2, 1], [0, 1, 2, 3], outlet=[0, 0, 2, 2], level=2
    )

    assert out.tolist() == [[1, 11], [1, 11], [1, 11], [1, 11]]


def test_kernel_unchosen_tributary_takes_the_codes_downstream():
    """A tributary left out, and everything upstream of it, takes the code it enters."""
    down = [-1, 0, 0, 0, 0, 0, 5]
    topo = [1, 2, 3, 4, 5, 6, 7]
    area = [9, 1, 5, 5, 5, 5, 1]
    rank = [0, 1, 2, 3, 4, 5, 6]
    out = _codes(down, topo, area, rank, outlet=[0, 1, 2, 3, 4, 5, 5]).tolist()

    assert out[1] == out[0] == [1]
    assert out[6] == out[5] == [8]


def test_kernel_dtype_shape_and_empty():
    """The result is int64, n by max_level; no positions give no rows."""
    out = _codes([-1, 0], [1, 2], [2, 1], [0, 1], level=3)
    empty = np.zeros(0, dtype=np.int64)
    none = pfafstetter(
        np.zeros(1, dtype=np.int64), empty, empty, empty, np.zeros(0), empty, 2
    )

    assert out.dtype == np.int64
    assert out.shape == (2, 3)
    assert none.shape == (0, 2)
    assert none.dtype == np.int64


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    down = [-1, *range(n - 1)]
    out = _codes(
        down, range(1, n + 1), np.ones(n), range(n), outlet=np.zeros(n), level=2
    )

    assert set(map(tuple, out.tolist())) == {(1, 11)}


# Stops ---------------------------------------------------------------------


def _leveled(**columns):
    """Build a chain 3 -> 2 -> 1 with a tributary 4 into 2, level paths first."""
    data = {
        "id": ["1", "2", "3", "4"],
        "toid": ["", "1", "2", "2"],
        "topo_sort": [1, 2, 3, 4],
        "levelpath": ["1", "1", "1", "4"],
        "total_da_sqkm": [10.0, 9.0, 5.0, 3.0],
    }
    data.update(columns)

    return pd.DataFrame(data)


def test_missing_value_names_the_flowlines_once_in_first_row_order():
    """The first column with a gap is named, its flowlines by id in row order."""
    net = pd.DataFrame(
        {
            "id": ["9", "8", "7", "9"],
            "toid": ["8", "7", "", "7"],
            "topo_sort": [3, 2, 1, 3],
            "levelpath": ["1"] * 4,
            "total_da_sqkm": [np.nan, 1.0, np.nan, 2.0],
        }
    )
    net = net.iloc[:3]
    text = msg("pfafstetter_value_missing", column="total_da_sqkm", rows="9, 7")

    with pytest.raises(HydroloomError) as info:
        add_pfafstetter(net)

    assert str(info.value) == text


def test_missing_value_column_order_and_input_name():
    """topo_sort is named before total_da_sqkm, as the caller gave it."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2],
            "ToCOMID": [0, 1],
            "Hydroseq": [np.nan, 2.0],
            "LevelPathI": [1, 1],
            "TotDASqKM": [np.nan, 1.0],
        }
    )
    text = msg("pfafstetter_value_missing", column="Hydroseq", rows="1")

    with pytest.raises(HydroloomError) as info:
        add_pfafstetter(net)

    assert str(info.value) == text


def test_missing_levelpath_is_named():
    """A missing levelpath stops, whether or not it would be read."""
    net = _leveled(levelpath=["1", "1", None, "4"])
    text = msg("pfafstetter_value_missing", column="levelpath", rows="3")

    with pytest.raises(HydroloomError) as info:
        add_pfafstetter(net)

    assert str(info.value) == text


def test_missing_value_raised_where_nothing_is_read():
    """One flowline with no area stops, though no tributary exists (S-6)."""
    net = pd.DataFrame(
        {
            "id": ["1"],
            "toid": [""],
            "topo_sort": [1],
            "levelpath": ["1"],
            "total_da_sqkm": [np.nan],
        }
    )

    with pytest.raises(HydroloomError):
        add_pfafstetter(net)


def test_drainage_area_required():
    """A table without total_da_sqkm stops with its remedy."""
    with pytest.raises(HydroloomError) as info:
        add_pfafstetter(_leveled().drop(columns="total_da_sqkm"))

    assert str(info.value) == msg("drainage_area_required")


@pytest.mark.parametrize(
    "value", [0, -1, 1.5, 2.0, True, False, "2", None, np.nan, [2], (1,)]
)
def test_max_level_invalid(value):
    """Only a whole number of at least 1 is a level count."""
    with pytest.raises(HydroloomError) as info:
        add_pfafstetter(_leveled(), max_level=value)

    assert str(info.value) == msg("max_level_invalid")


def test_max_level_accepts_a_numpy_integer():
    """A NumPy integer is a whole number."""
    out = add_pfafstetter(_leveled(), max_level=np.int64(1))

    assert out["pf_level_1"].tolist() == [1.0, 1.0, 3.0, 2.0]


@pytest.mark.parametrize("drop", ["topo_sort", "levelpath"])
def test_needs_leveled_without_the_pair(drop):
    """A table without topo_sort or levelpath stops with the guidance."""
    text = msg(
        "needs_leveled",
        function="add_pfafstetter",
        columns="topo_sort, levelpath",
        missing=drop,
    )

    with pytest.raises(RepresentationError) as info:
        add_pfafstetter(_leveled().drop(columns=drop))

    assert str(info.value) == text


def test_needs_leveled_hy_and_flownetwork():
    """Both columns present: no toid takes needs_topo, a flownetwork needs_one_row_per_id."""
    bare = _leveled().drop(columns="toid")
    flow = _leveled()
    flow = pd.concat([flow, flow.iloc[[3]].assign(toid="1")], ignore_index=True)

    with pytest.raises(RepresentationError) as info:
        add_pfafstetter(bare)
    assert str(info.value) == msg("needs_topo", function="add_pfafstetter")

    with pytest.raises(RepresentationError) as info:
        add_pfafstetter(flow)
    assert str(info.value) == msg("needs_one_row_per_id", function="add_pfafstetter")


def test_needs_leveled_node_without_the_pair():
    """A node table without the pair stops before the conversion."""
    node = pd.DataFrame({"id": [1, 2], "fromnode": [1, 2], "tonode": [2, 3]})

    with pytest.raises(RepresentationError) as info:
        add_pfafstetter(node)

    assert str(info.value) == msg(
        "needs_leveled",
        function="add_pfafstetter",
        columns="topo_sort, levelpath",
        missing="topo_sort, levelpath",
    )


def test_no_id_column():
    """A table with no id raises what as_hy raises."""
    with pytest.raises(RepresentationError):
        add_pfafstetter(pd.DataFrame({"x": [1]}))


# Interface -----------------------------------------------------------------


def test_node_table_is_converted_and_returns_no_toid():
    """A node table is read through add_toids; its columns come back, no toid."""
    node = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, 30],
            "tonode": [30, 30, 40],
            "divergence": [0, 0, 0],
            "topo_sort": [2, 3, 1],
            "levelpath": [1, 3, 1],
            "total_da_sqkm": [5.0, 3.0, 9.0],
        }
    )
    out = add_pfafstetter(node, max_level=1)

    assert "toid" not in out.columns
    assert out["id"].tolist() == ["1", "2", "3"]
    assert out["pf_level_1"].tolist() == [3.0, 2.0, 1.0]
    assert out.columns.tolist()[-1] == "pf_level_1"


def test_returns_input_names_and_types():
    """The input's names come back; the codes are float64, never missing."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2, 3, 4],
            "ToCOMID": [0, 1, 2, 2],
            "Hydroseq": [1, 2, 3, 4],
            "LevelPathI": [1, 1, 1, 4],
            "TotDASqKM": [10.0, 9.0, 5.0, 3.0],
        }
    )
    out = add_pfafstetter(net)

    assert out.columns.tolist() == [*net.columns, "pf_level_1", "pf_level_2"]
    assert out["COMID"].tolist() == ["1", "2", "3", "4"]
    assert out["pf_level_1"].dtype == np.float64
    assert out["pf_level_2"].dtype == np.float64
    assert not out[["pf_level_1", "pf_level_2"]].isna().any().any()


def test_input_code_columns_are_replaced_or_carried():
    """pf_level_1 is replaced in place; pf_level_3 above max_level is unchanged."""
    net = _leveled(pf_level_1=[9, 9, 9, 9], pf_level_3=[999, 999, 999, 999])
    out = add_pfafstetter(net, max_level=2)

    assert out.columns.tolist() == [
        "id",
        "toid",
        "topo_sort",
        "levelpath",
        "total_da_sqkm",
        "pf_level_1",
        "pf_level_3",
        "pf_level_2",
    ]
    assert out["pf_level_1"].tolist() == [1.0, 1.0, 3.0, 2.0]
    assert out["pf_level_3"].tolist() == [999] * 4


def test_rows_in_input_order():
    """The rows come back in input order, not in topo_sort order (D-14)."""
    net = _leveled().iloc[[3, 1, 0, 2]].reset_index(drop=True)
    out = add_pfafstetter(net)

    assert out["id"].tolist() == ["4", "2", "1", "3"]
    assert out["pf_level_1"].tolist() == [2.0, 1.0, 1.0, 3.0]


def test_levels_do_not_depend_on_max_level():
    """A flowline's level-k code is the same whatever max_level (Definition)."""
    one = add_pfafstetter(_leveled(), max_level=1)
    two = add_pfafstetter(_leveled(), max_level=2)

    assert one["pf_level_1"].tolist() == two["pf_level_1"].tolist()


def test_max_level_is_keyword_only():
    """The level count is not accepted by position (A-9)."""
    with pytest.raises(TypeError):
        add_pfafstetter(_leveled(), 2)


def test_no_status_argument():
    """Python takes no ``status`` argument (Signature, B-5)."""
    with pytest.raises(TypeError):
        add_pfafstetter(_leveled(), status=True)


def test_zero_rows_typed():
    """Zero rows return zero rows with the code columns typed (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "topo_sort": pd.Series([], dtype=np.int32),
            "levelpath": pd.Series([], dtype=object),
            "total_da_sqkm": pd.Series([], dtype=np.float64),
        }
    )
    out = add_pfafstetter(net, max_level=3)

    assert len(out) == 0
    assert out.columns.tolist()[-3:] == ["pf_level_1", "pf_level_2", "pf_level_3"]
    assert (out[["pf_level_1", "pf_level_2", "pf_level_3"]].dtypes == np.float64).all()


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame, its geometry last."""
    net = gpd.GeoDataFrame(_leveled(), geometry=[Point(i, 0) for i in range(4)])
    out = add_pfafstetter(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist()[-3:] == ["pf_level_1", "pf_level_2", "geometry"]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_levelpath_from_add_levelpaths():
    """The pair add_levelpaths returns is read as it stands."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3, 4],
            "toid": [0, 1, 2, 2],
            "name": ["a", "a", "a", "b"],
            "weight": [4.0, 3.0, 2.0, 1.0],
            "total_da_sqkm": [10.0, 9.0, 5.0, 3.0],
        }
    )
    out = add_pfafstetter(add_levelpaths(net, "name", "weight"))

    assert out["pf_level_2"].tolist() == [11.0, 11.0, 31.0, 21.0]


def test_every_flowline_a_terminal_is_its_own_basin():
    """With no connection every flowline is coded 1 and 11 (S-6)."""
    net = pd.DataFrame(
        {
            "id": [30, 4, 100],
            "toid": [0, 0, 0],
            "name": ["a", "b", "c"],
            "total_da_sqkm": [3.0, 2.0, 1.0],
        }
    )
    out = add_pfafstetter(add_levelpaths(net, "name", "total_da_sqkm"))

    assert out["pf_level_1"].tolist() == [1.0] * 3
    assert out["pf_level_2"].tolist() == [11.0] * 3


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _leveled(pf_level_1=[9, 9, 9, 9])
    before = net.copy()
    add_pfafstetter(net)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_pfafstetter, "add_pfafstetter").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_pfafstetter))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def cases(draw):
    """Draw a leveled table of up to sixteen flowlines and a level count.

    Each flowline drains to one of the next three, or out of the table; areas
    come from a small set so that ties occur.
    """
    n = draw(st.integers(1, 16))
    numbers = draw(st.lists(st.integers(1, 120), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    toids = []
    for i in range(n):
        step = draw(st.integers(1, 3))
        out = draw(st.integers(0, 9)) == 0
        toids.append(ids[i + step] if i + step < n and not out else "")
    weights = draw(
        st.lists(st.sampled_from([0.0, 1.0, 2.0, 3.0]), min_size=n, max_size=n)
    )
    areas = draw(st.lists(st.sampled_from([1.0, 2.0, 3.0]), min_size=n, max_size=n))
    base = pd.DataFrame(
        {"id": ids, "toid": toids, "name": ["a"] * n, "weight": weights}
    )
    net = add_levelpaths(base, "name", "weight").drop(columns="name")
    net["total_da_sqkm"] = areas

    return net, draw(st.integers(1, 4))


def _reference(net, max_level):
    """Return each id's codes from the Definition, one unit at a time."""
    ids = net["id"].tolist()
    known = set(ids)
    topo = dict(zip(ids, net["topo_sort"], strict=True))
    path = dict(zip(ids, net["levelpath"], strict=True))
    area = dict(zip(ids, net["total_da_sqkm"], strict=True))
    down = {i: t if t in known else None for i, t in zip(ids, net["toid"], strict=True)}
    up = defaultdict(list)
    for i, d in down.items():
        if d is not None:
            up[d].append(i)
    river_of = defaultdict(set)
    for i in ids:
        river_of[path[i]].add(i)

    code = {i: {} for i in ids}
    basin = set()

    def split(prefix, river, level):
        if level > max_level:
            return
        tributaries = sorted(
            (j for i in river for j in up[i] if path[j] != path[i] and j not in basin),
            key=lambda j: (-area[j], j),
        )[:4]
        tributaries.sort(key=lambda j: (topo[down[j]], topo[j], j))
        if not tributaries:
            for i in river:
                for k in range(level, max_level + 1):
                    code[i][k] = prefix + "1" * (k - level + 1)
            return

        bounds = [topo[down[t]] for t in tributaries]
        parts = defaultdict(set)
        for i in river:
            parts[2 * sum(b < topo[i] for b in bounds) + 1].add(i)
        basins = {}
        for number, t in enumerate(tributaries, start=1):
            basins[2 * number] = river_of[path[t]]
            basin.update(river_of[path[t]])
        for digit, members in {**parts, **basins}.items():
            child = prefix + str(digit)
            for i in members:
                code[i][level] = child
                if digit % 2 == 0:
                    for k in range(1, level):
                        code[i][k] = child[:k]
        for digit, members in {**parts, **basins}.items():
            split(prefix + str(digit), members, level + 1)

    for i in ids:
        if down[i] is None:
            split("", river_of[path[i]], 1)

    def final(i):
        if len(code[i]) < max_level:
            code[i] = {k: v for k, v in final(down[i]).items()}
        return code[i]

    return {i: [int(final(i)[k]) for k in range(1, max_level + 1)] for i in ids}


def _found(out, max_level):
    columns = [f"pf_level_{k}" for k in range(1, max_level + 1)]

    return {
        i: [int(v) for v in row]
        for i, row in zip(out["id"], out[columns].to_numpy(), strict=True)
    }


@PROPERTY
@given(cases())
def test_codes_follow_the_definition(case):
    """The codes are the reference ones, in the input's row order."""
    net, max_level = case
    out = add_pfafstetter(net, max_level=max_level)

    assert out["id"].tolist() == net["id"].tolist()
    assert _found(out, max_level) == _reference(net, max_level)


def _check_splits(net, codes, max_level):
    """Check Postconditions bullet 7 on the output alone.

    A unit is the flowlines of one terminal with one level-(k - 1) code c
    (every flowline at level 0). Its main river is the members on the level
    path of its lowest member. The outlets of the level paths coded 10c + 2,
    4, 6, 8 are the lowest members of each such code. They must run upstream in
    that order, and every tributary of the main river that is not a basin at a
    coarser level (its level-(k - 1) code is c) and was not chosen must rank
    after the chosen ones by area, larger first, then by id.
    """
    ids = net["id"].tolist()
    known = set(ids)
    topo = dict(zip(ids, net["topo_sort"], strict=True))
    path = dict(zip(ids, net["levelpath"], strict=True))
    area = dict(zip(ids, net["total_da_sqkm"], strict=True))
    down = {i: t if t in known else None for i, t in zip(ids, net["toid"], strict=True)}

    def terminal(i):
        while down[i] is not None:
            i = down[i]

        return i

    def code(i, k):
        return codes[i][k - 1] if k > 0 else 0

    for k in range(1, max_level + 1):
        units = defaultdict(list)
        for i in ids:
            units[terminal(i), code(i, k - 1)].append(i)

        for members in units.values():
            inside = set(members)
            bottom = [i for i in members if down[i] not in inside]
            assert len(bottom) == 1
            river = {i for i in members if path[i] == path[bottom[0]]}

            basins = defaultdict(list)
            for i in members:
                if code(i, k) % 10 % 2 == 0:
                    basins[code(i, k)].append(i)
            outlets = []
            for value in sorted(basins):
                part = set(basins[value])
                low = [i for i in part if down[i] not in part]
                assert len(low) == 1
                outlets.append(low[0])

            assert len(outlets) <= 4
            assert all(down[t] in river for t in outlets)
            places = [(topo[down[t]], topo[t]) for t in outlets]
            assert places == sorted(places)

            others = [
                j
                for j in members
                if down[j] in river and path[j] != path[down[j]] and j not in outlets
            ]
            if others:
                assert len(outlets) == 4
                smallest = max((-area[t], t) for t in outlets)
                assert all((-area[j], j) > smallest for j in others)


@PROPERTY
@given(cases())
def test_code_postconditions(case):
    """Digits, prefixes, terminal codes and the split of each unit hold."""
    net, max_level = case
    out = add_pfafstetter(net, max_level=max_level)
    codes = _found(out, max_level)
    ids = set(net["id"])
    toid = dict(zip(net["id"], net["toid"], strict=True))

    _check_splits(net, codes, max_level)

    for i, row in codes.items():
        for k, value in enumerate(row, start=1):
            text = str(value)
            assert len(text) == k
            assert set(text) <= set("123456789")
            if k > 1:
                assert row[k - 2] == value // 10
        if toid[i] not in ids:
            assert row == [int("1" * k) for k in range(1, max_level + 1)]


@PROPERTY
@given(cases())
def test_levels_are_prefixes_of_a_longer_run(case):
    """The level-k code does not depend on max_level (Definition)."""
    net, max_level = case
    short = _found(add_pfafstetter(net, max_level=max_level), max_level)
    long = _found(add_pfafstetter(net, max_level=4), 4)

    assert short == {i: row[:max_level] for i, row in long.items()}


@PROPERTY
@given(cases(), st.randoms(use_true_random=False))
def test_permutation(case, rng):
    """Row-permuted input: the codes of every flowline are equal (D-7)."""
    net, max_level = case
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    a = add_pfafstetter(net, max_level=max_level)
    b = add_pfafstetter(shuffled, max_level=max_level)

    assert _found(a, max_level) == _found(b, max_level)
    assert b["id"].tolist() == shuffled["id"].tolist()
