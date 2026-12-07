"""navigate_connected_paths: the connected_paths kernel, forms, stops, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, each form ``outlets`` takes, the full text
of each stop, the columns and types the function returns, and the
Postconditions of navigate_connected_paths.md as properties against a
reference written from the Definition alone.
"""

from __future__ import annotations

import itertools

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
from hydroloom import navigate_connected_paths
from hydroloom._kernels.walk import connected_paths
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

COLUMNS = ["id_1", "id_2", "network_distance_km", "path"]


def _worked() -> pd.DataFrame:
    """Return the worked example: 1, 2 join 3; 3, 4 join 5; 6 stands alone."""
    return pd.DataFrame(
        {
            "id": [1, 2, 3, 4, 5, 6],
            "toid": [3, 3, 5, 5, 0, 0],
            "length_km": [1.0, 2.0, 3.0, 4.0, 5.0, 6.0],
        }
    )


def _rows(out: pd.DataFrame) -> list[tuple]:
    return list(
        zip(
            out["id_1"],
            out["id_2"],
            out["network_distance_km"],
            out["path"],
            strict=True,
        )
    )


# Kernel --------------------------------------------------------------------


def _csr(down):
    """Return the CSR of a downstream vector, -1 where a node is a terminal."""
    counts = [1 if d >= 0 else 0 for d in down]
    indptr = np.concatenate([[0], np.cumsum(counts)]).astype(np.int64)
    indices = np.asarray([d for d in down if d >= 0], dtype=np.int64)

    return indptr, indices


def _paths(down, starts, left, right):
    indptr, indices = _csr(down)
    keep, ptr, nodes = connected_paths(
        indptr,
        indices,
        np.asarray(starts, dtype=np.int64),
        np.asarray(left, dtype=np.int64),
        np.asarray(right, dtype=np.int64),
    )

    return keep.tolist(), [
        nodes[ptr[i] : ptr[i + 1]].tolist() for i in range(len(ptr) - 1)
    ]


def test_kernel_down_up_and_siblings():
    """A walk up from a terminal, one flowline apart, and a confluence."""
    # Positions 0..5 are the worked example's ids 1..6. The starts are ids 5,
    # 1, 4, 2; the pairs are (5, 1), (5, 4), (1, 2), (4, 2).
    down = [2, 2, 4, 4, -1, -1]
    keep, paths = _paths(down, [4, 0, 3, 1], [0, 0, 1, 2], [1, 2, 3, 3])

    assert keep == [True, True, True, True]
    assert paths == [[4, 2], [4], [], [2]]


def test_kernel_other_terminal_is_dropped():
    """Outlets that reach different terminals have no path."""
    down = [2, 2, 4, 4, -1, -1]
    keep, paths = _paths(down, [0, 5], [0], [1])

    assert keep == [False]
    assert paths == []


def test_kernel_self_pair_is_empty():
    """An outlet with itself meets itself at its outlet."""
    keep, paths = _paths([1, -1], [0], [0], [0])

    assert keep == [True]
    assert paths == [[]]


def test_kernel_dtypes_and_empty():
    """No pair gives empty int64 arrays and a one-element indptr."""
    indptr, indices = _csr([-1])
    empty = np.zeros(0, dtype=np.int64)
    keep, ptr, nodes = connected_paths(
        indptr, indices, np.asarray([0], dtype=np.int64), empty, empty
    )

    assert keep.dtype == np.bool_
    assert ptr.dtype == np.int64
    assert nodes.dtype == np.int64
    assert ptr.tolist() == [0]


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 20_000
    down = [*range(1, n), -1]
    keep, paths = _paths(down, [0, n - 1], [0], [1])

    assert keep == [True]
    assert paths[0] == list(range(1, n))


# Forms of outlets ----------------------------------------------------------


def test_vector_forms_give_the_same_rows():
    """A list, tuple, array, Series, and Index of ids give one result."""
    expected = _rows(navigate_connected_paths(_worked(), [5, 1, 4]))
    forms = [
        (5, 1, 4),
        np.array([5, 1, 4]),
        pd.Series([5, 1, 4]),
        pd.Index([5, 1, 4]),
        ["5", "1", "4"],
    ]

    for form in forms:
        assert _rows(navigate_connected_paths(_worked(), form)) == expected


def test_vector_pair_order_is_combn_order():
    """Pairs follow first appearance: (u1, u2), (u1, u3), (u2, u3)."""
    out = navigate_connected_paths(_worked(), [4, 1, 2])

    assert list(zip(out["id_1"], out["id_2"], strict=True)) == [
        ("4", "1"),
        ("4", "2"),
        ("1", "2"),
    ]


def test_duplicated_outlet_in_a_vector_is_read_once():
    """A repeated value in a vector adds no pair."""
    once = navigate_connected_paths(_worked(), [1, 4])
    twice = navigate_connected_paths(_worked(), [1, 4, 1])

    pd.testing.assert_frame_equal(once, twice)


def test_scalar_outlet_is_one_outlet():
    """A single id gives no pair: zero rows, four columns."""
    out = navigate_connected_paths(_worked(), 5)

    assert out.columns.tolist() == COLUMNS
    assert len(out) == 0


def test_list_of_two_one_length_pairs_by_element():
    """Equal lengths pair element by element, repeats and self pairs kept."""
    out = navigate_connected_paths(_worked(), [[1, 1, 2], [4, 4, 2]])

    assert _rows(out) == [
        ("1", "4", 3.0, ["3"]),
        ("1", "4", 3.0, ["3"]),
        ("2", "2", 0.0, []),
    ]


def test_list_of_two_lengths_differ_gives_every_pair_first_fastest():
    """Lengths 2 and 3 give six pairs, the first outlet varying fastest."""
    out = navigate_connected_paths(_worked(), [[1, 2], [3, 4, 5]])

    assert list(zip(out["id_1"], out["id_2"], strict=True)) == [
        ("1", "3"),
        ("2", "3"),
        ("1", "4"),
        ("2", "4"),
        ("1", "5"),
        ("2", "5"),
    ]


def test_list_of_two_with_an_empty_vector_has_no_pair():
    """An empty vector gives no pair, and the other vector is still checked."""
    out = navigate_connected_paths(_worked(), [[1, 2], []])

    assert len(out) == 0
    with pytest.raises(HydroloomError, match="9"):
        navigate_connected_paths(_worked(), [[1, 9], []])


def test_tuple_of_two_vectors_is_the_list_form():
    """A tuple of two arrays pairs as a list of two does."""
    out = navigate_connected_paths(_worked(), (np.array([1]), np.array([4])))

    assert _rows(out) == [("1", "4", 3.0, ["3"])]


def test_table_form_pairs_by_row():
    """A table of two columns gives one pair per row, first column first."""
    outlets = pd.DataFrame({"a": [1, 5], "b": [4, 2]})
    out = navigate_connected_paths(_worked(), outlets)

    assert _rows(out) == [("1", "4", 3.0, ["3"]), ("5", "2", 8.0, ["5", "3"])]


def test_table_form_drops_geometry():
    """The geometry of a GeoDataFrame of outlets is not an outlet column."""
    outlets = gpd.GeoDataFrame(
        {"a": [1], "b": [4]}, geometry=[Point(0, 0)], crs="EPSG:4326"
    )
    out = navigate_connected_paths(_worked(), outlets)

    assert _rows(out) == [("1", "4", 3.0, ["3"])]


@pytest.mark.parametrize(
    "outlets",
    [
        None,
        {"a": [1, 2]},
        [[1], [2], [4]],
        [[1], 2],
        [[1, 2]],
        np.array([[1, 2], [3, 4]]),
        pd.DataFrame({"a": [1], "b": [2], "c": [3]}),
        pd.DataFrame({"a": [1]}),
    ],
    ids=[
        "none",
        "mapping",
        "list_of_three",
        "list_with_scalar",
        "list_of_one",
        "matrix",
        "wide_table",
        "narrow_table",
    ],
)
def test_outlets_form_stops(outlets):
    """A form outlets cannot take stops with connected_paths_outlets_form."""
    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(_worked(), outlets)

    assert str(info.value) == msg("connected_paths_outlets_form")


# Stops ---------------------------------------------------------------------


def test_outlets_not_in_network_listed_once_in_order():
    """Missing and unknown outlets are named once each, in the order given."""
    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(_worked(), [9, 1, 7, 9, None])

    assert str(info.value) == msg("outlet_not_in_network", outlets="9, 7, None")


def test_one_unique_unknown_outlet_is_still_checked():
    """A vector of one unique outlet gives no pair and is checked all the same."""
    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(_worked(), [9, 9])

    assert str(info.value) == msg("outlet_not_in_network", outlets="9")


def test_unknown_outlet_in_the_list_form_with_no_pair():
    """The tos of a list with an empty from are checked too."""
    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(_worked(), [[], [9]])

    assert str(info.value) == msg("outlet_not_in_network", outlets="9")


def test_repeated_id_names_ids_once():
    """An id on two rows stops, naming it once, in first-row order."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 1, 2, 3],
            "toid": [2, 3, 3, 0, 0],
            "length_km": [1.0] * 5,
        }
    )

    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(net, [1, 3])

    assert str(info.value) == msg("connected_paths_not_dendritic", rows="1, 2")


def test_no_length_km():
    """A table with no length_km stops with connected_paths_length_required."""
    net = _worked().drop(columns="length_km")

    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(net, [1, 4])

    assert str(info.value) == msg("connected_paths_length_required")


def test_missing_length_names_flowlines_in_row_order_off_the_path():
    """A missing length stops the call even where no path reaches it."""
    net = _worked()
    net["length_km"] = [1.0, np.nan, 3.0, 4.0, 5.0, None]

    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(net, [1, 4])

    assert str(info.value) == msg("connected_paths_length_missing", rows="2, 6")


def test_cycle_stops_with_network_cycle_even_with_no_pair():
    """The cycle check runs before the pairs: one unique outlet still stops."""
    net = pd.DataFrame(
        {"id": [1, 2, 3], "toid": [2, 3, 2], "length_km": [1.0, 1.0, 1.0]}
    )

    for outlets in ([1, 1], [1, 3]):
        with pytest.raises(HydroloomError) as info:
            navigate_connected_paths(net, outlets)

        assert str(info.value) == msg("network_cycle", rows="2, 3")


def test_no_topology_needs_topo():
    """A table with no toid and no node columns stops with needs_topo."""
    net = pd.DataFrame({"id": [1, 2], "length_km": [1.0, 2.0]})

    with pytest.raises(RepresentationError) as info:
        navigate_connected_paths(net, [1, 2])

    assert str(info.value) == msg("needs_topo", function="navigate_connected_paths")


def test_node_table_without_divergence_raises_the_conversion_stop():
    """The node conversion raises what add_toids raises."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "fromnode": [10, 20],
            "tonode": [20, 30],
            "length_km": [1.0, 2.0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        navigate_connected_paths(net, [1, 2])

    assert str(info.value) == msg("divergence_required", function="add_toids")


# Interface -----------------------------------------------------------------


def test_result_columns_and_types():
    """Four columns in order; identifiers str, distance float64, path lists."""
    out = navigate_connected_paths(_worked(), [5, 1, 4, 2, 6])

    assert type(out) is pd.DataFrame
    assert out.columns.tolist() == COLUMNS
    assert isinstance(out.index, pd.RangeIndex)
    assert out["network_distance_km"].dtype == np.float64
    assert all(isinstance(v, str) for v in out["id_1"])
    assert all(isinstance(v, str) for v in out["id_2"])
    assert all(isinstance(p, list) for p in out["path"])
    assert all(isinstance(i, str) for p in out["path"] for i in p)


def test_worked_example_rows():
    """The description's six rows, in order."""
    out = navigate_connected_paths(_worked(), [5, 1, 4, 2, 6])

    assert _rows(out) == [
        ("5", "1", 8.0, ["5", "3"]),
        ("5", "4", 5.0, ["5"]),
        ("5", "2", 8.0, ["5", "3"]),
        ("1", "4", 3.0, ["3"]),
        ("1", "2", 0.0, []),
        ("4", "2", 3.0, ["3"]),
    ]


def test_zero_rows_typed():
    """No pair returns zero rows with the four columns typed (I-11)."""
    out = navigate_connected_paths(_worked(), [1, 1])

    assert out.columns.tolist() == COLUMNS
    assert len(out) == 0
    assert out["network_distance_km"].dtype == np.float64
    assert out["id_1"].dtype == object
    assert isinstance(out.index, pd.RangeIndex)


def test_zero_row_network():
    """A table with no rows and no pair gives zero rows (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "length_km": pd.Series([], dtype=np.float64),
        }
    )
    out = navigate_connected_paths(net, [])

    assert out.columns.tolist() == COLUMNS
    assert len(out) == 0


def test_nhdplus_names_are_read():
    """COMID, ToCOMID and LENGTHKM read as id, toid and length_km."""
    net = _worked().rename(
        columns={"id": "COMID", "toid": "ToCOMID", "length_km": "LENGTHKM"}
    )

    assert _rows(navigate_connected_paths(net, [5, 1])) == [("5", "1", 8.0, ["5", "3"])]


def test_geometry_is_not_read():
    """A GeoDataFrame network is measured by length_km, geometry untouched."""
    net = gpd.GeoDataFrame(
        _worked(), geometry=[Point(i, 0) for i in range(6)], crs="EPSG:4326"
    )

    assert _rows(navigate_connected_paths(net, [1, 4])) == [("1", "4", 3.0, ["3"])]


def test_divergence_column_is_not_read():
    """A minor channel (divergence 2) with one toid is walked along its toid."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3, 4],
            "toid": [2, 4, 4, 0],
            "length_km": [1.0, 2.0, 3.0, 4.0],
            "divergence": [0, 1, 2, 0],
        }
    )

    assert _rows(navigate_connected_paths(net, [1, 3])) == [("1", "3", 2.0, ["2"])]


def test_distance_is_unsigned_and_direction_is_in_path():
    """Swapping the outlets gives the same distance and the reversed path."""
    forward = navigate_connected_paths(_worked(), [[5], [1]])
    backward = navigate_connected_paths(_worked(), [[1], [5]])

    assert _rows(forward) == [("5", "1", 8.0, ["5", "3"])]
    assert _rows(backward) == [("1", "5", 8.0, ["3", "5"])]


def test_input_not_modified():
    """Neither the network nor the outlets are modified (A-8)."""
    net = _worked()
    outlets = pd.DataFrame({"a": [1, 5], "b": [4, 2]})
    before, outlets_before = net.copy(), outlets.copy()
    navigate_connected_paths(net, outlets)

    pd.testing.assert_frame_equal(net, before)
    pd.testing.assert_frame_equal(outlets, outlets_before)


def test_outlets_is_positional_and_status_is_not_an_argument():
    """``outlets`` is the second positional argument; there is no ``status``."""
    out = navigate_connected_paths(_worked(), [1, 4])

    assert len(out) == 1
    assert len(navigate_connected_paths(_worked(), outlets=[1, 4])) == 1
    with pytest.raises(TypeError):
        navigate_connected_paths(_worked(), [1, 4], True)
    with pytest.raises(TypeError):
        navigate_connected_paths(_worked(), [1, 4], status=True)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(navigate_connected_paths, "navigate_connected_paths").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(navigate_connected_paths))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Draw a table: each flowline drains to a later one, or out of the table."""
    n = draw(st.integers(1, 12))
    numbers = draw(st.lists(st.integers(1, 200), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    outside = ["", "0", "999999"]
    toids = [draw(st.sampled_from([*ids[i + 1 :], *outside])) for i in range(n)]
    lengths = draw(
        st.lists(st.floats(0.1, 1000, allow_nan=False), min_size=n, max_size=n)
    )

    return pd.DataFrame({"id": ids, "toid": toids, "length_km": lengths})


@st.composite
def cases(draw):
    """Draw a network and a vector of outlets from it."""
    net = draw(networks())
    outlets = draw(st.lists(st.sampled_from(net["id"].tolist()), max_size=6))

    return net, outlets


def _chain(net, start):
    """Return the flowlines below ``start`` in downstream order."""
    toid = dict(zip(net["id"], net["toid"], strict=True))
    chain, here = [], start
    while toid[here] in toid:
        here = toid[here]
        chain.append(here)

    return chain


def _reference(net, outlets):
    """Return the rows of Algorithm steps 1 to 4, from the Definition."""
    length = dict(zip(net["id"], net["length_km"], strict=True))
    unique = list(dict.fromkeys(outlets))
    rows = []
    for a, b in itertools.combinations(unique, 2):
        chain_a, chain_b = _chain(net, a), _chain(net, b)
        end_a = chain_a[-1] if chain_a else a
        end_b = chain_b[-1] if chain_b else b
        if end_a != end_b:
            continue
        path = [x for x in chain_a if x not in set(chain_b)]
        path += [x for x in reversed(chain_b) if x not in set(chain_a)]
        rows.append((a, b, sum(length[x] for x in path), path))

    return rows


@PROPERTY
@given(cases())
def test_rows_are_the_connected_pairs_in_order(case):
    """Rows, distances, and paths equal the reference, in pair order."""
    net, outlets = case
    out = navigate_connected_paths(net, outlets)
    expected = _reference(net, outlets)

    assert out.columns.tolist() == COLUMNS
    assert [(r[0], r[1], r[3]) for r in _rows(out)] == [
        (a, b, p) for a, b, _, p in expected
    ]
    assert out["network_distance_km"].tolist() == pytest.approx(
        [d for _, _, d, _ in expected], abs=1e-9
    )


@PROPERTY
@given(cases())
def test_path_postconditions(case):
    """The path holds no flowline twice and meets end to end."""
    net, outlets = case
    out = navigate_connected_paths(net, outlets)
    toid = dict(zip(net["id"], net["toid"], strict=True))
    length = dict(zip(net["id"], net["length_km"], strict=True))

    for a, b, distance, path in _rows(out):
        assert len(set(path)) == len(path)
        assert distance == pytest.approx(sum(length[x] for x in path), abs=1e-9)
        assert (distance == 0.0) == (path == [])
        below_a, below_b = _chain(net, a), _chain(net, b)
        assert (a in path) <= (a in below_b)
        assert (b in path) <= (b in below_a)
        if b in below_a:
            assert path[-1] == b
        if a in below_b:
            assert path[0] == a
        for here, there in itertools.pairwise(path):
            assert (
                toid[here] == there
                or toid[there] == here
                or (toid[here] == toid[there])
            )
        if path:
            touches_a = {a, toid[a]} | {x for x in net["id"] if toid[x] == toid[a]}
            touches_b = {b, toid[b]} | {x for x in net["id"] if toid[x] == toid[b]}
            assert path[0] in touches_a
            assert path[-1] in touches_b


@PROPERTY
@given(cases())
def test_swapping_reverses_the_path(case):
    """Swapping id_1 and id_2 gives the same distance and the reversed path."""
    net, outlets = case
    out = navigate_connected_paths(net, outlets)

    for a, b, distance, path in _rows(out):
        swapped = navigate_connected_paths(net, [[b], [a]])
        row = _rows(swapped)

        assert [(r[0], r[1], r[3]) for r in row] == [(b, a, path[::-1])]
        assert row[0][2] == pytest.approx(distance, abs=1e-9)


@PROPERTY
@given(cases())
def test_an_outlet_with_itself_is_empty(case):
    """The row for (a, a) has distance 0 and an empty path."""
    net, outlets = case
    for a in outlets:
        assert _rows(navigate_connected_paths(net, [[a], [a]])) == [(a, a, 0.0, [])]


@PROPERTY
@given(cases(), st.randoms(use_true_random=False))
def test_row_order_of_the_network_does_not_matter(case, random):
    """Permuting the network rows leaves the result unchanged (D-7)."""
    net, outlets = case
    order = list(range(len(net)))
    random.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)

    pd.testing.assert_frame_equal(
        navigate_connected_paths(net, outlets),
        navigate_connected_paths(shuffled, outlets),
    )
