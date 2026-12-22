"""to_flownetwork: the outlet-fill layers, interface tests, and properties.

The node-route cases the manifest marks ``r_only`` stay ``[r]`` because R
writes the
outlet of an integer ``id`` as ``0`` where Python writes ``""``
(to_flownetwork.md Worked example, last sentence; I-5). Each is run here
against its stored layer with that one value replaced, as test_add_toids.py
does for add_toids (P-3); the expectation stays in the GeoPackage (S-7).
Properties follow the description's Postconditions.
"""

from __future__ import annotations

import re
import warnings

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import Point

from conformance import (
    assert_layer_equal,
    load_manifest,
    read_expected,
    read_fixture,
    result_to_layer,
    run_doctest,
)
from hydroloom import add_toids, representation, to_flownetwork
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

MANIFEST = load_manifest()
OUTLET_FILL = "to_flownetwork.md §Worked example"
FILL_CASES = [
    c
    for c in MANIFEST["cases"]
    if c["function"] == "to_flownetwork" and c.get("r_only") == OUTLET_FILL
]
CASES = {c["id"]: c for c in MANIFEST["cases"] if c["function"] == "to_flownetwork"}

COLUMNS = ["id", "toid", "upmain", "downmain"]


def _outlet_as_text(layer: pd.DataFrame) -> pd.DataFrame:
    """Replace R's integer outlet ``"0"`` with Python's ``""`` (I-5)."""
    out = layer.copy()
    toid = out["toid"].astype(str)
    assert "0" not in set(out["id"].astype(str))
    out["toid"] = toid.where(toid != "0", "")

    return out


def test_fill_cases_are_r_only():
    """The outlet-fill cases exist and are R-only in the manifest."""
    assert FILL_CASES
    assert all(c["supported_by"] == ["r"] for c in FILL_CASES)


@pytest.mark.parametrize("case", FILL_CASES, ids=[c["id"] for c in FILL_CASES])
def test_outlet_fill_layers(case):
    """Each R-only node-route layer matches once its outlet is written ``""``."""
    network = read_fixture(case["fixture"])
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)
        result = to_flownetwork(network)

    layer = result_to_layer(result, case, "frame")
    assert_layer_equal(
        layer,
        _outlet_as_text(read_expected(case)),
        compare=case["compare"],
        order=case["order"],
    )


# Interface -----------------------------------------------------------------


def _worked_example() -> pd.DataFrame:
    return read_fixture("to_flownetwork_worked_example.gpkg")


def _edge_list() -> pd.DataFrame:
    return read_fixture("to_flownetwork_edge_list.gpkg")


def test_geodataframe_returns_dataframe():
    """Geometry is dropped and the return is never a GeoDataFrame (Signature)."""
    table = _worked_example()
    net = gpd.GeoDataFrame(
        table, geometry=[Point(i, i) for i in range(len(table))], crs=5070
    )

    out = to_flownetwork(net)

    assert type(out) is pd.DataFrame
    assert out.columns.tolist() == COLUMNS


def test_types():
    """Text id and toid, bool flags (I-1, I-8)."""
    out = to_flownetwork(_worked_example())

    assert out["id"].dtype == object and out["toid"].dtype == object
    assert out["id"].map(type).eq(str).all() and out["toid"].map(type).eq(str).all()
    assert out["upmain"].dtype == bool and out["downmain"].dtype == bool


def test_names_not_restored():
    """Source names come back as hydroloom names (Signature)."""
    net = _edge_list().rename(columns={"id": "COMID", "toid": "ToCOMID"})

    assert to_flownetwork(net).columns.tolist() == COLUMNS


def test_representation_of_result():
    """hy_flownetwork where an id repeats, hy_topo otherwise (Signature)."""
    assert representation(to_flownetwork(_edge_list())) == "hy_flownetwork"
    single = read_fixture("to_flownetwork_single_flowline.gpkg")
    assert representation(to_flownetwork(single)) == "hy_topo"


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked_example()
    before = net.copy()
    to_flownetwork(net)

    pd.testing.assert_frame_equal(net, before)


def test_no_warn_dendritic():
    """Python takes no ``warn_dendritic`` argument (RULES B-5)."""
    with pytest.raises(TypeError):
        to_flownetwork(_edge_list(), warn_dendritic=False)


def test_hy_needs_leveled():
    """A table with no topology raises the leveled guidance (Preconditions)."""
    text = msg(
        "needs_leveled",
        function="to_flownetwork",
        columns="levelpath",
        missing="levelpath",
    )

    with pytest.raises(RepresentationError, match=re.escape(text)):
        to_flownetwork(pd.DataFrame({"id": [1, 2], "divergence": [0, 0]}))


def test_topo_without_levelpath_needs_leveled():
    """hy_topo without levelpath raises before any warning (Preconditions)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "divergence": [0, 0]})
    text = msg(
        "needs_leveled",
        function="to_flownetwork",
        columns="levelpath",
        missing="levelpath",
    )

    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(RepresentationError, match=re.escape(text)):
            to_flownetwork(net)


def test_toid_dendritic_points_at_caller():
    """The toid_dendritic warning is HydroloomWarning at the user's line (A-11)."""
    net = read_fixture("to_flownetwork_dendritic_toid.gpkg")

    with pytest.warns(HydroloomWarning, match=re.escape(msg("toid_dendritic"))) as rec:
        to_flownetwork(net)

    assert rec[0].filename == __file__


def test_node_no_main_warns_and_returns_id_toid():
    """A node table without levelpath warns and returns id, toid (Preconditions)."""
    net = _worked_example().drop(columns="levelpath")
    text = msg("node_to_flownetwork_no_main")

    with pytest.warns(HydroloomWarning, match=re.escape(text)) as rec:
        out = to_flownetwork(net)

    assert rec[0].filename == __file__
    assert out.columns.tolist() == ["id", "toid"]
    assert len(out) == len(_all_connections(net))


def _all_connections(net: pd.DataFrame) -> pd.DataFrame:
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)
        return add_toids(net, return_dendritic=False)


def test_node_route_no_deprecation_warning():
    """The node conversion keeps every connection with no FutureWarning."""
    net = _worked_example()
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        out = to_flownetwork(net)

    assert len(out) == len(_all_connections(net))


def test_errors_are_hydroloom_errors():
    """Every stop but needs_leveled is HydroloomError, not RepresentationError."""
    net = _edge_list().drop(columns="divergence")

    with pytest.raises(HydroloomError) as info:
        to_flownetwork(net)

    assert not isinstance(info.value, RepresentationError)


def test_zero_rows_node_route_typed():
    """Zero rows return the four columns typed (I-11)."""
    out = to_flownetwork(_worked_example().iloc[0:0])

    assert out.columns.tolist() == COLUMNS
    assert len(out) == 0
    assert out["upmain"].dtype == bool and out["downmain"].dtype == bool


def test_zero_rows_topo_route_typed():
    """Zero rows on the toid route return the four columns typed (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "divergence": pd.Series([], dtype="int64"),
            "levelpath": pd.Series([], dtype="int64"),
        }
    )

    with pytest.warns(HydroloomWarning, match=re.escape(msg("toid_dendritic"))):
        out = to_flownetwork(net)

    assert out.columns.tolist() == COLUMNS
    assert len(out) == 0
    assert out["id"].dtype == object and out["toid"].dtype == object
    assert out["upmain"].dtype == bool and out["downmain"].dtype == bool


# The flowlines each naming stop names (to_flownetwork.md §Edge cases).
NAMED = [
    ("to_flownetwork_levelpath_missing", "3", None),
    ("to_flownetwork_divergence_missing", "3", None),
    ("to_flownetwork_two_main_paths", "2, 3", None),
    ("to_flownetwork_two_upmain", "4, 5", None),
    ("to_flownetwork_attribute_inconsistent", "1", "levelpath"),
]


@pytest.mark.parametrize(
    ("case_id", "rows", "column"), NAMED, ids=[c for c, _, _ in NAMED]
)
def test_stop_names_flowlines(case_id, rows, column):
    """Each naming stop's full text names the Edge cases flowlines (Preconditions)."""
    case = CASES[case_id]
    text = msg(case["raises_key"], rows=rows, column=column)

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)
        with pytest.raises(HydroloomError) as info:
            to_flownetwork(read_fixture(case["fixture"]))

    assert str(info.value) == text


def test_stop_names_flowlines_in_row_order():
    """Two flowlines are named in input row order, not sorted (Algorithm)."""
    net = pd.DataFrame(
        {
            "id": ["5", "5", "2", "2"],
            "toid": ["2", "9", "", "8"],
            "divergence": [0, 0, 0, 0],
            "levelpath": [1, 2, 1, 2],
        }
    )
    text = msg("flownetwork_attribute_inconsistent", column="levelpath", rows="5, 2")

    with pytest.raises(HydroloomError) as info:
        to_flownetwork(net)

    assert str(info.value) == text


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(to_flownetwork, "to_flownetwork").failed == 0


# Properties ----------------------------------------------------------------


@st.composite
def edge_lists(draw):
    """Acyclic id/toid edge lists that keep every connection.

    Each flowline drains to up to two flowlines listed after it and may also
    carry an outside toid; one divergence and one levelpath per flowline,
    drawn from small ranges so conflicts and confluences happen.
    """
    n = draw(st.integers(1, 10))
    rows = []
    for i in range(n):
        later = list(range(i + 1, n))
        targets = draw(
            st.lists(st.sampled_from(later), unique=True, max_size=2)
            if later
            else st.just([])
        )
        toids = [str(t + 1) for t in targets]
        if not toids or draw(st.booleans()):
            toids.append(draw(st.sampled_from(["", "99", "98"])))
        rows += [(str(i + 1), t) for t in toids]
    divergence = draw(st.lists(st.sampled_from([0, 1, 2]), min_size=n, max_size=n))
    levelpath = draw(st.lists(st.integers(1, 3), min_size=n, max_size=n))
    table = pd.DataFrame(rows, columns=["id", "toid"])
    position = table["id"].astype(int) - 1
    table["divergence"] = [divergence[p] for p in position]
    table["levelpath"] = [levelpath[p] for p in position]

    return table


def _call(table: pd.DataFrame) -> pd.DataFrame | None:
    """Return the result, or None where a conflict stop is raised."""
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)
        try:
            return to_flownetwork(table)
        except HydroloomError as err:
            text = str(err)
            prefixes = tuple(
                msg(key, rows="\0").split("\0")[0]
                for key in ("downmain_divergence_conflict", "upmain_levelpath_conflict")
            )
            assert text.startswith(prefixes), text
            return None


def _attrs(table):
    first = table.drop_duplicates("id").set_index("id")
    return first["divergence"].to_dict(), first["levelpath"].to_dict()


@PROPERTY
@given(edge_lists())
def test_postconditions(table):
    """Columns, pairs, order, and the two flag rules (Postconditions)."""
    out = _call(table)
    if out is None:
        return
    divergence, levelpath = _attrs(table)
    ids = set(table["id"])

    assert out.columns.tolist() == COLUMNS
    assert out["upmain"].dtype == bool and out["downmain"].dtype == bool
    assert list(zip(out["id"], out["toid"], strict=True)) == list(
        zip(table["id"], table["toid"], strict=True)
    )
    assert not out[out["downmain"]]["id"].duplicated().any()
    assert not out[out["upmain"]]["toid"].duplicated().any()

    inside = out["toid"].isin(ids)
    for row in out.itertuples():
        if row.toid in ids:
            assert row.downmain == (divergence[row.toid] != 2)
            assert row.upmain == (levelpath[row.toid] == levelpath[row.id])
        else:
            same = out["id"] == row.id
            inside_main = (same & inside & out["downmain"]).any()
            leaving = (same & ~inside).sum()
            assert row.downmain == (not inside_main and leaving == 1)
            assert not row.upmain


@PROPERTY
@given(edge_lists())
def test_conflict_stops_only_on_a_conflict(table):
    """A conflict stop is raised exactly when two main rows would share an end."""
    divergence, levelpath = _attrs(table)
    ids = set(table["id"])
    inside = table[table["toid"].isin(ids)]
    down = inside["toid"].map(divergence) != 2
    up = inside["toid"].map(levelpath) == inside["id"].map(levelpath)
    two_down = inside[down]["id"].duplicated().any()
    two_up = inside[up]["toid"].duplicated().any()

    assert (_call(table) is None) == bool(two_down or two_up)


@PROPERTY
@given(edge_lists(), st.randoms(use_true_random=False))
def test_permutation(table, rng):
    """Shuffled rows give the same rows in the permuted order (D-7, D-14)."""
    out = _call(table)
    if out is None:
        return
    order = list(range(len(table)))
    rng.shuffle(order)
    shuffled = _call(table.iloc[order].reset_index(drop=True))

    pd.testing.assert_frame_equal(shuffled, out.iloc[order].reset_index(drop=True))


@st.composite
def node_tables(draw):
    """Node tables with divergence and levelpath, ids in drawn order."""
    n = draw(st.integers(0, 8))
    nodes = st.integers(1, 6)
    fromnode = draw(st.lists(nodes, min_size=n, max_size=n))
    tonode = draw(st.lists(nodes, min_size=n, max_size=n))
    ids = draw(st.permutations(list(range(1, n + 1))))
    tonode = [t + 6 if t <= f else t for f, t in zip(fromnode, tonode, strict=True)]

    return pd.DataFrame(
        {
            "id": ids,
            "fromnode": fromnode,
            "tonode": tonode,
            "divergence": draw(
                st.lists(st.sampled_from([0, 1, 2]), min_size=n, max_size=n)
            ),
            "levelpath": draw(st.lists(st.integers(1, 3), min_size=n, max_size=n)),
        }
    )


@PROPERTY
@given(node_tables())
def test_node_route_pairs_follow_add_toids(table):
    """The node route's pairs and order are add_toids(return_dendritic=False)'s."""
    out = _call(table)
    if out is None:
        return
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)
        edges = add_toids(table, return_dendritic=False)

    assert list(zip(out["id"], out["toid"], strict=True)) == list(
        zip(edges["id"], edges["toid"], strict=True)
    )
    assert np.all(out["toid"].map(type) == str)


@PROPERTY
@given(node_tables(), st.randoms(use_true_random=False))
def test_node_route_permutation(table, rng):
    """Shuffled node rows give the same rows in add_toids order (D-7, D-14)."""
    out = _call(table)
    order = list(range(len(table)))
    rng.shuffle(order)
    permuted = table.iloc[order].reset_index(drop=True)
    shuffled = _call(permuted)
    if out is None:
        assert shuffled is None
        return
    assert shuffled is not None

    def _sorted(frame):
        return frame.sort_values(COLUMNS).reset_index(drop=True)

    pd.testing.assert_frame_equal(_sorted(shuffled), _sorted(out))
    edges = _all_connections(permuted)
    assert list(zip(shuffled["id"], shuffled["toid"], strict=True)) == list(
        zip(edges["id"], edges["toid"], strict=True)
    )
