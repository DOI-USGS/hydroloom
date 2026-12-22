"""check_hy_graph: Postconditions of check_hy_graph.md as properties, and interface.

The manifest cases pin the computed values (S-7); these tests check the
Postconditions against a reference reachability walk, and the interface: error
classes, geometry, names, and the check order.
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

from hydroloom import check_hy_graph
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

SUM_LABEL = "divergence_fraction does not sum to 1 at a node"


# Reference -------------------------------------------------------------------


def _reach(table: pd.DataFrame) -> dict[str, set[str]]:
    """Return the ids reachable from each id by one or more toid steps."""
    down: dict[str, set[str]] = {i: set() for i in table["id"]}
    for i, t in zip(table["id"], table["toid"], strict=True):
        if t in down:
            down[i].add(t)
    reach = {}
    for start in down:
        seen: set[str] = set()
        frontier = list(down[start])
        while frontier:
            node = frontier.pop()
            if node not in seen:
                seen.add(node)
                frontier.extend(down[node])
        reach[start] = seen

    return reach


def _on_cycle(table: pd.DataFrame) -> np.ndarray:
    """Rows whose toid leads back to their id (Postconditions)."""
    reach = _reach(table)
    pairs = zip(table["id"], table["toid"], strict=True)

    return np.asarray(
        [t in reach and (t == i or i in reach[t]) for i, t in pairs], dtype=bool
    )


# Strategies --------------------------------------------------------------------


@st.composite
def networks(draw, *, repeated_id: bool = True):
    """id/toid tables with text ids that sort as "10" < "9" (D-1), cycles allowed.

    Each id has one or, with ``repeated_id``, two rows; a toid is any id, an id
    outside the table, or ``""``. (id, toid) pairs are distinct. ``v`` tags the
    input row.
    """
    n = draw(st.integers(0, 10))
    labels = draw(
        st.lists(st.integers(1, 120).map(str), min_size=n, max_size=n, unique=True)
    )
    targets = st.sampled_from([*labels, "", "x"]) if labels else st.just("")
    rows = []
    for label in labels:
        k = draw(st.integers(1, 2 if repeated_id else 1))
        for toid in dict.fromkeys(draw(st.lists(targets, min_size=k, max_size=k))):
            rows.append((label, toid))
    rows = draw(st.permutations(rows))

    return pd.DataFrame(
        {
            "id": [r[0] for r in rows],
            "toid": [r[1] for r in rows],
            "v": np.arange(len(rows), dtype=np.int64),
        }
    )


# Properties --------------------------------------------------------------------


def _check_cycle_result(table: pd.DataFrame, out) -> None:
    marked = _on_cycle(table)
    if not marked.any():
        assert out is True
        return

    assert isinstance(out, pd.DataFrame)
    assert list(out.columns) == ["id", "toid", "v", "component", "reciprocal"]
    assert out["component"].dtype == np.int32
    assert out["reciprocal"].dtype == bool
    # Exactly the rows on a cycle, in input order, each once, unchanged.
    assert out["v"].tolist() == table["v"][marked].tolist()
    pd.testing.assert_frame_equal(
        out[["id", "toid", "v"]], table[marked].reset_index(drop=True)
    )

    # Components: 1..k, shared exactly when the ids lie on a common cycle,
    # numbered by the byte order of each one's least id.
    reach = _reach(table)
    k = out["component"].max()
    assert sorted(set(out["component"])) == list(range(1, k + 1))
    ids = out["id"].tolist()
    comps = out["component"].tolist()
    for a, ca in zip(ids, comps, strict=True):
        for b, cb in zip(ids, comps, strict=True):
            common = a == b or (b in reach[a] and a in reach[b])
            assert (ca == cb) == common
    least = out.groupby("component")["id"].min().sort_index()
    assert least.tolist() == sorted(least)

    # reciprocal: two distinct ids in the component, constant within it.
    for _, group in out.groupby("component"):
        flags = group["reciprocal"].to_numpy()
        assert (flags == flags[0]).all()
        assert flags[0] == (group["id"].nunique() == 2)
    # A self-loop row is never reciprocal unless it shares a two-id cycle.
    for _, row in out[out["id"] == out["toid"]].iterrows():
        group = out[out["component"] == row["component"]]
        assert row["reciprocal"] == (group["id"].nunique() == 2)


@PROPERTY
@given(networks())
def test_cycle_postconditions(table):
    """TRUE exactly when no row is on a cycle; the cycle rows otherwise."""
    before = table.copy()
    out = check_hy_graph(table)

    _check_cycle_result(table, out)
    pd.testing.assert_frame_equal(table, before)


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_permutation(table, rng):
    """Permuting rows leaves the set of (id, toid, component, reciprocal) (D-7)."""
    shuffled = table.sample(frac=1, random_state=rng.randint(0, 2**31))
    a, b = check_hy_graph(table), check_hy_graph(shuffled)
    if a is True:
        assert b is True
        return

    cols = ["id", "toid", "component", "reciprocal"]
    a = a[cols].sort_values(cols, kind="stable").reset_index(drop=True)
    b = b[cols].sort_values(cols, kind="stable").reset_index(drop=True)
    pd.testing.assert_frame_equal(a, b)


@PROPERTY
@given(networks(), st.integers(1, 5), st.randoms(use_true_random=False))
def test_rows_on_no_cycle_do_not_change_components(table, extra, rng):
    """Adding headwaters that drain into the network changes no component."""
    targets = [*table["id"], ""]
    added = pd.DataFrame(
        {
            "id": [f"h{i}" for i in range(extra)],
            "toid": [rng.choice(targets) for _ in range(extra)],
            "v": np.arange(len(table), len(table) + extra, dtype=np.int64),
        }
    )
    grown = pd.concat([table, added], ignore_index=True)
    a, b = check_hy_graph(table), check_hy_graph(grown)
    if a is True:
        assert b is True
        return

    pd.testing.assert_frame_equal(a, b)


@PROPERTY
@given(networks(), st.data())
def test_repeated_pairs(table, data):
    """Repeated pairs come back as id and toid, one row each, by first row."""
    if table.empty:
        return
    picks = data.draw(st.lists(st.integers(0, len(table) - 1), min_size=1, max_size=4))
    grown = pd.concat([table, table.iloc[picks]], ignore_index=True)
    grown = grown.sample(frac=1, random_state=len(picks)).reset_index(drop=True)
    before = grown.copy()

    out = check_hy_graph(grown)

    assert list(out.columns) == ["id", "toid"]
    held = grown.groupby(["id", "toid"], sort=False)["v"].transform("size") > 1
    want = grown.loc[held, ["id", "toid"]].drop_duplicates()
    pd.testing.assert_frame_equal(out, want.reset_index(drop=True))
    pd.testing.assert_frame_equal(grown, before)


@st.composite
def divergence_tables(draw):
    """Flowlines grouped by fromnode with random divergence and fraction coding."""
    n = draw(st.integers(1, 10))
    nodes = st.one_of(st.none(), st.integers(1, 4).map(str))
    codes = st.one_of(st.none(), st.sampled_from([0, 1, 2, 3]))
    fractions = st.one_of(st.none(), st.sampled_from([0.0, 0.2, 0.4, 0.6, 1.0, 1.4]))

    return pd.DataFrame(
        {
            "id": [str(i) for i in range(1, n + 1)],
            "toid": [""] * n,
            "fromnode": pd.Series(draw(st.lists(nodes, min_size=n, max_size=n))),
            "divergence": pd.Series(
                draw(st.lists(codes, min_size=n, max_size=n)), dtype="float64"
            ),
            "divergence_fraction": pd.Series(
                draw(st.lists(fractions, min_size=n, max_size=n)), dtype="float64"
            ),
        }
    )


def _labels(out) -> dict[str, set[str]]:
    if out is True:
        return {}

    pairs = zip(out["id"], out["divergence_issue"], strict=True)

    return {i: set(s.split("; ")) for i, s in pairs}


@PROPERTY
@given(divergence_tables(), st.floats(0, 1), st.floats(0, 1))
def test_fraction_tol_monotone(table, low, high):
    """Raising fraction_tol never adds the "does not sum" label."""
    low, high = sorted((low, high))
    tight = _labels(check_hy_graph(table, divergence_check=True, fraction_tol=low))
    loose = _labels(check_hy_graph(table, divergence_check=True, fraction_tol=high))

    for i, labels in loose.items():
        if SUM_LABEL in labels:
            assert SUM_LABEL in tight.get(i, set())


@PROPERTY
@given(divergence_tables())
def test_divergence_result_shape(table):
    """Divergence rows keep input order, gain divergence_issue, nothing else."""
    out = check_hy_graph(table, divergence_check=True)
    if out is True:
        return

    assert list(out.columns) == [*table.columns, "divergence_issue"]
    rows = table["id"].isin(out["id"])
    pd.testing.assert_frame_equal(
        out.drop(columns="divergence_issue"), table[rows].reset_index(drop=True)
    )


# Interface ---------------------------------------------------------------------


def test_node_table_raises_needs_topo():
    """A node table is not converted; it stops with needs_topo (D3-45)."""
    node = pd.DataFrame({"id": [1, 2], "fromnode": [1, 2], "tonode": [2, 3]})
    text = msg("needs_topo", function="check_hy_graph", current="hy_node")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        check_hy_graph(node)


def test_node_table_divergence_problem_returns_rows():
    """On a node table the divergence check runs first (Preconditions)."""
    node = pd.DataFrame(
        {"id": [1, 2, 3], "fromnode": [1, 2, 2], "tonode": [2, 3, 4]}
    ).assign(divergence=[0, 2, 2])

    out = check_hy_graph(node, divergence_check=True)

    assert out["id"].tolist() == ["2", "3"]


def test_node_table_clean_divergence_raises_needs_topo():
    """A node table that passes the divergence check stops with needs_topo."""
    node = pd.DataFrame(
        {"id": [1, 2, 3], "fromnode": [1, 2, 2], "tonode": [2, 3, 4]}
    ).assign(divergence=[0, 1, 2])
    text = msg("needs_topo", function="check_hy_graph", current="hy_node")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        check_hy_graph(node, divergence_check=True)


def test_missing_divergence_columns_raise():
    """Absent fromnode and divergence are named (divergence_check_missing_columns)."""
    table = pd.DataFrame({"id": [1, 2], "toid": [2, 1]})
    text = msg("divergence_check_missing_columns", columns="fromnode, divergence")

    with pytest.raises(HydroloomError, match=re.escape(text)):
        check_hy_graph(table, divergence_check=True)


def test_divergence_check_before_repeated_pairs():
    """A divergence problem returns before a repeated pair is listed (D3-75)."""
    table = pd.DataFrame(
        {"id": [1, 1, 2], "toid": [2, 2, 0], "fromnode": [1, 1, 2]}
    ).assign(divergence=[1, 1, 1])

    out = check_hy_graph(table, divergence_check=True)

    assert "divergence_issue" in out.columns
    assert list(check_hy_graph(table).columns) == ["id", "toid"]


def _spatial(table: pd.DataFrame) -> gpd.GeoDataFrame:
    points = [Point(i, 0) for i in range(len(table))]

    return gpd.GeoDataFrame(table, geometry=points, crs=5070)


def test_geometry_kept_on_cycle_and_divergence_results():
    """Cycle and divergence rows keep their geometry, last (A-8, G-14)."""
    net = _spatial(
        pd.DataFrame(
            {
                "COMID": [1, 2, 3],
                "ToCOMID": [2, 1, 0],
                "FromNode": [1, 2, 2],
                "Divergence": [0, 2, 2],
            }
        )
    )

    for out in (check_hy_graph(net), check_hy_graph(net, divergence_check=True)):
        assert isinstance(out, gpd.GeoDataFrame)
        assert out.crs == net.crs
        assert out.columns[-1] == "geometry"
        assert [p.x for p in out.geometry] == [float(i) - 1 for i in out["id"]]
        assert out.columns[0] == "id"


def test_repeated_pair_table_has_no_geometry():
    """The repeated-pair table is id and toid only (D3-209)."""
    net = _spatial(pd.DataFrame({"id": [1, 1, 2], "toid": [2, 2, 0]}))

    out = check_hy_graph(net)

    assert type(out) is pd.DataFrame
    assert list(out.columns) == ["id", "toid"]


def test_true_is_python_bool():
    """A clean network returns ``True`` itself."""
    assert check_hy_graph(pd.DataFrame({"id": [1, 2], "toid": [2, 0]})) is True


def test_no_loop_check_argument():
    """``loop_check`` was removed (D-8)."""
    with pytest.raises(TypeError):
        check_hy_graph(pd.DataFrame({"id": [1], "toid": [0]}), loop_check=True)


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(check_hy_graph))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]
