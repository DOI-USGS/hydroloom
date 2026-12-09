"""add_measures: the chain kernel, the stops, the interface, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernels on small arrays, the full text of each stop and warning, the
frame the function returns, and the Postconditions of add_measures.md as
properties against a reference written from the Definition alone.
"""

from __future__ import annotations

import warnings

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import LineString, MultiLineString, Point

from conformance import run_doctest
from hydroloom import add_measures
from hydroloom._kernels.along import chain_depth, chain_measures
from hydroloom._kernels.match import match_endpoints
from hydroloom.errors import (
    CRSError,
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

FROM = "aggregate_id_from_measure"
TO = "aggregate_id_to_measure"


def _i64(values):
    return np.asarray(values, dtype=np.int64)


def _lines(ids, aggregates, coords, crs=5070, **extra):
    return gpd.GeoDataFrame(
        {"id": ids, "aggregate_id": aggregates, **extra},
        geometry=[LineString(c) for c in coords],
        crs=crs,
    )


def _engineering(unit):
    return (
        'ENGCRS["Local",EDATUM["Local datum"],CS[Cartesian,2],'
        f'AXIS["X",east,ORDER[1]],AXIS["Y",north,ORDER[2]],{unit}]'
    )


# Kernels -------------------------------------------------------------------


def test_chain_depth_walks_up_from_the_bottom():
    """Flowlines 0 <- 1 <- 2 drain 2 to 1 to 0: depth 2, 1, 0 from the top."""
    depth, broken = chain_depth(_i64([2, 1]), _i64([1, 0]), _i64([0, 0, 0]), 1)

    assert depth.tolist() == [0, 1, 2]
    assert broken.tolist() == [False]


def test_chain_depth_marks_split_confluence_gap_and_cycle():
    """Each shape inside one group breaks that group and no other."""
    # group 0: 0 drains to 1 and 2 (split); group 1: 3 and 4 drain to 5
    # (confluence); group 2: 6 and 7 with no link (gap); group 3: 8 and 9 in
    # a loop (cycle); group 4: 10 alone.
    group = _i64([0, 0, 0, 1, 1, 1, 2, 2, 3, 3, 4])
    source = _i64([0, 0, 3, 4, 8, 9])
    target = _i64([1, 2, 5, 5, 9, 8])
    _, broken = chain_depth(source, target, group, 5)

    assert broken.tolist() == [True, True, True, True, False]


def test_chain_depth_ignores_flowlines_with_no_group():
    """A flowline with group -1 has no depth and breaks nothing."""
    depth, broken = chain_depth(_i64([]), _i64([]), _i64([-1, 0]), 1)

    assert depth.tolist() == [-1, 0]
    assert broken.tolist() == [False]


def test_chain_measures_share_boundaries_and_ends():
    """100 * B / T from the bottom, with 0 and 100 exactly at the ends."""
    length = np.array([3.0, 1.0, 6.0, 5.0])
    group = _i64([0, 0, 0, 1])
    depth = _i64([2, 0, 1, 0])
    low, high = chain_measures(length, group, depth)

    assert low.tolist() == [70.0, 0.0, 10.0, 0.0]
    assert high.tolist() == [100.0, 10.0, 70.0, 100.0]


def test_chain_measures_of_a_group_with_no_length_are_zero():
    """T of 0 gives 0 and 0, and a flowline with no group stays missing."""
    low, high = chain_measures(
        np.array([0.0, 0.0, 2.0]), _i64([0, 0, -1]), _i64([0, 1, -1])
    )

    assert low[:2].tolist() == [0.0, 0.0]
    assert high[:2].tolist() == [0.0, 0.0]
    assert np.isnan(low[2]) and np.isnan(high[2])


def test_kernel_unrounded_ties_keep_only_the_nearest():
    """With no rounding, starts 0 and 0.00005 away link to the nearer only."""
    end = np.array([(0.0, 0.0), (90.0, 90.0), (80.0, 80.0)])
    start = np.array([(50.0, 50.0), (0.00005, 0.0), (0.0, 0.0)])
    rank = np.arange(3, dtype=np.int64)
    indptr, indices = match_endpoints(
        end[:, 0], end[:, 1], start[:, 0], start[:, 1], 0.0001, 1.0, None, rank
    )

    assert indices[indptr[0] : indptr[1]].tolist() == [2]


def test_kernel_unrounded_exact_ties_are_both_kept():
    """Two starts both at 0 are a split: both link."""
    end = np.array([(0.0, 0.0), (90.0, 90.0), (80.0, 80.0)])
    start = np.array([(50.0, 50.0), (0.0, 0.0), (0.0, 0.0)])
    rank = np.arange(3, dtype=np.int64)
    indptr, indices = match_endpoints(
        end[:, 0], end[:, 1], start[:, 0], start[:, 1], 0.0001, 1.0, None, rank
    )

    assert indices[indptr[0] : indptr[1]].tolist() == [1, 2]


# Stops and warnings --------------------------------------------------------

LINE = [(0, 10), (0, 0)]


def test_no_geometry_column():
    """A plain table stops with measures_geometry_required."""
    with pytest.raises(RepresentationError) as info:
        add_measures(pd.DataFrame({"id": [1], "aggregate_id": ["a"]}))

    assert str(info.value) == msg("measures_geometry_required")


def test_no_active_geometry_column():
    """A GeoDataFrame whose geometry is not set stops the same way."""
    lines = gpd.GeoDataFrame({"id": [1], "aggregate_id": ["a"], "g": [None]})

    with pytest.raises(RepresentationError) as info:
        add_measures(lines)

    assert str(info.value) == msg("measures_geometry_required")


def test_no_aggregate_id_column():
    """No column read as aggregate_id stops with its own key."""
    lines = gpd.GeoDataFrame({"id": [1]}, geometry=[LineString(LINE)], crs=5070)

    with pytest.raises(HydroloomError) as info:
        add_measures(lines)

    assert str(info.value) == msg("measures_aggregate_id_required")


def test_no_id_column():
    """No column read as id stops with no_id_column."""
    lines = gpd.GeoDataFrame(
        {"aggregate_id": ["a"]}, geometry=[LineString(LINE)], crs=5070
    )

    with pytest.raises(RepresentationError) as info:
        add_measures(lines)

    assert str(info.value) == msg("no_id_column")


def test_invalid_geometry_is_listed_by_id_once_in_row_order():
    """An empty, missing, or non-line flowline is named once, even on two rows."""
    lines = gpd.GeoDataFrame(
        {"id": [5, 6, 7, 5, 8], "aggregate_id": ["a"] * 5},
        geometry=[None, LineString(LINE), Point(0, 0), LineString(), LineString(LINE)],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        add_measures(lines)

    assert str(info.value) == msg("measures_geometry_invalid", rows="5, 7")


def test_geographic_crs_raises_naming_the_crs():
    """Python raises on a geographic CRS from its first release (G-4)."""
    lines = _lines([1], ["a"], [LINE], crs=4326)

    with pytest.raises(CRSError) as info:
        add_measures(lines)

    assert str(info.value) == msg("measures_crs_geographic", crs="WGS 84")


def test_no_crs_raises():
    """No CRS has no unit of length (G-4)."""
    with pytest.raises(CRSError) as info:
        add_measures(_lines([1], ["a"], [LINE], crs=None))

    assert str(info.value) == msg("measures_crs_missing")


def test_engineering_crs_in_angle_units_raises():
    """An engineering CRS whose axes are angles has no unit of length."""
    crs = _engineering('ANGLEUNIT["degree",0.0174532925199433]')

    with pytest.raises(CRSError) as info:
        add_measures(_lines([1], ["a"], [LINE], crs=crs))

    assert str(info.value) == msg("measures_crs_missing")


def test_features_that_are_not_linear_are_listed_once_in_first_row_order():
    """A gap in d, a split in a, and a loop in c are named in row order, once each."""
    ids = [1, 2, 3, 4, 5, 6, 7, 8]
    aggregates = ["d", "a", "c", "b", "d", "a", "a", "c"]
    coords = [
        [(10, 10), (10, 0)],
        [(0, 10), (0, 5)],
        [(20, 10), (20, 0)],
        [(30, 10), (30, 0)],
        [(10, 100), (10, 90)],
        [(0, 5), (-1, 0)],
        [(0, 5), (1, 0)],
        [(20, 0), (20, 10)],
    ]

    with pytest.raises(HydroloomError) as info:
        add_measures(_lines(ids, aggregates, coords))

    assert str(info.value) == msg("aggregate_id_not_linear", aggregates="d, a, c")


def test_zero_length_warning_names_each_flowline_once_in_row_order():
    """Every zero-length flowline is named, in input row order."""
    lines = _lines(
        [3, 2, 1],
        ["a", "a", "a"],
        [[(0, 20), (0, 20)], [(0, 20), (0, 10)], [(0, 10), (0, 0)]],
        toid=["2", "1", ""],
    )

    with pytest.warns(HydroloomWarning) as record:
        out = add_measures(lines)

    assert [str(w.message) for w in record] == [
        msg("measures_line_zero_length", rows="3")
    ]
    assert out[FROM].tolist() == [100.0, 50.0, 0.0]
    assert out[TO].tolist() == [100.0, 100.0, 50.0]


# Interface -----------------------------------------------------------------


def _worked():
    """Return the worked example: a is 1, 2, 3 top to bottom; b and c are single."""
    return _lines(
        [2, 4, 1, 3, 5],
        ["a", "b", "a", "a", "c"],
        [
            [(0, 300), (0, 200), (30, 160)],
            [(100, 160), (30, 160)],
            [(0, 400), (0, 300)],
            [(30, 160), (30, 10)],
            [(30, 10), (30, 0)],
        ],
    )


def test_worked_example_rows_in_reverse_have_the_same_measures():
    """Row order does not change a flowline's measures; the manifest has the values."""
    worked = _worked()
    out = add_measures(worked)
    back = add_measures(worked.iloc[::-1].reset_index(drop=True))

    assert out["id"].tolist() == [str(i) for i in worked["id"]]
    assert back["id"].tolist() == out["id"].tolist()[::-1]
    assert back[FROM].tolist() == out[FROM].tolist()[::-1]
    assert back[TO].tolist() == out[TO].tolist()[::-1]


def test_returns_the_input_rows_index_and_geometry():
    """Rows, index, geometry column, and the other columns come back as given."""
    lines = _worked().rename_geometry("shape")
    lines["note"] = list("vwxyz")
    lines.index = [50, 40, 30, 20, 10]
    before = lines.copy()
    out = add_measures(lines)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.name == "shape"
    assert out.index.tolist() == [50, 40, 30, 20, 10]
    assert out["note"].tolist() == list("vwxyz")
    assert out.geometry.equals(lines.geometry)
    assert out[FROM].dtype == np.float64
    assert out[TO].dtype == np.float64
    pd.testing.assert_frame_equal(lines, before)


def test_source_names_replace_the_input_measure_columns():
    """FromMeas and ToMeas are replaced in place, with no computed column beside."""
    lines = _lines(
        [1, 2],
        ["a", "a"],
        [[(0, 20), (0, 10)], [(0, 10), (0, 0)]],
        FromMeas=[-1.0, -1.0],
        ToMeas=[-1.0, -1.0],
    ).rename(columns={"id": "COMID", "aggregate_id": "REACHCODE"})
    out = add_measures(lines)

    plain = add_measures(
        _lines([1, 2], ["a", "a"], [[(0, 20), (0, 10)], [(0, 10), (0, 0)]])
    )

    assert list(out.columns) == [
        "COMID",
        "REACHCODE",
        "FromMeas",
        "ToMeas",
        "geometry",
    ]
    assert out["FromMeas"].tolist() == plain[FROM].tolist()
    assert out["ToMeas"].tolist() == plain[TO].tolist()


def test_toid_is_read_where_the_table_has_it_and_not_returned_from_geometry():
    """A given toid is kept; one found from the geometry is not added."""
    lines = _worked()
    plain = add_measures(lines)
    lines["toid"] = ["3", "", "2", "5", ""]
    given = add_measures(lines)

    assert "toid" not in plain.columns
    assert given["toid"].tolist() == ["3", "", "2", "5", ""]
    assert given[FROM].tolist() == plain[FROM].tolist()
    assert given[TO].tolist() == plain[TO].tolist()


def test_node_table_finds_links_from_the_geometry():
    """Read fromnode and tonode as nothing; the same measures come back."""
    lines = _worked()
    lines["fromnode"] = [2, 9, 1, 3, 4]
    lines["tonode"] = [3, 3, 2, 4, 5]
    out = add_measures(lines)

    assert out[FROM].tolist() == add_measures(_worked())[FROM].tolist()


def test_flowline_on_two_rows_carries_one_set_of_measures():
    """A flownetwork flowline on two rows is measured once (Algorithm step 3)."""
    lines = _worked()
    lines["toid"] = ["3", "", "2", "5", ""]
    extra = lines.iloc[[2]].copy()
    extra["toid"] = ["4"]
    out = add_measures(pd.concat([lines, extra], ignore_index=True))

    assert out[FROM].tolist()[2] == out[FROM].tolist()[5] == 75.0
    assert out[TO].tolist()[2] == out[TO].tolist()[5] == 100.0


def test_repeated_row_with_no_toid_gives_the_measures_of_the_unrepeated_call():
    """A flowline on two identical rows of a table with no toid is measured once."""
    lines = _worked()
    plain = add_measures(lines)

    for position in range(len(lines)):
        out = add_measures(
            pd.concat([lines, lines.iloc[[position]]], ignore_index=True)
        )

        assert out["id"].tolist() == plain["id"].tolist() + [plain["id"][position]]
        for column in (FROM, TO):
            assert out[column].tolist()[:-1] == plain[column].tolist()
            assert out[column].tolist()[-1] == plain[column][position]


def test_repeated_row_with_another_toid_gives_the_measures_of_the_unrepeated_call():
    """A second row of a flowline with a different toid carries the same measures."""
    lines = _worked()
    lines["toid"] = ["3", "", "2", "5", ""]
    plain = add_measures(lines)
    other = {"2": "4", "4": "5", "1": "5", "3": "4", "5": "4"}

    for position in range(len(lines)):
        row = lines.iloc[[position]].copy()
        row["toid"] = other[str(row["id"].iloc[0])]
        out = add_measures(pd.concat([lines, row], ignore_index=True))

        assert out["id"].tolist() == plain["id"].tolist() + [plain["id"][position]]
        for column in (FROM, TO):
            assert out[column].tolist()[:-1] == plain[column].tolist()
            assert out[column].tolist()[-1] == plain[column][position]


def test_row_repeated_with_its_toid_stops_in_as_hy():
    """The same (id, toid) pair on two rows stops before the function runs (S-6)."""
    lines = _worked()
    lines["toid"] = ["3", "", "2", "5", ""]

    with pytest.raises(HydroloomError) as info:
        add_measures(pd.concat([lines, lines.iloc[[2]]], ignore_index=True))

    assert str(info.value) == msg("id_toid_pair_repeated", rows="1")


def test_missing_aggregate_id_gives_missing_measures():
    """A flowline with no aggregate_id has NaN; the others are unaffected."""
    coords = [[(0, 20), (0, 10)], [(50, 20), (50, 10)], [(0, 10), (0, 0)]]
    out = add_measures(_lines([1, 2, 3], ["a", None, "a"], coords))
    without = add_measures(_lines([1, 3], ["a", "a"], [coords[0], coords[2]]))

    assert out[FROM].isna().tolist() == [False, True, False]
    assert out[TO].isna().tolist() == [False, True, False]
    assert out[FROM].dropna().tolist() == without[FROM].tolist()
    assert out[TO].dropna().tolist() == without[TO].tolist()


def test_multipart_lines_sum_their_parts_and_not_the_gap_between():
    """Parts of 40 m and 50 m with a 10 m gap measure as one 90 m line (Definition)."""
    parts = MultiLineString([[(0, 100), (0, 60)], [(0, 50), (0, 0)]])
    below = LineString([(0, 0), (0, -90)])
    split = gpd.GeoDataFrame(
        {"id": [1, 2], "aggregate_id": ["a", "a"]},
        geometry=[parts, below],
        crs=5070,
    )
    whole = gpd.GeoDataFrame(
        {"id": [1, 2], "aggregate_id": ["a", "a"]},
        geometry=[LineString([(0, 100), (0, 10)]), LineString([(0, 10), (0, -80)])],
        crs=5070,
    )

    out = add_measures(split)
    expected = add_measures(whole)

    assert out[FROM].tolist() == pytest.approx(expected[FROM].tolist())
    assert out[TO].tolist() == pytest.approx(expected[TO].tolist())


def test_z_values_are_not_read():
    """A Z value does not enter the length."""
    flat = _lines([1, 2], ["a", "a"], [[(0, 20), (0, 10)], [(0, 10), (0, 0)]])
    deep = _lines(
        [1, 2],
        ["a", "a"],
        [[(0, 20, 0), (0, 10, 500)], [(0, 10, 0), (0, 0, 0)]],
    )

    assert add_measures(deep)[FROM].tolist() == add_measures(flat)[FROM].tolist()


def test_zero_rows_are_typed():
    """Zero flowlines give zero rows with both columns, float64 (I-11)."""
    out = add_measures(_lines([], [], []))

    assert len(out) == 0
    assert out[FROM].dtype == np.float64
    assert out[TO].dtype == np.float64


def test_link_radius_is_one_tenth_millimeter_in_meters():
    """In a foot CRS the radius is 0.0001 m, 0.000328 ft (Algorithm step 3, G-2)."""
    feet = _engineering('LENGTHUNIT["foot",0.3048]')

    def measures(gap):
        lines = _lines(
            [1, 2], ["a", "a"], [[(0, 20), (0, 10)], [(0, 10 - gap), (0, 0)]], crs=feet
        )

        return add_measures(lines)

    assert measures(0.0003)[FROM].tolist() == pytest.approx([50.0, 0.0], abs=0.01)
    with pytest.raises(HydroloomError) as info:
        measures(0.0004)

    assert str(info.value) == msg("aggregate_id_not_linear", aggregates="a")


def test_measures_are_the_same_in_feet_and_meters():
    """The unit cancels in the ratio of lengths (Definition)."""
    worked = _worked()
    scale = 1 / 0.3048
    feet = _lines(
        worked["id"].tolist(),
        worked["aggregate_id"].tolist(),
        [[(x * scale, y * scale) for x, y in g.coords] for g in worked.geometry],
        crs=_engineering('LENGTHUNIT["foot",0.3048]'),
    )

    assert add_measures(feet)[FROM].tolist() == pytest.approx(
        add_measures(worked)[FROM].tolist(), abs=1e-6
    )


def test_minor_path_leaving_and_rejoining_a_feature_is_not_a_link():
    """A flowline of another feature at a split and a join does not break a (H-05)."""
    lines = _lines(
        [1, 2, 3, 4],
        ["a", "a", "a", "b"],
        [
            [(0, 30), (0, 20)],
            [(0, 20), (0, 10)],
            [(0, 10), (0, 0)],
            [(0, 20), (5, 15), (0, 10)],
        ],
    )
    out = add_measures(lines)

    assert out[FROM].tolist() == pytest.approx([200 / 3, 100 / 3, 0.0, 0.0])
    assert out[TO].tolist() == pytest.approx([100.0, 200 / 3, 100 / 3, 100.0])


def test_doctest():
    """The hand-written example runs."""
    assert run_doctest(add_measures, "add_measures").failed == 0


# Properties ----------------------------------------------------------------


@st.composite
def _networks(draw):
    """Features of straight vertical flowlines, in flow order and in input order.

    Returns the rows and a permutation: ``rows[k]`` has the aggregate (None
    for a flowline on no feature), the line, the feature, the rank from the
    bottom, and the measures the Definition gives.
    """
    features = draw(
        st.lists(st.lists(st.integers(1, 40), min_size=1, max_size=5), max_size=4)
    )
    loose = draw(st.integers(0, 2))
    if not features and not loose:
        features = [[draw(st.integers(1, 40))]]
    rows = []
    for f, lengths in enumerate(features):
        x, y, below, total = f * 1000.0, 0.0, 0, sum(lengths)
        for j, length in enumerate(lengths):
            rows.append(
                {
                    "aggregate": f"f{f}",
                    "line": [(x, y + length), (x, y)],
                    "feature": f,
                    "rank": j,
                    "from": 100 * below / total,
                    "to": 100 * (below + length) / total,
                    "length": length,
                }
            )
            below, y = below + length, y + length
    for k in range(loose):
        x = -(k + 1) * 1000.0
        rows.append(
            {
                "aggregate": None,
                "line": [(x, 5.0), (x, 0.0)],
                "feature": None,
                "rank": 0,
                "from": None,
                "to": None,
                "length": 5,
            }
        )
    for k, row in enumerate(rows):
        row["id"] = k + 1
    order = draw(st.permutations(range(len(rows))))

    return [rows[k] for k in order]


def _frame(rows, toid=False):
    ids = [r["id"] for r in rows]
    frame = _lines(ids, [r["aggregate"] for r in rows], [r["line"] for r in rows])
    if toid:
        below = {
            (r["feature"], r["rank"]): str(r["id"])
            for r in rows
            if r["feature"] is not None
        }
        frame["toid"] = [
            below.get((r["feature"], r["rank"] - 1), "") if r["rank"] else ""
            for r in rows
        ]

    return frame


@PROPERTY
@given(_networks())
def test_measures_equal_the_definition_in_input_order(rows):
    """Rows, order, and values are the reference's; missing where there is no feature."""
    out = add_measures(_frame(rows))

    assert out["id"].tolist() == [str(r["id"]) for r in rows]
    for column, key in ((FROM, "from"), (TO, "to")):
        expected = [np.nan if r[key] is None else r[key] for r in rows]
        np.testing.assert_allclose(out[column], expected, rtol=0, atol=1e-9)
        assert out[column].isna().tolist() == [r["aggregate"] is None for r in rows]


@PROPERTY
@given(_networks())
def test_postconditions_of_the_measures(rows):
    """Bounds, the two ends, shares, and the shared boundary hold in each feature."""
    out = add_measures(_frame(rows))
    low = dict(zip(out["id"], out[FROM], strict=True))
    high = dict(zip(out["id"], out[TO], strict=True))
    by_feature = {}
    for r in rows:
        if r["feature"] is not None:
            by_feature.setdefault(r["feature"], []).append(r)

    for members in by_feature.values():
        members.sort(key=lambda r: r["rank"])
        ids = [str(r["id"]) for r in members]
        total = sum(r["length"] for r in members)
        assert low[ids[0]] == 0.0
        assert high[ids[-1]] == 100.0
        assert sum(high[i] - low[i] for i in ids) == pytest.approx(100, abs=1e-9)
        for r, i in zip(members, ids, strict=True):
            assert 0 <= low[i] <= high[i] <= 100
            assert high[i] - low[i] == pytest.approx(
                100 * r["length"] / total, abs=1e-6
            )
        for below, above in zip(ids[:-1], ids[1:], strict=True):
            assert high[below] == low[above]


@PROPERTY
@given(_networks())
def test_toid_gives_the_same_measures_as_the_geometry(rows):
    """Links read from toid and from the geometry agree on a network of lines."""
    plain = add_measures(_frame(rows))
    given_toid = add_measures(_frame(rows, toid=True))

    for column in (FROM, TO):
        np.testing.assert_allclose(
            given_toid[column], plain[column], rtol=0, atol=1e-12
        )


@PROPERTY
@given(_networks(), st.randoms(use_true_random=False))
def test_permuted_rows_give_the_same_measures_per_flowline(rows, random):
    """D-7: each flowline's measures do not depend on input row order."""
    shuffled = list(rows)
    random.shuffle(shuffled)
    base = add_measures(_frame(rows))
    other = add_measures(_frame(shuffled))

    def by_id(out):
        return {
            i: (a, b) for i, a, b in zip(out["id"], out[FROM], out[TO], strict=True)
        }

    a, b = by_id(base), by_id(other)
    assert a.keys() == b.keys()
    for i in a:
        np.testing.assert_array_equal(a[i], b[i])


@PROPERTY
@given(_networks(), st.data())
def test_rows_of_one_id_carry_equal_measures(rows, data):
    """A flowline on two rows has one set of measures (Postconditions)."""
    frame = _frame(rows, toid=True)
    picked = data.draw(st.lists(st.integers(0, len(rows) - 1), max_size=3, unique=True))
    extra = frame.iloc[picked].copy()
    extra["toid"] = ""
    both = pd.concat([frame, extra], ignore_index=True)
    # A second row with the outlet toid makes the pair (id, "") a repeat only
    # where the flowline's own toid is "" already; drop those rows.
    both = both[~both.duplicated(["id", "toid"], keep="first")].reset_index(drop=True)
    out = add_measures(both)

    for _, group in out.groupby("id"):
        for column in (FROM, TO):
            values = group[column].to_numpy()
            np.testing.assert_array_equal(values, np.repeat(values[0], len(values)))
    plain = add_measures(frame)
    first = out.drop_duplicates("id").set_index("id")
    np.testing.assert_array_equal(
        first.loc[plain["id"], FROM].to_numpy(), plain[FROM].to_numpy()
    )


@PROPERTY
@given(_networks(), st.data())
def test_stops_exactly_where_a_feature_is_not_linear(rows, data):
    """A feature with a flowline cut off from the rest is named; no other is."""
    features = sorted({r["feature"] for r in rows if r["feature"] is not None})
    chosen = (
        data.draw(st.lists(st.sampled_from(features), unique=True)) if features else []
    )
    extra = [
        {
            "id": 1000 + k,
            "aggregate": f"f{f}",
            "line": [(f * 1000.0 + 500, 5.0), (f * 1000.0 + 500, 0.0)],
        }
        for k, f in enumerate(chosen)
    ]
    frame = _frame(rows + [{**e, "feature": None, "rank": 0} for e in extra])
    if not chosen:
        add_measures(frame)
        return

    with pytest.raises(HydroloomError) as info:
        add_measures(frame)

    first_row = {}
    for position, row in enumerate(rows + extra):
        if row["aggregate"] is not None:
            first_row.setdefault(row["aggregate"], position)
    named = sorted((f"f{f}" for f in chosen), key=lambda a: first_row[a])
    assert str(info.value) == msg(
        "aggregate_id_not_linear", aggregates=", ".join(named)
    )


def test_no_warning_without_a_zero_length_flowline():
    """A table of positive lengths warns nothing."""
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        add_measures(_worked())
