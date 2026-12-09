"""index_points_to_lines: the projection kernel, the stops, the interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, the full text of each stop, the frame the
function returns, and the Postconditions of index_points_to_lines.md as
properties against a reference written from the Definition alone.
"""

from __future__ import annotations

import math
import warnings

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import LineString, MultiLineString, Point

from conformance import run_doctest
from hydroloom import index_points_to_lines
from hydroloom._kernels.geom import project_point_to_line
from hydroloom.errors import CRSError, HydroloomError, HydroloomWarning, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


def _lines(ids, vertices, crs=5070, **columns):
    return gpd.GeoDataFrame(
        {"id": ids, **columns},
        geometry=[LineString(v) for v in vertices],
        crs=crs,
    )


def _points(xy, crs=5070):
    return gpd.GeoDataFrame(geometry=[Point(p) for p in xy], crs=crs)


def _project(point, vertices):
    """Run the kernel on one pair; return distance and fraction."""
    xy = np.asarray(vertices, dtype=np.float64)
    distance, fraction = project_point_to_line(
        np.asarray([point], dtype=np.float64), xy, np.array([0, len(xy)])
    )

    return float(distance[0]), float(fraction[0])


# Kernel --------------------------------------------------------------------


def test_kernel_projection_inside_a_segment():
    """A point 10 away and a quarter of the way along a vertical line."""
    distance, fraction = _project((10, 75), [(0, 100), (0, 0)])

    assert distance == 10.0
    assert fraction == 0.25


def test_kernel_ends_are_exactly_zero_and_one():
    """Beyond either end the fraction is 0 or 1 exactly, however long the line."""
    vertices = [(0.1, 0.3), (7.7, 1.9), (3.3, 9.1), (12.9, 4.4)]

    assert _project((-5, -5), vertices)[1] == 0.0
    assert _project((20, 0), vertices)[1] == 1.0
    assert _project(vertices[-1], vertices)[1] == 1.0
    assert _project(vertices[0], vertices)[1] == 0.0


def test_kernel_exact_tie_takes_the_first_segment():
    """Two segments 5 away: the first in digitized order wins."""
    distance, fraction = _project((5, 5), [(0, 0), (10, 0), (10, 10)])

    assert distance == 5.0
    assert fraction == 0.25


def test_kernel_zero_length_and_one_vertex_have_no_fraction():
    """A line of no length has fraction NaN; its distance is to the point."""
    distance, fraction = _project((3, 4), [(0, 0), (0, 0)])
    assert distance == 5.0
    assert math.isnan(fraction)

    distance, fraction = _project((3, 4), [(0, 0)])
    assert distance == 5.0
    assert math.isnan(fraction)


def test_kernel_zero_length_segment_inside_a_line():
    """A repeated vertex adds no length and does not stop the projection."""
    distance, fraction = _project((5, 3), [(0, 0), (10, 0), (10, 0), (10, 10)])

    assert distance == 3.0
    assert fraction == 0.25


def test_kernel_several_pairs_use_their_own_lines():
    """Each pair reads its own rows of line_xy through line_start."""
    points = np.array([[1.0, 1.0], [5.0, 5.0], [0.0, 0.0]])
    line_xy = np.array([[0.0, 0.0], [4.0, 0.0], [0.0, 10.0], [10.0, 10.0], [7.0, 7.0]])
    line_start = np.array([0, 2, 4, 5], dtype=np.int64)

    distance, fraction = project_point_to_line(points, line_xy, line_start)

    assert distance.tolist() == [1.0, 5.0, math.hypot(7, 7)]
    assert fraction[:2].tolist() == [0.25, 0.5]
    assert math.isnan(fraction[2])


def test_kernel_pair_does_not_depend_on_the_pairs_around_it():
    """A pair's result is the same alone and after a long pair (D-7)."""
    rng = np.random.default_rng(7)
    long_line = np.cumsum(rng.uniform(1e5, 1e6, size=(500, 2)), axis=0)
    line = np.cumsum(rng.uniform(0.1, 3.3, size=(40, 2)), axis=0)
    point = line[17] + 0.37

    alone = project_point_to_line(
        np.array([point]), line, np.array([0, len(line)], dtype=np.int64)
    )
    after = project_point_to_line(
        np.array([long_line[3], point]),
        np.concatenate([long_line, line]),
        np.array([0, len(long_line), len(long_line) + len(line)], dtype=np.int64),
    )

    assert after[0][1] == alone[0][0]
    assert after[1][1] == alone[1][0]


def test_kernel_empty():
    """No pairs give two empty arrays."""
    distance, fraction = project_point_to_line(
        np.zeros((0, 2)), np.zeros((0, 2)), np.zeros(1, dtype=np.int64)
    )

    assert distance.shape == fraction.shape == (0,)


_COORD = st.integers(0, 20).map(float)
_VERTEX = st.tuples(_COORD, _COORD)


@PROPERTY
@given(_VERTEX, st.lists(_VERTEX, min_size=2, max_size=5))
def test_kernel_matches_shapely(point, vertices):
    """The distance is the planar distance to the line; the fraction is in [0, 1]."""
    distance, fraction = _project(point, vertices)
    line = LineString(vertices)

    assert distance == pytest.approx(Point(point).distance(line), abs=1e-9)
    if line.length > 0:
        assert 0.0 <= fraction <= 1.0
        # The projected point is on the line at that share of its length.
        q = line.interpolate(fraction, normalized=True)
        assert Point(point).distance(q) == pytest.approx(distance, abs=1e-6)
    else:
        assert math.isnan(fraction)


# Stops ---------------------------------------------------------------------


def _worked():
    lines = _lines([9, 10], [[(100, 100), (100, 0)], [(0, 100), (0, 0)]])

    return lines, _points([(10, 25), (60, 50), (1000, 1000)])


@pytest.mark.parametrize(
    "value",
    [
        0,
        -1,
        "200",
        True,
        np.bool_(True),
        float("nan"),
        [200],
        None.__class__,
        np.int64(200),
        np.float32(200),
    ],
)
def test_search_radius_invalid(value):
    """A value that is not one int or float greater than 0 stops (B-2, P-1)."""
    lines, points = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, search_radius=value)

    assert str(info.value) == msg("search_radius_invalid")


@pytest.mark.parametrize(
    "value", [0, -1, "10", True, float("nan"), [10], np.int64(10), np.float32(10)]
)
def test_precision_invalid(value):
    """A precision given and not one int or float greater than 0 stops; None does not."""
    lines, points = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, precision=value)

    assert str(info.value) == msg("precision_invalid")
    assert len(index_points_to_lines(lines, points, precision=None)) == 2


@pytest.mark.parametrize(
    "value",
    [0, -1, 1.5, True, np.bool_(True), "1", None, 0.0, np.int64(2), np.float32(2)],
)
def test_max_matches_invalid(value):
    """max_matches that is not an int or whole float of 1 or more stops (B-2, P-1)."""
    lines, points = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, max_matches=value)

    assert str(info.value) == msg("max_matches_invalid")


def test_whole_float_and_numpy_float64_are_numbers():
    """2.0 and numpy.float64 (a float) read as the same number as a Python one."""
    lines, points = _worked()
    expected = index_points_to_lines(lines, points, search_radius=200, max_matches=2)

    for radius, matches in ((np.float64(200), np.float64(2)), (200.0, 2.0)):
        pd.testing.assert_frame_equal(
            index_points_to_lines(
                lines,
                points,
                search_radius=radius,
                precision=radius,
                max_matches=matches,
            ),
            expected,
        )


def test_points_not_geometry_are_all_named():
    """A table with no geometry names every position, counted from 1."""
    lines, _ = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, pd.DataFrame({"x": [1, 2]}))

    assert str(info.value) == msg("points_geometry_invalid", rows="1, 2")


def test_points_that_are_empty_or_not_points_are_named_by_position():
    """Each such feature is named by position, in order."""
    lines, _ = _worked()
    points = gpd.GeoDataFrame(
        geometry=[Point(1, 1), Point(), LineString([(0, 0), (1, 1)]), None],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points)

    assert str(info.value) == msg("points_geometry_invalid", rows="2, 3, 4")


def test_flowlines_that_are_not_lines_are_named_by_id():
    """Each flowline with empty, missing, or point geometry is named, in row order."""
    lines = gpd.GeoDataFrame(
        {"id": [5, 6, 7, 8]},
        geometry=[None, LineString([(0, 0), (1, 1)]), Point(0, 0), LineString()],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, _points([(0, 0)]))

    assert str(info.value) == msg("index_lines_geometry_invalid", rows="5, 7, 8")


def test_ids_and_aggregate_ids_stops():
    """The ids and aggregate_ids stops carry their catalog text."""
    lines, points = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, ids=["9"] * 3, aggregate_ids=["a"] * 3)
    assert str(info.value) == msg("aggregate_ids_with_ids")

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, ids=["9", "10"])
    assert str(info.value) == msg("index_ids_length", ids=2, points=3)

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, ids=["9", None, "11"])
    assert str(info.value) == msg("index_ids_unknown", rows="NA, 11")

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, aggregate_ids=["a"] * 3)
    assert str(info.value) == msg("aggregate_id_required")


def test_aggregate_ids_length_and_missing():
    """A wrong length and a missing value stop, the points named from 1."""
    lines = _lines(
        [1, 2],
        [[(0, 100), (0, 0)], [(100, 100), (100, 0)]],
        REACHCODE=["A", "B"],
    )
    points = _points([(1, 50), (99, 50), (50, 50)])

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, aggregate_ids=["A"])
    assert str(info.value) == msg("aggregate_ids_length", ids=1, points=3)

    with pytest.raises(HydroloomError) as info:
        index_points_to_lines(lines, points, aggregate_ids=["A", None, float("nan")])
    assert str(info.value) == msg("aggregate_ids_missing", rows="2, 3")


def test_geographic_points_raise_naming_the_crs():
    """Python raises on points in a geographic CRS (G-4)."""
    lines, _ = _worked()

    with pytest.raises(CRSError) as info:
        index_points_to_lines(lines, _points([(-75, 40)], crs=4326))

    assert str(info.value) == msg("points_crs_geographic", crs="WGS 84")


def test_no_crs_on_either_raises():
    """No CRS on the points, or on the flowlines, raises index_crs_missing."""
    lines, points = _worked()

    for bad_lines, bad_points in (
        (lines, points.set_crs(None, allow_override=True)),
        (lines.set_crs(None, allow_override=True), points),
    ):
        with pytest.raises(CRSError) as info:
            index_points_to_lines(bad_lines, bad_points)
        assert str(info.value) == msg("index_crs_missing")


def test_no_geometry_and_no_id():
    """A plain table has no geometry; a table with no id has no identifier."""
    with pytest.raises(Exception, match="no geometry column"):
        index_points_to_lines(pd.DataFrame({"id": [1]}), _points([(0, 0)]))

    lines = gpd.GeoDataFrame(
        {"a": [1]}, geometry=[LineString([(0, 0), (1, 1)])], crs=5070
    )
    with pytest.raises(Exception, match="No column was recognized as id"):
        index_points_to_lines(lines, _points([(0, 0)]))


# Warnings ------------------------------------------------------------------


def _warnings(call):
    with warnings.catch_warnings(record=True) as record:
        warnings.simplefilter("always")
        out = call()

    return out, [w for w in record if issubclass(w.category, HydroloomWarning)]


def test_precision_over_radius_warns_and_goes_on():
    """A precision greater than search_radius warns with both values (G-8)."""
    lines, points = _worked()
    out, caught = _warnings(
        lambda: index_points_to_lines(lines, points, search_radius=100, precision=300)
    )

    assert [str(w.message) for w in caught] == [
        msg("precision_exceeds_search_radius", precision=300.0, search_radius=100.0)
    ]
    assert len(out) == 2


def test_zero_length_flowline_names_each_once_in_result_order():
    """A point indexed to a zero-length flowline gets id_measure 0 and a warning."""
    lines = _lines([7, 3], [[(0, 0), (0, 0)], [(500, 500), (500, 600)]])
    points = _points([(1, 0), (2, 0)])
    out, caught = _warnings(lambda: index_points_to_lines(lines, points))

    assert out["id_measure"].tolist() == [0.0, 0.0]
    assert [str(w.message) for w in caught] == [msg("line_zero_length", rows="7")]


def test_multipart_flowline_is_read_as_one_line_and_named():
    """The two parts join in stored order; a single-part multi line is not named."""
    lines = gpd.GeoDataFrame(
        {"id": [1, 2]},
        geometry=[
            MultiLineString([[(0, 0), (0, 50)], [(0, 50), (0, 100)]]),
            MultiLineString([[(100, 0), (100, 100)]]),
        ],
        crs=5070,
    )
    one_line = _lines(
        [1, 2],
        [[(0, 0), (0, 50), (0, 50), (0, 100)], [(100, 0), (100, 100)]],
    )
    points = _points([(10, 25), (90, 25)])
    out, caught = _warnings(lambda: index_points_to_lines(lines, points))

    # Read as one line through the parts, so the same rows as the joined line.
    pd.testing.assert_frame_equal(out, index_points_to_lines(one_line, points))
    assert [str(w.message) for w in caught] == [
        msg("lines_multipart_combined", rows="1")
    ]


def test_network_in_another_crs_is_transformed_with_a_warning():
    """The flowlines move to the points' CRS; the rows follow (G-5)."""
    lines, points = _worked()
    expected = index_points_to_lines(lines, points)
    out, caught = _warnings(
        lambda: index_points_to_lines(lines.to_crs(2264), points.to_crs(5070))
    )

    assert len(caught) == 1
    assert caught[0].message.args[0].startswith("The flowlines are in ")
    pd.testing.assert_frame_equal(out, expected, atol=1e-6)


# Interface -----------------------------------------------------------------


def test_returns_a_plain_table_with_the_columns_in_order():
    """The result is a DataFrame on a fresh index, without geometry."""
    lines, points = _worked()
    out = index_points_to_lines(lines.iloc[::-1], points)

    assert type(out) is pd.DataFrame
    assert list(out.columns) == ["point_id", "id", "id_measure", "offset"]
    assert out.index.equals(pd.RangeIndex(2))
    assert out.dtypes.tolist() == [object, object, np.float64, np.float64]
    # The rows do not depend on the order of the flowlines.
    pd.testing.assert_frame_equal(out, index_points_to_lines(lines, points))


def test_points_may_be_a_geoseries():
    """A GeoSeries of points is read as a GeoDataFrame's geometry is."""
    lines, points = _worked()

    pd.testing.assert_frame_equal(
        index_points_to_lines(lines, points.geometry),
        index_points_to_lines(lines, points),
    )


def test_callers_names_and_aggregate_measure():
    """id, aggregate_id, and the measure come back under the caller's names."""
    vertices = [[(0, 100), (0, 0)], [(0, 200), (0, 100)]]
    points = _points([(3, 150)])
    lines = _lines(
        [1, 2],
        vertices,
        REACHCODE=["A", "A"],
        FromMeas=[0.0, 50.0],
        ToMeas=[50.0, 100.0],
    ).rename(columns={"id": "COMID"})
    hy_names = _lines(
        [1, 2],
        vertices,
        aggregate_id=["A", "A"],
        aggregate_id_from_measure=[0.0, 50.0],
        aggregate_id_to_measure=[50.0, 100.0],
    )
    out = index_points_to_lines(lines, points)

    assert list(out.columns) == [
        "point_id",
        "COMID",
        "id_measure",
        "REACHCODE",
        "REACHCODE_measure",
        "offset",
    ]
    # The same rows as the call under hydroloom's names.
    expected = index_points_to_lines(hy_names, points).rename(
        columns={
            "id": "COMID",
            "aggregate_id": "REACHCODE",
            "aggregate_id_measure": "REACHCODE_measure",
        }
    )
    pd.testing.assert_frame_equal(out, expected)


def test_aggregate_without_measures_has_no_measure_column():
    """aggregate_id alone gives aggregate_id and no measure (Signature)."""
    lines = _lines([1], [[(0, 100), (0, 0)]], REACHCODE=["A"])
    out = index_points_to_lines(lines, _points([(1, 1)]))

    assert list(out.columns) == ["point_id", "id", "id_measure", "REACHCODE", "offset"]


def test_state_plane_offsets_are_meters():
    """In feet, search_radius, precision, and offset are meters (G-2, G-4)."""
    lines, points = _worked()
    expected = index_points_to_lines(lines, points)
    feet = index_points_to_lines(
        lines.to_crs(2264), points.to_crs(2264), search_radius=200, precision=50
    )

    assert feet["id"].tolist() == expected["id"].tolist()
    assert feet["offset"].to_numpy() == pytest.approx(expected["offset"], abs=0.5)


def test_search_radius_boundary_is_a_candidate():
    """A vertex exactly search_radius away makes a candidate; farther does not."""
    lines = _lines([1], [[(10, 0), (10, 100)]])

    assert len(index_points_to_lines(lines, _points([(0, 0)]), search_radius=10)) == 1
    assert len(index_points_to_lines(lines, _points([(0, 0)]), search_radius=9.9)) == 0


def test_zero_points_give_typed_empty_columns():
    """Zero points give zero rows with every column typed (I-11)."""
    lines, _ = _worked()
    out = index_points_to_lines(lines, _points([]))

    assert list(out.columns) == ["point_id", "id", "id_measure", "offset"]
    assert len(out) == 0
    assert out.dtypes.tolist() == [object, object, np.float64, np.float64]


def test_ids_keep_the_named_flowline_only():
    """With ids, the named flowline alone, where it is a candidate."""
    lines, points = _worked()
    named = [9, "10", 9]
    out = index_points_to_lines(lines, points, ids=named, max_matches=2)

    # Each row is on the flowline its point names, read as text; the third
    # point's flowline is out of reach, so it has no row.
    assert out["id"].tolist() == [str(named[int(p) - 1]) for p in out["point_id"]]
    assert "3" not in out["point_id"].tolist()
    assert len(out) == 2


def test_point_ids_sort_as_positions_not_text():
    """Rows follow the points by position: point 10 comes after point 9."""
    lines = _lines([1], [[(0, 100), (0, 0)]])
    points = _points([(1, i) for i in range(1, 12)])
    out = index_points_to_lines(lines, points)

    assert out["point_id"].tolist() == [str(i) for i in range(1, 12)]


def test_boundary_rule_input_order_does_not_change_the_rows():
    """The three flowlines at a vertex give the same rows in either input order."""
    vertices = [[(0, 200), (0, 100)], [(0, 100), (0, 0)], [(-100, 100), (0, 100)]]
    points = _points([(10, 100)])
    out = index_points_to_lines(_lines([1, 2, 3], vertices), points, max_matches=3)
    flipped = index_points_to_lines(
        _lines([3, 2, 1], vertices[::-1]), points, max_matches=3
    )

    assert len(out) == 3
    pd.testing.assert_frame_equal(out, flipped)


def test_doctest():
    """The hand-written example runs."""
    assert run_doctest(index_points_to_lines, "index_points_to_lines").failed == 0


# Properties ----------------------------------------------------------------


@st.composite
def _cases(draw):
    n = draw(st.integers(1, 4))
    ids = draw(st.lists(st.integers(1, 30), min_size=n, max_size=n, unique=True))
    vertices = draw(
        st.lists(st.lists(_VERTEX, min_size=2, max_size=4), min_size=n, max_size=n)
    )
    points = draw(st.lists(_VERTEX, min_size=0, max_size=4))
    radius = draw(st.sampled_from([1, 3, 5, 10, 30]))
    matches = draw(st.integers(1, 3))

    return ids, vertices, points, radius, matches


def _call(ids, vertices, points, **kw):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)

        return index_points_to_lines(_lines(ids, vertices), _points(points), **kw)


@PROPERTY
@given(_cases())
def test_rows_hold_the_postconditions(case):
    """Order, counts, ranges, and the distance to the line hold on any input."""
    ids, vertices, points, radius, matches = case
    out = _call(ids, vertices, points, search_radius=radius, max_matches=matches)
    by_id = {str(i): LineString(v) for i, v in zip(ids, vertices, strict=True)}

    position = out["point_id"].astype(int).tolist()
    assert position == sorted(position)
    assert set(position) <= set(range(1, len(points) + 1))
    for point_id, rows in out.groupby("point_id", sort=False):
        assert len(rows) <= matches
        ranks = np.round(rows["offset"].to_numpy()).tolist()
        assert ranks == sorted(ranks)
        point = Point(points[int(point_id) - 1])
        for _, row in rows.iterrows():
            assert 0.0 <= row["id_measure"] <= 100.0
            assert row["offset"] <= radius
            assert row["offset"] == pytest.approx(
                point.distance(by_id[row["id"]]), abs=1e-9
            )
        assert len(set(rows["id"])) == len(rows)


@PROPERTY
@given(_cases())
def test_rows_are_the_first_candidates_in_rank_order(case):
    """Each point gets the candidates nearest by rank, as many as max_matches."""
    ids, vertices, points, radius, matches = case
    out = _call(ids, vertices, points, search_radius=radius, max_matches=matches)

    for k, xy in enumerate(points, start=1):
        near = sorted(
            (round(Point(xy).distance(LineString(v))), str(i))
            for i, v in zip(ids, vertices, strict=True)
            if any(math.dist(xy, c) <= radius for c in v)
        )
        rows = out[out["point_id"] == str(k)]
        assert len(rows) == min(matches, len(near))
        if len(rows):
            kept = np.round(rows["offset"].to_numpy()).astype(int).tolist()
            cut = max(kept)
            assert kept == sorted(r for r, _ in near)[: len(kept)]
            # No left-out candidate ranks ahead of the last kept row.
            assert all(r >= cut for r, i in near if i not in set(rows["id"]))


@PROPERTY
@given(_cases())
def test_precision_changes_no_offset_or_measure(case):
    """A pair found with and without precision has the same offset and measure."""
    ids, vertices, points, radius, matches = case
    plain = _call(ids, vertices, points, search_radius=radius, max_matches=4)
    dense = _call(
        ids, vertices, points, search_radius=radius, precision=2, max_matches=4
    )
    keyed = plain.set_index(["point_id", "id"])
    other = dense.set_index(["point_id", "id"])
    shared = keyed.index.intersection(other.index)

    if len(shared):
        pd.testing.assert_frame_equal(keyed.loc[shared], other.loc[shared])


@PROPERTY
@given(_cases(), st.randoms(use_true_random=False))
def test_permuted_rows_give_the_same_rows(case, random):
    """D-7: the rows do not depend on the input row order of the flowlines."""
    ids, vertices, points, radius, matches = case
    order = list(range(len(ids)))
    random.shuffle(order)
    base = _call(ids, vertices, points, search_radius=radius, max_matches=matches)
    shuffled = _call(
        [ids[k] for k in order],
        [vertices[k] for k in order],
        points,
        search_radius=radius,
        max_matches=matches,
    )

    pd.testing.assert_frame_equal(base, shuffled)


_LABELS = ["a", "b"]


@st.composite
def _labeled_cases(draw):
    # A case, with an aggregate_id and two measures per flowline, and an id and
    # an aggregate_id per point.
    ids, vertices, points, radius, matches = draw(_cases())
    n, k = len(ids), len(points)
    labels = draw(st.lists(st.sampled_from(_LABELS), min_size=n, max_size=n))
    low = draw(st.lists(st.integers(0, 100), min_size=n, max_size=n))
    high = draw(st.lists(st.integers(0, 100), min_size=n, max_size=n))
    named = draw(st.lists(st.sampled_from(ids), min_size=k, max_size=k))
    wanted = draw(st.lists(st.sampled_from(_LABELS), min_size=k, max_size=k))

    return ids, vertices, points, radius, matches, labels, low, high, named, wanted


def _labeled_lines(ids, vertices, labels, low, high):
    return _lines(
        ids,
        vertices,
        aggregate_id=labels,
        aggregate_id_from_measure=[float(v) for v in low],
        aggregate_id_to_measure=[float(v) for v in high],
    )


def _call_lines(lines, points, **kw):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)

        return index_points_to_lines(lines, _points(points), **kw)


def _in_reach(xy, vertices, radius):
    return any(math.dist(xy, c) <= radius for c in vertices)


@PROPERTY
@given(_cases())
def test_equal_rank_rows_are_in_identifier_byte_order(case):
    """Rows of one rank follow byte order of id, but for the boundary rule (G-9).

    A row at its flowline's outlet follows the first row, in byte order, whose
    flowline starts at that vertex; the rest of the rank keeps byte order.
    """
    ids, vertices, points, radius, matches = case
    out = _call(ids, vertices, points, search_radius=radius, max_matches=4)
    line = {str(i): LineString(v) for i, v in zip(ids, vertices, strict=True)}

    def first(row):
        return line[row["id"]].coords[0]

    def last(row):
        return line[row["id"]].coords[-1]

    for _, rows in out.groupby("point_id", sort=False):
        ranks = np.round(rows["offset"].to_numpy())
        for rank in sorted(set(ranks.tolist())):
            group = [r for _, r in rows[ranks == rank].iterrows()]
            starts = [
                j
                for j, r in enumerate(group)
                if r["id_measure"] == 100.0 and line[r["id"]].length > 0
            ]
            moved = [
                k
                for k, r in enumerate(group)
                if r["id_measure"] == 0.0
                and line[r["id"]].length > 0
                and any(first(group[j]) == last(r) for j in starts)
            ]
            rest = [r["id"] for k, r in enumerate(group) if k not in moved]
            assert rest == sorted(rest)
            for k in moved:
                joined = [j for j in starts if first(group[j]) == last(group[k])]
                inlet = min(joined, key=lambda j: group[j]["id"])
                assert inlet < k
                assert all(j in moved for j in range(inlet + 1, k))


@PROPERTY
@given(_labeled_cases())
def test_ids_give_the_named_flowline_alone(case):
    """With ids, a row's id is the point's ids value, one row at most."""
    ids, vertices, points, radius, matches, labels, low, high, named, _ = case
    out = _call_lines(
        _lines(ids, vertices),
        points,
        search_radius=radius,
        max_matches=matches,
        ids=named,
    )
    by_id = {i: v for i, v in zip(ids, vertices, strict=True)}

    assert out["point_id"].is_unique
    for _, row in out.iterrows():
        assert row["id"] == str(named[int(row["point_id"]) - 1])
    # A named flowline within reach of its point has its row.
    reached = [
        str(k)
        for k, (xy, i) in enumerate(zip(points, named, strict=True), start=1)
        if _in_reach(xy, by_id[i], radius)
    ]
    assert out["point_id"].tolist() == reached


@PROPERTY
@given(_labeled_cases())
def test_aggregate_ids_give_flowlines_that_carry_them(case):
    """With aggregate_ids, a row's flowline carries the point's aggregate_id."""
    ids, vertices, points, radius, matches, labels, low, high, _, wanted = case
    lines = _labeled_lines(ids, vertices, labels, low, high)
    out = _call_lines(
        lines, points, search_radius=radius, max_matches=matches, aggregate_ids=wanted
    )
    label = {str(i): s for i, s in zip(ids, labels, strict=True)}

    for _, row in out.iterrows():
        assert label[row["id"]] == wanted[int(row["point_id"]) - 1]
        assert row["aggregate_id"] == wanted[int(row["point_id"]) - 1]
    # The first max_matches of the candidates that carry the label.
    for k, (xy, tag) in enumerate(zip(points, wanted, strict=True), start=1):
        candidates = [
            i
            for i, v, s in zip(ids, vertices, labels, strict=True)
            if s == tag and _in_reach(xy, v, radius)
        ]
        assert (out["point_id"] == str(k)).sum() == min(matches, len(candidates))


@PROPERTY
@given(_labeled_cases())
def test_aggregate_id_measure_lies_between_the_two_measures(case):
    """aggregate_id_measure is between the from and to measures of its flowline."""
    ids, vertices, points, radius, matches, labels, low, high, _, _ = case
    lines = _labeled_lines(ids, vertices, labels, low, high)
    out = _call_lines(lines, points, search_radius=radius, max_matches=4)
    bounds = {
        str(i): (min(a, b), max(a, b)) for i, a, b in zip(ids, low, high, strict=True)
    }

    for _, row in out.iterrows():
        lo, hi = bounds[row["id"]]
        assert lo <= row["aggregate_id_measure"] <= hi
        assert row["aggregate_id_measure"] == round(row["aggregate_id_measure"], 4)
