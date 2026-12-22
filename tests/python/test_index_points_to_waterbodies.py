"""index_points_to_waterbodies: the stops, the interface, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the full text of each stop, the frame the function returns, a result
compared with another call's result where no manifest row exists, and the
Postconditions of index_points_to_waterbodies.md as properties against a
reference written from the Definition alone.
"""

from __future__ import annotations

import warnings

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.affinity import scale
from shapely.geometry import (
    LineString,
    MultiPoint,
    MultiPolygon,
    Point,
    Polygon,
    box,
)

from conformance import run_doctest
from hydroloom import index_points_to_waterbodies
from hydroloom.errors import (
    CRSError,
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


def _waterbodies(ids, shapes, crs=5070, column="wbid", **columns):
    return gpd.GeoDataFrame({column: ids, **columns}, geometry=shapes, crs=crs)


def _points(xy, crs=5070):
    return gpd.GeoDataFrame(geometry=[Point(p) for p in xy], crs=crs)


def _flines(ids, wbids, topo_sort):
    return pd.DataFrame({"id": ids, "wbid": wbids, "topo_sort": topo_sort})


def _worked():
    """Return the worked example of the description: 10 is a square, 9 a rectangle."""
    waterbodies = _waterbodies([10, 9], [box(0, 0, 100, 100), box(300, 0, 700, 100)])
    points = _points([(50, 50), (150, 50), (500, 150), (1000, 1000)])

    return waterbodies, points


def _rows(frame):
    return frame.astype(object).where(frame.notna(), None).to_numpy().tolist()


# Stops ---------------------------------------------------------------------


@pytest.mark.parametrize(
    "value", [0, -1, "200", True, np.bool_(True), float("nan"), [200], None.__class__]
)
def test_search_radius_invalid(value):
    """A value that is not one number greater than 0 stops (B-2)."""
    waterbodies, points = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points, search_radius=value)

    assert str(info.value) == msg("waterbodies_search_radius_invalid")


def test_whole_float_and_numpy_numbers_are_numbers():
    """200, 200.0, and numpy numbers read as the same radius."""
    waterbodies, points = _worked()
    expected = index_points_to_waterbodies(waterbodies, points, search_radius=200)

    for radius in (200.0, np.float64(200), np.int64(200)):
        pd.testing.assert_frame_equal(
            index_points_to_waterbodies(waterbodies, points, search_radius=radius),
            expected,
        )


def test_no_geometry_stops_with_a_representation_error():
    """A plain table, or a table with no active geometry, has no polygons (G-14)."""
    _, points = _worked()

    for bad in (pd.DataFrame({"wbid": [1]}), gpd.GeoDataFrame({"wbid": [1]})):
        with pytest.raises(RepresentationError) as info:
            index_points_to_waterbodies(bad, points)
        assert str(info.value) == msg("waterbodies_geometry_required")


def test_no_identifier_column_stops():
    """A table with no wbid or waterbody alias column stops."""
    _, points = _worked()
    waterbodies = _waterbodies([1], [box(0, 0, 1, 1)], column="name")

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_wbid_required")


def test_missing_wbid_is_named_by_position():
    """A missing identifier is named by position counted from 1 (RULES B-2)."""
    _, points = _worked()
    waterbodies = _waterbodies(
        [1, None, 3, np.nan], [box(0, 0, 1, 1)] * 4, column="wbid"
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_wbid_missing", rows="2, 4")


def test_waterbodies_that_are_not_polygons_are_named_by_id():
    """Empty, missing, and non-polygon geometry is named by identifier, in row order."""
    _, points = _worked()
    waterbodies = _waterbodies(
        [5, 6, 7, 8, 9],
        [None, box(0, 0, 1, 1), LineString([(0, 0), (1, 1)]), Polygon(), Point(0, 0)],
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_geometry_invalid", rows="5, 7, 8, 9")


def test_multipart_waterbody_is_named_and_single_part_is_not():
    """Only a MULTIPOLYGON of more than one part stops, named by identifier."""
    _, points = _worked()
    waterbodies = _waterbodies(
        [1, 2],
        [
            MultiPolygon([box(0, 0, 1, 1), box(5, 5, 6, 6)]),
            MultiPolygon([box(0, 0, 100, 100)]),
        ],
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_multipart", rows="1")


def test_points_that_are_not_points_are_named_by_position():
    """Empty, missing, line, and MULTIPOINT features are named from 1 (G-10, G-13)."""
    waterbodies, _ = _worked()
    points = gpd.GeoDataFrame(
        geometry=[
            Point(1, 1),
            Point(),
            LineString([(0, 0), (1, 1)]),
            None,
            MultiPoint([(0, 0), (1, 1)]),
        ],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_points_invalid", rows="2, 3, 4, 5")


def test_multipoint_stops_with_the_points_key():
    """A MULTIPOINT point, the Edge-cases sentence, raises the key the description names."""
    waterbodies, _ = _worked()
    points = gpd.GeoDataFrame(geometry=[MultiPoint([(50, 50)])], crs=5070)

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points)

    assert str(info.value) == msg("waterbodies_points_invalid", rows="1")


def test_points_with_no_geometry_are_all_named():
    """A table with no geometry names every position, counted from 1."""
    waterbodies, _ = _worked()

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, pd.DataFrame({"x": [1, 2]}))

    assert str(info.value) == msg("waterbodies_points_invalid", rows="1, 2")


def test_flines_without_a_column_names_it():
    """A flines table lacking a column names what is missing, in order."""
    waterbodies, points = _worked()

    for columns, missing in (
        (["id", "wbid"], "topo_sort"),
        (["id", "topo_sort"], "wbid"),
        (["id"], "wbid, topo_sort"),
    ):
        flines = _flines([1], [10], [1])[columns]
        with pytest.raises(HydroloomError) as info:
            index_points_to_waterbodies(waterbodies, points, flines)
        assert str(info.value) == msg(
            "waterbodies_flines_columns_missing", columns=missing
        )


def test_reached_flowline_without_topo_sort_stops_and_others_do_not():
    """A flowline of a reached waterbody with no topo_sort is named; others are not."""
    waterbodies, points = _worked()
    flines = _flines([1, 2, 3, 4], [10, 10, 9, 77], [5, None, 1, None])

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(waterbodies, points, flines)
    assert str(info.value) == msg("waterbodies_outlet_topo_sort_missing", rows="2")

    # Waterbody 77 is reached by no point, so its flowline needs none.
    flines = _flines([1, 3, 4], [10, 9, 77], [5, 1, None])
    assert index_points_to_waterbodies(waterbodies, points, flines)[
        "wb_outlet_id"
    ].tolist() == ["1", "1", "3", None]


def test_geographic_points_raise_naming_the_crs():
    """Python raises on points in a geographic CRS (G-4)."""
    waterbodies, _ = _worked()

    with pytest.raises(CRSError) as info:
        index_points_to_waterbodies(waterbodies, _points([(-75, 40)], crs=4326))

    assert str(info.value) == msg("waterbodies_crs_geographic", crs="WGS 84")


def test_no_crs_on_either_raises():
    """No CRS on the points, or on the waterbodies, raises waterbodies_crs_missing."""
    waterbodies, points = _worked()

    for bad_waterbodies, bad_points in (
        (waterbodies, points.set_crs(None, allow_override=True)),
        (waterbodies.set_crs(None, allow_override=True), points),
    ):
        with pytest.raises(CRSError) as info:
            index_points_to_waterbodies(bad_waterbodies, bad_points)
        assert str(info.value) == msg("waterbodies_crs_missing")


# Warnings and units --------------------------------------------------------


def _warnings(call):
    with warnings.catch_warnings(record=True) as record:
        warnings.simplefilter("always")
        out = call()

    return out, [w for w in record if issubclass(w.category, HydroloomWarning)]


def test_waterbodies_in_another_crs_are_transformed_with_a_warning():
    """The waterbodies move to the points' CRS; the rows follow (G-5)."""
    waterbodies, points = _worked()
    expected = index_points_to_waterbodies(waterbodies, points)
    out, caught = _warnings(
        lambda: index_points_to_waterbodies(waterbodies.to_crs(2264), points)
    )

    assert len(caught) == 1
    assert str(caught[0].message).startswith("The waterbodies are in ")
    pd.testing.assert_frame_equal(out, expected, atol=1e-6)


def test_state_plane_distances_are_meters():
    """In feet, search_radius and near_wb_dist are meters (G-2, G-4)."""
    waterbodies, points = _worked()
    expected = index_points_to_waterbodies(waterbodies, points)
    # The same geometry written in US survey feet: a foot is 1200/3937 m.
    feet = 3937 / 1200
    shapes = [scale(g, feet, feet, origin=(0, 0)) for g in waterbodies.geometry]
    xy = [(p.x * feet, p.y * feet) for p in points.geometry]
    out = index_points_to_waterbodies(
        _waterbodies(waterbodies["wbid"].tolist(), shapes, crs=2264),
        _points(xy, crs=2264),
        search_radius=200,
    )

    assert out["near_wbid"].tolist() == expected["near_wbid"].tolist()
    assert out["in_wbid"].tolist() == expected["in_wbid"].tolist()
    pd.testing.assert_series_equal(
        out["near_wb_dist"], expected["near_wb_dist"], atol=1e-9
    )


# Interface -----------------------------------------------------------------


def test_returns_a_plain_table_on_a_fresh_index():
    """The result is a DataFrame on a fresh index, with or without flines.

    The rows are the manifest case's (_worked_example_flines); here the
    waterbody row order changes and the rows stay the same, and the table
    without flines is the same columns less the outlet.
    """
    waterbodies, points = _worked()
    flines = _flines([1, 2, 3, 4], [10, 10, None, 9], [5, 3, 2, 1])
    out = index_points_to_waterbodies(waterbodies.iloc[::-1], points, flines)

    assert type(out) is pd.DataFrame
    assert list(out.columns) == ["near_wbid", "near_wb_dist", "in_wbid", "wb_outlet_id"]
    assert out.index.equals(pd.RangeIndex(len(points)))
    assert out.dtypes.tolist() == [object, np.float64, object, object]
    pd.testing.assert_frame_equal(
        out, index_points_to_waterbodies(waterbodies, points, flines)
    )

    plain = index_points_to_waterbodies(waterbodies, points)
    assert type(plain) is pd.DataFrame
    assert list(plain.columns) == ["near_wbid", "near_wb_dist", "in_wbid"]
    pd.testing.assert_frame_equal(plain, out[list(plain.columns)])


def test_points_may_be_a_geoseries():
    """A GeoSeries of points is read as a GeoDataFrame's geometry is."""
    waterbodies, points = _worked()

    pd.testing.assert_frame_equal(
        index_points_to_waterbodies(waterbodies, points.geometry),
        index_points_to_waterbodies(waterbodies, points),
    )


def test_comid_waterbodies_keep_the_hydroloom_names():
    """COMID is read as wbid and the result keeps the hydroloom names (B-4, B-5)."""
    waterbodies, points = _worked()
    comid = waterbodies.rename(columns={"wbid": "COMID"})
    flines = _flines([1, 2], [10, 9], [2, 1])

    assert list(index_points_to_waterbodies(comid, points).columns) == [
        "near_wbid",
        "near_wb_dist",
        "in_wbid",
    ]
    out = index_points_to_waterbodies(comid, points, flines)
    assert list(out.columns) == ["near_wbid", "near_wb_dist", "in_wbid", "wb_outlet_id"]
    pd.testing.assert_frame_equal(
        out, index_points_to_waterbodies(waterbodies, points, flines)
    )


@pytest.mark.parametrize("alias", ["comid", "Permanent_Identifier", "id3dhp", "WBID"])
def test_waterbody_aliases_are_read_as_wbid(alias):
    """Each waterbody alias, in any case, is the identifier column (B-4)."""
    waterbodies, points = _worked()

    pd.testing.assert_frame_equal(
        index_points_to_waterbodies(
            waterbodies.rename(columns={"wbid": alias}), points
        ),
        index_points_to_waterbodies(waterbodies, points),
    )


def test_two_identifier_columns_stop_naming_them_in_column_order():
    """Two identifier columns, wbid and COMID, stop and are named as the input names them."""
    waterbodies, points = _worked()
    both = waterbodies.assign(COMID=[501, 502])

    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(both, points)

    assert str(info.value) == msg("waterbodies_wbid_conflict", columns="wbid, COMID")


def test_waterbody_identifier_is_ingested_as_as_hy_does():
    """A fractional or infinite number stops by row (I-2); a flowline alias is not one."""
    waterbodies, points = _worked()

    for values, key in (
        ([1.0, 2.5], "identifier_not_whole"),
        ([1.0, np.inf], "identifier_not_finite"),
    ):
        bad = waterbodies.assign(wbid=values)
        with pytest.raises(HydroloomError) as info:
            index_points_to_waterbodies(bad, points)
        assert str(info.value) == msg(key, column="wbid", rows="2")

    # NHDPlus WBAreaComI is a flowline alias of wbid, not a waterbody one.
    other = waterbodies.rename(columns={"wbid": "WBAreaComI"})
    with pytest.raises(HydroloomError) as info:
        index_points_to_waterbodies(other, points)
    assert str(info.value) == msg("waterbodies_wbid_required")


def test_nhdplushr_table_reads_permanent_identifier_beside_nhdplusid():
    """NHDPlusID is not a waterbody alias: the table reads like its wbid twin (B-4).

    A real NHDPlusHR NHDWaterbody carries both columns, whichever comes first.
    The manifest case `_nhdplushr` holds the rows; here the frame is the wbid
    table's and no waterbodies_wbid_conflict is raised.
    """
    guids = [
        "{5F2C0D4E-6B1A-4F37-9C58-0A1B2C3D4E5F}",
        "{0E1D2C3B-4A59-4687-8796-A5B4C3D2E1F0}",
    ]
    shapes = [box(0, 0, 100, 100), box(300, 0, 700, 100)]
    points = _points([(50, 50), (150, 50), (500, 150), (1000, 1000)])
    flines = _flines([1, 2, 3], guids + [None], [5, 3, 2])
    twin = _waterbodies(guids, shapes)

    for first in ("Permanent_Identifier", "NHDPlusID"):
        hr = _waterbodies(
            guids, shapes, column="Permanent_Identifier", NHDPlusID=[5001, 5002]
        )
        columns = ["Permanent_Identifier", "NHDPlusID"]
        hr = hr[columns[:: 1 if first == "Permanent_Identifier" else -1] + ["geometry"]]

        for args in ((points,), (points, flines)):
            pd.testing.assert_frame_equal(
                index_points_to_waterbodies(hr, *args),
                index_points_to_waterbodies(twin, *args),
            )


def test_repeated_waterbody_identifier_is_read_as_two_waterbodies():
    """Two disjoint waterbodies with one identifier give each point its own row.

    Each point is near one shape only, so its row is the row of a call on that
    shape alone, and the identifier is the same either way.
    """
    first, second = box(0, 0, 100, 100), box(300, 0, 700, 100)
    points = _points([(50, 50), (500, 150), (1000, 1000)])

    both = index_points_to_waterbodies(_waterbodies([10, 10], [first, second]), points)
    one = index_points_to_waterbodies(_waterbodies([10], [first]), points)
    other = index_points_to_waterbodies(_waterbodies([10], [second]), points)

    pd.testing.assert_frame_equal(both, one.where(one.notna(), other))
    assert both["near_wbid"].tolist()[:2] == ["10", "10"]


def test_single_part_multipolygon_is_read_as_its_polygon():
    """A MULTIPOLYGON of one part gives the rows of the POLYGON (D-01)."""
    waterbodies, points = _worked()
    multi = waterbodies.copy()
    multi["geometry"] = [MultiPolygon([g]) for g in waterbodies.geometry]

    pd.testing.assert_frame_equal(
        index_points_to_waterbodies(multi, points),
        index_points_to_waterbodies(waterbodies, points),
    )


def test_outlet_is_the_lowest_topo_sort_whatever_the_row_order():
    """A lake with a flowline leaving by each of two paths gets the lower topo_sort.

    The rule reads topo_sort only: no flag of a main path or a divergence is
    read (H-01), and the first row is not preferred.
    """
    waterbodies, points = _worked()
    leaves = [(11, 10, 4), (12, 10, 3), (13, 10, 6)]

    for rows in (leaves, leaves[::-1]):
        flines = _flines(*zip(*rows, strict=True))
        out = index_points_to_waterbodies(waterbodies, points.iloc[:1], flines)
        assert out["wb_outlet_id"].tolist() == ["12"]


def test_outlet_tie_takes_the_first_id_in_byte_order():
    """Two flowlines at the lowest topo_sort: '10' comes before '2' as text (D-1)."""
    waterbodies, points = _worked()
    flines = _flines([2, 10, 7], [10, 10, 10], [3, 3, 4])

    out = index_points_to_waterbodies(waterbodies, points.iloc[:1], flines)

    assert out["wb_outlet_id"].tolist() == ["10"]


def test_waterbody_no_flowline_carries_has_no_outlet():
    """A waterbody with no flowline, and a flowline with wbid 0, give no outlet."""
    waterbodies, points = _worked()
    flines = _flines([1, 2], [0, None], [1, 2])

    out = index_points_to_waterbodies(waterbodies, points, flines)

    assert out["wb_outlet_id"].isna().all()
    pd.testing.assert_frame_equal(
        out.drop(columns="wb_outlet_id"),
        index_points_to_waterbodies(waterbodies, points),
    )


def test_zero_points_give_typed_empty_columns():
    """Zero points give zero rows with every column typed (I-11)."""
    waterbodies, _ = _worked()
    flines = _flines([1], [10], [1])
    out = index_points_to_waterbodies(waterbodies, _points([]), flines)

    assert list(out.columns) == ["near_wbid", "near_wb_dist", "in_wbid", "wb_outlet_id"]
    assert len(out) == 0
    assert out.dtypes.tolist() == [object, np.float64, object, object]


def test_zero_waterbodies_give_missing_everywhere():
    """No waterbodies: every identifier and distance is missing."""
    _, points = _worked()
    waterbodies = _waterbodies([], [])
    out = index_points_to_waterbodies(waterbodies, points)

    assert _rows(out) == [[None, None, None]] * 4


def test_search_radius_boundary_is_a_candidate():
    """A shore exactly search_radius away is a candidate; farther is not."""
    waterbodies = _waterbodies([1], [box(10, 0, 20, 100)])
    point = _points([(0, 50)])

    # At the radius the row is the one a wider radius gives; under it, none.
    at_radius = index_points_to_waterbodies(waterbodies, point, search_radius=10)
    pd.testing.assert_frame_equal(
        at_radius, index_points_to_waterbodies(waterbodies, point, search_radius=200)
    )
    assert at_radius["near_wbid"].notna().all()
    assert (
        index_points_to_waterbodies(waterbodies, point, search_radius=9.9)["near_wbid"]
        .isna()
        .all()
    )


def test_point_in_an_island_is_not_in_the_waterbody():
    """The island's hole is not in the polygon, and its shore is the near one."""
    lake = Polygon(
        [(0, 0), (200, 0), (200, 200), (0, 200)],
        holes=[[(80, 80), (120, 80), (120, 120), (80, 120)]],
    )
    xy = [(100, 100), (20, 100)]
    out = index_points_to_waterbodies(_waterbodies([1], [lake]), _points(xy))

    # The rows are the manifest case's (_island); here they follow shapely.
    contains = [Point(p).intersects(lake) for p in xy]
    assert out["in_wbid"].notna().tolist() == contains
    assert not contains[0]
    assert out["near_wbid"].notna().all()
    assert out["near_wb_dist"].to_numpy() == pytest.approx(
        [Point(p).distance(lake.boundary) for p in xy], abs=1e-9
    )


def test_shared_boundary_point_is_in_the_first_id_in_byte_order():
    """On the edge 9 and 10 share, both are 0 m away and the first id as text wins."""
    ids = [9, 10]
    shapes = [box(0, 0, 100, 100), box(100, 0, 200, 100)]
    points = _points([(100, 50)])
    out = index_points_to_waterbodies(_waterbodies(ids, shapes), points)

    # D-1: byte order, so "10" before "9"; the row order of the input is not it.
    first = min(str(i) for i in ids)
    assert first != str(ids[0])
    assert out["in_wbid"].tolist() == [first]
    assert out["near_wbid"].tolist() == [first]
    assert out["near_wb_dist"].tolist() == [0.0]
    pd.testing.assert_frame_equal(
        out, index_points_to_waterbodies(_waterbodies(ids[::-1], shapes[::-1]), points)
    )


def test_doctest():
    """The hand-written example runs."""
    assert (
        run_doctest(index_points_to_waterbodies, "index_points_to_waterbodies").failed
        == 0
    )


# Properties ----------------------------------------------------------------


@st.composite
def _cases(draw):
    n = draw(st.integers(1, 4))
    ids = draw(st.lists(st.integers(1, 30), min_size=n, max_size=n, unique=True))
    corners = draw(
        st.lists(
            st.tuples(
                st.integers(0, 30),
                st.integers(0, 30),
                st.integers(1, 12),
                st.integers(1, 12),
            ),
            min_size=n,
            max_size=n,
        )
    )
    points = draw(
        st.lists(
            st.tuples(st.integers(-5, 45), st.integers(-5, 45)), min_size=0, max_size=5
        )
    )
    radius = draw(st.sampled_from([1, 3, 5, 10, 30]))
    shapes = [box(x, y, x + w, y + h) for x, y, w, h in corners]

    return ids, shapes, [(float(x), float(y)) for x, y in points], radius


def _call(ids, shapes, points, **kw):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)

        return index_points_to_waterbodies(
            _waterbodies(ids, shapes), _points(points), **kw
        )


def _reference(ids, shapes, xy, radius):
    """Return the Definition written with shapely: in, then near by rank and id."""
    point = Point(xy)
    inside = sorted(
        str(i) for i, s in zip(ids, shapes, strict=True) if s.intersects(point)
    )
    near = sorted(
        (round(point.distance(s.exterior)), str(i), point.distance(s.exterior))
        for i, s in zip(ids, shapes, strict=True)
        if point.distance(s.exterior) <= radius
    )

    return (
        near[0][1] if near else None,
        near[0][2] if near else None,
        inside[0] if inside else None,
    )


@PROPERTY
@given(_cases())
def test_rows_are_the_definition(case):
    """Each row is the nearest shore by rank, then byte order, and the first containing id."""
    ids, shapes, points, radius = case
    out = _call(ids, shapes, points, search_radius=radius)

    assert len(out) == len(points)
    for row, xy in zip(_rows(out), points, strict=True):
        near, dist, inside = _reference(ids, shapes, xy, radius)
        assert row[0] == near
        assert row[2] == inside
        if near is None:
            assert row[1] is None
        else:
            assert row[1] == pytest.approx(dist, abs=1e-9)
            assert 0.0 <= row[1] <= radius


@PROPERTY
@given(_cases(), st.randoms(use_true_random=False))
def test_permuted_rows_give_the_same_rows(case, random):
    """D-7: the rows do not depend on the row order of either table or the points.

    The waterbodies and the flowlines are shuffled, and the points are
    shuffled with the rows following them; the flowlines tie on topo_sort so
    the identifier byte order decides.
    """
    ids, shapes, points, radius = case
    flowlines = [(f"f{i}-{k}", i, (i * 7 + k * 3) % 3) for i in ids for k in range(3)]
    order = random.sample(range(len(ids)), len(ids))
    fl_order = random.sample(range(len(flowlines)), len(flowlines))
    pt_order = random.sample(range(len(points)), len(points))

    def run(ids, shapes, flowlines, points):
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", HydroloomWarning)

            return index_points_to_waterbodies(
                _waterbodies(ids, shapes),
                _points(points),
                _flines(*zip(*flowlines, strict=True)),
                search_radius=radius,
            )

    base = run(ids, shapes, flowlines, points)
    shuffled = run(
        [ids[k] for k in order],
        [shapes[k] for k in order],
        [flowlines[k] for k in fl_order],
        [points[k] for k in pt_order],
    )

    pd.testing.assert_frame_equal(base.iloc[pt_order].reset_index(drop=True), shuffled)


@PROPERTY
@given(_cases())
def test_outlet_has_the_lowest_topo_sort(case):
    """Where wb_outlet_id is present, no flowline of that wbid has a lower topo_sort."""
    ids, shapes, points, radius = case
    flowlines = [(f"f{i}-{k}", i, (i * 7 + k * 3) % 5) for i in ids for k in range(2)]
    flines = _flines(*zip(*flowlines, strict=True))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", HydroloomWarning)
        out = index_points_to_waterbodies(
            _waterbodies(ids, shapes), _points(points), flines, search_radius=radius
        )

    for row in _rows(out):
        target = row[2] if row[2] is not None else row[0]
        if target is None:
            assert row[3] is None
            continue
        carrying = [(t, f) for f, w, t in flowlines if str(w) == target]
        assert row[3] == min(carrying)[1]
