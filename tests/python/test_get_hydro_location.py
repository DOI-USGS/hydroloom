"""get_hydro_location: the stops, the interface, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the full text of each stop and warning, the series the function
returns, and the Postconditions of get_hydro_location.md as properties against a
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
from shapely.geometry import LineString, MultiLineString, Point

from conformance import run_doctest
from hydroloom import get_hydro_location, index_points_to_lines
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

# The worked example of get_hydro_location.md: reachcode A is flowlines 1 over
# 2, and B is flowline 3.
WORKED = [
    (1, 50.0, 100.0, [(0, 300), (0, 200), (60, 120)]),
    (2, 0.0, 50.0, [(60, 120), (60, -80)]),
    (3, 0.0, 100.0, [(160, 120), (60, 120)]),
]


def _flowpath(rows=WORKED, crs=5070, **extra):
    return gpd.GeoDataFrame(
        {
            "id": [r[0] for r in rows],
            FROM: [r[1] for r in rows],
            TO: [r[2] for r in rows],
            **extra,
        },
        geometry=[LineString(r[3]) for r in rows],
        crs=crs,
    )


def _indexes(ids, measures):
    return pd.DataFrame({"id": ids, "aggregate_id_measure": measures})


def _xy(points):
    return [
        (np.nan, np.nan) if p is None else (round(p.x, 6), round(p.y, 6))
        for p in points
    ]


# Stops and warnings --------------------------------------------------------


def test_flowpath_without_geometry_stops():
    """A plain table stops with hydro_location_geometry_required."""
    plain = pd.DataFrame({"id": [1], FROM: [0.0], TO: [100.0]})

    with pytest.raises(RepresentationError) as info:
        get_hydro_location(_indexes([1], [50.0]), plain)

    assert str(info.value) == msg("hydro_location_geometry_required")


def test_flowpath_without_active_geometry_stops():
    """A GeoDataFrame whose geometry is not set stops the same way."""
    flowpath = gpd.GeoDataFrame({"id": [1], FROM: [0.0], TO: [100.0], "g": [None]})

    with pytest.raises(RepresentationError) as info:
        get_hydro_location(_indexes([1], [50.0]), flowpath)

    assert str(info.value) == msg("hydro_location_geometry_required")


def test_flowpath_without_id_stops():
    """No column of flowpath read as id stops with no_id_column."""
    with pytest.raises(RepresentationError) as info:
        get_hydro_location(_indexes([1], [50.0]), _flowpath().drop(columns="id"))

    assert str(info.value) == msg("no_id_column")


def test_flowpath_without_measures_names_the_missing_columns():
    """The missing measure columns are named in hydroloom names, in order."""
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(_indexes([1], [50.0]), _flowpath().drop(columns=[FROM, TO]))

    assert str(info.value) == msg(
        "hydro_location_flowpath_columns_missing", columns=f"{FROM}, {TO}"
    )
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(_indexes([1], [50.0]), _flowpath().drop(columns=TO))

    assert str(info.value) == msg("hydro_location_flowpath_columns_missing", columns=TO)


def test_indexes_with_id_measure_only_run_without_flowpath_measures():
    """id_measure is 0 to 100 on every flowline; the aggregate measures are not read."""
    indexes = pd.DataFrame({"id": [1, 2], "id_measure": [75.0, 50.0]})
    bare = _flowpath().drop(columns=[FROM, TO])
    reversed_range = _flowpath(
        [(1, 60.0, 60.0, WORKED[0][3]), (2, 90.0, 10.0, WORKED[1][3])]
    )
    expected = get_hydro_location(_indexes([1, 2], [87.5, 25.0]), _flowpath())

    assert _xy(get_hydro_location(indexes, bare)) == _xy(expected)
    assert _xy(get_hydro_location(indexes, reversed_range)) == _xy(expected)


def test_aggregate_measure_is_read_where_both_are_present():
    """The choice is made once for the table: id_measure is not read beside it."""
    indexes = pd.DataFrame(
        {
            "id": [1, 1],
            "aggregate_id_measure": [87.5, np.nan],
            "id_measure": [0.0, 75.0],
        }
    )
    points = get_hydro_location(indexes, _flowpath())
    expected = get_hydro_location(_indexes([1, 1], [87.5, np.nan]), _flowpath())

    assert points.isna().tolist() == [False, True]
    assert _xy(points) == _xy(expected)
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath().drop(columns=FROM))

    assert str(info.value) == msg(
        "hydro_location_flowpath_columns_missing", columns=FROM
    )


def test_id_measure_outside_zero_to_100_stops_or_reads_as_the_end():
    """0.1 or more outside stops, naming the rows; less reads as the nearer end."""
    indexes = pd.DataFrame(
        {"id": [1, 1, 1, 1], "id_measure": [-0.05, 100.2, 100.05, -3.0]}
    )

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath())

    assert str(info.value) == msg("hydro_location_measure_outside_range", rows="2, 4")
    near = get_hydro_location(indexes.iloc[[0, 2]], _flowpath())
    ends = get_hydro_location(
        pd.DataFrame({"id": [1, 1], "id_measure": [0.0, 100.0]}), _flowpath()
    )

    assert _xy(near) == _xy(ends)


def test_missing_id_or_id_measure_is_no_position_and_not_checked():
    """A missing id or id_measure is None; the other rows are unaffected."""
    indexes = pd.DataFrame({"id": [1, None, 2], "id_measure": [np.nan, 500.0, 50.0]})
    points = get_hydro_location(indexes, _flowpath())

    assert points.isna().tolist() == [True, True, False]


def test_indexes_without_id_or_measure_name_both():
    """id, then both measure names where it has neither, are named in order."""
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(pd.DataFrame({"offset": [1.0]}), _flowpath())

    assert str(info.value) == msg(
        "hydro_location_indexes_columns_missing",
        columns="id, aggregate_id_measure, id_measure",
    )
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(pd.DataFrame({"id_measure": [1.0]}), _flowpath())

    assert str(info.value) == msg(
        "hydro_location_indexes_columns_missing", columns="id"
    )
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(pd.DataFrame({"id": [1]}), _flowpath())

    assert str(info.value) == msg(
        "hydro_location_indexes_columns_missing",
        columns="aggregate_id_measure, id_measure",
    )


def test_unknown_ids_are_named_once_in_index_row_order():
    """Id 99 on two rows and id 98 are named, each once; a missing id is not."""
    indexes = _indexes([99, 1, 98, 99, None], [60.0] * 5)

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath())

    assert str(info.value) == msg("hydro_location_id_unknown", rows="99, 98")


def test_ids_are_matched_as_text():
    """A float 1.0 and the text "1" are flowline 1 (I-1)."""
    points = get_hydro_location(_indexes([1.0, 2.0], [87.5, 25.0]), _flowpath())

    assert _xy(points) == [(0.0, 250.0), (60.0, 20.0)]
    points = get_hydro_location(_indexes(["1"], [87.5]), _flowpath())

    assert _xy(points) == [(0.0, 250.0)]


def test_repeated_id_with_different_rows_names_each_id_once():
    """Rows of one id that differ in geometry or a measure stop, naming the id."""
    rows = [
        *WORKED,
        (2, 0.0, 50.0, [(60, 120), (60, 0)]),
        (3, 0.0, 99.0, [(160, 120), (60, 120)]),
    ]
    indexes = _indexes([3, 2, 3, 1], [50.0] * 4)

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath(rows))

    assert str(info.value) == msg("hydro_location_id_repeated", rows="3, 2")


def test_repeated_id_differing_only_in_measures_runs_by_id_measure_only():
    """The aggregate measures are read only on the aggregate_id_measure path."""
    measures = [*WORKED, (2, 10.0, 60.0, WORKED[1][3])]
    geometry = [*WORKED, (2, 0.0, 50.0, [(60, 120), (60, 0)])]
    by_id_measure = pd.DataFrame({"id": [2, 1], "id_measure": [25.0, 75.0]})
    by_aggregate = _indexes([2, 1], [25.0, 87.5])

    points = get_hydro_location(by_id_measure, _flowpath(measures))
    expected = get_hydro_location(by_id_measure, _flowpath(WORKED))

    assert _xy(points) == _xy(expected)
    with pytest.raises(HydroloomError) as info:
        get_hydro_location(by_aggregate, _flowpath(measures))

    assert str(info.value) == msg("hydro_location_id_repeated", rows="2")
    for indexes in (by_id_measure, by_aggregate):
        with pytest.raises(HydroloomError) as info:
            get_hydro_location(indexes, _flowpath(geometry))

        assert str(info.value) == msg("hydro_location_id_repeated", rows="2")


def test_repeated_id_that_no_row_names_is_not_read():
    """A repeated id whose rows differ is ignored when indexes does not name it."""
    rows = [*WORKED, (2, 0.0, 50.0, [(60, 120), (60, 0)])]
    points = get_hydro_location(_indexes([1], [87.5]), _flowpath(rows))

    assert _xy(points) == [(0.0, 250.0)]


def test_repeated_id_with_equal_rows_reads_the_first():
    """Rows that agree, as a flownetwork carries, are read as one flowline."""
    rows = [*WORKED, WORKED[0]]
    flowpath = _flowpath(rows, toid=["2", "", "", "3"])
    points = get_hydro_location(_indexes([1, 2], [87.5, 25.0]), flowpath)

    assert _xy(points) == [(0.0, 250.0), (60.0, 20.0)]


def test_geometry_that_is_not_a_line_is_named_once_in_index_row_order():
    """Only the flowlines indexes names are read; each is named once."""
    flowpath = gpd.GeoDataFrame(
        {"id": [1, 2, 3], FROM: [50.0, 0.0, 0.0], TO: [100.0, 50.0, 100.0]},
        geometry=[Point(0, 0), LineString(), None],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(_indexes([3, 1, 3, 2], [50.0] * 4), flowpath)

    assert str(info.value) == msg("hydro_location_geometry_invalid", rows="3, 1, 2")
    points = get_hydro_location(_indexes([None], [50.0]), flowpath)

    assert points.isna().tolist() == [True]


def test_range_that_is_not_increasing_names_the_rows_by_position():
    """From equal to or above to stops, with rows counted from 1."""
    rows = [(1, 50.0, 100.0, [(0, 10), (0, 0)]), (2, 60.0, 60.0, [(0, 0), (0, -10)])]
    indexes = _indexes([1, 2, 2], [75.0, 60.0, np.nan])

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath(rows))

    assert str(info.value) == msg("hydro_location_measure_range_invalid", rows="2")


def test_range_stop_comes_before_the_outside_stop():
    """A row outside its range and a row on an empty range report the range first."""
    rows = [(1, 50.0, 100.0, [(0, 10), (0, 0)]), (2, 60.0, 60.0, [(0, 0), (0, -10)])]
    indexes = _indexes([1, 2], [20.0, 60.0])

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath(rows))

    assert str(info.value) == msg("hydro_location_measure_range_invalid", rows="2")


def test_measure_outside_the_range_names_the_rows_by_position():
    """A measure 0.1 or more outside stops; 0.05 outside reads as the end."""
    indexes = _indexes([1, 1, 1, 1], [49.95, 20.0, 100.2, 100.05])

    with pytest.raises(HydroloomError) as info:
        get_hydro_location(indexes, _flowpath())

    assert str(info.value) == msg("hydro_location_measure_outside_range", rows="2, 3")
    ok = get_hydro_location(indexes.iloc[[0, 3]], _flowpath())
    ends = get_hydro_location(_indexes([1, 1], [50.0, 100.0]), _flowpath())

    assert _xy(ok) == _xy(ends)


def test_geographic_crs_raises_naming_the_crs():
    """Python raises on a geographic CRS from its first release (G-4)."""
    with pytest.raises(CRSError) as info:
        get_hydro_location(_indexes([1], [87.5]), _flowpath(crs=4326))

    assert str(info.value) == msg("hydro_location_crs_geographic", crs="WGS 84")


def test_no_crs_raises():
    """No CRS has no unit of length (G-4)."""
    with pytest.raises(CRSError) as info:
        get_hydro_location(_indexes([1], [87.5]), _flowpath(crs=None))

    assert str(info.value) == msg("hydro_location_crs_missing")


def test_engineering_crs_in_angle_units_raises():
    """An engineering CRS whose axes are angles has no unit of length."""
    crs = (
        'ENGCRS["Local",EDATUM["Local datum"],CS[Cartesian,2],'
        'AXIS["X",east,ORDER[1]],AXIS["Y",north,ORDER[2]],'
        'ANGLEUNIT["degree",0.0174532925199433]]'
    )

    with pytest.raises(CRSError) as info:
        get_hydro_location(_indexes([1], [87.5]), _flowpath(crs=crs))

    assert str(info.value) == msg("hydro_location_crs_missing")


def test_feet_give_the_same_point_scaled():
    """The fraction is a ratio of lengths, so a foot CRS needs no factor (G-4)."""
    feet = (
        'ENGCRS["Local",EDATUM["Local datum"],CS[Cartesian,2],'
        'AXIS["X",east,ORDER[1]],AXIS["Y",north,ORDER[2]],LENGTHUNIT["foot",0.3048]]'
    )
    scale = 1 / 0.3048
    rows = [(i, a, b, [(x * scale, y * scale) for x, y in c]) for i, a, b, c in WORKED]
    metres = get_hydro_location(_indexes([1, 2], [62.5, 25.0]), _flowpath())
    in_feet = get_hydro_location(_indexes([1, 2], [62.5, 25.0]), _flowpath(rows, feet))

    np.testing.assert_allclose(
        [(p.x, p.y) for p in in_feet],
        [(p.x * scale, p.y * scale) for p in metres],
        atol=1e-6,
    )


def test_multipart_warning_names_each_flowline_once_in_flowpath_row_order():
    """Only the multipart flowlines indexes names are listed, once each."""
    parts = MultiLineString([[(0, 200), (0, 100)], [(0, 90), (0, 0)]])
    flowpath = gpd.GeoDataFrame(
        {"id": [5, 4, 6], FROM: [0.0] * 3, TO: [100.0] * 3},
        geometry=[parts, parts, parts],
        crs=5070,
    )
    indexes = _indexes([4, 5, 4], [50.0, 50.0, 25.0])

    with pytest.warns(HydroloomWarning) as record:
        points = get_hydro_location(indexes, flowpath)

    assert [str(w.message) for w in record] == [
        msg("lines_multipart_combined", rows="5, 4")
    ]
    # Measure 50 on the same parts is one point for both flowlines.
    assert len(points) == 3
    assert _xy(points)[0] == _xy(points)[1]


def test_single_part_multilinestring_does_not_warn():
    """A MULTILINESTRING of one part is one line."""
    flowpath = gpd.GeoDataFrame(
        {"id": [1], FROM: [0.0], TO: [100.0]},
        geometry=[MultiLineString([[(0, 10), (0, 0)]])],
        crs=5070,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        points = get_hydro_location(_indexes([1], [50.0]), flowpath)

    assert _xy(points) == [(0.0, 5.0)]


# Interface -----------------------------------------------------------------


def test_returns_a_geoseries_with_the_index_of_indexes_and_the_crs_of_flowpath():
    """The series can be set as the geometry of indexes."""
    indexes = _indexes([1, 1, 2], [87.5, 62.5, 25.0])
    indexes.index = [30, 20, 10]
    points = get_hydro_location(indexes, _flowpath())

    assert isinstance(points, gpd.GeoSeries)
    assert points.index.tolist() == [30, 20, 10]
    assert points.crs == _flowpath().crs
    assert _xy(points) == [(0.0, 250.0), (30.0, 160.0), (60.0, 20.0)]
    assert (
        gpd.GeoDataFrame(indexes, geometry=points).geometry.tolist() == points.tolist()
    )


def test_worked_example_in_nhdplus_names():
    """COMID and REACHCODE_measure of indexes, FromMeas and ToMeas of flowpath."""
    indexes = pd.DataFrame(
        {
            "point_id": [1, 2, 3, 4],
            "COMID": [1, 1, 2, 3],
            "REACHCODE_measure": [87.5, 62.5, 25.0, 30.0],
        }
    )
    flowpath = _flowpath().rename(
        columns={"id": "COMID", FROM: "FromMeas", TO: "ToMeas"}
    )
    points = get_hydro_location(indexes, flowpath)
    expected = get_hydro_location(
        _indexes([1, 1, 2, 3], [87.5, 62.5, 25.0, 30.0]), _flowpath()
    )

    assert _xy(points) == _xy(expected)


def test_legacy_point_id_layout_stops_in_python():
    """An id beside COMID aligns two columns to id and stops (B-5)."""
    indexes = pd.DataFrame({"id": [1], "COMID": [1], "REACHCODE_measure": [87.5]})

    with pytest.raises(KeyError) as info:
        get_hydro_location(indexes, _flowpath())

    assert info.value.args[0] == msg("name_alias_conflict", columns="COMID", names="id")


def test_geometry_column_is_read_whatever_its_name():
    """G-14: the active geometry column, not one called geometry."""
    flowpath = _flowpath().rename_geometry("shape")
    points = get_hydro_location(_indexes([1], [87.5]), flowpath)

    assert _xy(points) == [(0.0, 250.0)]


def test_missing_values_give_none_and_leave_the_other_rows():
    """A missing id, measure, or flowline measure is None for that row only."""
    flowpath = _flowpath()
    flowpath.loc[2, TO] = np.nan
    indexes = _indexes([1, 1, None, 3, 2], [87.5, np.nan, 50.0, 30.0, 25.0])
    points = get_hydro_location(indexes, flowpath)

    assert points.isna().tolist() == [False, True, True, True, False]
    assert points.iloc[1] is None
    assert _xy(points)[0] == (0.0, 250.0)
    assert _xy(points)[4] == (60.0, 20.0)


def test_zero_rows_give_an_empty_series_with_the_crs():
    """I-11: zero rows of indexes, length 0, the CRS of flowpath."""
    points = get_hydro_location(_indexes([], []).astype({"id": "int32"}), _flowpath())

    assert isinstance(points, gpd.GeoSeries)
    assert len(points) == 0
    assert points.crs == _flowpath().crs


def test_zero_length_flowline_is_its_one_place():
    """All vertices at one place: that place at any measure, with no warning."""
    rows = [(1, 0.0, 100.0, [(7, 8), (7, 8), (7, 8)])]
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        points = get_hydro_location(
            _indexes([1, 1, 1], [0.0, 40.0, 100.0]), _flowpath(rows)
        )

    assert _xy(points) == [(7.0, 8.0)] * 3


def test_ends_are_exact():
    """Measure 100 is the first vertex and 0 the last, to the bit."""
    coords = [(0.1, 0.7), (1 / 3, 2 / 3), (5.3, 9.1)]
    rows = [(1, 0.0, 100.0, coords)]
    points = get_hydro_location(_indexes([1, 1], [100.0, 0.0]), _flowpath(rows))

    assert (points.iloc[0].x, points.iloc[0].y) == coords[0]
    assert (points.iloc[1].x, points.iloc[1].y) == coords[-1]


def test_z_values_are_not_read_and_the_point_has_none():
    """A Z value does not enter the length, and the point is 2D."""
    rows = [(1, 0.0, 100.0, [(0, 10, 0), (0, 0, 500)])]
    points = get_hydro_location(_indexes([1], [50.0]), _flowpath(rows))

    assert not points.iloc[0].has_z
    assert _xy(points) == [(0.0, 5.0)]


def test_inputs_are_not_modified():
    """A-8: neither argument changes."""
    flowpath = _flowpath(note=list("abc"))
    indexes = _indexes([1, 2], [87.5, 25.0])
    flow_before, index_before = flowpath.copy(), indexes.copy()
    get_hydro_location(indexes, flowpath)

    pd.testing.assert_frame_equal(flowpath, flow_before)
    pd.testing.assert_frame_equal(indexes, index_before)


def test_flowpath_may_be_any_representation():
    """A topo, node, or flownetwork table of flowlines is read as it is."""
    base = _flowpath()
    topo = _flowpath(toid=["2", "", ""])
    node = _flowpath(fromnode=[1, 2, 3], tonode=[2, 4, 2])
    indexes = _indexes([1, 2], [87.5, 25.0])
    expected = _xy(get_hydro_location(indexes, base))

    assert _xy(get_hydro_location(indexes, topo)) == expected
    assert _xy(get_hydro_location(indexes, node)) == expected


def _projections(flowpath, indexes, points):
    """Return each point's projection onto the flowline its index row names."""
    lines = dict(zip(flowpath["id"].astype(str), flowpath.geometry, strict=True))
    out = []
    for point, flowline in zip(points.geometry, indexes["id"].astype(str), strict=True):
        line = lines[flowline]
        out.append(line.interpolate(line.project(point)))

    return out


def test_inverse_of_index_points_to_lines_on_the_worked_example():
    """The points come back as their projections onto the flowlines."""
    flowpath = _flowpath(aggregate_id=["A", "A", "B"])
    points = gpd.GeoDataFrame(
        geometry=[Point(10, 250), Point(38, 166), Point(70, 20), Point(90, 130)],
        crs=5070,
    )
    indexes = index_points_to_lines(flowpath, points)
    located = get_hydro_location(indexes, flowpath)

    # Within the rounding of aggregate_id_measure to four decimals (Postconditions).
    for there, projected in zip(
        located, _projections(flowpath, indexes, points), strict=True
    ):
        assert there.distance(projected) < 1e-3


def test_inverse_of_index_points_to_lines_by_id_measure():
    """Without aggregate measures the index is read by id_measure, unrounded."""
    flowpath = _flowpath(aggregate_id=["A", "A", "B"]).drop(columns=[FROM, TO])
    points = gpd.GeoDataFrame(
        geometry=[Point(10, 250), Point(38, 166), Point(70, 20), Point(90, 130)],
        crs=5070,
    )
    indexes = index_points_to_lines(flowpath, points)
    located = get_hydro_location(indexes, flowpath)

    assert "aggregate_id_measure" not in indexes.columns
    for there, projected in zip(
        located, _projections(flowpath, indexes, points), strict=True
    ):
        assert there.distance(projected) < 1e-6


def test_doctest():
    """The hand-written example runs."""
    assert run_doctest(get_hydro_location, "get_hydro_location").failed == 0


# Properties ----------------------------------------------------------------


def _reference(coords, measure, low, high):
    """Return the point of the Definition and Algorithm step 6, in plain Python."""
    m = 100 * (measure - low) / (high - low)
    m = min(max(m, 0.0), 100.0)
    steps = [
        float(np.hypot(b[0] - a[0], b[1] - a[1]))
        for a, b in zip(coords[:-1], coords[1:], strict=True)
    ]
    total = sum(steps)
    if total == 0 or m == 100:
        return coords[0]
    if m == 0:
        return coords[-1]
    d = total * (100 - m) / 100
    done = 0.0
    for a, b, s in zip(coords[:-1], coords[1:], steps, strict=True):
        if s > 0 and done + s >= d:
            t = (d - done) / s
            return (a[0] + t * (b[0] - a[0]), a[1] + t * (b[1] - a[1]))
        done += s

    return coords[-1]


@st.composite
def _cases(draw):
    """Flowlines, rows of indexes on them, and whether the rows are read by id_measure.

    An id_measure case has bounds 0 and 100 on every flowline, and its flowpath
    has no aggregate measures (see _inputs).
    """
    by_id_measure = draw(st.booleans())
    n = draw(st.integers(1, 4))
    flowlines = []
    for k in range(n):
        vertices = draw(
            st.lists(
                st.tuples(st.integers(-50, 50), st.integers(-50, 50)),
                min_size=2,
                max_size=6,
            )
        )
        low = draw(st.integers(0, 90))
        high = low + draw(st.integers(1, 100 - low))
        if by_id_measure:
            low, high = 0, 100
        flowlines.append((k + 1, float(low), float(high), vertices))
    rows = draw(
        st.lists(
            st.tuples(
                st.integers(0, n - 1),
                st.one_of(st.none(), st.floats(0, 1)),
            ),
            min_size=1,
            max_size=8,
        )
    )
    indexes = []
    for k, fraction in rows:
        _, low, high, _ = flowlines[k]
        measure = np.nan if fraction is None else low + (high - low) * fraction
        indexes.append((k + 1, measure))

    return flowlines, indexes, by_id_measure


def _inputs(flowlines, rows, by_id_measure, order=None):
    """Return indexes and flowpath of a case, by id_measure without the flowpath measures."""
    column = "id_measure" if by_id_measure else "aggregate_id_measure"
    indexes = pd.DataFrame({"id": [r[0] for r in rows], column: [r[1] for r in rows]})
    flowpath = _flowpath(flowlines if order is None else order)
    if by_id_measure:
        flowpath = flowpath.drop(columns=[FROM, TO])

    return indexes, flowpath


@PROPERTY
@given(_cases())
def test_points_equal_the_reference_and_missing_only_without_a_measure(case):
    """One element per row, in order; missing exactly where the measure is."""
    flowlines, rows, by_id_measure = case
    indexes, flowpath = _inputs(flowlines, rows, by_id_measure)
    points = get_hydro_location(indexes, flowpath)

    assert len(points) == len(rows)
    assert points.isna().tolist() == [bool(np.isnan(r[1])) for r in rows]
    for point, (flowline, measure) in zip(points, rows, strict=True):
        if np.isnan(measure):
            continue
        _, low, high, coords = flowlines[flowline - 1]
        x, y = _reference(coords, measure, low, high)
        assert point.x == pytest.approx(x, abs=1e-6)
        assert point.y == pytest.approx(y, abs=1e-6)


@PROPERTY
@given(_cases())
def test_point_is_on_its_line_at_the_distance_of_the_definition(case):
    """The point lies on the line and is L * (100 - m) / 100 along it."""
    flowlines, rows, by_id_measure = case
    indexes, flowpath = _inputs(flowlines, rows, by_id_measure)
    points = get_hydro_location(indexes, flowpath)

    for point, (flowline, measure) in zip(points, rows, strict=True):
        if np.isnan(measure):
            continue
        _, low, high, coords = flowlines[flowline - 1]
        line = LineString(coords)
        if line.length == 0:
            assert (point.x, point.y) == coords[0]
            continue
        assert line.distance(point) == pytest.approx(0, abs=1e-6)
        m = min(max(100 * (measure - low) / (high - low), 0.0), 100.0)
        # A line that crosses itself has more than one distance for a point,
        # so the check is the point at that distance, not the distance.
        there = line.interpolate(line.length * (100 - m) / 100)
        assert point.distance(there) == pytest.approx(0, abs=1e-6)


@PROPERTY
@given(_cases(), st.randoms(use_true_random=False))
def test_permuted_rows_permute_the_result(case, random):
    """D-7: permuting indexes permutes the result; permuting flowpath changes nothing."""
    flowlines, rows, by_id_measure = case
    indexes, flowpath = _inputs(flowlines, rows, by_id_measure)
    base = get_hydro_location(indexes, flowpath)

    order = list(range(len(rows)))
    random.shuffle(order)
    other = get_hydro_location(indexes.iloc[order], flowpath)
    assert _xy(other) == [_xy(base)[i] for i in order]

    shuffled = list(flowlines)
    random.shuffle(shuffled)
    _, shuffled_flowpath = _inputs(flowlines, rows, by_id_measure, shuffled)
    again = get_hydro_location(indexes, shuffled_flowpath)
    assert _xy(again) == _xy(base)


@PROPERTY
@given(_cases())
def test_inputs_are_unchanged_and_the_index_and_crs_are_kept(case):
    """A-8, and the series has the index of indexes and the CRS of flowpath."""
    flowlines, rows, by_id_measure = case
    indexes, flowpath = _inputs(flowlines, rows, by_id_measure)
    indexes.index = [10 * (i + 1) for i in range(len(rows))]
    flow_before, index_before = flowpath.copy(), indexes.copy()
    points = get_hydro_location(indexes, flowpath)

    assert points.index.tolist() == indexes.index.tolist()
    assert points.crs == flowpath.crs
    pd.testing.assert_frame_equal(flowpath, flow_before)
    pd.testing.assert_frame_equal(indexes, index_before)
