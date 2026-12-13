"""dissolve_polygons: the Postconditions, `fns`, the GeoSeries form, and the stops.

Properties follow dissolve_polygons.md. The manifest cases cover the worked
example, holes, gaps, feet, missing and integer groups, zero rows, the Walker
Lake coverage, and the stops; the tests here cover what the harness cannot
read: `fns` (a function is not a manifest literal, S-4 `args`), the GeoSeries
form, the Postconditions over drawn boxes, and the KeyError stops.
"""

from __future__ import annotations

import math
from decimal import Decimal

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import LineString, Point, Polygon, box

from conformance import remedy_pattern
from hydroloom import dissolve_polygons
from hydroloom.errors import CRSError, HydroloomError, RepresentationError
from test_hy import PROPERTY

CRS = "EPSG:5070"


@st.composite
def boxes(draw):
    """Draw 1 to 8 boxes on a 20 by 20 grid, which touch, overlap, or stand apart.

    Returns the table, with a text group ``grp`` and numbers ``v`` and ``w``.
    """
    n = draw(st.integers(1, 8))
    geoms, groups = [], []
    for _ in range(n):
        x, y = draw(st.integers(0, 20)), draw(st.integers(0, 20))
        w, h = draw(st.integers(1, 5)), draw(st.integers(1, 5))
        geoms.append(box(x, y, x + w, y + h))
        groups.append(draw(st.sampled_from(["a", "b", "c"])))

    return gpd.GeoDataFrame(
        {"grp": groups, "v": np.arange(n, dtype=float), "w": np.ones(n)},
        geometry=geoms,
        crs=CRS,
    )


def _holes(geometry):
    return [
        Polygon(ring) for part in shapely.get_parts(geometry) for ring in part.interiors
    ]


def _raises(exception, key, call):
    with pytest.raises(exception) as info:
        call()

    assert remedy_pattern(key).fullmatch(str(info.value))


def _squares():
    return gpd.GeoDataFrame(
        {
            "grp": ["b", "a", "b", "a"],
            "id": [1, 2, 3, 4],
            "COMID": [5, 6, 7, 8],
            "v": [1, 2, 3, 4],
            "w": [0.5, 0.5, 0.5, 0.5],
        },
        geometry=[
            box(0, 0, 100, 100),
            box(500, 0, 600, 100),
            box(100, 0, 200, 100),
            box(300, 0, 400, 100),
        ],
        crs=CRS,
    )


@PROPERTY
@given(table=boxes())
def test_postconditions(table):
    """One row per group, valid single-or-multi polygons, the union's area."""
    before = table.copy()
    out = dissolve_polygons(table, group_id="grp", max_hole_area=0, work_crs=None)

    groups = list(dict.fromkeys(table["grp"]))
    assert out["grp"].tolist() == groups
    assert isinstance(out.index, pd.RangeIndex)
    assert out.crs == table.crs
    assert out.geometry.name == table.geometry.name
    assert shapely.is_valid(out.geometry.to_numpy()).all()
    assert out.geom_type.isin(["Polygon", "MultiPolygon"]).all()
    assert not out.is_empty.any()
    assert (
        shapely.get_num_geometries(out.geometry.to_numpy())[
            out.geom_type == "MultiPolygon"
        ]
        > 1
    ).all()
    # max_hole_area 0, gap_tolerance 0, single_polygon False: the union itself.
    for group, geometry in zip(out["grp"], out.geometry, strict=True):
        union = shapely.union_all(table.geometry[table["grp"] == group].to_numpy())
        assert shapely.area(shapely.symmetric_difference(geometry, union)) < 1e-6
    # The input is not changed.
    pd.testing.assert_frame_equal(table, before)


@PROPERTY
@given(table=boxes(), threshold=st.sampled_from([0.5, 1.0, 2.0, 5.0, math.inf]))
def test_holes_below_the_threshold_are_gone(table, threshold):
    """No hole of the result is below ``max_hole_area``; infinity leaves none."""
    out = dissolve_polygons(
        table, group_id="grp", max_hole_area=threshold, work_crs=None
    )

    for geometry in out.geometry:
        for hole in _holes(geometry):
            assert hole.area >= threshold
        if math.isinf(threshold):
            assert not _holes(geometry)


@PROPERTY
@given(table=boxes())
def test_single_polygon_gives_polygons(table):
    """With ``single_polygon`` every geometry is a POLYGON of the largest part."""
    out = dissolve_polygons(table, group_id="grp", single_polygon=True, work_crs=None)
    whole = dissolve_polygons(table, group_id="grp", work_crs=None)

    assert (out.geom_type == "Polygon").all()
    for single, full in zip(out.geometry, whole.geometry, strict=True):
        parts = shapely.get_parts(full)
        assert single.area == max(p.area for p in parts)


@PROPERTY
@given(table=boxes())
def test_fns_hold_each_groups_value(table):
    """Each ``fns`` column holds its function's value on the group's rows."""
    out = dissolve_polygons(
        table,
        group_id="grp",
        fns={"v": sum, "w": len},
        single_polygon=True,
        work_crs=None,
    )
    expected = table.groupby("grp", sort=False).agg(v=("v", "sum"), w=("w", "count"))

    assert list(out.columns) == ["grp", "v", "w", "geometry"]
    assert out["v"].tolist() == expected["v"].tolist()
    # H-04: the rows of the parts that single_polygon drops still count.
    assert out["w"].tolist() == expected["w"].tolist()


def test_dropped_parts_still_count_in_fns():
    """The summaries read the input rows, not the kept part (H-04)."""
    table = _squares()
    out = dissolve_polygons(
        table,
        group_id="grp",
        fns={"v": len},
        single_polygon=True,
        work_crs=None,
    )

    assert out["v"].tolist() == [2, 2]
    assert out.geom_type.tolist() == ["Polygon", "Polygon"]


def test_result_columns_are_group_fns_and_geometry():
    """An `id` or `COMID` column does not pass through (H-06, P-1)."""
    out = dissolve_polygons(_squares(), group_id="grp", fns={"v": len}, work_crs=None)

    assert list(out.columns) == ["grp", "v", "geometry"]
    assert list(dissolve_polygons(_squares(), work_crs=None).columns) == ["geometry"]


def test_geometry_alone_without_group_id():
    """With no ``group_id`` the table has one row holding every part."""
    out = dissolve_polygons(_squares(), work_crs=None)

    assert len(out) == 1
    assert out.geom_type.tolist() == ["MultiPolygon"]
    assert len(out.geometry.iloc[0].geoms) == 3


def test_fns_with_no_group_id_read_the_whole_column():
    """One row, each function on its whole column."""
    out = dissolve_polygons(_squares(), fns={"v": sum}, work_crs=None)

    assert out["v"].tolist() == [10]


def test_fns_function_gets_the_groups_rows_in_input_order():
    """The group's rows are passed as a Series, in input row order."""
    seen = []

    def record(values):
        seen.append(values.tolist())

        return values.iloc[0]

    dissolve_polygons(_squares(), group_id="grp", fns={"id": record}, work_crs=None)

    assert seen == [[1, 3], [2, 4]]


def test_geoseries_form():
    """A GeoSeries gives one geometry per group on a RangeIndex, with its name."""
    series = _squares().geometry.rename("shape")
    out = dissolve_polygons(series, work_crs=None)

    assert isinstance(out, gpd.GeoSeries)
    assert out.name == "shape"
    assert len(out) == 1
    assert out.crs == series.crs


def test_geoseries_with_columns_raises_key_error():
    """A GeoSeries has no columns, so ``group_id`` or ``fns`` raise KeyError."""
    series = _squares().geometry
    with pytest.raises(KeyError, match="grp"):
        dissolve_polygons(series, group_id="grp", work_crs=None)
    with pytest.raises(KeyError, match="v"):
        dissolve_polygons(series, fns={"v": sum}, work_crs=None)


def test_missing_columns_raise_key_error():
    """A name that is no column raises KeyError carrying it, with no key (A-10)."""
    with pytest.raises(KeyError, match="zz"):
        dissolve_polygons(_squares(), group_id="zz", work_crs=None)
    with pytest.raises(KeyError, match="zz"):
        dissolve_polygons(_squares(), fns={"zz": sum}, work_crs=None)


def test_a_missing_group_value_is_a_group():
    """``None`` and ``NaN`` rows form one group, at the place they first appear."""
    table = _squares()
    table["grp"] = ["a", None, "a", np.nan]
    out = dissolve_polygons(table, group_id="grp", fns={"v": len}, work_crs=None)

    assert out["grp"].isna().tolist() == [False, True]
    assert out["v"].tolist() == [2, 2]


def test_group_column_keeps_its_type():
    """An integer group column stays integer, in first-appearance order."""
    table = _squares()
    table["code"] = [2, 1, 2, 1]
    out = dissolve_polygons(table, group_id="code", work_crs=None)

    assert out["code"].dtype == table["code"].dtype
    assert out["code"].tolist() == [2, 1]


def test_zero_rows_are_typed():
    """Zero rows give zero rows, the group column's type and each function's."""
    table = _squares().iloc[0:0]
    out = dissolve_polygons(
        table, group_id="grp", fns={"v": len, "w": np.mean}, work_crs=None
    )

    assert len(out) == 0
    assert out["grp"].dtype == table["grp"].dtype
    assert out["v"].dtype == np.int64
    assert out["w"].dtype == np.float64
    assert out.crs == table.crs
    assert out.geometry.name == "geometry"


def test_island_in_a_filled_lake_merges():
    """A part that sat in a removed hole is merged into the filled polygon."""
    lake = Polygon(
        box(0, 0, 300, 300).exterior.coords, [box(50, 50, 250, 250).exterior.coords]
    )
    island = box(100, 100, 200, 200)
    table = gpd.GeoDataFrame(geometry=[lake, island], crs=CRS)
    out = dissolve_polygons(table, work_crs=None)

    assert out.geom_type.tolist() == ["Polygon"]
    assert out.area.iloc[0] == 90000.0


def test_work_crs_transforms_back():
    """The result is in the CRS of the input, whatever the working CRS."""
    out = dissolve_polygons(_squares(), group_id="grp", work_crs=3857)

    assert out.crs == _squares().crs


def test_the_input_is_not_changed_by_a_work_crs():
    """The call leaves its input as it was."""
    table = _squares()
    before = table.copy()
    dissolve_polygons(table, group_id="grp", fns={"v": len}, work_crs=3857)

    pd.testing.assert_frame_equal(table, before)


def test_overlapping_polygons_are_unioned():
    """Overlap is not a coverage; the union is still the point set."""
    table = gpd.GeoDataFrame(geometry=[box(0, 0, 10, 10), box(5, 0, 15, 10)], crs=CRS)
    out = dissolve_polygons(table, work_crs=None)

    assert out.geom_type.tolist() == ["Polygon"]
    assert out.area.iloc[0] == 150.0


def test_not_a_table_with_geometry():
    """A plain table, or a table with no active geometry, is a representation stop."""
    for bad in (
        pd.DataFrame({"a": [1]}),
        gpd.GeoDataFrame({"a": [1]}),
        [box(0, 0, 1, 1)],
    ):
        _raises(
            RepresentationError,
            "dissolve_geometry_required",
            lambda bad=bad: dissolve_polygons(bad, work_crs=None),
        )


def test_work_crs_is_required():
    """Omitting ``work_crs`` raises, whose text names EPSG:5070."""
    _raises(
        HydroloomError,
        "dissolve_work_crs_required",
        lambda: dissolve_polygons(_squares()),
    )


def test_fns_must_be_a_mapping_of_callables():
    """``fns`` that is not a mapping of callables stops."""
    for bad in ({"v": 1}, [sum], {1: sum}, "sum"):
        _raises(
            HydroloomError,
            "dissolve_fns_invalid",
            lambda bad=bad: dissolve_polygons(_squares(), fns=bad, work_crs=None),
        )


def test_fns_name_taken_by_group_id_or_geometry_stops():
    """A ``fns`` name equal to ``group_id`` or the geometry column stops."""
    for name in ("grp", "geometry"):
        with pytest.raises(HydroloomError) as info:
            dissolve_polygons(
                _squares(), group_id="grp", fns={"v": len, name: len}, work_crs=None
            )

        assert remedy_pattern("dissolve_fns_name_taken").fullmatch(str(info.value))
        assert f"A fns entry is called {name}," in str(info.value)

    renamed = _squares().rename_geometry("geom")
    _raises(
        HydroloomError,
        "dissolve_fns_name_taken",
        lambda: dissolve_polygons(renamed, fns={"geom": len}, work_crs=None),
    )


def test_fns_names_taken_are_listed_in_fns_order():
    """Two clashing names appear in ``fns`` order, not in column order."""
    # The columns run grp, then geometry; fns lists geometry first.
    with pytest.raises(HydroloomError) as info:
        dissolve_polygons(
            _squares(),
            group_id="grp",
            fns={"geometry": len, "v": len, "grp": len},
            work_crs=None,
        )

    assert remedy_pattern("dissolve_fns_name_taken").fullmatch(str(info.value))
    assert "A fns entry is called geometry, grp," in str(info.value)


def test_a_missing_number_stops():
    """A missing ``max_hole_area`` or ``gap_tolerance`` stops, naming the argument."""
    for argument in ("max_hole_area", "gap_tolerance"):
        for missing in (math.nan, None, pd.NA, np.float32("nan"), np.float64("nan")):
            with pytest.raises(HydroloomError) as info:
                dissolve_polygons(_squares(), work_crs=None, **{argument: missing})

            assert remedy_pattern("dissolve_number_missing").fullmatch(str(info.value))
            assert str(info.value).startswith(f"{argument} is missing")


def test_both_numbers_missing_names_max_hole_area():
    """Where both are missing, the stop names ``max_hole_area`` (Preconditions)."""
    with pytest.raises(HydroloomError) as info:
        dissolve_polygons(
            _squares(), max_hole_area=math.nan, gap_tolerance=math.nan, work_crs=None
        )

    assert remedy_pattern("dissolve_number_missing").fullmatch(str(info.value))
    assert str(info.value).startswith("max_hole_area is missing")


def test_a_number_that_is_not_one_number_stops():
    """A str, a bool, a list, or a Decimal is not converted and stops."""
    bad = ["400", True, False, np.bool_(True), [1, 2], (1,), Decimal("1"), 1 + 0j]
    for argument in ("max_hole_area", "gap_tolerance"):
        for value in bad:
            with pytest.raises(HydroloomError) as info:
                dissolve_polygons(_squares(), work_crs=None, **{argument: value})

            assert remedy_pattern("dissolve_number_invalid").fullmatch(str(info.value))
            assert str(info.value).startswith(f"{argument} is not a number")


def test_numpy_numbers_are_numbers():
    """A numpy integer or float is read as the number it holds."""
    out = dissolve_polygons(
        _squares(),
        max_hole_area=np.float32(400),
        gap_tolerance=np.int64(0),
        work_crs=None,
    )

    assert len(out) == 1


def test_both_numbers_invalid_names_max_hole_area():
    """Where both are not a number, the stop names ``max_hole_area``."""
    with pytest.raises(HydroloomError) as info:
        dissolve_polygons(
            _squares(), max_hole_area="1", gap_tolerance="2", work_crs=None
        )

    assert remedy_pattern("dissolve_number_invalid").fullmatch(str(info.value))
    assert str(info.value).startswith("max_hole_area is not a number")


def test_features_that_are_not_polygons_stop_with_their_types():
    """A line or point among the polygons stops, naming each type once."""
    table = gpd.GeoDataFrame(
        geometry=[
            box(0, 0, 1, 1),
            LineString([(0, 0), (1, 1)]),
            Point(0, 0),
            Point(1, 1),
        ],
        crs=CRS,
    )
    with pytest.raises(HydroloomError) as info:
        dissolve_polygons(table, work_crs=None)

    assert remedy_pattern("dissolve_not_polygon").fullmatch(str(info.value))
    assert "LINESTRING, POINT" in str(info.value)


def test_empty_and_missing_geometry_are_counted():
    """An empty polygon and a missing geometry each count in the stop."""
    table = gpd.GeoDataFrame(geometry=[box(0, 0, 1, 1), Polygon(), None], crs=CRS)
    with pytest.raises(HydroloomError) as info:
        dissolve_polygons(table, work_crs=None)

    assert remedy_pattern("dissolve_geometry_empty").fullmatch(str(info.value))
    assert "empty or missing geometry in polygons: 2" in str(info.value)


def test_geographic_working_crs_raises():
    """A geographic working CRS stops, from ``work_crs`` or from the input."""
    table = gpd.GeoDataFrame(geometry=[box(0, 0, 1, 1)], crs="EPSG:4326")
    _raises(
        CRSError,
        "dissolve_crs_geographic",
        lambda: dissolve_polygons(table, work_crs=None),
    )
    _raises(
        CRSError,
        "dissolve_crs_geographic",
        lambda: dissolve_polygons(_squares(), work_crs=4326),
    )


def test_no_crs_raises():
    """No CRS stops, with a ``work_crs`` or without."""
    table = gpd.GeoDataFrame(geometry=[box(0, 0, 1, 1)])
    for work_crs in (None, CRS):
        _raises(
            CRSError,
            "dissolve_crs_missing",
            lambda work_crs=work_crs: dissolve_polygons(table, work_crs=work_crs),
        )


def test_gap_tolerance_in_meters_on_a_feet_crs():
    """``gap_tolerance`` and ``max_hole_area`` are in meters whatever the CRS unit."""
    feet = "EPSG:2264"
    table = gpd.GeoDataFrame(
        geometry=[box(0, 0, 100, 100), box(104, 0, 204, 100)], crs=feet
    )
    # 1 m is 3.28 ft: the 4 ft gap is closed.
    out = dissolve_polygons(table, gap_tolerance=1, work_crs=None)

    assert out.geom_type.tolist() == ["Polygon"]
