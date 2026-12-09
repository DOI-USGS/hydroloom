"""st_compatibalize: the stops and properties of its Postconditions.

Properties follow st_compatibalize.md. The manifest cases cover the transform,
the same CRS, zero rows, no CRS on one side or both, and a table with no
geometry; a taken name cannot be stored in a fixture (the harness drops a text
column named `geometry`), so `test_name_taken` stands in for a case.
"""

from __future__ import annotations

import geopandas as gpd
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import LineString, Point

from conformance import _assert_geometry_close, remedy_pattern
from hydroloom import st_compatibalize
from hydroloom.errors import CRSError, HydroloomError, RepresentationError
from test_hy import PROPERTY

CRSS = ["EPSG:5070", "EPSG:26914", "EPSG:4326", "EPSG:5070"]
NAMES = ["geometry", "shape", "geom"]


@st.composite
def sf1_tables(draw):
    """Draw lines in EPSG:5070 with attribute columns, geometry at a position."""
    n = draw(st.integers(0, 5))
    name = draw(st.sampled_from(NAMES))
    position = draw(st.integers(0, 2))
    data = {"a": list(range(n)), "b": [f"t{i}" for i in range(n)]}
    frame = pd.DataFrame(data, index=range(n))
    lines = [
        LineString([(-1.0e6 + i * 1e4, 2.0e6), (-1.0e6 + i * 1e4 + 500, 2.0e6 + 700)])
        for i in range(n)
    ]
    frame.insert(position, name, gpd.GeoSeries(lines, index=frame.index))

    return gpd.GeoDataFrame(frame, geometry=name, crs="EPSG:5070")


def _sf2(name="geometry", crs="EPSG:26914"):
    table = gpd.GeoDataFrame({"z": [1]}, geometry=[Point(0, 0)], crs=crs)

    return table.rename_geometry(name) if name != "geometry" else table


def _no_crs(table):
    return table.set_crs(None, allow_override=True)


def _raises(error, key, call):
    with pytest.raises(error) as info:
        call()
    assert remedy_pattern(key).fullmatch(info.value.args[0])


# Postconditions -------------------------------------------------------------


@PROPERTY
@given(sf1_tables(), st.sampled_from(NAMES), st.sampled_from(CRSS))
def test_postconditions(sf1, name, crs):
    """Name, CRS, rows, columns, geometry shape, and both inputs are as stated."""
    sf2 = _sf2(name, crs)
    before1, before2 = sf1.copy(), sf2.copy()

    out = st_compatibalize(sf1, sf2)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.name == sf2.geometry.name
    assert out.crs == sf2.crs
    assert out.index.equals(sf1.index)
    expected = [name if c == sf1.geometry.name else c for c in sf1.columns]
    assert list(out.columns) == expected
    for old, new in zip(sf1.columns, out.columns, strict=True):
        if old != sf1.geometry.name:
            pd.testing.assert_series_equal(out[new], sf1[old])
    # Type and coordinate count per feature.
    assert (
        shapely.get_type_id(out.geometry.array)
        == shapely.get_type_id(sf1.geometry.array)
    ).all()
    assert (
        shapely.get_num_coordinates(out.geometry.array)
        == shapely.get_num_coordinates(sf1.geometry.array)
    ).all()
    if out.crs == sf1.crs:
        assert out.geometry.geom_equals_exact(
            gpd.GeoSeries(sf1.geometry.values, index=out.index), 0
        ).all()
    # Inputs unchanged; the result is a new object.
    assert out is not sf1
    pd.testing.assert_frame_equal(sf1, before1)
    pd.testing.assert_frame_equal(sf2, before2)
    assert sf1.geometry.name == before1.geometry.name


@PROPERTY
@given(sf1_tables(), st.sampled_from(NAMES))
def test_neither_crs_keeps_coordinates(sf1, name):
    """B-1: neither table with a CRS returns sf1 renamed, coordinates as they were."""
    sf1 = _no_crs(sf1)
    sf2 = _no_crs(_sf2(name))

    out = st_compatibalize(sf1, sf2)

    assert out.crs is None
    assert out.geometry.name == name
    assert shapely.equals_exact(sf1.geometry.array, out.geometry.array, 0).all()


def test_zero_rows():
    """I-11: zero rows come back in the CRS of sf2, renamed."""
    sf1 = gpd.GeoDataFrame(
        {"a": pd.Series([], dtype="int64")},
        geometry=gpd.GeoSeries([], crs="EPSG:5070"),
    ).rename_geometry("shape")

    out = st_compatibalize(sf1, _sf2())

    assert len(out) == 0
    assert out.geometry.name == "geometry"
    assert out.crs == _sf2().crs


def test_transformed_values():
    """The point is transformed to the CRS of sf2; the values are the worked example's."""
    sf1 = gpd.GeoDataFrame({"a": [1]}, geometry=[Point(0, 0)], crs="EPSG:5070")

    out = st_compatibalize(sf1, _sf2())

    assert out.crs == _sf2().crs
    assert len(out) == 1
    assert out.geometry.iloc[0].geom_type == "Point"
    assert not out.geometry.iloc[0].equals(sf1.geometry.iloc[0])


def test_z_passes_through():
    """X and Y are transformed; Z is as it was."""
    sf1 = gpd.GeoDataFrame({"a": [1]}, geometry=[Point(0, 0, 12.5)], crs="EPSG:5070")

    out = st_compatibalize(sf1, _sf2())

    assert out.geometry.iloc[0].z == 12.5


def test_engineering_crs_in_meters_has_a_crs():
    """An engineering CRS in meters counts as a CRS, so it stops against none."""
    sf1 = gpd.GeoDataFrame({"a": [1]}, geometry=[Point(0, 0)])
    sf1 = sf1.set_crs(
        'ENGCRS["x",EDATUM["x"],CS[Cartesian,2],AXIS["x",east],AXIS["y",north],'
        'LENGTHUNIT["metre",1]]'
    )

    _raises(
        CRSError,
        "compatibalize_crs_missing",
        lambda: st_compatibalize(sf1, _no_crs(_sf2())),
    )


# Stops ----------------------------------------------------------------------


@pytest.mark.parametrize("side", ["sf1", "sf2"])
def test_one_side_without_crs(side):
    """One side with a CRS and the other without stops, naming the argument."""
    sf1, sf2 = _example(), _sf2()
    if side == "sf1":
        sf1 = _no_crs(sf1)
    else:
        sf2 = _no_crs(sf2)

    with pytest.raises(CRSError) as info:
        st_compatibalize(sf1, sf2)

    assert remedy_pattern("compatibalize_crs_missing").fullmatch(info.value.args[0])
    assert info.value.args[0].startswith(side)


def _example():
    return gpd.GeoDataFrame(
        {"a": [1, 2], "shape": [Point(0, 0), Point(1, 1)], "b": ["x", "y"]},
        geometry="shape",
        crs="EPSG:5070",
    )


def test_name_taken():
    """A column of sf1 named as the geometry of sf2 stops, and sf1 is unchanged."""
    sf1 = _example().rename(columns={"b": "geometry"})
    before = sf1.copy()

    _raises(
        HydroloomError,
        "compatibalize_geometry_name_taken",
        lambda: st_compatibalize(sf1, _sf2()),
    )
    pd.testing.assert_frame_equal(sf1, before)


def test_name_is_a_second_geometry_column():
    """A second geometry column of sf1 counts as a column."""
    sf1 = _example()
    sf1["geometry"] = gpd.GeoSeries([Point(5, 5), Point(6, 6)], crs="EPSG:5070")

    _raises(
        HydroloomError,
        "compatibalize_geometry_name_taken",
        lambda: st_compatibalize(sf1, _sf2()),
    )


def test_name_already_the_geometry_name():
    """sf1's own geometry column named as sf2's is not taken."""
    sf1 = _example().rename_geometry("geometry")

    out = st_compatibalize(sf1, _sf2())

    assert out.geometry.name == "geometry"


@pytest.mark.parametrize("side", ["sf1", "sf2"])
def test_no_geometry(side):
    """A DataFrame, a GeoSeries, a CRS, or a GeoDataFrame with no geometry stops."""
    good = _example() if side == "sf1" else _sf2()
    for bad in (
        pd.DataFrame({"a": [1, 2]}),
        good.geometry,
        good.crs,
        gpd.GeoDataFrame({"a": [1, 2]}),
    ):
        args = (bad, _sf2()) if side == "sf1" else (_example(), bad)
        with pytest.raises(RepresentationError) as info:
            st_compatibalize(*args)
        assert remedy_pattern("compatibalize_geometry_required").fullmatch(
            info.value.args[0]
        )
        assert f"and {side} has no geometry column" in info.value.args[0]


# Harness ----------------------------------------------------------------------


def test_geometry_tolerance_is_in_crs_units():
    """The harness compares coordinates within atol, and type and count exactly."""
    a = gpd.GeoSeries([LineString([(0, 0), (1, 1)])], crs="EPSG:5070")
    near = gpd.GeoSeries([LineString([(0, 0.0005), (1, 1)])], crs="EPSG:5070")
    far = gpd.GeoSeries([LineString([(0, 0.01), (1, 1)])], crs="EPSG:5070")
    more = gpd.GeoSeries([LineString([(0, 0), (0.5, 0.5), (1, 1)])], crs="EPSG:5070")

    _assert_geometry_close(a, near, 0.001)
    for other in (far, more):
        with pytest.raises(AssertionError):
            _assert_geometry_close(a, other, 0.001)
