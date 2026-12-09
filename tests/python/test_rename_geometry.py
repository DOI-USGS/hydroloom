"""rename_geometry: the stops, the no-op, and properties of its Postconditions.

Properties follow rename_geometry.md. The manifest cases cover the renames and
the stops a GeoPackage can store; a table with a second geometry column, a
GeoSeries, and a GeoDataFrame with no active geometry cannot be stored as a
fixture, so these tests stand in for a case (H-02, H-03).
"""

from __future__ import annotations

import geopandas as gpd
import pandas as pd
import pytest
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import Point

from conformance import remedy_pattern
from hydroloom import rename_geometry
from hydroloom.errors import HydroloomError, RepresentationError
from test_hy import PROPERTY

NAMES = ["a", "b", "c", "geometry", "shape", "Geometry", "SHAPE"]


@st.composite
def geo_tables(draw):
    """Draw a GeoDataFrame whose geometry column sits at a drawn position."""
    n = draw(st.integers(0, 5))
    columns = draw(
        st.lists(st.sampled_from(NAMES), min_size=1, max_size=5, unique=True)
    )
    position = draw(st.integers(0, len(columns) - 1))
    geom = columns[position]
    data = {
        c: list(range(i * 10, i * 10 + n)) for i, c in enumerate(columns) if c != geom
    }
    points = [Point(i, -i) for i in range(n)]
    frame = pd.DataFrame(data, index=range(n))
    frame.insert(position, geom, gpd.GeoSeries(points, index=frame.index))

    return gpd.GeoDataFrame(frame, geometry=geom, crs="EPSG:5070")


def _table():
    return gpd.GeoDataFrame(
        {"a": [1, 2], "shape": [Point(0, 0), Point(1, 1)], "b": ["x", "y"]},
        geometry="shape",
        crs="EPSG:5070",
    )


def _raises(error, key, call, **fields):
    with pytest.raises(error) as info:
        call()
    assert remedy_pattern(key).fullmatch(info.value.args[0])


# Postconditions -------------------------------------------------------------


@PROPERTY
@given(geo_tables(), st.sampled_from(NAMES + ["new", "x_1"]))
def test_postconditions(g, name):
    """The name, the other columns, the rows, the CRS, and `g` are as stated."""
    before = g.copy()
    taken = name in g.columns and name != g.geometry.name
    if taken:
        with pytest.raises(HydroloomError):
            rename_geometry(g, name=name)
        pd.testing.assert_frame_equal(g, before)
        return

    out = rename_geometry(g, name=name)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.geometry.name == name
    # Same positions, with the geometry column's name replaced; no two equal.
    expected = [name if c == g.geometry.name else c for c in g.columns]
    assert list(out.columns) == expected
    assert out.columns.is_unique
    assert out.crs == g.crs
    assert out.index.equals(g.index)
    for old, new in zip(g.columns, out.columns, strict=True):
        if old == g.geometry.name:
            assert out[new].geom_equals(g[old]).all()
        else:
            pd.testing.assert_series_equal(out[new], g[old])
    # `g` is unchanged, and the result is a new object.
    assert out is not g
    assert g.geometry.name == before.geometry.name
    pd.testing.assert_frame_equal(g, before)


@PROPERTY
@given(geo_tables())
def test_same_name_returns_a_copy(g):
    """Where `name` is the current name the result equals `g` and is not `g`."""
    out = rename_geometry(g, name=g.geometry.name)

    assert out is not g
    assert out.geometry.name == g.geometry.name
    pd.testing.assert_frame_equal(out, g)


def test_renamed_column_keeps_its_position():
    """D-02: the geometry is not last, and the renamed column stays in the middle."""
    g = _table()

    out = rename_geometry(g, name="geometry")

    assert list(out.columns) == ["a", "geometry", "b"]
    assert out.geometry.name == "geometry"


def test_zero_rows():
    """I-11: zero rows come back renamed."""
    g = _table().iloc[:0]

    out = rename_geometry(g, name="geometry")

    assert len(out) == 0
    assert list(out.columns) == ["a", "geometry", "b"]
    assert out.crs == g.crs


def test_names_compare_with_case():
    """H-01: `Shape` is not the column `shape`, so it renames."""
    g = _table()

    out = rename_geometry(g, name="Shape")

    assert list(out.columns) == ["a", "Shape", "b"]
    assert out.geometry.name == "Shape"


# Stops ----------------------------------------------------------------------


def test_name_is_an_attribute_column():
    """`name` that is another column stops, and `g` is unchanged."""
    g = _table()

    _raises(HydroloomError, "geometry_name_taken", lambda: rename_geometry(g, name="a"))
    assert list(g.columns) == ["a", "shape", "b"]


def test_name_is_a_second_geometry_column():
    """H-02: a second geometry column counts as a column."""
    g = _table()
    g["other"] = gpd.GeoSeries([Point(5, 5), Point(6, 6)], crs="EPSG:5070")

    _raises(
        HydroloomError,
        "geometry_name_taken",
        lambda: rename_geometry(g, name="other"),
    )
    assert g.geometry.name == "shape"


@pytest.mark.parametrize("name", ["", 1, None, ["x", "y"], [None], b"x", ("x",)])
def test_name_not_one_nonempty_string(name):
    """Anything but a non-empty `str` stops with `geometry_name_invalid`."""
    g = _table()

    _raises(
        HydroloomError, "geometry_name_invalid", lambda: rename_geometry(g, name=name)
    )


def test_not_a_geodataframe_with_geometry():
    """H-03: a GeoSeries, a DataFrame, and a GeoDataFrame with no active geometry stop."""
    g = _table()
    inputs = {
        "geoseries": g.geometry,
        "dataframe": pd.DataFrame({"a": [1, 2]}),
        "no active geometry": gpd.GeoDataFrame({"a": [1, 2]}),
    }

    for label, bad in inputs.items():
        with pytest.raises(RepresentationError) as info:
            rename_geometry(bad, name="geometry")
        assert remedy_pattern("rename_geometry_required").fullmatch(
            info.value.args[0]
        ), label


def test_name_is_keyword_only():
    """A-9: `name` follows `*`."""
    with pytest.raises(TypeError):
        rename_geometry(_table(), "geometry")  # type: ignore[misc]
