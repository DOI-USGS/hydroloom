"""get_node: the stops and properties of its Postconditions.

Properties follow get_node.md. The manifest cases cover the worked example, the
multipart, mixed, Z, own-start, geometry-name, CRS, New Hope, and zero-row
results, and every stop; the tests here cover the Postconditions over drawn
lines and the argument and class checks of the Python interface.
"""

from __future__ import annotations

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import LineString, MultiLineString, Point, Polygon

from conformance import assert_layer_equal, remedy_pattern
from hydroloom import get_node
from hydroloom.errors import HydroloomError, RepresentationError
from test_hy import PROPERTY

CRSS = [None, "EPSG:5070", "EPSG:4326"]
NAMES = ["geometry", "shape"]

coordinate = st.floats(-1.0e6, 1.0e6, allow_nan=False, allow_infinity=False)


@st.composite
def vertices(draw, z):
    """Draw the vertices of one line, with Z when ``z``."""
    n = draw(st.integers(2, 5))
    if z:
        return draw(
            st.lists(
                st.tuples(coordinate, coordinate, coordinate), min_size=n, max_size=n
            )
        )

    return draw(st.lists(st.tuples(coordinate, coordinate), min_size=n, max_size=n))


@st.composite
def line_tables(draw):
    """Draw LINESTRING and MULTILINESTRING features, with or without Z."""
    n = draw(st.integers(0, 6))
    z = draw(st.booleans())
    geoms = []
    for _ in range(n):
        parts = draw(st.integers(0, 2))
        if parts == 0:
            geoms.append(LineString(draw(vertices(z))))
        else:
            geoms.append(MultiLineString([draw(vertices(z)) for _ in range(parts)]))
    name = draw(st.sampled_from(NAMES))
    index = draw(st.permutations(range(n))) if n else []
    frame = gpd.GeoDataFrame(
        {"a": list(range(n))},
        geometry=gpd.GeoSeries(geoms, index=index),
        crs=draw(st.sampled_from(CRSS)),
    )

    return frame.rename_geometry(name) if name != "geometry" else frame


def _raises(error, key, call):
    with pytest.raises(error) as info:
        call()
    assert remedy_pattern(key).fullmatch(info.value.args[0])

    return info.value.args[0]


def _lines(*geoms, **kw):
    return gpd.GeoDataFrame(
        {"id": list(range(1, len(geoms) + 1))}, geometry=list(geoms), **kw
    )


# Postconditions -------------------------------------------------------------


@PROPERTY
@given(line_tables(), st.sampled_from(["start", "end"]))
def test_postconditions(lines, position):
    """Rows, index, one geometry column, 2-D points, coordinates, CRS, input."""
    before = lines.copy()

    out = get_node(lines, position=position)

    assert isinstance(out, gpd.GeoDataFrame)
    assert list(out.columns) == ["geometry"]
    assert out.geometry.name == "geometry"
    assert out.index.equals(lines.index)
    assert out.crs == lines.crs
    assert (shapely.get_type_id(out.geometry.array) == 0).all()
    assert not shapely.has_z(out.geometry.array).any()
    pick = 0 if position == "start" else -1
    for point, line in zip(out.geometry, lines.geometry, strict=True):
        expected = shapely.get_coordinates(line)[pick]
        assert (point.x, point.y) == (expected[0], expected[1])
    # The input is unchanged and the result is a new object.
    assert out is not lines
    pd.testing.assert_frame_equal(lines, before)
    assert lines.geometry.name == before.geometry.name


@PROPERTY
@given(line_tables())
def test_geoseries_gives_the_same_points(lines):
    """A GeoSeries gives the points of the table it came from (Signature)."""
    for position in ("start", "end"):
        from_table = get_node(lines, position=position)
        from_series = get_node(lines.geometry, position=position)

        pd.testing.assert_frame_equal(from_series, from_table)


@PROPERTY
@given(line_tables())
def test_default_is_end(lines):
    """The default position is "end"."""
    pd.testing.assert_frame_equal(get_node(lines), get_node(lines, position="end"))


def test_multilinestring_reads_first_and_last_part():
    """A multipart line gives one point per row, as a single-part line does."""
    lines = _lines(
        MultiLineString([[(0, 0), (1, 1)], [(5, 5), (9, 9)]]),
        LineString([(2, 2), (3, 3)]),
    )

    for position in ("start", "end"):
        out = get_node(lines, position=position)

        assert len(out) == 2
        assert (shapely.get_type_id(out.geometry.array) == 0).all()


def test_z_is_not_returned():
    """A line with Z gives two-dimensional points."""
    out = get_node(_lines(LineString([(0, 0, 5), (1, 2, 7)])))

    assert out.geometry.iloc[0].has_z is False


def test_zero_rows():
    """I-11: zero rows give a zero-row table of the CRS, one geometry column."""
    lines = gpd.GeoDataFrame(
        {"id": pd.Series([], dtype="int64")},
        geometry=gpd.GeoSeries([], crs="EPSG:5070"),
    )

    out = get_node(lines)

    assert len(out) == 0
    assert list(out.columns) == ["geometry"]
    assert out.crs == lines.crs


# Stops ----------------------------------------------------------------------


def test_no_geometry():
    """A DataFrame, a list, a CRS, or a GeoDataFrame with no geometry stops."""
    good = _lines(LineString([(0, 0), (1, 1)]), crs="EPSG:5070")
    for bad in (
        pd.DataFrame({"a": [1, 2]}),
        good.crs,
        [LineString([(0, 0), (1, 1)])],
        gpd.GeoDataFrame({"a": [1, 2]}),
    ):
        _raises(
            RepresentationError, "get_node_geometry_required", lambda b=bad: get_node(b)
        )


@pytest.mark.parametrize(
    "position",
    [
        "middle",
        "End",
        "START",
        "",
        ["start", "end"],
        ["start"],
        None,
        [None],
        1,
        True,
        ("end",),
    ],
)
def test_position_invalid(position):
    """Anything but the str "start" or "end" stops, case included."""
    lines = _lines(LineString([(0, 0), (1, 1)]))

    _raises(
        HydroloomError,
        "get_node_position_invalid",
        lambda: get_node(lines, position=position),
    )


def test_position_is_keyword_only():
    """`position` follows `*` (A-9)."""
    lines = _lines(LineString([(0, 0), (1, 1)]))

    with pytest.raises(TypeError):
        get_node(lines, "start")


def _mixed_types():
    return (
        Polygon([(0, 0), (1, 0), (1, 1)]),
        LineString([(0, 0), (1, 1)]),
        Point(0, 0),
        Polygon([(0, 0), (2, 0), (2, 2)]),
    )


def test_empty_and_missing_geometry_are_named_by_id():
    """A table with an `id` names each empty or missing feature's id."""
    lines = _lines(
        LineString([(0, 0), (1, 1)]), LineString(), None, LineString([(2, 2), (3, 3)])
    )
    before = lines.copy()

    message = _raises(
        HydroloomError, "get_node_geometry_empty_ids", lambda: get_node(lines)
    )

    assert "point: 2, 3." in message
    pd.testing.assert_frame_equal(lines, before)


def test_empty_and_missing_geometry_are_counted_without_an_id():
    """A GeoSeries or a table with no `id` gets the count."""
    geoms = [LineString([(0, 0), (1, 1)]), LineString(), None]
    for lines in (
        gpd.GeoSeries(geoms),
        gpd.GeoDataFrame({"a": [1, 2, 3]}, geometry=geoms),
    ):
        message = _raises(
            HydroloomError, "get_node_geometry_empty", lambda x=lines: get_node(x)
        )

        assert message.startswith("Lines with empty or missing geometry in lines: 2,")


def test_id_is_read_under_a_source_alias():
    """A `COMID` column names the features as `id` does; `id` is read first."""
    geoms = [LineString([(0, 0), (1, 1)]), LineString()]
    comid = gpd.GeoDataFrame({"COMID": [10, 20]}, geometry=geoms)
    both = gpd.GeoDataFrame({"COMID": [10, 20], "id": [7, 8]}, geometry=geoms)

    first = _raises(
        HydroloomError, "get_node_geometry_empty_ids", lambda: get_node(comid)
    )
    second = _raises(
        HydroloomError, "get_node_geometry_empty_ids", lambda: get_node(both)
    )

    assert "point: 20." in first
    assert "point: 8." in second


def test_other_types_are_named_by_id_and_type():
    """A table with an `id` gives each non-line feature as `id (TYPE)`, in row order."""
    message = _raises(
        HydroloomError,
        "get_node_geometry_type_invalid_ids",
        lambda: get_node(_lines(*_mixed_types())),
    )

    assert "by id and type: 1 (POLYGON), 3 (POINT), 4 (POLYGON)." in message


def test_other_types_are_named_once_in_row_order_without_an_id():
    """With no `id`, each upper-case type is named once, in input row order."""
    lines = gpd.GeoSeries(_mixed_types())

    message = _raises(
        HydroloomError, "get_node_geometry_type_invalid", lambda: get_node(lines)
    )

    assert "not lines: POLYGON, POINT." in message


def _two_id_columns(*geoms):
    # A GeoPackage cannot hold two columns of one name, so no shared case
    # reaches this input; the table is built in memory.
    lines = gpd.GeoDataFrame(
        {"id": list(range(len(geoms))), "other": list(range(len(geoms)))},
        geometry=list(geoms),
    )
    lines.columns = ["id", "id", "geometry"]

    return lines


def test_two_id_columns_stop_where_a_feature_stop_is_reached():
    """Two columns named `id` stop with column_name_duplicate, naming both."""
    line = LineString([(0, 0), (1, 1)])
    for geoms in ((line, LineString()), (line, Point(0, 0))):
        message = _raises(
            KeyError,
            "column_name_duplicate",
            lambda g=geoms: get_node(_two_id_columns(*g)),
        )

        assert "Columns id, id have the same name" in message


def test_two_id_columns_do_not_stop_where_every_feature_is_a_line():
    """The check runs only on the feature-stop path; the success path is unchanged."""
    lines = _two_id_columns(LineString([(0, 0), (1, 1)]), LineString([(2, 2), (3, 3)]))

    out = get_node(lines)

    assert [(p.x, p.y) for p in out.geometry] == [(1, 1), (3, 3)]


def test_fix_flowdir_stops_on_two_id_columns_in_the_flowline():
    """fix_flowdir reads its fn_list flowline through the same stop."""
    from hydroloom import fix_flowdir

    flowline = _two_id_columns(LineString())
    fn_list = {"flowline": flowline, "network": flowline, "check_end": "end"}

    _raises(KeyError, "column_name_duplicate", lambda: fix_flowdir(fn_list=fn_list))


def test_errors_are_value_errors_of_their_classes():
    """RepresentationError for no geometry, HydroloomError for the others (A-10)."""
    lines = _lines(Point(0, 0))

    assert issubclass(RepresentationError, HydroloomError)
    with pytest.raises(ValueError):
        get_node(lines)
    with pytest.raises(ValueError):
        get_node(pd.DataFrame({"a": [1]}))


# Harness ----------------------------------------------------------------------


def test_fix_flowdir_names_itself_and_the_flowline_it_reads():
    """The geometry stops of fix_flowdir name fix_flowdir and the table read."""
    from hydroloom import fix_flowdir

    network = gpd.GeoDataFrame(
        {"id": ["1", "2"], "toid": ["2", "0"]},
        geometry=[Point(0, 0), LineString([(0, 0), (1, 1)])],
    )
    with pytest.raises(HydroloomError) as info:
        fix_flowdir(network, "1")

    assert "fix_flowdir() reads the first or last point" in str(info.value)
    assert "network holds features that are not lines, by id and type: 1 (POINT)" in (
        str(info.value)
    )

    flowline = gpd.GeoDataFrame(geometry=[Point(0, 0)])
    fn_list = {"flowline": flowline, "network": flowline, "check_end": "end"}
    with pytest.raises(HydroloomError) as info:
        fix_flowdir(fn_list=fn_list)

    assert 'fn_list["flowline"] holds features that are not lines: POINT' in str(
        info.value
    )

    empty = gpd.GeoDataFrame(geometry=[LineString([(0, 0), (1, 1)])])
    fn_list = {
        "flowline": empty,
        "network": gpd.GeoDataFrame(geometry=[LineString()]),
        "check_end": "end",
    }
    with pytest.raises(HydroloomError) as info:
        fix_flowdir(fn_list=fn_list)

    assert 'the flowline checked, fn_list["flowline"], has none' in str(info.value)


# Harness ----------------------------------------------------------------------


def test_geometry_only_layers_compare_sorted_under_order_ignore():
    """A layer of geometry alone sorts on its geometry, so a permutation compares."""
    points = [Point(0, 0), Point(5, 1), Point(2, 9)]
    a = gpd.GeoDataFrame(geometry=points)
    b = gpd.GeoDataFrame(geometry=[points[2], points[0], points[1]])
    other = gpd.GeoDataFrame(geometry=[points[2], points[0], Point(7, 7)])

    assert_layer_equal(a, b, order="ignore")
    with pytest.raises(AssertionError):
        assert_layer_equal(a, other, order="ignore")
    with pytest.raises(AssertionError):
        assert_layer_equal(a, b, order="exact")


def test_crs_is_not_checked():
    """A geographic CRS and no CRS pass through (Preconditions)."""
    geographic = get_node(_lines(LineString([(-96, 40), (-95, 41)]), crs="EPSG:4326"))
    none = get_node(_lines(LineString([(0, 0), (1, 1)])))

    assert geographic.crs == "EPSG:4326"
    assert none.crs is None
