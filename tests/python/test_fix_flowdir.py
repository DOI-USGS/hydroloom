"""fix_flowdir: the properties of its Postconditions and the Python interface.

Properties follow fix_flowdir.md. The manifest cases cover the worked example,
headwaters, outlets, interior contact, multipart lines, the flownetwork, New Hope,
the ``fn_list`` form, and every stop; the tests here draw lines and compare the
result with an independent reading of the Postconditions, and check the argument
and class rules of the Python interface.
"""

from __future__ import annotations

import geopandas as gpd
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import LineString, MultiLineString

from conformance import remedy_pattern
from hydroloom import fix_flowdir
from hydroloom.errors import HydroloomError, RepresentationError
from test_hy import PROPERTY

CRSS = [None, "EPSG:5070"]
NAMES = ["geometry", "shape"]

# A small grid, so that the end of one line often lies on another.
grid = st.tuples(st.integers(0, 3), st.integers(0, 3))


@st.composite
def lines(draw, *, empty=False):
    """Draw a LINESTRING or MULTILINESTRING on the grid, or an empty LINESTRING."""
    if empty and draw(st.booleans()):
        return LineString()
    part = st.lists(grid, min_size=2, max_size=4).filter(
        lambda v: (
            len(set(v)) >= 2 and all(a != b for a, b in zip(v, v[1:], strict=False))
        )
    )
    if draw(st.booleans()):
        return LineString(draw(part))

    return MultiLineString([draw(part) for _ in range(draw(st.integers(1, 2)))])


def _end(line, position):
    coordinates = shapely.get_coordinates(line)

    return shapely.Point(coordinates[0 if position == "start" else -1])


def _expected(line, position, features):
    """Postconditions 2 and 3: kept, or reversed when no feature is touched."""
    point = _end(line, position)
    kept = any(point.intersects(f) for f in features)

    return line if kept else _reverse(line)


def _reverse(line):
    if line.geom_type == "MultiLineString":
        return MultiLineString(
            [LineString(p.coords[::-1]) for p in reversed(list(line.geoms))]
        )

    return LineString(line.coords[::-1])


def _frame(geoms, crs, name="geometry", index=None, **columns):
    frame = gpd.GeoDataFrame(columns, geometry=list(geoms), crs=crs)
    if index is not None:
        frame.index = index

    return frame.rename_geometry(name) if name != "geometry" else frame


def _raises(error, key, call):
    with pytest.raises(error) as info:
        call()
    assert remedy_pattern(key).fullmatch(info.value.args[0])


# Postconditions -------------------------------------------------------------


@PROPERTY
@given(
    lines(),
    st.lists(lines(empty=True), max_size=3),
    st.sampled_from(["start", "end"]),
    st.sampled_from(CRSS),
    st.sampled_from(NAMES),
    st.integers(-5, 5),
)
def test_fn_list_postconditions(line, features, position, crs, name, label):
    """Kept or exactly reversed; type, CRS, name, index label; no change to input."""
    flowline = _frame([line], crs, name, index=[label])
    network = _frame(features, crs, id=list(range(len(features))))
    fn_list = {"flowline": flowline, "network": network, "check_end": position}
    before_line, before_network = flowline.copy(), network.copy()
    present = [f for f in features if not f.is_empty]

    if not present:
        _raises(
            HydroloomError,
            "fix_flowdir_no_neighbor",
            lambda: fix_flowdir(fn_list=fn_list),
        )
    else:
        out = fix_flowdir(fn_list=fn_list)
        expected = _expected(line, position, present)

        assert isinstance(out, gpd.GeoSeries)
        assert len(out) == 1
        assert out.index.tolist() == [label]
        assert out.name == name
        assert out.crs == flowline.crs
        assert out.iloc[0].geom_type == line.geom_type
        # Coordinates are copied, not computed: equality is exact.
        assert out.iloc[0].equals_exact(expected, 0)
        if not out.iloc[0].equals_exact(line, 0):
            # Postcondition 4: the start of a reversal is the input's end.
            assert _end(out.iloc[0], "start").equals(_end(line, "end"))
            assert _end(out.iloc[0], "end").equals(_end(line, "start"))
    pd.testing.assert_frame_equal(flowline, before_line)
    pd.testing.assert_frame_equal(network, before_network)


@st.composite
def networks(draw):
    """Draw lines for a five-flowline network and the CRS and row order to store."""
    geoms = {i: draw(lines()) for i in range(1, 6)}
    order = draw(st.permutations(list(geoms)))

    return geoms, order


# 1 and 2 flow to 3, 3 to 4 (to nothing), 5 to 1; 4 is the outlet.
TOID = {1: 3, 2: 3, 3: 4, 4: 0, 5: 1}


@PROPERTY
@given(networks(), st.sampled_from(CRSS), st.integers(1, 5))
def test_network_checks_the_end_downstream_and_an_outlets_start(drawn, crs, flowline):
    """The end against the flowline below; an outlet's start against all above."""
    geoms, order = drawn
    network = _frame(
        [geoms[i] for i in order],
        crs,
        index=[f"row{i}" for i in order],
        id=order,
        toid=[TOID[i] for i in order],
    )
    before = network.copy()

    out = fix_flowdir(network, str(flowline))

    if TOID[flowline] == 0:
        position = "start"
        neighbors = [geoms[i] for i in geoms if TOID[i] == flowline]
    else:
        position = "end"
        neighbors = [geoms[TOID[flowline]]]
    expected = _expected(geoms[flowline], position, neighbors)

    assert out.index.tolist() == [f"row{flowline}"]
    assert out.iloc[0].equals_exact(expected, 0)
    assert out.crs == network.crs
    pd.testing.assert_frame_equal(network, before)


# Interface ------------------------------------------------------------------


def _pair():
    network = _frame(
        [
            LineString([(0, 300), (0, 200)]),
            LineString([(0, 100), (0, 200)]),
        ],
        "EPSG:5070",
        id=[1, 2],
        toid=[2, 0],
    )

    return network


def test_id_is_second_and_fn_list_keyword_only():
    """`fix_flowdir(network, id, *, fn_list)` (A-9)."""
    network = _pair()

    assert fix_flowdir(network, "2").iloc[0].wkt == "LINESTRING (0 200, 0 100)"
    assert fix_flowdir(network, id="2").iloc[0].wkt == "LINESTRING (0 200, 0 100)"
    with pytest.raises(TypeError):
        fix_flowdir(None, None, {})


def test_fn_list_wins_over_network_and_id():
    """With ``fn_list`` given, ``network`` and ``id`` are not read."""
    network = _pair()
    fn_list = {
        "flowline": network.iloc[[1]],
        "network": network.iloc[[0]],
        "check_end": "start",
    }

    assert fix_flowdir(fn_list=fn_list).iloc[0].wkt == "LINESTRING (0 200, 0 100)"
    assert fix_flowdir(network, "no such id", fn_list=fn_list).iloc[0].wkt == (
        "LINESTRING (0 200, 0 100)"
    )


def test_z_travels_with_its_coordinate():
    """A reversed line keeps each coordinate's Z with it."""
    flowline = _frame([LineString([(0, 0, 1), (0, 1, 2)])], None)
    network = _frame([LineString([(5, 5, 0), (6, 6, 0)])], None)
    fn_list = {"flowline": flowline, "network": network, "check_end": "end"}

    assert fix_flowdir(fn_list=fn_list).iloc[0].wkt == "LINESTRING Z (0 1 2, 0 0 1)"


def test_parts_of_a_multilinestring_reverse_in_order():
    """Parts and the coordinates of each are in reverse order."""
    line = MultiLineString([[(0, 0), (1, 1)], [(5, 5), (9, 9)]])
    flowline = _frame([line], None)
    network = _frame([LineString([(20, 20), (30, 30)])], None)
    fn_list = {"flowline": flowline, "network": network, "check_end": "end"}

    out = fix_flowdir(fn_list=fn_list).iloc[0]

    assert out.geom_type == "MultiLineString"
    assert out.equals_exact(MultiLineString([[(9, 9), (5, 5)], [(1, 1), (0, 0)]]), 0)


def test_string_id_only():
    """``id`` is read as ``str``; a number or a sequence is not an identifier."""
    network = _pair()
    for bad in (2, 2.0, ["2"], ("1", "2"), None, float("nan")):
        _raises(
            HydroloomError,
            "fix_flowdir_id_invalid",
            lambda b=bad: fix_flowdir(network, b),
        )


def test_flowline_with_two_rows_names_its_id():
    """A flownetwork flowline with two rows stops, naming ``id``; others are read."""
    network = _frame(
        [
            LineString([(0, 300), (0, 200)]),
            LineString([(0, 200), (0, 100)]),
            LineString([(0, 200), (50, 100)]),
        ],
        None,
        id=[1, 2, 2],
        toid=[2, 3, 4],
    )

    _raises(RepresentationError, "needs_one_toid", lambda: fix_flowdir(network, "2"))
    assert fix_flowdir(network, "1").iloc[0].wkt == "LINESTRING (0 300, 0 200)"


def test_fn_list_is_not_a_mapping_of_the_three_parts():
    """Anything but the mapping Signature gives raises ``fix_flowdir_fn_list_invalid``."""
    network = _pair()
    one = network.iloc[[0]]
    for bad in (
        [one, one, "end"],
        {"flowline": one, "network": one},
        {"flowline": one.geometry, "network": one, "check_end": "end"},
        {"flowline": one, "network": pd.DataFrame({"a": [1]}), "check_end": "end"},
        {"flowline": one, "network": one, "check_end": None},
        {"flowline": one, "network": one, "check_end": "End"},
    ):
        _raises(
            HydroloomError,
            "fix_flowdir_fn_list_invalid",
            lambda b=bad: fix_flowdir(fn_list=b),
        )


def test_errors_are_hydroloom_errors():
    """Every stop is a ``HydroloomError`` and a ``ValueError`` (A-10)."""
    with pytest.raises(HydroloomError):
        fix_flowdir()
    with pytest.raises(ValueError):
        fix_flowdir(id="1")
