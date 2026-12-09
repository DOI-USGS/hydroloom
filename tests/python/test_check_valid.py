"""check_valid: the Postconditions, the GeoSeries form, and the stops.

Properties follow check_valid.md. The manifest cases cover the worked example,
collections, lines, Z, points, a geographic CRS, no CRS, out_prj, zero rows,
New Hope, and the two stops; the tests here compare the untransformed cases
byte for byte (the harness compares geometry topologically), cover the
Postconditions over drawn geometry, and cover the GeoSeries form, which the
harness does not read.
"""

from __future__ import annotations

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import (
    GeometryCollection,
    LineString,
    MultiLineString,
    MultiPoint,
    MultiPolygon,
    Point,
    Polygon,
)

from conformance import (
    load_manifest,
    read_expected,
    read_fixture,
    remedy_pattern,
)
from hydroloom import check_valid
from hydroloom.errors import CRSError, HydroloomError, RepresentationError
from test_hy import PROPERTY

CRSS = [None, "EPSG:5070", "EPSG:4326"]

CASES = {c["id"]: c for c in load_manifest()["cases"] if c["function"] == "check_valid"}
EXACT = [
    i
    for i, c in CASES.items()
    if c.get("geometry") and c["compare"] == "exact" and "raises" not in c
]

coordinate = st.integers(-20, 20).map(float)
point = st.tuples(coordinate, coordinate)


@st.composite
def polygons(draw):
    """Draw a polygon of 3 to 6 vertices; many cross themselves or have no area."""
    shell = draw(st.lists(point, min_size=3, max_size=6))

    return Polygon(shell)


@st.composite
def lines(draw):
    """Draw a line of 2 to 5 vertices, with repeated and collinear vertices."""
    return LineString(draw(st.lists(point, min_size=2, max_size=5)))


@st.composite
def features(draw, kinds):
    """Draw one feature of the named kinds."""
    kind = draw(st.sampled_from(kinds))
    if kind == "polygon":
        return draw(polygons())
    if kind == "multipolygon":
        return MultiPolygon([draw(polygons()) for _ in range(draw(st.integers(1, 2)))])
    if kind == "line":
        return draw(lines())
    if kind == "multiline":
        return MultiLineString([draw(lines()) for _ in range(draw(st.integers(1, 2)))])
    if kind == "point":
        return Point(draw(point))
    if kind == "multipoint":
        return MultiPoint([draw(point) for _ in range(draw(st.integers(1, 2)))])
    if kind == "empty":
        return draw(st.sampled_from([Polygon(), LineString(), Point()]))
    members = [draw(features(["polygon", "line", "point", "empty"]))]
    members += [draw(features(["polygon", "line", "point"])) for _ in range(2)]

    return GeometryCollection(members[: draw(st.integers(0, 3))])


KINDS = [
    "polygon",
    "multipolygon",
    "line",
    "multiline",
    "point",
    "multipoint",
    "empty",
    "collection",
]


@st.composite
def tables(draw, kinds=tuple(KINDS)):
    """Draw a table of features of the named kinds, with a permuted index."""
    n = draw(st.integers(0, 6))
    geoms = [draw(features(list(kinds))) for _ in range(n)]
    index = draw(st.permutations(range(10, 10 + n))) if n else []
    frame = gpd.GeoDataFrame(
        {"a": list(range(n))},
        geometry=gpd.GeoSeries(geoms, index=index),
        index=index,
        crs=draw(st.sampled_from(CRSS)),
    )

    return frame.rename_geometry("shape") if draw(st.booleans()) else frame


def _dimension(geometry):
    # An independent reading of the dimension, by type name: -1 for an empty
    # collection, the highest part's for a collection, the type's otherwise.
    name = geometry.geom_type
    if name == "GeometryCollection":
        return max([-1] + [_dimension(g) for g in geometry.geoms])

    return {
        "Point": 0,
        "MultiPoint": 0,
        "LineString": 1,
        "MultiLineString": 1,
        "Polygon": 2,
        "MultiPolygon": 2,
    }[name]


def _raises(error, key, call):
    with pytest.raises(error) as info:
        call()
    assert remedy_pattern(key).fullmatch(info.value.args[0])


# The cases, byte for byte --------------------------------------------------


@pytest.mark.parametrize("case", EXACT)
def test_untransformed_cases_match_the_layers_byte_for_byte(case):
    """The geometry equals the layer's, vertex order and ring orientation included."""
    spec = CASES[case]
    out = check_valid(read_fixture(spec["fixture"]))
    expected = read_expected(spec)

    assert out.geometry.name == spec.get("geometry_name", "geometry")
    assert out.crs == expected.crs
    assert out.geometry.to_wkb().tolist() == expected.geometry.to_wkb().tolist()


# Postconditions ------------------------------------------------------------


@PROPERTY
@given(tables())
def test_postconditions(x):
    """Rows, columns, CRS, validity, 2-D, one dimension, no collection, no one-part multi."""
    before = x.copy()
    kept = max([-1] + [_dimension(g) for g in x.geometry])

    out = check_valid(x)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out is not x
    assert out.index.equals(x.index)
    assert list(out.columns) == list(x.columns)
    assert out.geometry.name == x.geometry.name
    assert out["a"].tolist() == x["a"].tolist()
    assert out.crs == x.crs
    geometry = out.geometry.array
    assert shapely.is_valid(geometry).all()
    assert not shapely.has_z(geometry).any()
    assert not (shapely.get_type_id(geometry) == 7).any()
    sizes = shapely.get_num_geometries(geometry)
    multi = np.isin(shapely.get_type_id(geometry), [4, 5, 6])
    assert not (multi & (sizes == 1)).any()
    full = ~shapely.is_empty(geometry)
    if kept >= 0:
        assert all(_dimension(g) == kept for g in out.geometry[full])
    else:
        assert not full.any()
    # The input is unchanged.
    pd.testing.assert_frame_equal(x, before)
    assert x.geometry.to_wkb().tolist() == before.geometry.to_wkb().tolist()


@PROPERTY
@given(tables(("polygon", "multipolygon")))
def test_valid_polygons_keep_their_area(x):
    """A valid input polygon comes back with its area (D-13)."""
    out = check_valid(x)

    valid = shapely.is_valid(x.geometry.array)
    area = np.abs(shapely.area(out.geometry.array) - shapely.area(x.geometry.array))
    assert (area[valid] <= 1.0e-9).all()


@PROPERTY
@given(tables(("line", "multiline")))
def test_valid_lines_keep_a_subset_of_their_vertices(x):
    """A valid input line keeps vertices in input order, its first and last among them."""
    out = check_valid(x)

    for before, after in zip(x.geometry, out.geometry, strict=True):
        if before.geom_type != "LineString" or not before.is_valid:
            continue
        kept = shapely.get_coordinates(before).tolist()
        left = shapely.get_coordinates(after).tolist()
        if after.is_empty:
            continue
        assert left[0] == kept[0]
        assert left[-1] == kept[-1]
        position = 0
        for vertex in left:
            position = kept.index(vertex, position) + 1


@PROPERTY
@given(tables(), st.randoms(use_true_random=False))
def test_permutation_invariance(x, random):
    """Each feature is repaired alone, so permuted rows give the permuted result (D-7)."""
    order = list(range(len(x)))
    random.shuffle(order)

    forward = check_valid(x).iloc[order]
    permuted = check_valid(x.iloc[order])

    assert forward.index.equals(permuted.index)
    assert forward.geometry.to_wkb().tolist() == permuted.geometry.to_wkb().tolist()


@PROPERTY
@given(tables(("polygon", "line")), st.sampled_from([2056, 4326]))
def test_out_prj_sets_the_crs(x, target):
    """The CRS of the result is out_prj where x has a CRS (Postconditions)."""
    if x.crs is None:
        return
    out = check_valid(x, out_prj=target)

    assert out.crs.to_epsg() == target
    assert len(out) == len(x)


@PROPERTY
@given(tables())
def test_geoseries_gives_the_geometry_of_the_table(x):
    """A GeoSeries gives what the table gives, on its index and with its name."""
    series = x.geometry.rename("flowlines")

    out = check_valid(series)

    assert isinstance(out, gpd.GeoSeries)
    assert out.name == "flowlines"
    assert out.index.equals(x.index)
    assert out.crs == x.crs
    assert out.to_wkb().tolist() == check_valid(x).geometry.to_wkb().tolist()


# Behavior ------------------------------------------------------------------


def test_worked_example_rows_by_text():
    """The bowtie splits into its triangles; the polygon of no area is emptied."""
    x = gpd.GeoDataFrame(
        {"a": [1, 2, 3]},
        geometry=[
            Polygon([(20, 0), (30, 10), (30, 0), (20, 10)]),
            Polygon([(80, 0), (90, 0), (90, 10), (80, 10)]),
            Polygon([(100, 0), (110, 0), (105, 0)]),
        ],
        crs=5070,
    )

    out = check_valid(x)

    assert out.geometry.to_wkt().tolist() == [
        "MULTIPOLYGON (((20 0, 20 10, 25 5, 20 0)), ((25 5, 30 10, 30 0, 25 5)))",
        "POLYGON ((80 0, 80 10, 90 10, 90 0, 80 0))",
        "POLYGON EMPTY",
    ]


def test_geographic_crs_is_repaired_on_the_plane():
    """A bowtie in EPSG:4326 comes back as both its triangles."""
    x = gpd.GeoSeries([Polygon([(0, 0), (10, 10), (10, 0), (0, 10)])], crs=4326)

    assert check_valid(x).iloc[0].geom_type == "MultiPolygon"


def test_missing_geometry_stays_missing():
    """A missing geometry has no dimension and stays missing."""
    x = gpd.GeoSeries([Polygon([(0, 0), (1, 0), (1, 1)]), None])

    out = check_valid(x)

    assert out.iloc[1] is None
    assert out.iloc[0].geom_type == "Polygon"


def test_missing_only_is_returned():
    """Nothing but missing geometry comes back missing."""
    out = check_valid(gpd.GeoSeries([None, None], crs=5070))

    assert out.isna().tolist() == [True, True]
    assert out.crs == 5070


def test_z_is_dropped():
    """A line with Z comes back with X and Y only."""
    out = check_valid(gpd.GeoSeries([LineString([(0, 0, 5), (1, 2, 7), (4, 4, 1)])]))

    assert not out.has_z.any()


def test_out_prj_equal_to_the_crs_keeps_the_coordinates():
    """An out_prj equal to the CRS of x transforms nothing."""
    x = gpd.GeoSeries([Polygon([(0, 0), (10, 0), (10, 10)])], crs=5070)

    same = check_valid(x, out_prj=5070)

    assert same.to_wkb().tolist() == check_valid(x).to_wkb().tolist()


def test_out_prj_none_is_not_given():
    """out_prj None keeps the CRS of x, and none at all stays none."""
    x = gpd.GeoSeries([Polygon([(0, 0), (10, 0), (10, 10)])])

    assert check_valid(x, out_prj=None).crs is None


def test_zero_rows():
    """I-11: zero rows come back zero rows, in the CRS out_prj names."""
    x = gpd.GeoDataFrame(
        {"a": pd.Series([], dtype="int64")}, geometry=gpd.GeoSeries([], crs=5070)
    )

    out = check_valid(x, out_prj=4326)

    assert len(out) == 0
    assert list(out.columns) == ["a", "geometry"]
    assert out.crs.to_epsg() == 4326
    assert check_valid(x).crs == 5070


def test_dimension_comes_from_the_input_not_the_repair():
    """A polygon of no area repairs to a line, and the polygon dimension stays."""
    x = gpd.GeoSeries(
        [Polygon([(0, 0), (10, 0), (5, 0)]), Polygon([(0, 0), (4, 0), (4, 4)])]
    )

    out = check_valid(x)

    assert out.iloc[0].wkt == "POLYGON EMPTY"
    assert out.iloc[1].geom_type == "Polygon"


# Stops ---------------------------------------------------------------------


def test_no_geometry():
    """None, a DataFrame, a list, a CRS, and a GeoDataFrame with no geometry stop."""
    for bad in (
        None,
        pd.DataFrame({"a": [1, 2]}),
        [LineString([(0, 0), (1, 1)])],
        pd.Series([1, 2]),
        gpd.GeoDataFrame({"a": [1, 2]}),
    ):
        _raises(
            RepresentationError,
            "check_valid_geometry_required",
            lambda b=bad: check_valid(b),
        )


def test_no_crs_with_out_prj():
    """A table with no CRS and an out_prj stops with a CRSError; without out_prj it passes."""
    x = gpd.GeoSeries([Polygon([(0, 0), (10, 0), (10, 10)])])

    _raises(CRSError, "check_valid_crs_missing", lambda: check_valid(x, out_prj=5070))
    _raises(
        CRSError,
        "check_valid_crs_missing",
        lambda: check_valid(gpd.GeoDataFrame(geometry=x), out_prj=5070),
    )
    assert check_valid(x).crs is None


def test_out_prj_is_keyword_only():
    """`out_prj` follows `*` (A-9)."""
    x = gpd.GeoSeries([Point(0, 0)], crs=5070)

    with pytest.raises(TypeError):
        check_valid(x, 4326)


def test_errors_are_value_errors_of_their_classes():
    """RepresentationError and CRSError are HydroloomError and ValueError (A-10)."""
    assert issubclass(RepresentationError, HydroloomError)
    assert issubclass(CRSError, HydroloomError)
    with pytest.raises(ValueError):
        check_valid(None)
