"""make_attribute_topology: the match kernel, the stops, the interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel on small arrays, the full text of each stop, the frame the
function returns, and the Postconditions of make_attribute_topology.md as
properties against a reference written from the Definition alone.
"""

from __future__ import annotations

import math

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import LineString, Point

from conformance import (
    assert_layer_equal,
    case_args,
    load_manifest,
    read_expected,
    read_fixture,
    result_to_layer,
    run_doctest,
)
from hydroloom import align_names, make_attribute_topology
from hydroloom._kernels.match import match_endpoints
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)

MANIFEST = load_manifest()
OUTLET_FILL = "make_attribute_topology.md §Signature"
FILL_CASES = [
    c
    for c in MANIFEST["cases"]
    if c["function"] == "make_attribute_topology" and c.get("r_only") == OUTLET_FILL
]


# Outlet fill ---------------------------------------------------------------
#
# The manifest marks 14 integer-id cases r_only because R writes the outlet
# toid of an integer id as 0 where Python writes "" (make_attribute_topology.md
# Signature, I-5). Each is run here against its stored layer with that one
# value replaced (P-3); the expectation stays in the GeoPackage (S-7).


def _outlet_as_text(layer: pd.DataFrame) -> pd.DataFrame:
    """Replace R's integer outlet ``"0"`` with Python's ``""`` in toid (I-5)."""
    out = layer.copy()
    names = dict(zip(align_names(out).columns, out.columns, strict=True))
    assert "0" not in set(out[names["id"]].astype(str)), (
        "an id 0 would make the outlet replacement ambiguous"
    )
    toid = out["toid"].astype(str)
    out["toid"] = toid.where(toid != "0", "")

    return out


def test_fill_cases_are_the_marked_fourteen():
    """The parametrized set below is every case the outlet fill keeps R-only."""
    assert len(FILL_CASES) == 14


@pytest.mark.parametrize("case", FILL_CASES, ids=[c["id"] for c in FILL_CASES])
def test_outlet_fill_layers(case):
    """Each R-only layer matches once its outlet is written ``""``."""
    result = make_attribute_topology(read_fixture(case["fixture"]), **case_args(case))

    assert_layer_equal(
        result_to_layer(result, case, "frame"),
        _outlet_as_text(read_expected(case)),
        compare=case["compare"],
        order=case["order"],
    )


def _lines(ids, ends, crs=5070):
    """Build flowlines from ``(start, end)`` coordinate pairs."""
    return gpd.GeoDataFrame(
        {"id": ids}, geometry=[LineString(pair) for pair in ends], crs=crs
    )


def _match(end, start, radius, scale=1.0, tie_tol=1.0):
    end = np.asarray(end, dtype=np.float64)
    start = np.asarray(start, dtype=np.float64)
    rank = np.arange(len(end), dtype=np.int64)

    return match_endpoints(
        end[:, 0], end[:, 1], start[:, 0], start[:, 1], radius, scale, tie_tol, rank
    )


# Kernel --------------------------------------------------------------------


def test_kernel_boundary_is_a_candidate():
    """A start exactly ``radius`` from an end is kept; one farther is not."""
    indptr, indices = _match([(0, 0), (50, 50)], [(100, 100), (10, 0)], 10.0)

    assert indptr.tolist() == [0, 1, 1]
    assert indices.tolist() == [1]


def test_kernel_own_start_is_never_a_candidate():
    """A closed loop does not drain to itself."""
    indptr, indices = _match([(0, 0), (9, 0)], [(0, 0), (9, 0)], 10.0)

    assert indptr.tolist() == [0, 1, 2]
    assert indices.tolist() == [1, 0]


def test_kernel_rounds_halves_to_even():
    """Starts 2.5 m and 3 m away rank 2 and 3, so only the nearer is kept."""
    indptr, indices = _match(
        [(0, 0), (900, 900), (900, 910)], [(500, 500), (2.5, 0), (3, 0)], 10.0
    )

    assert indptr.tolist() == [0, 1, 1, 1]
    assert indices.tolist() == [1]


def test_kernel_scale_converts_to_meters():
    """The rank is in meters: 0.6 and 1.4 units tie at 1 m a unit, not at 2 m."""
    end = [(0, 0), (90, 90), (80, 80)]
    start = [(50, 50), (0.6, 0), (1.4, 0)]
    one = _match(end, start, 2.0, 1.0)
    two = _match(end, start, 2.0, 2.0)

    assert one[1].tolist() == [1, 2]
    assert two[1].tolist() == [1]


def test_kernel_keeps_every_tie_in_rank_order():
    """Equal ranks are all kept, in the order of ``rank``."""
    end = np.asarray([(0.0, 0.0), (90.0, 90.0), (80.0, 80.0)])
    start = np.asarray([(50.0, 50.0), (0.0, 5.0), (5.0, 0.0)])
    rank = np.asarray([0, 2, 1], dtype=np.int64)
    indptr, indices = match_endpoints(
        end[:, 0], end[:, 1], start[:, 0], start[:, 1], 10.0, 1.0, 1.0, rank
    )

    assert indices[indptr[0] : indptr[1]].tolist() == [2, 1]


def test_kernel_empty():
    """No flowlines give an empty graph."""
    empty = np.zeros(0)
    indptr, indices = match_endpoints(
        empty, empty, empty, empty, 1.0, 1.0, 1.0, np.zeros(0, dtype=np.int64)
    )

    assert indptr.tolist() == [0]
    assert indices.tolist() == []


# Stops ---------------------------------------------------------------------


@pytest.mark.parametrize(
    "value", [-1, "10", True, np.bool_(True), float("nan"), None, [10], [10, 20]]
)
def test_min_distance_invalid(value):
    """A value that is not one number of 0 or more stops (B-2)."""
    lines = _lines([1, 2], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]])

    with pytest.raises(HydroloomError) as info:
        make_attribute_topology(lines, min_distance=value)

    assert str(info.value) == msg("min_distance_invalid")


def test_min_distance_zero_and_numpy_numbers_are_numbers():
    """Numpy integers and floats are read as the same number as a Python one."""
    lines = _lines([1, 2], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]])
    expected = make_attribute_topology(lines, min_distance=0)

    for value in (np.int64(0), np.float64(0.0), 0.0):
        pd.testing.assert_frame_equal(
            make_attribute_topology(lines, min_distance=value), expected
        )


def test_no_geometry_column():
    """A plain table stops with geometry_required, a representation error."""
    with pytest.raises(RepresentationError) as info:
        make_attribute_topology(pd.DataFrame({"id": [1]}), min_distance=10)

    assert str(info.value) == msg("geometry_required")


def test_no_active_geometry_column():
    """A GeoDataFrame whose geometry column is not set stops the same way."""
    lines = gpd.GeoDataFrame({"id": [1], "g": [None]})

    with pytest.raises(RepresentationError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("geometry_required")


def test_no_id_column():
    """No column read as id stops with no_id_column."""
    lines = gpd.GeoDataFrame(
        {"a": [1]}, geometry=[LineString([(0, 0), (1, 1)])], crs=5070
    )

    with pytest.raises(RepresentationError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("no_id_column")


def test_empty_and_missing_geometry_are_listed_by_id():
    """Each flowline with no geometry is named, in input row order."""
    lines = gpd.GeoDataFrame(
        {"id": [5, 6, 7, 8]},
        geometry=[None, LineString([(0, 0), (1, 1)]), LineString(), None],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("geometry_empty", rows="5, 7, 8")


def test_features_that_are_not_lines_are_listed_by_id():
    """Each point is named, in input row order."""
    lines = gpd.GeoDataFrame(
        {"id": [3, 1, 2]},
        geometry=[Point(0, 0), LineString([(0, 0), (1, 1)]), Point(2, 2)],
        crs=5070,
    )

    with pytest.raises(HydroloomError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("geometry_type_invalid", rows="3, 2")


def test_repeated_ids_are_listed_once_in_first_row_order():
    """Each repeated id is named once."""
    line = [(0, 0), (1, 1)]
    lines = _lines([4, 2, 4, 2, 4, 9], [line] * 6)

    with pytest.raises(HydroloomError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("lines_id_repeated", rows="4, 2")


def test_repeated_id_beside_repeated_toid_is_still_a_repeated_id():
    """A repeated id stops with lines_id_repeated whatever else the table holds."""
    line = [(0, 0), (1, 1)]
    lines = _lines([1, 1], [line, line])
    lines["toid"] = [2, 3]

    with pytest.raises(HydroloomError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("lines_id_repeated", rows="1")


def test_geographic_crs_raises_naming_the_crs():
    """Python raises on a geographic CRS from its first release (G-4)."""
    lines = _lines([1, 2], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]], crs=4326)

    with pytest.raises(CRSError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("crs_geographic", crs="WGS 84")


def test_no_crs_raises():
    """No CRS has no unit of length (G-4)."""
    lines = _lines([1, 2], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]], crs=None)

    with pytest.raises(CRSError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("crs_missing")


def test_crs_without_a_unit_of_length_raises():
    """A Cartesian engineering CRS, as a GeoPackage without a CRS reads, raises."""
    lines = _lines(
        [1, 2],
        [[(0, 0), (0, 1)], [(0, 1), (0, 2)]],
        crs='ENGCRS["Undefined Cartesian SRS",EDATUM["Unknown engineering datum"],'
        'CS[Cartesian,2],AXIS["X",unspecified,ORDER[1]],'
        'AXIS["Y",unspecified,ORDER[2]],LENGTHUNIT["unknown",0]]',
    )

    with pytest.raises(CRSError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("crs_missing")


def test_engineering_crs_in_angle_units_raises():
    """An engineering CRS whose axes are angles has no unit of length (G-4)."""
    lines = _lines(
        [1, 2],
        [[(0, 0), (0, 1)], [(0, 1), (0, 2)]],
        crs=_engineering('ANGLEUNIT["degree",0.0174532925199433]'),
    )

    with pytest.raises(CRSError) as info:
        make_attribute_topology(lines, min_distance=10)

    assert str(info.value) == msg("crs_missing")


def _engineering(unit):
    """Return WKT of a Cartesian engineering CRS with the given axis unit."""
    return (
        'ENGCRS["Local",EDATUM["Local datum"],CS[Cartesian,2],'
        f'AXIS["X",east,ORDER[1]],AXIS["Y",north,ORDER[2]],{unit}]'
    )


def test_engineering_crs_in_meters_reads_like_a_projected_crs():
    """An engineering CRS with a meter axis is admitted, as 5070 is (G-2, G-4)."""
    ends = [[(0, 0), (0, 100)], [(0, 105), (0, 200)]]
    engineering = _lines([1, 2], ends, crs=_engineering('LENGTHUNIT["metre",1]'))
    projected = _lines([1, 2], ends, crs=5070)

    out = make_attribute_topology(engineering, min_distance=10)

    pd.testing.assert_frame_equal(
        out, make_attribute_topology(projected, min_distance=10)
    )
    assert out["toid"].tolist()[0] != ""


def test_engineering_crs_in_feet_converts_min_distance():
    """With a foot axis, 10 m reaches a start 30 ft away and not 35 ft (G-2)."""
    engineering = _engineering('LENGTHUNIT["foot",0.3048]')
    near = [[(0, 0), (0, 100)], [(0, 130), (0, 200)]]
    far = [[(0, 0), (0, 100)], [(0, 135), (0, 200)]]
    metres = _engineering('LENGTHUNIT["metre",1]')

    reached = make_attribute_topology(
        _lines([1, 2], near, crs=engineering), min_distance=10
    )
    missed = make_attribute_topology(
        _lines([1, 2], far, crs=engineering), min_distance=10
    )

    # The same coordinates in a meter CRS reach 30 units only with a larger radius.
    pd.testing.assert_frame_equal(
        reached,
        make_attribute_topology(
            _lines([1, 2], near, crs=metres), min_distance=10 / 0.3048
        ),
    )
    assert reached["toid"].tolist()[0] == reached["id"].tolist()[1]
    assert missed["toid"].tolist()[0] == ""


# Interface -----------------------------------------------------------------


def test_returns_a_plain_table_on_a_fresh_index():
    """The result is a DataFrame of id and toid, not a GeoDataFrame."""
    lines = _lines([2, 1], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]]).iloc[::-1]
    out = make_attribute_topology(lines, min_distance=1)

    assert type(out) is pd.DataFrame
    assert list(out.columns) == ["id", "toid"]
    assert out.index.equals(pd.RangeIndex(len(out)))


def test_id_keeps_the_callers_name_and_toid_is_not_read():
    """A table input returns its own id name; an input toid does not change rows."""
    lines = _lines([10, 20], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]]).rename(
        columns={"id": "COMID"}
    )
    plain = make_attribute_topology(lines, min_distance=1)
    lines["toid"] = ["20", "10"]
    out = make_attribute_topology(lines, min_distance=1)

    assert list(out.columns) == ["COMID", "toid"]
    pd.testing.assert_frame_equal(out, plain)


def test_z_values_are_not_read():
    """A Z value does not enter the distance.

    The Definition says a Z or M value is not read. The Definition does not
    bind, so no manifest case is required; this checks it in Python.
    """
    flat = _lines([1, 2], [[(0, 0), (0, 1)], [(0, 1), (0, 2)]])
    deep = gpd.GeoDataFrame(
        {"id": [1, 2]},
        geometry=[
            LineString([(0, 0, 0), (0, 1, 500)]),
            LineString([(0, 1, 0), (0, 2, 0)]),
        ],
        crs=5070,
    )
    out = make_attribute_topology(deep, min_distance=0)

    pd.testing.assert_frame_equal(out, make_attribute_topology(flat, min_distance=0))
    assert (out["toid"] != "").any()


def test_zero_rows_are_typed():
    """Zero flowlines give zero typed rows (I-11)."""
    lines = _lines([], [])
    out = make_attribute_topology(lines, min_distance=10)

    assert list(out.columns) == ["id", "toid"]
    assert len(out) == 0


def test_doctest():
    """The hand-written example runs."""
    assert run_doctest(make_attribute_topology, "make_attribute_topology").failed == 0


# Properties ----------------------------------------------------------------

_COORD = st.integers(0, 8).map(lambda v: v / 2)
_POINT = st.tuples(_COORD, _COORD)


@st.composite
def _networks(draw):
    n = draw(st.integers(1, 8))
    ids = draw(st.lists(st.integers(1, 40), min_size=n, max_size=n, unique=True))
    ends = draw(st.lists(st.tuples(_POINT, _POINT), min_size=n, max_size=n))
    distance = draw(st.sampled_from([0, 0.5, 1, 1.5, 2.5, 3, 10]))

    return ids, ends, distance


def _reference(ids, ends, distance):
    """Return the rows of the Definition, one flowline at a time."""
    text = [str(i) for i in ids]
    rows = []
    for i, (_, end) in enumerate(ends):
        found = []
        for j, (start, _) in enumerate(ends):
            if j == i:
                continue
            d = math.sqrt((end[0] - start[0]) ** 2 + (end[1] - start[1]) ** 2)
            if d <= distance:
                found.append((round(d), text[j]))
        if not found:
            rows.append((text[i], ""))
            continue
        smallest = min(r for r, _ in found)
        rows += [(text[i], t) for t in sorted(t for r, t in found if r == smallest)]

    return rows


def _call(ids, ends, distance):
    out = make_attribute_topology(_lines(ids, ends), min_distance=distance)

    return list(zip(out["id"], out["toid"], strict=True))


@PROPERTY
@given(_networks())
def test_rows_equal_the_definition(network):
    """The rows are the reference's: Postconditions 1 to 5, in row order."""
    ids, ends, distance = network

    assert _call(ids, ends, distance) == _reference(ids, ends, distance)


@PROPERTY
@given(_networks())
def test_postconditions_of_the_rows(network):
    """Ids, toids, repeats, outlets, and byte order hold on any network."""
    ids, ends, distance = network
    rows = _call(ids, ends, distance)
    text = [str(i) for i in ids]

    assert list(dict.fromkeys(r for r, _ in rows)) == text
    assert len(set(rows)) == len(rows)
    for flowline, toid in rows:
        assert toid == "" or (toid in text and toid != flowline)
    for flowline in text:
        toids = [t for r, t in rows if r == flowline]
        assert toids == sorted(set(toids))
        assert ("" in toids) == (toids == [""])


@PROPERTY
@given(_networks(), st.randoms(use_true_random=False))
def test_permuted_rows_give_the_same_rows_per_flowline(network, random):
    """D-7: each flowline's rows do not depend on input row order."""
    ids, ends, distance = network
    order = list(range(len(ids)))
    random.shuffle(order)
    base = _call(ids, ends, distance)
    shuffled = _call([ids[k] for k in order], [ends[k] for k in order], distance)

    def by_flowline(rows):
        grouped = {}
        for flowline, toid in rows:
            grouped.setdefault(flowline, []).append(toid)

        return grouped

    assert by_flowline(shuffled) == by_flowline(base)
    assert list(dict.fromkeys(r for r, _ in shuffled)) == [str(ids[k]) for k in order]
