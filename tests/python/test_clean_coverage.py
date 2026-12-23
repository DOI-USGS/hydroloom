"""clean_coverage, coverage_log, coverage_gaps: what a manifest case cannot carry.

The manifest cases cover the worked example, the rules, priority, fixed and
protected features, gaps, units, remnants, stray parts, ties, the log, the kept
gaps, and the stops. The tests here cover `main_part` and `overrides` (neither
is a manifest literal, S-4 `args`), the settings the log carries, the accessors
on a table with no log, `pd.concat` of two results, the argument checks, and the
Postconditions over drawn boxes (clean_coverage.md).
"""

from __future__ import annotations

import math

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
import shapely
from hypothesis import given
from hypothesis import strategies as st
from shapely.geometry import LineString, MultiPolygon, Point, Polygon, box

from conformance import remedy_pattern
from hydroloom import clean_coverage, coverage_gaps, coverage_log
from hydroloom.errors import CRSError, HydroloomError, RepresentationError
from test_hy import PROPERTY

CRS = "EPSG:5070"
NUMBERS = ("max_gap", "part_max", "min_area", "erode_frac", "precision")
ACTIONS = (
    "repaired",
    "deleted",
    "restored",
    "overlap",
    "dropped",
    "gap",
    "remnant",
    "remnant_kept",
    "part",
)
NO_SHARE = {"gap", "dropped", "repaired", "deleted", "restored"}


def _raises(exception, key, call):
    with pytest.raises(exception) as info:
        call()

    assert remedy_pattern(key).fullmatch(str(info.value)), str(info.value)

    return str(info.value)


def _table(geoms, ids=None, **columns):
    ids = list(range(1, len(geoms) + 1)) if ids is None else ids

    return gpd.GeoDataFrame({"id": ids, **columns}, geometry=geoms, crs=CRS)


def _overlap():
    # The worked example: feature 1 is the smaller and takes the strip.
    return _table([box(0, 0, 1000, 1000), box(900, 0, 2500, 1000)], rank=[1, 2])


def _three():
    # Three squares over one location; every pair overlaps.
    return _table(
        [
            box(0, 0, 1000, 1000),
            box(800, 0, 2000, 1000),
            box(700, 500, 2500, 2000),
        ]
    )


def _ring():
    # Four features around a hole of 100 by 100 m.
    return _table(
        [
            box(0, 0, 1000, 2100),
            box(1100, 0, 2100, 2100),
            box(1000, 0, 1100, 1000),
            box(1000, 1100, 1100, 2100),
        ]
    )


def _log(result):
    return coverage_log(result)[["action", "from", "to", "rule"]].to_numpy().tolist()


# Postconditions over drawn boxes ---------------------------------------------


@st.composite
def boxes(draw):
    """Draw 1 to 6 boxes on a 100 m grid, which touch, overlap, or stand apart."""
    n = draw(st.integers(1, 6))
    geoms = []
    for _ in range(n):
        x, y = draw(st.integers(0, 15)), draw(st.integers(0, 15))
        w, h = draw(st.integers(1, 6)), draw(st.integers(1, 6))
        geoms.append(box(100 * x, 100 * y, 100 * (x + w), 100 * (y + h)))
    ids = draw(st.permutations(list(range(1, n + 1))))

    return _table(geoms, ids=list(ids), rank=[i % 3 for i in range(n)])


def _filled(geometry):
    return shapely.union_all([Polygon(p.exterior) for p in shapely.get_parts(geometry)])


@PROPERTY
@given(
    table=boxes(),
    max_gap=st.sampled_from([0.0, 5e3, 1e6]),
    erode_frac=st.sampled_from([0.0, 0.5]),
)
def test_postconditions(table, max_gap, erode_frac):
    """The Postconditions of clean_coverage.md on drawn boxes."""
    before = table.copy()
    out = clean_coverage(table, max_gap=max_gap, erode_frac=erode_frac)
    log = coverage_log(out)
    gaps = coverage_gaps(out)
    geoms = out.geometry.to_numpy()
    ids = [str(i) for i in table["id"]]

    # Rows in input order, the input columns, CRS and geometry name.
    assert list(out.columns) == list(table.columns)
    positions = [ids.index(str(i)) for i in out["id"]]
    assert positions == sorted(positions)
    assert out.crs == table.crs and out.geometry.name == table.geometry.name
    # Valid POLYGON, or MULTIPOLYGON of more than one part.
    assert shapely.is_valid(geoms).all()
    assert not shapely.is_empty(geoms).any()
    assert out.geom_type.isin(["Polygon", "MultiPolygon"]).all()
    multi = (out.geom_type == "MultiPolygon").to_numpy()
    assert (shapely.get_num_geometries(geoms[multi]) > 1).all()
    # No two features overlap by more than 1 m2.
    for i in range(len(geoms)):
        for j in range(i + 1, len(geoms)):
            assert shapely.area(shapely.intersection(geoms[i], geoms[j])) <= 1.0
    # Every location under an input feature is under the result; the holes of
    # the result are the kept gaps.
    union_in = shapely.union_all(table.geometry.to_numpy())
    union_out = shapely.union_all(geoms) if len(geoms) else Polygon()
    assert shapely.area(shapely.difference(union_in, union_out)) < 1e-3
    hole_area = shapely.area(_filled(union_out)) - shapely.area(union_out)
    assert math.isclose(hole_area, gaps["area"].sum(), abs_tol=1e-3)
    for g in gaps.geometry:
        assert shapely.area(shapely.intersection(g, union_out)) < 1e-3
        if max_gap > 0:
            assert shapely.area(g) > max_gap
    # Every input id is in the result or the `from` of a row that removes it.
    gone = set(log.loc[log["action"].isin(["deleted", "dropped", "remnant"]), "from"])
    assert set(ids) == set(out["id"].astype(str)) | gone
    # The log: input ids only, its order, no repeated key, area and share.
    assert set(log["from"].dropna()) | set(log["to"].dropna()) <= set(ids)
    order = [
        (
            ACTIONS.index(a),
            -1 if f is None else ids.index(f),
            -1 if t is None else ids.index(t),
            r.encode(),
        )
        for a, f, t, r in log[["action", "from", "to", "rule"]].to_numpy()
    ]
    assert order == sorted(order)
    assert not log.duplicated(["action", "from", "to", "rule"]).any()
    logged = log["action"].isin(["overlap", "gap"])
    assert (log.loc[logged, "area"] >= 1.0).all()
    assert (log["share"].isna() == log["action"].isin(NO_SHARE)).all()
    assert (log["share"].dropna() <= 1 + 1e-9).all()
    # Every vertex is on the grid of precision.
    for g in [*geoms, *gaps.geometry]:
        xy = shapely.get_coordinates(g) / 1e-6
        assert np.abs(xy - np.round(xy)).max() < 1e-3
    # The input is not changed.
    pd.testing.assert_frame_equal(table, before)


@PROPERTY
@given(table=boxes())
def test_protected_and_fixed_features(table):
    """A protected feature stays; a fixed one keeps its input shape."""
    flags = [i == 0 for i in range(len(table))]
    try:
        out = clean_coverage(table, priority="rank", protect=2, fixed=flags)
    except HydroloomError as err:
        # Two protected features that cover one another stop.
        assert remedy_pattern("coverage_protected_empty").fullmatch(str(err))
        return
    kept = set(out["id"].astype(str))
    for i, rank in zip(table["id"], table["rank"], strict=True):
        if rank >= 2 or i == table["id"].iloc[0]:
            assert str(i) in kept
    first = out.geometry.iloc[0]
    sym = shapely.symmetric_difference(first, table.geometry.iloc[0])

    assert shapely.area(sym) < 1.0


# The interface ----------------------------------------------------------------


def test_result_keeps_the_rows_and_columns_as_given():
    """Input columns, index and dtypes as given; the geometry replaced."""
    table = _overlap()
    table.index = [10, 20]
    table = table.rename_geometry("shape")
    out = clean_coverage(table)

    assert list(out.columns) == ["id", "rank", "shape"]
    assert out.index.tolist() == [10, 20]
    assert out["id"].dtype == table["id"].dtype
    assert out.geometry.name == "shape"
    assert out.area.tolist() == [1_000_000.0, 1_500_000.0]


def test_settings_ride_on_the_log():
    """The log carries the arguments of the call as ``attrs["settings"]``."""
    out = clean_coverage(_overlap(), max_gap=10, overlap_rule="lowest_id")
    settings = coverage_log(out).attrs["settings"]

    assert settings["max_gap"] == 10
    assert settings["overlap_rule"] == ("lowest_id",)
    assert settings["gap_rule"] == ("lowest_id",)
    assert settings["merge_rule"] == ("longest_boundary",)
    assert settings["fixed"] is None
    assert settings["main_part"] is False and settings["overrides"] is False
    flagged = clean_coverage(_overlap(), fixed=np.array([False, True]))
    assert coverage_log(flagged).attrs["settings"]["fixed"] == (False, True)


def test_accessors_on_a_table_with_no_log():
    """A table that clean_coverage did not return stops, naming the accessor."""
    for table in (_overlap(), pd.DataFrame({"id": [1]})):
        text = _raises(
            HydroloomError, "coverage_result_required", lambda t=table: coverage_log(t)
        )
        assert "no coverage_log to read" in text
        text = _raises(
            HydroloomError, "coverage_result_required", lambda t=table: coverage_gaps(t)
        )
        assert "no coverage_gaps to read" in text


def test_accessors_after_a_file_round_trip(tmp_path):
    """Writing the result to a file drops the log and the gaps."""
    out = clean_coverage(_overlap())
    path = tmp_path / "out.gpkg"
    out.to_file(path)
    back = gpd.read_file(path)

    _raises(HydroloomError, "coverage_result_required", lambda: coverage_log(back))
    _raises(HydroloomError, "coverage_result_required", lambda: coverage_gaps(back))


def test_concat_of_two_results_drops_them():
    """``pd.concat`` of two results does not raise and drops the log and gaps."""
    one = clean_coverage(_overlap())
    two = clean_coverage(_ring(), max_gap=5000)
    both = pd.concat([one, two])

    assert "coverage_log" not in both.attrs and "coverage_gaps" not in both.attrs
    _raises(HydroloomError, "coverage_result_required", lambda: coverage_log(both))
    # Each result still holds its own.
    assert len(coverage_log(one)) == 1
    assert len(coverage_gaps(two)) == 1


def test_a_row_subset_may_carry_the_log():
    """A subset by row keeps the log of the whole result."""
    out = clean_coverage(_overlap())

    assert len(coverage_log(out.iloc[[1]])) == 1


def test_accessors_return_copies():
    """Changing what an accessor returns leaves the result as it was."""
    out = clean_coverage(_ring(), max_gap=5000)
    log = coverage_log(out)
    log.loc[:, "area"] = -1.0
    gaps = coverage_gaps(out)
    gaps["area"] = -1.0

    assert (coverage_log(out)["area"] >= 0).all()
    assert coverage_gaps(out)["area"].tolist() == [10000.0]
    assert isinstance(coverage_gaps(out).index, pd.RangeIndex)
    assert coverage_gaps(out).crs == out.crs


def test_empty_log_and_gaps_are_typed():
    """A clean coverage gives zero rows of the log's and the gaps' columns."""
    out = clean_coverage(_table([box(0, 0, 10, 10), box(10, 0, 20, 10)]))
    log, gaps = coverage_log(out), coverage_gaps(out)

    assert list(log.columns) == ["action", "from", "to", "area", "share", "rule"]
    assert len(log) == 0
    assert log["area"].dtype == np.float64 and log["share"].dtype == np.float64
    assert list(gaps.columns) == ["area", "geometry"] and len(gaps) == 0
    assert gaps["area"].dtype == np.float64 and gaps.crs == out.crs


def test_the_input_is_not_changed():
    """The call leaves its input and its attrs as they were."""
    table = _overlap()
    before = table.copy()
    clean_coverage(table)

    pd.testing.assert_frame_equal(table, before)
    assert table.attrs == {}


def test_a_polygon_with_a_hole_is_filled_as_a_gap():
    """A hole in one feature is a gap, and the feature takes it up to max_gap."""
    donut = Polygon(box(0, 0, 300, 300).exterior, [box(100, 100, 200, 200).exterior])
    table = _table([donut])

    assert clean_coverage(table).area.tolist() == [90000.0]
    kept = clean_coverage(table, max_gap=5000)
    assert kept.area.tolist() == [80000.0]
    assert coverage_gaps(kept)["area"].tolist() == [10000.0]


def test_features_touching_at_a_point_change_nothing():
    """Two squares that meet at a corner share no edge."""
    table = _table([box(0, 0, 10, 10), box(10, 10, 20, 20)])
    out = clean_coverage(table)

    assert len(coverage_log(out)) == 0
    assert out.geom_type.tolist() == ["Polygon", "Polygon"]


def test_numpy_flags_and_numbers():
    """A numpy bool array is one flag per row; numpy numbers are numbers."""
    out = clean_coverage(
        _overlap(), fixed=np.array([False, True]), max_gap=np.float32(10)
    )

    assert _log(out) == [["overlap", "1", "2", "fixed"]]


def test_text_ids():
    """Text ids compare in byte order, so "10" is before "9"."""
    table = _table([box(0, 0, 10, 10), box(0, 0, 10, 10)], ids=["9", "10"])
    out = clean_coverage(table)

    assert out["id"].tolist() == ["10"]


# main_part -----------------------------------------------------------------------


def _two_parts():
    # Feature 1 has a large part and a small one; feature 2 touches both.
    one = MultiPolygon([box(0, 0, 400, 400), box(500, 0, 600, 100)])
    two = box(400, 0, 500, 1000)

    return _table([one, two])


def test_main_part_none_keeps_the_largest_part():
    """With no main_part, the largest part is kept and the small part moves."""
    out = clean_coverage(_two_parts())

    assert _log(out) == [["part", "1", "2", "only_candidate"]]
    assert out.geom_type.tolist() == ["Polygon", "Polygon"]


def test_main_part_is_the_part_that_meets_it():
    """The part a main_part line meets is kept, so the large part is the stray."""
    lines = gpd.GeoSeries([LineString([(550, 50), (590, 90)]), None], crs=CRS)
    out = clean_coverage(_two_parts(), main_part=lines)

    assert _log(out) == [["part", "1", "2", "only_candidate"]]
    assert out.geometry.iloc[0].equals(box(500, 0, 600, 100))


def test_main_part_empty_or_missing_meets_nothing():
    """An empty geometry, or one that meets no part, is the largest part."""
    for line in (LineString(), Point(5000, 5000)):
        out = clean_coverage(_two_parts(), main_part=[line, None])

        assert out.geometry.iloc[0].area == 160000.0


def test_a_small_main_part_is_not_moved():
    """A main part of part_max or less stays with its feature."""
    lines = [Point(550, 50), None]
    out = clean_coverage(_two_parts(), main_part=lines, part_max=1e6)

    assert out.geometry.iloc[0].equals(box(500, 0, 600, 100))


def test_main_part_must_be_one_geometry_per_row():
    """A main_part of the wrong length, or not geometry, stops."""
    for bad in ([None], [None, None, None], ["a", "b"], "line", 3):
        _raises(
            HydroloomError,
            "coverage_main_part_invalid",
            lambda bad=bad: clean_coverage(_two_parts(), main_part=bad),
        )


# overrides -----------------------------------------------------------------------


def _row(id, other=None, owner=None):
    return pd.DataFrame({"id": [id], "other": [other], "owner": [owner]})


def test_override_gives_the_overlap_ahead_of_rank_and_criteria():
    """A row gives its pair's overlap to its owner, either order, rule override."""
    for row in (_row(1, 2, 2), _row(2, 1, 2)):
        out = clean_coverage(_overlap(), priority="rank", overrides=row.iloc[:0])
        assert _log(out) == [["overlap", "1", "2", "priority"]]
        out = clean_coverage(_overlap(), overrides=row)

        assert _log(out) == [["overlap", "1", "2", "override"]]
        assert out.area.tolist() == [900_000.0, 1_600_000.0]


def test_override_beats_priority():
    """An override applies before rank."""
    out = clean_coverage(_overlap(), priority="rank", overrides=_row(1, 2, 1))

    assert _log(out) == [["overlap", "2", "1", "override"]]


def test_override_deletes_a_feature():
    """A row with no other and owner deletes the feature; its area is a gap."""
    donut = Polygon(box(0, 0, 300, 300).exterior, [box(100, 100, 200, 200).exterior])
    table = _table([donut, box(100, 100, 200, 200)])
    out = clean_coverage(table, overrides=_row(2))

    assert out["id"].tolist() == [1]
    assert coverage_log(out).to_numpy().tolist()[0][:4] == [
        "deleted",
        "2",
        None,
        10_000.0,
    ]
    # The island's place is a gap of 10,000 m2, under max_gap, so 1 takes it.
    assert _log(out)[1] == ["gap", None, "1", "only_candidate"]
    assert out.area.tolist() == [90_000.0]
    kept = clean_coverage(table, overrides=_row(2), max_gap=0)
    assert coverage_gaps(kept)["area"].tolist() == [10_000.0]


def test_override_ids_compare_as_text():
    """An integer id matches the same number given as text."""
    out = clean_coverage(_overlap(), overrides=_row("1", "2", "2"))

    assert _log(out) == [["overlap", "1", "2", "override"]]


def test_empty_overrides_change_nothing():
    """An empty table, or None, gives the result with no overrides."""
    plain = clean_coverage(_overlap())
    empty = pd.DataFrame({"id": [], "other": [], "owner": []})
    out = clean_coverage(_overlap(), overrides=empty)

    assert _log(out) == _log(plain)


def test_fixed_wins_over_an_override():
    """A fixed feature owns the face whatever a row says."""
    out = clean_coverage(_overlap(), fixed=[False, True], overrides=_row(1, 2, 1))

    assert _log(out) == [["overlap", "1", "2", "fixed"]]


def test_rows_that_remove_every_candidate_are_ignored():
    """Rows that would leave a face with no candidate do not apply to it."""
    rows = pd.concat([_row(1, 2, 2), _row(2, 3, 3), _row(3, 1, 1)])
    out = clean_coverage(_three(), overrides=rows)
    log = coverage_log(out)
    # The face under all three keeps the default owner, feature 1.
    three_way = box(800, 500, 1000, 1000)
    owner = out.loc[out.intersects(three_way.centroid), "id"].tolist()

    assert owner == [1]
    assert set(log["rule"]) == {"override", "smallest_area"}


def test_overrides_without_their_columns_stop():
    """The overrides table needs id, other and owner."""
    text = _raises(
        HydroloomError,
        "coverage_overrides_columns",
        lambda: clean_coverage(_overlap(), overrides=pd.DataFrame({"id": [1]})),
    )
    assert "it is missing other, owner" in text


def test_invalid_overrides_rows_stop():
    """A missing id, a wrong owner, half a pair, or a pair with two owners."""
    for rows, named in (
        (_row(7, 2, 2), "1"),
        (_row(1, 2, 5), "1"),
        (_row(1, 2), "1"),
        (_row(1, 9, 9), "1"),
        (pd.concat([_row(1, 2, 2), _row(2, 1, 1)]), "1, 2"),
    ):
        text = _raises(
            HydroloomError,
            "coverage_overrides_invalid",
            lambda rows=rows: clean_coverage(_overlap(), overrides=rows),
        )
        assert f"have two different owners: {named}." in text or (
            f": {named}. Rows" in text
        )


def test_overrides_with_no_overlap_stop():
    """A pair of features that do not overlap stops, naming the row."""
    rows = pd.concat([_row(1, 2, 1), _row(1, 4, 1)])
    _raises(
        HydroloomError,
        "coverage_overrides_no_overlap",
        lambda: clean_coverage(_ring(), overrides=rows),
    )


# The checks ------------------------------------------------------------------


def test_not_a_table_with_geometry():
    """A plain table, or a table with no active geometry, is a representation stop."""
    for bad in (
        pd.DataFrame({"id": [1]}),
        gpd.GeoDataFrame({"id": [1]}),
        [box(0, 0, 1, 1)],
    ):
        _raises(
            RepresentationError,
            "coverage_geometry_required",
            lambda bad=bad: clean_coverage(bad),
        )


def test_a_missing_number_stops():
    """None, NaN or pd.NA stops, naming the argument."""
    for argument in NUMBERS:
        for missing in (None, math.nan, pd.NA, np.float32("nan")):
            text = _raises(
                HydroloomError,
                "coverage_number_missing",
                lambda a=argument, m=missing: clean_coverage(_overlap(), **{a: m}),
            )
            assert text.startswith(f"{argument} is missing")


def test_a_value_that_is_not_one_number_stops():
    """A str, a bool or a list is not converted."""
    for argument in NUMBERS:
        for value in ("1", True, np.bool_(False), [1], (1,)):
            text = _raises(
                HydroloomError,
                "coverage_number_invalid",
                lambda a=argument, v=value: clean_coverage(_overlap(), **{a: v}),
            )
            assert text.startswith(f"{argument} is not a number")


def test_a_number_out_of_range_stops():
    """Below 0, or erode_frac above 1, stops with the value and the bound."""
    for argument in NUMBERS:
        text = _raises(
            HydroloomError,
            "coverage_number_range",
            lambda a=argument: clean_coverage(_overlap(), **{a: -1}),
        )
        assert text.startswith(f"{argument} is -1,")
    text = _raises(
        HydroloomError,
        "coverage_number_range",
        lambda: clean_coverage(_overlap(), erode_frac=1.5),
    )
    assert "needs from 0 to 1" in text


def test_numbers_are_checked_in_order():
    """The first argument at fault is named, in the order of the Preconditions."""
    text = _raises(
        HydroloomError,
        "coverage_number_range",
        lambda: clean_coverage(_overlap(), part_max=-1, precision=None),
    )
    assert text.startswith("part_max")


def test_infinite_max_gap_fills_every_gap():
    """``inf`` is a number above 0."""
    out = clean_coverage(_ring(), max_gap=math.inf)

    assert len(coverage_gaps(out)) == 0


def test_rules_must_name_the_criteria():
    """An empty rule or an unknown name stops, naming the first rule at fault."""
    for kwargs, argument in (
        ({"overlap_rule": []}, "overlap_rule"),
        ({"gap_rule": ["lowest_id", "nearest"]}, "gap_rule"),
        ({"merge_rule": 1}, "merge_rule"),
        ({"overlap_rule": "x", "merge_rule": "y"}, "overlap_rule"),
    ):
        text = _raises(
            HydroloomError,
            "coverage_rule_invalid",
            lambda k=kwargs: clean_coverage(_overlap(), **k),
        )
        assert text.startswith(f"{argument} must give")
    assert "it holds nothing" in _raises(
        HydroloomError,
        "coverage_rule_invalid",
        lambda: clean_coverage(_overlap(), overlap_rule=()),
    )


def test_a_lone_flag_is_a_sequence_of_one():
    """``fixed=True`` is one flag, not a rank, so two rows stop."""
    for flag in (True, False, np.bool_(True)):
        _raises(
            HydroloomError,
            "coverage_fixed_rows",
            lambda f=flag: clean_coverage(_overlap(), fixed=f),
        )
    one = _table([box(0, 0, 10, 10)])
    assert len(clean_coverage(one, fixed=True)) == 1


def test_flags_with_a_missing_value_stop():
    """A missing flag stops."""
    _raises(
        HydroloomError,
        "coverage_fixed_rows",
        lambda: clean_coverage(_overlap(), fixed=[True, None]),
    )


def test_a_lone_integer_is_a_rank():
    """``fixed=2`` is a rank and needs priority."""
    _raises(
        HydroloomError,
        "coverage_priority_required",
        lambda: clean_coverage(_overlap(), fixed=np.int64(2)),
    )
    out = clean_coverage(_overlap(), priority="rank", fixed=np.int64(2))
    assert _log(out) == [["overlap", "1", "2", "fixed"]]


def test_priority_naming_no_column_raises_key_error():
    """A priority that names no column raises KeyError carrying it (A-10)."""
    with pytest.raises(KeyError, match="zz"):
        clean_coverage(_overlap(), priority="zz")


def test_missing_priority_stops_with_the_ids():
    """A missing rank stops, naming the column and the ids."""
    table = _overlap()
    table["rank"] = [np.nan, 1]
    text = _raises(
        HydroloomError,
        "coverage_priority_missing",
        lambda: clean_coverage(table, priority="rank"),
    )
    assert "The priority column rank has no value for these features by id: 1." in text


def test_geometry_that_is_not_a_polygon_stops_with_the_ids():
    """A line, a point, an empty polygon and a missing geometry are named."""
    table = _table(
        [box(0, 0, 1, 1), LineString([(0, 0), (1, 1)]), Polygon(), None, Point(0, 0)]
    )
    text = _raises(
        HydroloomError, "coverage_geometry_invalid", lambda: clean_coverage(table)
    )
    assert text.endswith(
        ": 2, 3, 4, 5. Remove those features, or give them polygon "
        "geometry, as check_valid() does for the polygon parts of a "
        "collection, then call again."
    )


def test_repeated_ids_are_named_once():
    """Each repeated id once, in the order of its first row."""
    table = _table([box(0, 0, 1, 1)] * 5, ids=[3, 1, 3, 1, 2])
    text = _raises(
        HydroloomError, "coverage_id_repeated", lambda: clean_coverage(table)
    )

    assert "more than one feature: 3, 1." in text


def test_a_feature_that_collapses_on_the_grid_stops():
    """A polygon thinner than precision has no area left."""
    sliver = Polygon([(0, 0), (100, 0), (100, 1e-7), (0, 1e-7)])
    table = _table([box(0, 0, 10, 10), sliver])
    text = _raises(
        HydroloomError, "coverage_geometry_collapsed", lambda: clean_coverage(table)
    )
    assert "is repaired: 2." in text


def test_geographic_and_missing_crs_raise_crs_error():
    """A geographic CRS or none is a CRSError."""
    _raises(
        CRSError,
        "coverage_crs_geographic",
        lambda: clean_coverage(_overlap().set_crs(4326, allow_override=True)),
    )
    _raises(
        CRSError,
        "coverage_crs_missing",
        lambda: clean_coverage(_overlap().set_crs(None, allow_override=True)),
    )


def test_two_fixed_features_name_their_pairs():
    """Fixed features that overlap stop, naming each pair once."""
    text = _raises(
        HydroloomError,
        "coverage_fixed_overlap",
        lambda: clean_coverage(_three(), fixed=[True, True, True]),
    )
    assert "min_area or more: 1-2, 1-3, 2-3." in text


def test_fixed_features_under_min_area_may_overlap():
    """An overlap of fixed features under min_area gets an owner among them."""
    table = _table([box(0, 0, 10, 10), box(9.99, 0, 20, 10)])
    out = clean_coverage(table, fixed=[True, True])

    assert len(out) == 2
    assert len(coverage_log(out)) == 0


def test_fixed_overlap_and_overrides_messages():
    """The two stops name each pair once and every row of a pair.

    The same inputs and answers as test_clean_coverage.R, "the two stops name
    each pair once and every row of a pair".
    """
    table = _table(
        [box(0, 0, 1000, 1000), box(900, 0, 2000, 1000), box(800, 0, 1900, 1000)],
        ids=[30, 10, 20],
    )
    text = _raises(
        HydroloomError,
        "coverage_fixed_overlap",
        lambda: clean_coverage(table, fixed=[True, True, True]),
    )
    assert "min_area or more: 30-10, 30-20, 10-20." in text

    rows = pd.concat([_row(1, 2, 1), _row(2, 1, 2), _row(1, 2, 1), _row(9, 1, 1)])
    text = _raises(
        HydroloomError,
        "coverage_overrides_invalid",
        lambda: clean_coverage(_overlap(), overrides=rows),
    )
    assert "two different owners: 1, 2, 3, 4." in text
