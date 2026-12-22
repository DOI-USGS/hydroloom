"""disambiguate_indexes: the kernel, the normalization, the stops, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel by signature, the normalization character by character, the
full text of each stop, the frame the function returns, and the Postconditions
of disambiguate_indexes.md as properties against a reference written from the
Definition alone.
"""

from __future__ import annotations

import json
from difflib import SequenceMatcher

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import Point

import hydroloom
from conformance import run_doctest
from hydroloom import disambiguate_indexes
from hydroloom._kernels.string import string_score
from hydroloom.disambiguate import _abbreviations, _normalize
from hydroloom.errors import HydroloomError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


def _indexes(rows, id_name="COMID"):
    """Return indexes from (point_id, id, id_measure, offset) rows, as text ids."""
    return pd.DataFrame(
        {
            "point_id": pd.Series([str(r[0]) for r in rows], dtype=object),
            id_name: pd.Series([str(r[1]) for r in rows], dtype=object),
            "id_measure": pd.Series([r[2] for r in rows], dtype=np.float64),
            "offset": pd.Series([r[3] for r in rows], dtype=np.float64),
        }
    )


def _tables(flow, point):
    return (
        pd.DataFrame({"COMID": list(flow), "value": list(flow.values())}),
        pd.DataFrame({"site": list(point), "value": list(point.values())}),
    )


def _kept(out):
    return list(zip(out["point_id"], out.iloc[:, 1], strict=True))


# The kernel ----------------------------------------------------------------


def test_string_score_is_one_minus_distance_over_longest():
    """Unit-cost Levenshtein over the longer length, in pair order (G-16)."""
    out = string_score(
        ["big river", "elk fork", "pine fork", "abc", "kitten"],
        ["big river", "elk creek", "pine creek", "abd", "sitting"],
    )

    assert out.dtype == np.float64
    assert out[0] == 1.0
    assert out[1] == pytest.approx(1 - 4 / 9)
    assert out[2] == 1 - 4 / 10
    assert out[3] == pytest.approx(1 - 1 / 3)
    assert out[4] == pytest.approx(1 - 3 / 7)


def test_string_score_threshold_compares_equal_to_cutoff():
    """A score where d / max is 2/5 is exactly 0.6 (G-16)."""
    assert string_score(["pine fork"], ["pine creek"])[0] >= 0.6
    assert string_score(["abcde"], ["abxye"])[0] == 0.6


def test_string_score_empty_name_scores_zero():
    """Either name empty, or both, scores 0, not NaN (S-6)."""
    out = string_score(["", "a", "", "ab"], ["", "", "a", "ab"])

    assert out.tolist() == [0.0, 0.0, 0.0, 1.0]


def test_string_score_is_not_difflib_ratio():
    """Levenshtein scores 0 where difflib's ratio gives 0.5 and 0.25 (G-16)."""
    assert string_score(["abcd"], ["dcba"])[0] == 0.0
    assert string_score(["ab"], ["ba"])[0] == 0.0
    assert SequenceMatcher(None, "ab", "ba").ratio() == 0.5
    assert SequenceMatcher(None, "abcd", "dcba").ratio() == 0.25


def test_string_score_takes_arrays_and_counts_code_points():
    """An object array reads like a list, and a character is a code point."""
    out = string_score(np.array(["é", "ab"], dtype=object), ["e", "ab"])

    assert out.tolist() == [0.0, 1.0]
    assert string_score([], []).shape == (0,)


def _reference_distance(a, b):
    if not a or not b:
        return max(len(a), len(b))
    last = 0 if a[-1] == b[-1] else 1

    return min(
        _reference_distance(a[:-1], b) + 1,
        _reference_distance(a, b[:-1]) + 1,
        _reference_distance(a[:-1], b[:-1]) + last,
    )


@PROPERTY
@given(
    st.lists(
        st.tuples(
            st.text(alphabet="abc ", max_size=6), st.text(alphabet="abc ", max_size=6)
        ),
        max_size=6,
    )
)
def test_string_score_matches_the_recursive_definition(pairs):
    """Each score is 1 - d / max over the recursive Levenshtein distance."""
    out = string_score([a for a, _ in pairs], [b for _, b in pairs])

    for score, (a, b) in zip(out.tolist(), pairs, strict=True):
        expected = (
            1.0 - _reference_distance(a, b) / max(len(a), len(b)) if a and b else 0.0
        )
        assert score == expected


# Normalization -------------------------------------------------------------


@pytest.mark.parametrize(
    ("name", "expected"),
    [
        ("Big Rv.", "big river"),
        ("Clear Ck", "clear creek"),
        ("Mill's Creek (upper)", "mill s creek upper"),
        ("O'Hara \t Br.", "o hara branch"),
        ("UNT (Elm)", "unnamed tributary elm"),
        ("  Rock   St  ", "rock stream"),
        ("Fish Str.", "fish stream"),
        ("Trib. to Rock Ck", "tributary to rock creek"),
        ("a\nb\x0bc\x0cd\re", "a b c d e"),
        ("a_b-c/d", "a b c d"),
        ("", ""),
        (None, ""),
        (float("nan"), ""),
        (pd.NA, ""),
    ],
)
def test_normalize(name, expected):
    """Lowercase, 32 punctuation characters to spaces, spaces collapsed, abbreviations."""
    assert _normalize(name, _abbreviations()) == expected


def test_normalize_collapses_only_ascii_white_space():
    """A no-break space is not one of the six collapsed characters (G-16)."""
    assert _normalize("a\xa0b", _abbreviations()) == "a\xa0b"


def test_normalize_expands_in_one_pass():
    """A value is not itself expanded, and only a whole word is a key."""
    table = {"a": "b", "b": "c", "st": "stream"}

    assert _normalize("a b", table) == "b c"
    assert _normalize("stone st", table) == "stone stream"


def test_abbreviations_are_read_from_the_file():
    """The table is the one in abbreviations.json, read at run time."""
    from importlib.resources import files

    resource = files("hydroloom.data").joinpath("abbreviations.json")
    expected = json.loads(resource.read_text(encoding="utf-8"))["abbreviations"]

    assert _abbreviations() == expected
    assert expected["unt"] == "unnamed tributary"


# Stops ---------------------------------------------------------------------


def _worked():
    indexes = _indexes([(1, 12, 50.0, 30.0), (1, 11, 50.0, 10.0)])
    flowpath = pd.DataFrame({"COMID": [12, 11], "GNIS_NAME": ["Big River", "Mill Ck"]})
    hydro_location = pd.DataFrame({"site": [1], "name": ["Big Rv."]})

    return indexes, flowpath, hydro_location


def test_missing_columns_are_named_in_order():
    """Columns lacking after the names are aligned are listed (A-10)."""
    indexes, flowpath, hydro_location = _worked()

    for drop, named in (
        (["offset"], "offset"),
        (["COMID", "offset"], "id, offset"),
        (["point_id", "COMID", "offset"], "point_id, id, offset"),
    ):
        with pytest.raises(HydroloomError) as info:
            disambiguate_indexes(indexes.drop(columns=drop), flowpath, hydro_location)
        assert str(info.value) == msg(
            "disambiguate_indexes_columns_missing", columns=named
        )


def test_aliases_are_aligned_and_names_are_kept():
    """COMID is the id; the result keeps the caller's column names (Signature)."""
    indexes, flowpath, hydro_location = _worked()
    out = disambiguate_indexes(indexes, flowpath, hydro_location)
    other = disambiguate_indexes(
        indexes.rename(columns={"COMID": "id"}), flowpath, hydro_location
    )

    assert list(out.columns) == ["point_id", "COMID", "id_measure", "offset"]
    assert list(other.columns) == ["point_id", "id", "id_measure", "offset"]
    assert out["COMID"].tolist() == other["id"].tolist()


def test_flowpath_and_hydro_location_need_two_columns():
    """A third column, or one, stops and names the tables (A-10)."""
    indexes, flowpath, hydro_location = _worked()
    three = flowpath.assign(extra=1)
    one = hydro_location[["site"]]

    for flow, point, tables in (
        (three, hydro_location, "flowpath"),
        (flowpath, one, "hydro_location"),
        (three, one, "flowpath and hydro_location"),
    ):
        with pytest.raises(HydroloomError) as info:
            disambiguate_indexes(indexes, flow, point)
        assert str(info.value) == msg("disambiguate_two_columns", tables=tables)


def test_geometry_is_not_a_column():
    """A geometry column is dropped before the columns are counted."""
    indexes, flowpath, hydro_location = _worked()
    points = gpd.GeoDataFrame(
        hydro_location, geometry=[Point(0, 0)], crs=5070
    ).rename_geometry("shape")

    out = disambiguate_indexes(indexes, flowpath, points)

    pd.testing.assert_frame_equal(
        out, disambiguate_indexes(indexes, flowpath, hydro_location)
    )


@pytest.mark.parametrize(
    "metric",
    [
        pd.Series([True]),
        pd.Series([1], dtype=object),
        pd.Series(pd.Categorical(["a"])),
        pd.Series(["a"]).astype("category"),
    ],
)
def test_value_columns_must_be_numbers_or_names(metric):
    """A bool, a factor-like column, and mixed kinds are neither (A-10)."""
    indexes, flowpath, hydro_location = _worked()

    with pytest.raises(HydroloomError) as info:
        disambiguate_indexes(
            indexes, flowpath, pd.DataFrame({"site": [1], "value": metric})
        )
    assert str(info.value) == msg("disambiguate_metric_types")


def test_names_against_numbers_stops():
    """Names on one side and numbers on the other stop, either way round."""
    indexes, flowpath, hydro_location = _worked()
    numbers = pd.DataFrame({"site": [1], "area": [190.0]})

    for flow, point in (
        (flowpath, numbers),
        (flowpath.assign(v=[1, 2])[["COMID", "v"]], hydro_location),
    ):
        with pytest.raises(HydroloomError) as info:
            disambiguate_indexes(indexes, flow, point)
        assert str(info.value) == msg("disambiguate_metric_types")


def test_missing_values_in_indexes_are_named_by_position():
    """A missing point_id, id, or offset names the rows counted from 1 (B-2)."""
    indexes, flowpath, hydro_location = _worked()
    indexes = pd.concat([indexes, indexes, indexes], ignore_index=True)
    indexes.loc[1, "offset"] = np.nan
    indexes.loc[2, "COMID"] = None
    indexes.loc[4, "point_id"] = None

    with pytest.raises(HydroloomError) as info:
        disambiguate_indexes(indexes, flowpath, hydro_location)

    assert str(info.value) == msg("disambiguate_indexes_value_missing", rows="2, 3, 5")


def test_repeated_identifiers_are_named_in_order_of_second_row():
    """For identifiers 1, 2, 2, 1 the repeats are 2, 1 (Preconditions)."""
    indexes, flowpath, hydro_location = _worked()
    flow = pd.DataFrame({"COMID": [1, 2, 2, 1, 3, None, None], "v": ["a"] * 7})
    point = pd.DataFrame({"site": [1.0, 2.0, 2.0, 1.0, np.nan, np.nan], "v": ["a"] * 6})

    with pytest.raises(HydroloomError) as info:
        disambiguate_indexes(indexes, flow, hydro_location)
    assert str(info.value) == msg("disambiguate_flowpath_id_repeated", ids="2, 1")

    with pytest.raises(HydroloomError) as info:
        disambiguate_indexes(indexes, flowpath, point)
    assert str(info.value) == msg("disambiguate_hydro_location_id_repeated", ids="2, 1")


def test_missing_identifier_is_not_a_repeat():
    """Two missing identifiers match nothing and are not a repeat."""
    indexes, flowpath, hydro_location = _worked()
    flow = pd.concat(
        [flowpath, pd.DataFrame({"COMID": [None, None], "GNIS_NAME": ["a", "b"]})],
        ignore_index=True,
    )

    out = disambiguate_indexes(indexes, flow, hydro_location)

    pd.testing.assert_frame_equal(
        out, disambiguate_indexes(indexes, flowpath, hydro_location)
    )


# Interface -----------------------------------------------------------------


def test_returns_a_plain_table_on_a_fresh_index():
    """A DataFrame with a RangeIndex, the input unchanged."""
    indexes, flowpath, hydro_location = _worked()
    indexes = indexes.iloc[::-1]
    before = indexes.copy()
    out = disambiguate_indexes(indexes, flowpath, hydro_location)

    assert type(out) is pd.DataFrame
    assert out.index.equals(pd.RangeIndex(1))
    pd.testing.assert_frame_equal(indexes, before)


def test_other_columns_pass_through():
    """Every column of indexes comes back with its values and type."""
    indexes, flowpath, hydro_location = _worked()
    indexes["extra"] = ["x", "y"]
    indexes["count"] = np.array([7, 8], dtype=np.int64)
    out = disambiguate_indexes(indexes, flowpath, hydro_location)

    assert list(out.columns) == list(indexes.columns)
    assert out.dtypes.equals(indexes.dtypes)
    kept = indexes[indexes["COMID"] == out["COMID"].iloc[0]]
    pd.testing.assert_frame_equal(out, kept.reset_index(drop=True))


def test_identifiers_join_as_text():
    """1, 1.0, "1" join alike (I-1); the result column keeps its type."""
    indexes = _indexes([(1, 12, 50.0, 30.0), (1, 11, 50.0, 10.0)])
    flowpath = pd.DataFrame({"COMID": [12.0, 11.0], "name": ["Big River", "Mill Ck"]})

    base = disambiguate_indexes(
        indexes, flowpath, pd.DataFrame({"site": ["1"], "name": ["Big Rv."]})
    )

    for site in ([1], [1.0], ["1"], np.array([1], dtype=np.int32)):
        point = pd.DataFrame({"site": site, "name": ["Big Rv."]})
        pd.testing.assert_frame_equal(
            disambiguate_indexes(indexes, flowpath, point), base
        )

    integer = indexes.assign(point_id=1, COMID=[12, 11])
    out = disambiguate_indexes(
        integer, flowpath, pd.DataFrame({"s": ["1"], "n": ["Big Rv."]})
    )
    assert out["COMID"].tolist() == [int(base["COMID"].iloc[0])]
    assert out["point_id"].dtype == integer["point_id"].dtype


def test_row_order_of_indexes_is_kept():
    """The kept rows come back in the order they have in indexes."""
    rows = [
        (2, 21, 50.0, 5.0),
        (2, 22, 50.0, 3.0),
        (1, 12, 50.0, 30.0),
        (1, 11, 50.0, 10.0),
    ]
    flow, point = _tables({12: 200.0, 11: 5.0, 21: 40.0, 22: 60.0}, {1: 190.0, 2: 61.0})

    out = disambiguate_indexes(_indexes(rows), flow, point)
    # The same rows with the points in the other order keep the same pairs.
    other = disambiguate_indexes(_indexes(rows[2:] + rows[:2]), flow, point)

    assert _kept(out) == _kept(other)[::-1]


def test_without_id_measure_every_candidate_keeps_its_place():
    """No id_measure column: the boundary rule does not apply (Algorithm step 5)."""
    rows = [(1, 121, 0.0, 10.0), (1, 122, 100.0, 10.0)]
    flow, point = _tables({121: 90.0, 122: 110.0}, {1: 100.0})
    without = disambiguate_indexes(
        _indexes(rows).drop(columns="id_measure"), flow, point
    )
    with_measure = disambiguate_indexes(_indexes(rows), flow, point)
    # The tie goes to the first in byte order without the column, and to the
    # candidate at the inlet with it.
    alone = [
        disambiguate_indexes(_indexes([row]), flow, point)["COMID"].tolist()
        for row in rows
    ]

    assert without.iloc[:, 1].tolist() == alone[0]
    assert with_measure["COMID"].tolist() == alone[1]


def test_missing_measure_is_neither_outlet_nor_inlet():
    """A NaN id_measure takes no part in the rule: the rows keep their places."""
    rows = [(1, 121, np.nan, 10.0), (1, 122, 100.0, 10.0)]
    flow, point = _tables({121: 90.0, 122: 110.0}, {1: 100.0})
    indexes = _indexes(rows)

    out = disambiguate_indexes(indexes, flow, point)
    without = disambiguate_indexes(indexes.drop(columns="id_measure"), flow, point)

    assert out["COMID"].tolist() == without["COMID"].tolist()


def test_equal_candidates_keep_the_first_row():
    """A repeated (point_id, id) pair: the first in indexes row order is kept."""
    rows = [(1, 5, 50.0, 3.0), (1, 5, 50.0, 3.0)]
    indexes = _indexes(rows).assign(tag=["first", "second"])
    flow, point = _tables({5: 1.0}, {1: 1.0})

    out = disambiguate_indexes(indexes, flow, point)

    pd.testing.assert_frame_equal(
        out, disambiguate_indexes(indexes.iloc[:1], flow, point)
    )


def test_zero_rows_give_zero_rows_with_the_columns():
    """Zero rows of indexes return zero rows with every column typed (I-11)."""
    indexes, flowpath, hydro_location = _worked()
    out = disambiguate_indexes(indexes.iloc[0:0], flowpath, hydro_location)

    assert len(out) == 0
    assert list(out.columns) == list(indexes.columns)
    assert out.dtypes.equals(indexes.dtypes)


def test_doctest():
    """The hand-written example runs."""
    assert run_doctest(disambiguate_indexes, "disambiguate_indexes").failed == 0


def test_exported():
    """The function is public."""
    assert "disambiguate_indexes" in hydroloom.__all__


# Properties ----------------------------------------------------------------

NAMES = [
    "Big River",
    "Big Rv.",
    "Mill Creek",
    "Bear Creek",
    "Mill Ck",
    "Elk Fork",
    "",
    None,
]
OFFSETS = [0.0, 0.4, 0.5, 1.0, 1.5, 2.0, 20.0, 20.4, 20.5, 30.0]


@st.composite
def _cases(draw, kind, measures=(50.0,)):
    n_points = draw(st.integers(1, 4))
    rows = []
    for p in range(1, n_points + 1):
        ids = draw(st.lists(st.integers(1, 12), min_size=1, max_size=5, unique=True))
        for i in ids:
            rows.append(
                (
                    p,
                    i,
                    draw(st.sampled_from(measures)),
                    draw(st.sampled_from(OFFSETS)),
                )
            )
    if kind == "number":
        value = st.one_of(st.none(), st.integers(0, 6).map(float))
    else:
        value = st.sampled_from(NAMES)
    flow = {i: draw(value) for i in range(1, 13)}
    point = {p: draw(value) for p in range(1, n_points + 1)}

    return rows, flow, point


def _frames(flow, point, kind):
    dtype = np.float64 if kind == "number" else object
    return (
        pd.DataFrame(
            {"COMID": list(flow), "v": pd.Series(list(flow.values()), dtype=dtype)}
        ),
        pd.DataFrame(
            {"site": list(point), "v": pd.Series(list(point.values()), dtype=dtype)}
        ),
    )


def _reference_score(a, b):
    a = _normalize(a, _abbreviations())
    b = _normalize(b, _abbreviations())

    return float(string_score([a], [b])[0])


def test_names_pool_holds_all_three_classes():
    """A draw can hold a score of 1, one from 0.6 up to 1, and one below 0.6."""
    scores = [_reference_score(a, b) for a in NAMES for b in NAMES]

    assert any(s == 1.0 for s in scores)
    assert any(0.6 <= s < 1.0 for s in scores)
    assert any(0.0 < s < 0.6 for s in scores)
    # Bear Creek and Mill Creek are the pair at 0.6 (Edge cases).
    assert _reference_score("Bear Creek", "Mill Creek") == 0.6


def _reference(rows, flow, point, kind):
    """Return the kept (point, id) pairs by the Definition; no boundary rule."""
    kept = {}
    for p in sorted({r[0] for r in rows}):
        keys = []
        for k, (pp, i, _, offset) in enumerate(rows):
            if pp != p:
                continue
            if kind == "number":
                fv, pv = flow[i], point[p]
                if fv is None or pv is None:
                    continue
                keys.append((abs(fv - pv), str(i), k))
            else:
                score = _reference_score(flow[i], point[p])
                klass = 0 if score == 1.0 else 1 if score >= 0.6 else 2
                keys.append((klass, round(offset), str(i), k))
        if keys:
            keys.sort()
            kept[p] = keys[0][-1]

    return kept


@pytest.mark.parametrize("kind", ["number", "name"])
@PROPERTY
@given(data=st.data())
def test_kept_rows_are_the_definition(kind, data):
    """Each point keeps the first candidate by the keys, then byte order."""
    rows, flow, point = data.draw(_cases(kind))
    flow_table, point_table = _frames(flow, point, kind)
    out = disambiguate_indexes(_indexes(rows), flow_table, point_table)
    expected = _reference(rows, flow, point, kind)

    assert _kept(out) == [
        (str(rows[k][0]), str(rows[k][1])) for k in sorted(expected.values())
    ]
    assert out.index.equals(pd.RangeIndex(len(out)))
    # Every row is a row of indexes, unchanged.
    pd.testing.assert_frame_equal(
        out, _indexes(rows).iloc[sorted(expected.values())].reset_index(drop=True)
    )


@PROPERTY
@given(data=st.data())
def test_by_name_every_point_is_kept(data):
    """By name, every point of indexes appears once (Postconditions)."""
    rows, flow, point = data.draw(_cases("name", measures=(0.0, 50.0, 100.0)))
    flow_table, point_table = _frames(flow, point, "name")
    out = disambiguate_indexes(_indexes(rows), flow_table, point_table)

    assert sorted(out["point_id"]) == sorted({str(r[0]) for r in rows})


@PROPERTY
@given(data=st.data())
def test_by_name_the_kept_candidate_is_in_the_best_class(data):
    """Where a candidate scores 1 the kept one does; else at 0.6 or more if any does."""
    rows, flow, point = data.draw(_cases("name"))
    flow_table, point_table = _frames(flow, point, "name")
    out = disambiguate_indexes(_indexes(rows), flow_table, point_table)

    for kept in out.itertuples():
        p = int(kept.point_id)
        classes = {
            int(i): _tie_class("name", flow, point, p, i)
            for q, i, _, _ in rows
            if q == p
        }

        assert classes[int(kept.COMID)] == min(classes.values())


@PROPERTY
@given(data=st.data())
def test_by_magnitude_a_point_is_kept_when_a_candidate_has_both_values(data):
    """By magnitude, a point appears exactly when one candidate has both values."""
    rows, flow, point = data.draw(_cases("number", measures=(0.0, 50.0, 100.0)))
    flow_table, point_table = _frames(flow, point, "number")
    out = disambiguate_indexes(_indexes(rows), flow_table, point_table)
    expected = {
        str(p) for p, i, _, _ in rows if flow[i] is not None and point[p] is not None
    }

    assert set(out["point_id"]) == expected
    assert len(out["point_id"]) == len(set(out["point_id"]))


def _tie_class(kind, flow, point, p, i):
    # The key before byte order: the difference by magnitude, the class by
    # name (exact match, at least 0.6, the rest).
    if kind == "number":
        if flow[i] is None or point[p] is None:
            return None

        return abs(flow[i] - point[p])

    score = _reference_score(flow[i], point[p])

    return 0 if score == 1.0 else 1 if score >= 0.6 else 2


@pytest.mark.parametrize("kind", ["number", "name"])
@PROPERTY
@given(data=st.data())
def test_an_outlet_is_not_kept_over_a_tied_inlet(kind, data):
    """No point whose tied candidates include an inlet keeps an outlet (G-9)."""
    rows, flow, point = data.draw(_cases(kind, measures=(0.0, 100.0)))
    flow_table, point_table = _frames(flow, point, kind)
    out = disambiguate_indexes(_indexes(rows), flow_table, point_table)

    for kept in out.itertuples():
        if kept.id_measure != 0.0:
            continue
        p, i = int(kept.point_id), int(kept.COMID)
        own = _tie_class(kind, flow, point, p, i)
        for q, j, measure, offset in rows:
            if q == p and measure == 100.0:
                tied = _tie_class(kind, flow, point, p, j) == own
                assert not (tied and round(offset) == round(kept.offset))


@PROPERTY
@given(data=st.data(), shuffle=st.randoms(use_true_random=False))
def test_flowpath_and_hydro_location_row_order_do_not_matter(data, shuffle):
    """D-7: the result does not depend on the row order of the two tables."""
    kind = data.draw(st.sampled_from(["number", "name"]))
    rows, flow, point = data.draw(_cases(kind, measures=(0.0, 50.0, 100.0)))
    flow_table, point_table = _frames(flow, point, kind)
    base = disambiguate_indexes(_indexes(rows), flow_table, point_table)
    flow_order = list(range(len(flow_table)))
    point_order = list(range(len(point_table)))
    shuffle.shuffle(flow_order)
    shuffle.shuffle(point_order)
    out = disambiguate_indexes(
        _indexes(rows),
        flow_table.iloc[flow_order],
        point_table.iloc[point_order],
    )

    pd.testing.assert_frame_equal(base, out)


@PROPERTY
@given(data=st.data(), shuffle=st.randoms(use_true_random=False))
def test_kept_rows_do_not_depend_on_indexes_row_order(data, shuffle):
    """The kept (point_id, id) pairs are the same for any order of unique rows."""
    kind = data.draw(st.sampled_from(["number", "name"]))
    rows, flow, point = data.draw(_cases(kind, measures=(0.0, 50.0, 100.0)))
    flow_table, point_table = _frames(flow, point, kind)
    base = disambiguate_indexes(_indexes(rows), flow_table, point_table)
    order = list(range(len(rows)))
    shuffle.shuffle(order)
    out = disambiguate_indexes(
        _indexes([rows[k] for k in order]), flow_table, point_table
    )

    assert sorted(_kept(out)) == sorted(_kept(base))
