"""is_dendritic: interface tests and properties.

Properties follow the Postconditions of is_dendritic.md; the values the
manifest compares are not repeated here (S-7).
"""

from __future__ import annotations

import re

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from shapely.geometry import Point

from hydroloom import is_dendritic, representation
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

DIVERGENCE = st.sampled_from([0, 1, 2, np.nan])


@st.composite
def networks(draw):
    """Tables with ``id`` and, by draw, ``toid``, ``divergence``, and ``v``.

    With ``toid``, each flowline lists one or two distinct downstream values,
    so no (``id``, ``toid``) pair repeats (S-6) and ``id`` repeats only at a
    flownetwork divergence (I-6). Without ``toid``, ``id`` may repeat.
    """
    n = draw(st.integers(0, 8))
    labels = draw(
        st.lists(st.integers(1, 40).map(str), min_size=n, max_size=n, unique=True)
    )
    has_toid = draw(st.booleans())
    rows: list[tuple[str, str]] = []
    for label in labels:
        if has_toid:
            k = draw(st.integers(1, 2))
            targets = draw(
                st.lists(
                    st.sampled_from([*labels, "", "x"]),
                    min_size=k,
                    max_size=k,
                    unique=True,
                )
            )
            rows.extend((label, t) for t in targets)
        else:
            rows.extend((label, "") for _ in range(draw(st.integers(1, 2))))

    table = pd.DataFrame({"id": pd.Series([r[0] for r in rows], dtype=object)})
    if has_toid:
        table["toid"] = pd.Series([r[1] for r in rows], dtype=object)
    if draw(st.booleans()):
        values = draw(st.lists(DIVERGENCE, min_size=len(rows), max_size=len(rows)))
        table["divergence"] = pd.Series(values, dtype=float)
    if draw(st.booleans()):
        table["v"] = np.arange(len(rows), dtype=np.int64)

    return table


@st.composite
def node_tables(draw):
    """Node tables: unique ``id``, ``fromnode`` drawn with repeats and gaps."""
    n = draw(st.integers(0, 8))
    froms = draw(
        st.lists(
            st.one_of(st.none(), st.integers(1, 5).map(str)),
            min_size=n,
            max_size=n,
        )
    )
    table = pd.DataFrame(
        {
            "id": pd.Series([str(i) for i in range(1, n + 1)], dtype=object),
            "fromnode": pd.Series(froms, dtype=object),
            "tonode": pd.Series([str(100 + i) for i in range(n)], dtype=object),
        }
    )
    if draw(st.booleans()):
        table["divergence"] = pd.Series(
            draw(st.lists(st.sampled_from([0, 1, np.nan]), min_size=n, max_size=n)),
            dtype=float,
        )

    return table


def _has_minor(table: pd.DataFrame) -> bool:
    return "divergence" in table.columns and bool((table["divergence"] == 2).any())


@PROPERTY
@given(networks(), st.randoms(use_true_random=False))
def test_postconditions(table, rng):
    """is_dendritic.md Postconditions, on one drawn table."""
    before = table.copy()
    strict = is_dendritic(table)
    loose = is_dendritic(table, validate_data=False)

    # A single bool for both values of validate_data.
    assert type(strict) is bool
    assert type(loose) is bool
    # validate_data true implies validate_data false.
    assert loose or not strict
    # A divergence 2 is False either way; without one, the loose test is True.
    if _has_minor(table):
        assert not strict
        assert not loose
    else:
        assert loose
    # The flownetwork pattern with toid is False under validation (A-2).
    if "toid" in table.columns and representation(table) == "hy_flownetwork":
        assert not strict
    # Unchanged by row order (D-7).
    shuffled = table.sample(frac=1, random_state=rng.randint(0, 2**31))
    assert is_dendritic(shuffled) == strict
    assert is_dendritic(shuffled, validate_data=False) == loose
    # The input is not modified (A-8).
    pd.testing.assert_frame_equal(table, before)


@PROPERTY
@given(
    st.one_of(networks(), node_tables()),
    st.sampled_from(["v", "name", "levelpath"]),
)
def test_other_columns_not_read(table, column):
    """Adding, removing, or changing another column leaves the result unchanged.

    The node tables carry ``fromnode`` and ``tonode``, so rule 3 is covered.
    """
    strict = is_dendritic(table)
    loose = is_dendritic(table, validate_data=False)
    changed = table.assign(**{column: np.arange(len(table)) * 7})
    removed = table.drop(columns=column, errors="ignore")

    for other in (changed, removed):
        assert is_dendritic(other) == strict
        assert is_dendritic(other, validate_data=False) == loose


@PROPERTY
@given(networks())
def test_source_names_read_after_alignment(table):
    """A column alignment maps to a read name is read under it (D3-197)."""
    source = table.rename(
        columns={"id": "COMID", "toid": "ToCOMID", "divergence": "Divergence"}
    )

    assert is_dendritic(source) == is_dendritic(table)
    assert is_dendritic(source, validate_data=False) == is_dendritic(
        table, validate_data=False
    )


# Shared fromnode -----------------------------------------------------------


@PROPERTY
@given(node_tables(), st.randoms(use_true_random=False))
def test_shared_fromnode(table, rng):
    """Definition rule 3: different flowlines sharing a non-missing fromnode."""
    strict = is_dendritic(table)
    loose = is_dendritic(table, validate_data=False)
    shared = table["fromnode"].dropna().duplicated().any()
    expected = not shared

    assert strict == expected
    assert loose
    # Repeating a row repeats one flowline's fromnode, which is no new split.
    if len(table):
        again = pd.concat([table, table.iloc[[0]]], ignore_index=True)
        assert is_dendritic(again) == strict
    shuffled = table.sample(frac=1, random_state=rng.randint(0, 2**31))
    assert is_dendritic(shuffled) == strict


def test_two_missing_fromnodes_are_no_node():
    """A missing fromnode matches nothing (Definition rule 3)."""
    table = pd.DataFrame(
        {"id": [1, 2, 3], "fromnode": [None, None, 7], "tonode": [4, 4, 8]}
    )

    assert is_dendritic(table)


def test_present_divergence_column_without_2_still_reads_shared_fromnode():
    """A divergence column holding no 2 does not hide a shared fromnode (rule 3)."""
    table = pd.DataFrame(
        {
            "id": [1, 2],
            "fromnode": [5, 5],
            "tonode": [6, 7],
            "divergence": [np.nan, np.nan],
        }
    )

    bare = table.drop(columns="divergence")

    assert is_dendritic(table) == is_dendritic(bare)
    assert is_dendritic(table, validate_data=False) == is_dendritic(
        bare, validate_data=False
    )


@pytest.mark.parametrize("absent", ["tonode", "fromnode"])
def test_rule_3_needs_both_node_columns(absent):
    """Without both fromnode and tonode, a shared node is not read (rule 3)."""
    table = pd.DataFrame({"id": [1, 2, 3], "fromnode": [5, 5, 7], "tonode": [6, 7, 8]})

    assert not is_dendritic(table)
    assert is_dendritic(table.drop(columns=absent))


def test_repeated_id_and_fromnode_with_other_tonode_counts_once():
    """One id repeated from one fromnode is one flowline, not a split (rule 3)."""
    table = pd.DataFrame({"id": [1, 1, 2], "fromnode": [5, 5, 7], "tonode": [6, 9, 8]})

    assert is_dendritic(table)


# Interface -----------------------------------------------------------------


def test_geodataframe_answers_as_its_table():
    """Geometry is set aside; the answer is the attribute table's (G-14)."""
    table = pd.DataFrame({"id": [1, 1, 2, 3], "toid": [2, 3, 0, 0]})
    net = gpd.GeoDataFrame(table, geometry=[Point(i, 0) for i in range(4)], crs=5070)

    assert is_dendritic(net) == is_dendritic(table)
    assert is_dendritic(net, validate_data=False) == is_dendritic(
        table, validate_data=False
    )


def test_repeated_pair_raises_as_as_hy():
    """A repeated (id, toid) pair raises at alignment (D3-57, S-6)."""
    table = pd.DataFrame({"id": [1, 1, 2], "toid": [2, 2, 0]})
    text = msg("id_toid_pair_repeated", rows="1")

    for validate in (True, False):
        with pytest.raises(HydroloomError, match=re.escape(text)):
            is_dendritic(table, validate_data=validate)


def test_no_id_raises_as_as_hy():
    """A table with no id raises what as_hy raises (D3-29)."""
    with pytest.raises(RepresentationError, match=re.escape(msg("no_id_column"))):
        is_dendritic(pd.DataFrame({"toid": [1, 2]}))


@pytest.mark.parametrize("value", [None, 0, 1, "no", "", np.nan, [True]])
def test_validate_data_not_bool_raises(value):
    """A non-bool validate_data raises, including the values that skip checks.

    None and 0 would turn the repeated-id and shared-fromnode checks off, and
    "no" and nan would turn them on (RULES B-1, SPEC A-10).
    """
    table = pd.DataFrame({"id": [1, 2], "toid": [2, 0]})

    with pytest.raises(
        HydroloomError,
        match=re.escape(msg("validate_data_not_bool", value=repr(value))),
    ):
        is_dendritic(table, validate_data=value)


def test_validate_data_checked_before_data_and_early_return():
    """The check precedes alignment and a divergence of 2 that ends the test."""
    minor = pd.DataFrame({"id": [1, 2], "divergence": [2, 0]})
    no_id = pd.DataFrame({"toid": [1, 2]})

    for table in (minor, no_id):
        with pytest.raises(HydroloomError, match="validate_data must be"):
            is_dendritic(table, validate_data=None)  # type: ignore[arg-type]


@pytest.mark.parametrize("value", [np.bool_(True), np.bool_(False)])
def test_validate_data_numpy_bool_raises(value):
    """numpy.bool_ is not a bool; the Preconditions bind Python to bool (P-1)."""
    table = pd.DataFrame({"id": [1, 1, 2], "toid": [2, 3, 0]})

    with pytest.raises(
        HydroloomError,
        match=re.escape(msg("validate_data_not_bool", value=repr(value))),
    ):
        is_dendritic(table, validate_data=value)  # type: ignore[arg-type]


def test_validate_data_is_keyword_only():
    """`validate_data` is keyword-only, after `network` (A-16)."""
    table = pd.DataFrame({"id": [1, 2], "toid": [2, 0]})

    with pytest.raises(TypeError):
        is_dendritic(table, False)  # type: ignore[misc]
