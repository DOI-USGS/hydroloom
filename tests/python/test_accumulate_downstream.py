"""accumulate_downstream: the kernels, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernels on small arrays, the full text of each stop, the Series the
function returns, and the Postconditions of accumulate_downstream.md as
properties against a reference written from the Definition alone.
"""

from __future__ import annotations

import re

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import Point

from conformance import run_doctest
from hydroloom import accumulate_downstream
from hydroloom._kernels.accumulate import upstream_sum, upstream_total
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)


# Kernels -------------------------------------------------------------------


def _int(values):
    return np.asarray(values, dtype=np.int64)


def _float(values):
    return np.asarray(values, dtype=np.float64)


# The split of the description's worked example, as positions 0 to 4 for the
# flowlines 1 to 5: 1 drains to 2 and 3, which rejoin above 5 through 4.
SPLIT_INDPTR = [0, 0, 1, 2, 3, 5]
SPLIT_INDICES = [0, 0, 1, 2, 3]
SPLIT_VALUE = [1.0, 2.0, 4.0, 1.0, 8.0]
SPLIT_ORDER = [0, 1, 2, 3, 4]


def test_upstream_sum_headwater_keeps_its_value():
    """A position with nothing upstream is its own value."""
    out = upstream_sum(_int([0, 0]), _int([]), _float([3.5]), _float([0.0]), _int([0]))

    assert out.tolist() == [3.5]


def test_upstream_sum_factor_scales_everything_upstream():
    """The factor of a position multiplies the whole sum upstream of it."""
    out = upstream_sum(
        _int([0, 0, 0, 2]),
        _int([0, 1]),
        _float([1.0, 2.0, 4.0]),
        _float([1.0, 1.0, 0.5]),
        _int([0, 1, 2]),
    )

    assert out.tolist() == [1.0, 2.0, 5.5]


def test_upstream_sum_dendritic_apportionment():
    """A factor of 0 starts a position again from its own value."""
    out = upstream_sum(
        _int(SPLIT_INDPTR),
        _int(SPLIT_INDICES),
        _float(SPLIT_VALUE),
        _float([1.0, 1.0, 0.0, 1.0, 1.0]),
        _int(SPLIT_ORDER),
    )

    assert out.tolist() == [1.0, 3.0, 4.0, 4.0, 16.0]


def test_upstream_sum_empty():
    """No positions give an empty float64 result."""
    out = upstream_sum(_int([0]), _int([]), _float([]), _float([]), _int([]))

    assert out.dtype == np.float64
    assert out.tolist() == []


def test_upstream_total_counts_a_rejoining_flowline_once():
    """The value above a split that rejoins is counted once below the rejoin."""
    out = upstream_total(
        _int(SPLIT_INDPTR),
        _int(SPLIT_INDICES),
        _float(SPLIT_VALUE),
        _int([1, 0, 0, 0, 1]),
        _int(SPLIT_ORDER),
    )

    assert out.tolist() == [1.0, 3.0, 5.0, 4.0, 16.0]


def test_upstream_total_all_bridges_is_the_plain_sum():
    """With every position a bridge the total adds the upstream totals."""
    out = upstream_total(
        _int([0, 0, 0, 2]),
        _int([0, 1]),
        _float([1.0, 2.0, 4.0]),
        _int([1, 1, 1]),
        _int([0, 1, 2]),
    )

    assert out.tolist() == [1.0, 2.0, 7.0]


def test_upstream_total_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    indptr = _int([0, 0, *range(1, n)])
    indices = _int(range(n - 1))
    out = upstream_total(
        indptr, indices, np.ones(n), np.ones(n, dtype=np.int64), _int(range(n))
    )

    assert out[-1] == n


# Stops ---------------------------------------------------------------------

# 1 splits into main 2 and minor 3, which rejoin at 4.
SPLIT = {
    "id": [1, 1, 2, 3, 4],
    "toid": [2, 3, 4, 4, 0],
    "divergence": [0, 0, 1, 2, 0],
    "da_sqkm": [1.0, 1.0, 2.0, 4.0, 8.0],
}


def _split(**columns):
    return pd.DataFrame({**SPLIT, **columns})


def test_no_var_raises_key_error():
    """A var that is no column raises KeyError carrying it (RULES B-2)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "da_sqkm": [1.0, 2.0]})

    with pytest.raises(KeyError) as info:
        accumulate_downstream(net, "weight")

    assert info.value.args == ("weight",)


def test_var_is_read_by_the_callers_name():
    """The var of a table in NHDPlus names is the name the caller's table has."""
    net = pd.DataFrame(
        {"COMID": [1, 2, 3], "ToCOMID": [3, 3, 0], "AreaSqKM": [1.0, 2.0, 4.0]}
    )
    out = accumulate_downstream(net, "AreaSqKM")

    assert out.tolist() == [1.0, 2.0, 7.0]
    assert out.name == "AreaSqKM"


def test_non_dendritic_without_divergence_raises_key_error():
    """Repeated ids without a divergence column raise KeyError with total false."""
    net = _split().drop(columns="divergence")

    with pytest.raises(KeyError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert info.value.args == ("divergence",)


def test_total_without_divergence_is_not_required():
    """With total true no divergence column is read or required."""
    net = _split().drop(columns="divergence")

    assert accumulate_downstream(net, "da_sqkm", total=True).tolist() == [
        1.0,
        1.0,
        3.0,
        5.0,
        15.0,
    ]


def test_dendritic_without_divergence_is_fine():
    """One row per flowline needs no divergence."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "da_sqkm": [1.0, 2.0]})

    assert accumulate_downstream(net, "da_sqkm").tolist() == [1.0, 3.0]


def test_no_topology_needs_topo():
    """An id with no topology raises the topo guidance."""
    net = pd.DataFrame({"id": [1, 2], "da_sqkm": [1.0, 2.0]})
    text = msg("needs_topo", function="accumulate_downstream", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        accumulate_downstream(net, "da_sqkm")


def test_cycle_raises_network_cycle():
    """A cycle, whatever flows into it, stops with network_cycle."""
    net = pd.DataFrame({"id": [1, 2, 3], "toid": [2, 3, 2], "da_sqkm": [1.0, 1.0, 1.0]})

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == msg("network_cycle", rows="2, 3")


def _missing_text(column, rows):
    return msg("accumulate_value_missing", column=column, rows=rows)


def test_missing_var_lists_each_flowline_once_in_row_order():
    """None reads as missing; flowlines are listed once, in input row order."""
    net = pd.DataFrame(
        {"id": [9, 8, 7], "toid": [8, 7, 0], "da_sqkm": [None, 1.0, np.nan]}
    )

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("da_sqkm", "9, 7")


def test_missing_var_is_raised_where_nothing_is_downstream():
    """The stop is raised whether or not a flowline lies downstream (S-6)."""
    net = pd.DataFrame({"id": [1], "toid": [0], "da_sqkm": [np.nan]})

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("da_sqkm", "1")


def test_missing_var_lists_a_split_flowline_once():
    """A flowline with two rows is listed once."""
    net = _split(da_sqkm=[np.nan, np.nan, 2.0, 4.0, 8.0])

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("da_sqkm", "1")


def test_missing_column_is_named_in_var_divergence_fraction_order():
    """The first of var, divergence, divergence_fraction with a gap is named."""
    fraction = [1.0, 1.0, 1.0, 1.0, 1.0]
    net = _split(
        da_sqkm=[1.0, 1.0, np.nan, 4.0, 8.0],
        divergence=[0, 0, np.nan, 2, 0],
        divergence_fraction=[np.nan, 1.0, 1.0, 1.0, 1.0],
    )
    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == _missing_text("da_sqkm", "2")

    net = _split(divergence=[0, 0, np.nan, 2, 0])
    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == _missing_text("divergence", "2")

    net = _split(divergence_fraction=[np.nan, 1.0, *fraction[:3]])
    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == _missing_text("divergence_fraction", "1")


def test_missing_divergence_is_named_as_the_caller_did():
    """The stop gives the NHDPlus name of a column the table aligned."""
    net = pd.DataFrame(
        {
            "COMID": [1, 1, 2, 3, 4],
            "ToCOMID": [2, 3, 4, 4, 0],
            "Divergence": [0, 0, 1, np.nan, 0],
            "AreaSqKM": [1.0, 1.0, 2.0, 4.0, 8.0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "AreaSqKM")

    assert str(info.value) == _missing_text("Divergence", "3")


def _not_number_text(column, rows):
    return msg("accumulate_divergence_not_number", column=column, rows=rows)


def test_divergence_text_is_refused_as_the_caller_named_it():
    """A divergence with no numeric reading stops, each flowline once (B-2)."""
    net = pd.DataFrame(
        {
            "COMID": [1, 1, 2, 3, 4],
            "ToCOMID": [2, 3, 4, 4, 0],
            "Divergence": ["None", "None", "Main", "Minor", "None"],
            "AreaSqKM": [1.0, 1.0, 2.0, 4.0, 8.0],
        }
    )

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "AreaSqKM")

    assert str(info.value) == _not_number_text("Divergence", "1, 2, 3, 4")


def test_divergence_text_is_a_value_not_a_missing_one():
    """The text "None" is present: it is refused as text, never as missing."""
    net = _split(divergence=["0", "0", "1", "Minor", "None"])

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _not_number_text("divergence", "3, 4")


def test_divergence_text_that_reads_as_a_number_is_that_number():
    """The text "2.0" is 2, a minor path (RULES B-2, B-4)."""
    net = _split(divergence=["0", "0", "1", "2.0", "0"])

    assert accumulate_downstream(net, "da_sqkm").tolist() == [1.0, 1.0, 3.0, 4.0, 15.0]


def test_divergence_text_is_not_read_with_a_fraction_or_total():
    """Text in divergence stops nothing with divergence_fraction or total."""
    net = _split(
        divergence=["0", "0", "Main", "Minor", "None"],
        divergence_fraction=[1.0, 1.0, 0.75, 0.25, 1.0],
    )

    assert accumulate_downstream(net, "da_sqkm").tolist() == [
        1.0,
        1.0,
        2.75,
        4.25,
        15.0,
    ]
    assert accumulate_downstream(net, "da_sqkm", total=True).tolist() == [
        1.0,
        1.0,
        3.0,
        5.0,
        15.0,
    ]


def test_missing_divergence_with_text_is_still_missing():
    """Without a fraction, a missing divergence stops as missing, not as text."""
    net = _split(divergence=["0", "0", None, "Minor", "0"])

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("divergence", "2")


FRACTION_VALUES = [1.0, 1.0, 2.75, 4.25, 15.0]
FRACTION = [1.0, 1.0, 0.75, 0.25, 1.0]


def test_missing_divergence_beside_a_fraction_is_not_read():
    """With divergence_fraction, a missing divergence stops nothing (RULES B-2)."""
    net = _split(
        divergence=["0", "0", None, "Minor", "0"], divergence_fraction=FRACTION
    )

    assert accumulate_downstream(net, "da_sqkm").tolist() == FRACTION_VALUES

    net = _split(divergence=[0, 0, 1, np.nan, 0], divergence_fraction=FRACTION)

    assert accumulate_downstream(net, "da_sqkm").tolist() == FRACTION_VALUES


def test_inconsistent_divergence_beside_a_fraction_is_not_read():
    """With divergence_fraction, rows of a flowline may disagree in divergence."""
    net = _split(divergence=[0, 1, 1, 2, 0], divergence_fraction=FRACTION)

    assert accumulate_downstream(net, "da_sqkm").tolist() == FRACTION_VALUES


def test_divergence_column_is_not_required_beside_a_fraction():
    """A fraction routes with no divergence column (RULES B-2)."""
    net = _split(divergence_fraction=FRACTION).drop(columns="divergence")

    assert accumulate_downstream(net, "da_sqkm").tolist() == FRACTION_VALUES


def test_neither_divergence_nor_fraction_raises_key_error():
    """With neither column on a split, the stop is KeyError("divergence")."""
    net = _split().drop(columns="divergence")
    assert "divergence_fraction" not in net.columns

    with pytest.raises(KeyError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert info.value.args == ("divergence",)


def test_fraction_gap_and_disagreement_still_stop():
    """The fraction is read, so its gap and disagreement stop the call."""
    net = _split(divergence_fraction=[1.0, 1.0, np.nan, 0.25, 1.0])
    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == _missing_text("divergence_fraction", "2")

    net = _split(divergence_fraction=[1.0, 0.5, 0.75, 0.25, 1.0])
    text = msg("accumulate_value_inconsistent", column="divergence_fraction", rows="1")
    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == text


def test_total_does_not_read_divergence_or_fraction():
    """With total true a gap or a disagreement in them is not read."""
    net = _split(
        divergence=[0, 0, np.nan, 2, 0], divergence_fraction=[1, 0.5, np.nan, 1, 1]
    )

    assert accumulate_downstream(net, "da_sqkm", total=True).tolist() == [
        1.0,
        1.0,
        3.0,
        5.0,
        15.0,
    ]


def test_dendritic_route_does_not_read_divergence_or_fraction():
    """One row per flowline: neither column is read, whatever its values."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "toid": [2, 0],
            "da_sqkm": [1.0, 2.0],
            "divergence": [np.nan, 2],
            "divergence_fraction": [np.nan, 7.0],
        }
    )

    assert accumulate_downstream(net, "da_sqkm").tolist() == [1.0, 3.0]


def test_inconsistent_var_lists_the_flowline():
    """Two rows of one flowline that disagree in var stop the call."""
    net = _split(da_sqkm=[1.0, 2.0, 2.0, 4.0, 8.0])
    text = msg("accumulate_value_inconsistent", column="da_sqkm", rows="1")

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == text


def test_inconsistent_divergence_is_read_only_without_total():
    """A disagreement in divergence stops apportioned routing only."""
    net = _split(divergence=[0, 1, 1, 2, 0])
    text = msg("accumulate_value_inconsistent", column="divergence", rows="1")

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")
    assert str(info.value) == text
    assert accumulate_downstream(net, "da_sqkm", total=True).tolist()[-1] == 15.0


def test_unrepresentable_junctions_stop_total_routing():
    """Total routing names the flowline whose upstream drain differently."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 2, 3, 4],
            "toid": [3, 3, 4, 0, 0],
            "divergence": [0, 0, 0, 0, 0],
            "da_sqkm": [1.0, 2.0, 2.0, 4.0, 8.0],
        }
    )
    text = msg(
        "bridge_junctions_unrepresentable", function="accumulate_downstream", rows="3"
    )

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm", total=True)

    assert str(info.value) == text
    assert len(accumulate_downstream(net, "da_sqkm")) == 5


def test_node_table_without_toid_is_converted():
    """A node table keeps every connection at its split (Preconditions)."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3, 4, 5],
            "fromnode": [10, 20, 20, 30, 50],
            "tonode": [20, 30, 50, 50, 60],
            "divergence": [0, 1, 2, 0, 0],
            "da_sqkm": [1.0, 2.0, 4.0, 1.0, 8.0],
        }
    )

    assert accumulate_downstream(net, "da_sqkm").tolist() == [1, 3, 4, 4, 16]
    out = accumulate_downstream(net, "da_sqkm", total=True)
    assert out.tolist() == [1, 3, 5, 4, 16]
    assert list(net.columns) == ["id", "fromnode", "tonode", "divergence", "da_sqkm"]


def test_node_table_missing_var_names_the_flowline():
    """The conversion keeps the value of each flowline, so a gap is named."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "fromnode": [10, 20],
            "tonode": [20, 30],
            "da_sqkm": [1.0, np.nan],
        }
    )

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("da_sqkm", "2")


def test_missing_is_checked_before_the_cycle():
    """A cycle plus a missing value raises accumulate_value_missing."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 1], "da_sqkm": [np.nan, 2.0]})

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "da_sqkm")

    assert str(info.value) == _missing_text("da_sqkm", "1")


# Interface -----------------------------------------------------------------


def test_returns_float64_series_on_the_input_index_named_var():
    """The return is a float64 Series on the input's index, named var."""
    net = pd.DataFrame(
        {"id": [3, 1, 2], "toid": [0, 2, 3], "da_sqkm": [4, 1, 2]},
        index=[30, 10, 20],
    )
    out = accumulate_downstream(net, "da_sqkm")

    assert isinstance(out, pd.Series)
    assert out.dtype == np.float64
    assert out.index.tolist() == [30, 10, 20]
    assert out.name == "da_sqkm"
    assert out.tolist() == [7.0, 1.0, 3.0]


def test_flownetwork_rows_of_one_flowline_carry_one_value():
    """Each row takes the value of its flowline."""
    out = accumulate_downstream(_split(), "da_sqkm")

    assert out.tolist() == [1.0, 1.0, 3.0, 4.0, 15.0]


def test_divergence_fraction_apportions():
    """A fraction multiplies everything draining to its flowline."""
    net = _split(divergence_fraction=[1.0, 1.0, 0.75, 0.25, 1.0])
    out = accumulate_downstream(net, "da_sqkm")

    assert out.tolist() == [1.0, 1.0, 2.75, 4.25, 15.0]


def test_integer_var_is_double():
    """A whole-number var is accumulated and returned as float64."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "n": [3, 4]})
    out = accumulate_downstream(net, "n")

    assert out.dtype == np.float64
    assert out.tolist() == [3.0, 7.0]


def test_leveled_frame_takes_the_topo_body():
    """A table with topo_sort, levelpath and levelpath_outlet_id is computed."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "toid": [2, 0],
            "da_sqkm": [1.0, 2.0],
            "topo_sort": [2, 1],
            "levelpath": [1, 1],
            "levelpath_outlet_id": [2, 2],
        }
    )

    assert accumulate_downstream(net, "da_sqkm").tolist() == [1.0, 3.0]


def test_geometry_is_not_read():
    """A GeoDataFrame gives the same Series, on its index."""
    net = gpd.GeoDataFrame(
        {"id": [1, 2], "toid": [2, 0], "da_sqkm": [1.0, 2.0]},
        geometry=[Point(0, 0), Point(1, 0)],
    )
    out = accumulate_downstream(net, "da_sqkm")

    assert type(out) is pd.Series
    assert out.tolist() == [1.0, 3.0]


def test_zero_rows_typed():
    """Zero rows return an empty float64 Series (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "da_sqkm": pd.Series([], dtype=np.float64),
        }
    )
    out = accumulate_downstream(net, "da_sqkm")

    assert len(out) == 0
    assert out.dtype == np.float64


def test_total_is_keyword_only():
    """Only the network and var are positional (A-9)."""
    net = pd.DataFrame({"id": [1], "toid": [0], "da_sqkm": [1.0]})

    with pytest.raises(TypeError):
        accumulate_downstream(net, "da_sqkm", True)
    with pytest.raises(TypeError):
        accumulate_downstream(net, "da_sqkm", quiet=True)


def test_input_not_modified():
    """The input is not modified and gains no column (A-8)."""
    net = _split()
    before = net.copy()
    accumulate_downstream(net, "da_sqkm")
    accumulate_downstream(net, "da_sqkm", total=True)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(accumulate_downstream, "accumulate_downstream").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(accumulate_downstream))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------

VALUES = st.sampled_from([0.0, 0.5, 1.0, 2.0, 3.0, 8.0, 100.0])
FRACTIONS = st.sampled_from([0.0, 0.25, 0.5, 0.75, 1.0])


@st.composite
def forests(draw):
    """Draw a dendritic table: each flowline drains to a later one or out."""
    n = draw(st.integers(1, 12))
    numbers = draw(st.lists(st.integers(1, 200), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    outside = ["", "0", "999999"]
    toids = [draw(st.sampled_from([*ids[i + 1 :], *outside])) for i in range(n)]
    values = draw(st.lists(VALUES, min_size=n, max_size=n))

    return pd.DataFrame({"id": ids, "toid": toids, "v": values})


@st.composite
def flownetworks(draw):
    """Draw a flownetwork whose junctions are representable.

    Flowlines are edges between junctions 0 to m - 1 in order; a flowline
    drains to every flowline that starts where it ends, so those ending at one
    junction share a set. Parallel flowlines are allowed.
    """
    m = draw(st.integers(2, 7))
    start = st.integers(0, m - 2)
    edges = draw(
        st.lists(
            start.flatmap(lambda a: st.tuples(st.just(a), st.integers(a + 1, m - 1))),
            min_size=1,
            max_size=10,
        )
    )
    n = len(edges)
    numbers = draw(st.lists(st.integers(1, 200), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    values = draw(st.lists(VALUES, min_size=n, max_size=n))
    divergence = draw(st.lists(st.sampled_from([0, 1, 2]), min_size=n, max_size=n))
    fraction = draw(st.lists(FRACTIONS, min_size=n, max_size=n))

    rows = []
    for i, (_, end) in enumerate(edges):
        down = [j for j, (start, _) in enumerate(edges) if start == end]
        for j in down or [None]:
            rows.append(
                {
                    "id": ids[i],
                    "toid": "0" if j is None else ids[j],
                    "v": values[i],
                    "divergence": divergence[i],
                    "divergence_fraction": fraction[i],
                }
            )

    return pd.DataFrame(rows)


def _reference(net, *, total, fractions=False):
    """Return the value of each id from the Definition, by recursion on toid."""
    first = net.drop_duplicates("id").set_index("id")
    value = first["v"].to_dict()
    drains = {i: set() for i in first.index}
    for i, t in zip(net["id"], net["toid"], strict=True):
        if t in drains:
            drains[t].add(i)

    if total:

        def upstream(i, seen):
            for u in drains[i]:
                if u not in seen:
                    seen.add(u)
                    upstream(u, seen)

            return seen

        return {i: sum(value[j] for j in upstream(i, {i})) for i in first.index}

    # One row per flowline is the dendritic route: neither column is read.
    dendritic = len(first) == len(net)
    if dendritic:
        share = dict.fromkeys(first.index, 1.0)
    elif fractions:
        share = first["divergence_fraction"].to_dict()
    else:
        share = {i: 0.0 if d == 2 else 1.0 for i, d in first["divergence"].items()}
    memo = {}

    def accumulate(i):
        if i not in memo:
            memo[i] = value[i] + share[i] * sum(accumulate(u) for u in drains[i])

        return memo[i]

    return {i: accumulate(i) for i in first.index}


def _check(net, expected, **kw):
    out = accumulate_downstream(net, "v", **kw)

    assert out.index.tolist() == net.index.tolist()
    for i, found in zip(net["id"], out, strict=True):
        assert found == pytest.approx(expected[i], abs=1e-9)


@PROPERTY
@given(forests())
def test_dendritic_total_and_apportioned_agree_with_the_sum_upstream(net):
    """On one row per flowline both routings give the sum upstream."""
    expected = _reference(net.assign(divergence=0), total=True)

    _check(net, expected)
    _check(net, expected, total=True)


@PROPERTY
@given(flownetworks())
def test_total_routing_counts_each_flowline_upstream_once(net):
    """Total routing is the sum of var over the flowline and all upstream of it."""
    _check(net, _reference(net, total=True), total=True)


@PROPERTY
@given(flownetworks())
def test_dendritic_apportionment_on_a_flownetwork(net):
    """A minor path starts again from its own value; the rest add up."""
    net = net.drop(columns="divergence_fraction")

    _check(net, _reference(net, total=False))


@PROPERTY
@given(flownetworks())
def test_divergence_fraction_on_a_flownetwork(net):
    """The fraction of a flowline multiplies everything that drains to it."""
    _check(net, _reference(net, total=False, fractions=True))


@PROPERTY
@given(flownetworks())
def test_a_flowline_nothing_drains_to_has_its_own_value(net):
    """A headwater is its own value, in either routing."""
    headwater = ~net["id"].isin(net["toid"])
    for total in (False, True):
        out = accumulate_downstream(net, "v", total=total)
        assert out[headwater].tolist() == net.loc[headwater, "v"].tolist()


@PROPERTY
@given(flownetworks(), st.data())
def test_rows_of_one_flowline_share_a_value_and_no_value_is_missing(net, data):
    """Every row of an id carries one value, and none is missing."""
    out = accumulate_downstream(net, "v", total=data.draw(st.booleans()))

    assert not out.isna().any()
    assert len(set(zip(net["id"], out, strict=True))) == net["id"].nunique()


@PROPERTY
@given(flownetworks(), st.booleans(), st.randoms(use_true_random=False))
def test_row_permutation_gives_each_flowline_the_same_value(net, total, rng):
    """D-7: a row-permuted input gives every flowline an equal value."""
    order = list(range(len(net)))
    rng.shuffle(order)
    shuffled = net.iloc[order].reset_index(drop=True)
    base = accumulate_downstream(net, "v", total=total)
    out = accumulate_downstream(shuffled, "v", total=total)

    assert out.tolist() == base.iloc[order].tolist()


@PROPERTY
@given(forests(), st.data())
def test_a_missing_value_stops_the_call(net, data):
    """A missing value on any flowline raises, whatever lies downstream of it."""
    at = data.draw(st.integers(0, len(net) - 1))
    net = net.assign(v=net["v"].where(net.index != at, np.nan))

    with pytest.raises(HydroloomError) as info:
        accumulate_downstream(net, "v", total=data.draw(st.booleans()))

    assert str(info.value) == _missing_text("v", net["id"][at])
