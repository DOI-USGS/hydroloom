"""add_pathlength: the downstream_sum kernel, the stops, interface, properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel's operand order and missing-value rule on small arrays, the
full text of each stop, the names and column positions the function returns,
and the Postconditions of add_pathlength.md as properties against a reference
written from the Definition alone.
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

from conformance import load_manifest, read_fixture, run_doctest
from hydroloom import add_pathlength
from hydroloom._kernels.accumulate import downstream_sum
from hydroloom.errors import HydroloomError, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=200, deadline=None)
CASES = {case["id"]: case for case in load_manifest()["cases"]}


# Kernel --------------------------------------------------------------------


def _sum(down, weight, order):
    return downstream_sum(
        np.asarray(down, dtype=np.int64),
        np.asarray(weight, dtype=np.float64),
        np.asarray(order, dtype=np.int64),
    )


def test_kernel_reads_the_downstream_weight():
    """A position gets its downstream neighbor's weight, not its own."""
    out = _sum([1, -1], [10.0, 3.0], [1, 0])

    assert out.tolist() == [3.0, 0.0]


def test_kernel_chain_accumulates():
    """Each position adds one weight to its neighbor's total."""
    out = _sum([1, 2, -1], [1.0, 2.0, 4.0], [2, 1, 0])

    assert out.tolist() == [6.0, 4.0, 0.0]


def test_kernel_adds_one_weight_per_step():
    """Each total is the neighbor's total plus its weight, in float64 (D-12)."""
    out = _sum([1, 2, 3, -1], [0.1, 0.2, 0.3, 0.7], [3, 2, 1, 0])
    third = 0.0 + 0.7
    second = third + 0.3
    first = second + 0.2

    assert out.tolist() == [first, second, third, 0.0]


def test_kernel_order_does_not_change_values():
    """Any order that visits a position after its downstream one agrees."""
    down = [2, 2, 3, -1]
    weight = [1.0, 2.0, 0.5, 4.0]

    assert (
        _sum(down, weight, [3, 2, 0, 1]).tolist()
        == _sum(down, weight, [3, 2, 1, 0]).tolist()
    )


def test_kernel_nan_passes_up_and_not_down():
    """A NaN weight spoils the positions that drain to it, not its own total."""
    out = _sum([1, 2, 3, -1], [1.0, np.nan, 2.0, 5.0], [3, 2, 1, 0])

    assert out[3] == 0.0
    assert out[2] == 5.0
    assert out[1] == 7.0
    assert np.isnan(out[0])


def test_kernel_empty():
    """No positions give an empty float64 result."""
    out = _sum([], [], [])

    assert out.dtype == np.float64
    assert out.tolist() == []


def test_kernel_long_chain():
    """A chain far longer than the recursion limit is walked."""
    n = 50_000
    down = [*range(1, n), -1]
    out = _sum(down, [1.0] * n, range(n - 1, -1, -1))

    assert out[0] == n - 1


# Stops ---------------------------------------------------------------------


def test_no_length_km_raises_key_error():
    """A table with no length_km raises KeyError carrying it (RULES B-2)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0]})

    with pytest.raises(KeyError) as info:
        add_pathlength(net)

    assert info.value.args == ("length_km",)


def test_no_topology_needs_topo():
    """An id with no topology raises the topo guidance (Preconditions)."""
    net = pd.DataFrame({"id": [1, 2], "length_km": [1.0, 2.0]})
    text = msg("needs_topo", function="add_pathlength", current="hy")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_pathlength(net)


def test_flownetwork_needs_one_toid():
    """A flownetwork stops, listing the flowlines with more than one toid."""
    net = pd.DataFrame(
        {"id": [1, 1, 2, 3], "toid": [2, 3, 0, 0], "length_km": [1.0] * 4}
    )
    text = msg("needs_one_toid", function="add_pathlength", rows="1")

    with pytest.raises(RepresentationError, match=re.escape(text)):
        add_pathlength(net)


def test_cycle_raises_network_cycle():
    """A cycle, whatever flows into it, stops with network_cycle."""
    net = pd.DataFrame(
        {"id": [1, 2, 3], "toid": [2, 3, 2], "length_km": [1.0, 1.0, 1.0]}
    )

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == msg("network_cycle", rows="2, 3")


def test_node_table_without_divergence():
    """The conversion raises what add_toids raises, before the column check."""
    net = pd.DataFrame({"id": [1, 2], "fromnode": [10, 20], "tonode": [20, 30]})

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == msg("divergence_required", function="add_toids")


def test_node_table_without_length_km():
    """A converted node table without length_km raises the KeyError."""
    net = pd.DataFrame(
        {"id": [1, 2], "fromnode": [10, 20], "tonode": [20, 30], "divergence": [0, 0]}
    )

    with pytest.raises(KeyError) as info:
        add_pathlength(net)

    assert info.value.args == ("length_km",)


def test_missing_length_fixture_lists_2_and_4():
    """The fixture's stop lists 2 and 4, which the raise case does not compare."""
    case = CASES["add_pathlength_missing_length"]
    text = msg(case["raises_key"], column="length_km", rows="2, 4")

    with pytest.raises(HydroloomError) as info:
        add_pathlength(read_fixture(case["fixture"]))

    assert str(info.value) == text


def test_missing_length_none_lists_each_flowline_once_in_row_order():
    """None reads as missing; flowlines are listed once, in input row order."""
    net = pd.DataFrame(
        {
            "id": [9, 8, 7],
            "toid": [8, 7, 0],
            "length_km": [None, 1.0, None],
        }
    )
    text = msg("length_missing", column="length_km", rows="9, 7")

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == text


def test_missing_length_names_the_column_as_called():
    """The stop gives the length column as the caller named it."""
    net = pd.DataFrame({"COMID": [1, 2], "ToCOMID": [2, 0], "LENGTHKM": [np.nan, 2.0]})
    text = msg("length_missing", column="LENGTHKM", rows="1")

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == text


def test_missing_length_raised_where_nothing_is_upstream():
    """The stop is raised whether or not a flowline lies upstream (S-6)."""
    net = pd.DataFrame({"id": [1], "toid": [0], "length_km": [np.nan]})
    text = msg("length_missing", column="length_km", rows="1")

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == text


def test_missing_length_is_checked_before_the_cycle():
    """A cycle plus a missing length raises length_missing (Preconditions order)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 1], "length_km": [np.nan, 2.0]})
    text = msg("length_missing", column="length_km", rows="1")

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == text


# Interface -----------------------------------------------------------------


def test_returns_input_names_and_replaces_pathlength():
    """The input's names come back; NHDPlus Pathlength is replaced in place."""
    net = pd.DataFrame(
        {
            "COMID": [1, 2, 3],
            "Pathlength": [99.0, 99.0, 99.0],
            "ToCOMID": [2, 3, 0],
            "LENGTHKM": [1.5, 2.0, 4.0],
        }
    )
    out = add_pathlength(net)

    assert out.columns.tolist() == ["COMID", "Pathlength", "ToCOMID", "LENGTHKM"]
    assert not (out["Pathlength"] == 99.0).any()


def test_new_column_appended_after_the_inputs():
    """A table without the column gets pathlength_km last."""
    net = pd.DataFrame({"length_km": [1.0, 2.0], "id": [1, 2], "toid": [2, 0]})
    out = add_pathlength(net)

    assert out.columns.tolist() == ["length_km", "id", "toid", "pathlength_km"]
    assert out["pathlength_km"].dtype == np.float64


def test_input_values_are_not_read():
    """A supplied pathlength_km, even NaN, does not reach the result."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "toid": [2, 0],
            "length_km": [1.0, 2.0],
            "pathlength_km": [np.nan, np.nan],
        }
    )

    bare = net[["id", "toid", "length_km"]]

    assert add_pathlength(net)["pathlength_km"].tolist() == (
        add_pathlength(bare)["pathlength_km"].tolist()
    )


def test_integer_length_km():
    """Whole-number lengths sum as float64."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "length_km": [3, 4]})
    out = add_pathlength(net)

    assert out["pathlength_km"].dtype == np.float64


def test_leveled_frame_takes_the_topo_body():
    """A table with topo_sort, levelpath and levelpath_outlet_id is computed."""
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "toid": [2, 0],
            "length_km": [1.0, 2.0],
            "topo_sort": [2, 1],
            "levelpath": [1, 1],
            "levelpath_outlet_id": [2, 2],
        }
    )

    out = add_pathlength(net)
    expected = _reference(net)

    assert out["pathlength_km"].tolist() == [expected[i] for i in net["id"]]


def test_node_table_adds_the_column_and_toid():
    """A node table is converted; toid comes back with the node columns."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "fromnode": [10, 20, 30],
            "tonode": [20, 30, 40],
            "divergence": [0, 0, 0],
            "length_km": [1.0, 2.0, 4.0],
        }
    )
    out = add_pathlength(net)

    assert {"toid", "fromnode", "tonode", "pathlength_km"} <= set(out.columns)


def test_rows_in_input_order():
    """Rows come back in input order, not sorted order (D-14)."""
    net = pd.DataFrame(
        {"id": [3, 1, 2], "toid": [0, 2, 3], "length_km": [4.0, 1.0, 2.0]}
    )
    out = add_pathlength(net)

    assert out["id"].tolist() == ["3", "1", "2"]


def test_zero_rows_typed():
    """Zero rows return zero rows with pathlength_km typed float64 (I-11)."""
    net = pd.DataFrame(
        {
            "id": pd.Series([], dtype=object),
            "toid": pd.Series([], dtype=object),
            "length_km": pd.Series([], dtype=np.float64),
        }
    )
    out = add_pathlength(net)

    assert len(out) == 0
    assert out["pathlength_km"].dtype == np.float64


def test_geometry_carried_last():
    """A GeoDataFrame returns a GeoDataFrame, its geometry last."""
    net = gpd.GeoDataFrame(
        {"id": [1, 2], "toid": [2, 0], "length_km": [1.0, 2.0]},
        geometry=[Point(0, 0), Point(1, 0)],
    )
    out = add_pathlength(net)

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.columns.tolist() == [
        "id",
        "toid",
        "length_km",
        "pathlength_km",
        "geometry",
    ]
    assert out.geometry.tolist() == net.geometry.tolist()


def test_no_class_or_attributes():
    """Python returns no hydroloom class and no attribute."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "length_km": [1.0, 2.0]})
    out = add_pathlength(net)

    assert type(out) is pd.DataFrame
    assert out.attrs == {}


def test_only_network_is_positional():
    """The function takes the network and nothing else (A-9)."""
    net = pd.DataFrame({"id": [1], "toid": [0], "length_km": [1.0]})

    with pytest.raises(TypeError):
        add_pathlength(net, 1)
    with pytest.raises(TypeError):
        add_pathlength(net, status=True)


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = pd.DataFrame({"id": [1, 2], "toid": [2, 0], "length_km": [1.0, 2.0]})
    before = net.copy()
    add_pathlength(net)

    pd.testing.assert_frame_equal(net, before)


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(add_pathlength, "add_pathlength").failed == 0


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(add_pathlength))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Draw a table: each flowline drains to a later one, or out of the table."""
    n = draw(st.integers(1, 12))
    numbers = draw(st.lists(st.integers(1, 200), min_size=n, max_size=n, unique=True))
    ids = [str(v) for v in numbers]
    outside = ["", "0", "999999"]
    toids = [draw(st.sampled_from([*ids[i + 1 :], *outside])) for i in range(n)]
    lengths = draw(
        st.lists(
            st.one_of(
                st.sampled_from([0.0, 0.5, 1.0, 2.25, 100.0]),
                st.floats(0, 1000, allow_nan=False),
            ),
            min_size=n,
            max_size=n,
        )
    )

    return pd.DataFrame({"id": ids, "toid": toids, "length_km": lengths})


def _reference(net):
    """Return the path length of each id by walking its toid chain downstream."""
    toid = dict(zip(net["id"], net["toid"], strict=True))
    length = dict(zip(net["id"], net["length_km"], strict=True))
    out = {}
    for start in net["id"]:
        # Sum the lengths strictly downstream, nearest first.
        total, here = 0.0, start
        chain = []
        while toid[here] in toid:
            here = toid[here]
            chain.append(length[here])
        for value in reversed(chain):
            total = total + value
        out[start] = total

    return out


@PROPERTY
@given(networks())
def test_path_length_is_the_sum_downstream(net):
    """Each value is the sum of lengths strictly downstream, to D-13."""
    out = add_pathlength(net)
    expected = _reference(net)
    found = dict(zip(out["id"], out["pathlength_km"], strict=True))

    assert out["id"].tolist() == net["id"].tolist()
    assert out["length_km"].tolist() == pytest.approx(net["length_km"].tolist())
    for key, value in expected.items():
        assert found[key] == pytest.approx(value, abs=1e-3)


@PROPERTY
@given(networks())
def test_outlets_zero_and_recurrence(net):
    """An outlet is 0; the rest equal the downstream value plus its length."""
    out = add_pathlength(net)
    path = dict(zip(out["id"], out["pathlength_km"], strict=True))
    length = dict(zip(out["id"], out["length_km"], strict=True))

    for id_, toid in zip(out["id"], out["toid"], strict=True):
        if toid not in path:
            assert path[id_] == 0.0
        else:
            assert path[id_] == pytest.approx(path[toid] + length[toid], abs=1e-3)


@PROPERTY
@given(networks(), st.data())
def test_a_missing_length_stops_the_call(net, data):
    """A missing length on any flowline raises, whatever lies upstream of it."""
    at = data.draw(st.integers(0, len(net) - 1))
    net = net.assign(length_km=net["length_km"].where(net.index != at, np.nan))
    text = msg("length_missing", column="length_km", rows=net["id"][at])

    with pytest.raises(HydroloomError) as info:
        add_pathlength(net)

    assert str(info.value) == text


@PROPERTY
@given(networks())
def test_not_negative(net):
    """Path lengths are not negative where no length is."""
    assert (add_pathlength(net)["pathlength_km"] >= 0).all()
