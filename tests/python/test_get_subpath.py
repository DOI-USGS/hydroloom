"""get_subpath: columns, stops, and the Postconditions as properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the types and index of the result, the full text of each stop, and the
Postconditions of get_subpath.md as properties against a reference written from
the Definition alone. Lengths and measures in the properties are dyadic, so
every comparison of a position or a snap distance is exact in float64.
"""

from __future__ import annotations

import geopandas as gpd
import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import LineString, MultiLineString

from conformance import run_doctest
from hydroloom import get_subpath
from hydroloom._hy import _join
from hydroloom.errors import HydroloomError, HydroloomWarning, RepresentationError, msg

PROPERTY = settings(derandomize=True, max_examples=100, deadline=None)

NAME = "get_subpath"
COLUMNS = [
    "line_id",
    "segment_order",
    "id",
    "id_from_measure",
    "id_to_measure",
    "length_km",
    "reversed",
]


def _net() -> pd.DataFrame:
    """Return A (a1, a2, a3 up), B (b1) joining A, and a flowline with no aggregate_id."""
    return pd.DataFrame(
        {
            "id": ["a1", "a2", "a3", "b1", "u1"],
            "toid": ["", "a1", "a2", "a2", "a3"],
            "aggregate_id": ["A", "A", "A", "B", None],
            "length_km": [1.0, 2.0, 3.0, 2.0, 1.0],
        }
    )


def _ends(ids, measures) -> pd.DataFrame:
    return pd.DataFrame(
        {"id": pd.Series(ids, dtype=object), "id_measure": np.asarray(measures, float)}
    )


def _node_form(net: pd.DataFrame) -> pd.DataFrame:
    """Return the table with fromnode and tonode in place of toid."""
    start = {i: f"n_{i}" for i in net["id"]}
    end = [
        start.get(t, f"end_{i}") if t != "" else f"end_{i}"
        for i, t in zip(net["id"], net["toid"], strict=True)
    ]
    out = net.drop(columns="toid").copy()
    out["fromnode"] = [start[i] for i in net["id"]]
    out["tonode"] = end

    return out


def _texts(values) -> list:
    """Return the values with every missing one as None (pandas may store NaN)."""
    return [None if pd.isna(v) else v for v in values]


# Columns and types ---------------------------------------------------------


def test_columns_types_and_index_of_the_result():
    """Seven columns, typed as the Signature says, on a fresh RangeIndex."""
    start = _ends(["a1", "a2", None], [50, 25, 10])
    start.index = [7, 8, 9]
    start["line_id"] = ["x", "y", "z"]
    end = _ends(["a3", "a2", "a1"], [50, 75, 10])
    out = get_subpath(start, end, _net())

    assert list(out.columns) == COLUMNS
    assert isinstance(out.index, pd.RangeIndex)
    assert out["segment_order"].dtype == np.int32
    assert out["id_from_measure"].dtype == np.float64
    assert out["id_to_measure"].dtype == np.float64
    assert out["length_km"].dtype == np.float64
    assert out["line_id"].tolist() == ["x", "x", "x", "y", "z"]
    # The pieces of one row of from and to are the same alone (the values are
    # the manifest cases').
    alone = get_subpath(start.iloc[:1], end.iloc[:1], _net())
    pd.testing.assert_frame_equal(
        out.iloc[:3].drop(columns=["line_id", "reversed"]).reset_index(drop=True),
        alone.drop(columns=["line_id", "reversed"]),
    )
    assert out["reversed"].iloc[:3].tolist() == alone["reversed"].tolist()
    # A missing subpath makes `reversed` object with None on its row, and a
    # missing id and length.
    assert out["reversed"].dtype == object
    assert out["reversed"].iloc[4] is None
    assert _texts(out["id"])[4] is None
    assert np.isnan(out["length_km"].iloc[4])


def test_reversed_is_a_plain_bool_where_no_subpath_is_missing():
    """With no missing subpath `reversed` is bool, true on a walk down the chain."""
    out = get_subpath(
        _ends(["a3", "a1"], [50, 25]), _ends(["a1", "a1"], [50, 25]), _net()
    )

    assert out["reversed"].dtype == bool
    assert out["reversed"].tolist() == [True, True, True, False]
    # The walk down is the walk up in the other order.
    up = get_subpath(_ends(["a1"], [50]), _ends(["a3"], [50]), _net())
    columns = ["id", "id_from_measure", "id_to_measure", "length_km"]
    pd.testing.assert_frame_equal(
        out[columns].iloc[:3].reset_index(drop=True),
        up[columns].iloc[::-1].reset_index(drop=True),
    )
    assert not up["reversed"].any()


def test_line_id_is_the_row_number_or_the_column_as_given():
    """Without line_id the number counts rows from 1; with it the dtype is kept."""
    start, end = _ends(["a1", "a2"], [0, 0]), _ends(["a1", "a3"], [100, 100])
    plain = get_subpath(start, end, _net())
    assert plain["line_id"].tolist() == [1, 2, 2]
    assert plain["line_id"].dtype == np.int32

    kept = get_subpath(start.assign(line_id=[10, 20]), end, _net())
    assert kept["line_id"].tolist() == [10, 20, 20]
    assert kept["line_id"].dtype == np.int64


def test_the_inputs_are_not_modified():
    """No argument is changed (A-8)."""
    net, start, end = _net(), _ends(["a1"], [25]), _ends(["a3"], [75])
    before = [net.copy(), start.copy(), end.copy()]
    get_subpath(start, end, net, snap_m=100)

    for frame, kept in zip([net, start, end], before, strict=True):
        pd.testing.assert_frame_equal(frame, kept)


def test_source_names_are_read_and_numeric_ids_match_as_text():
    """COMID is id; a numeric id matches the id of x by its decimal string."""
    net = pd.DataFrame(
        {
            "id": [1, 2, 3],
            "toid": [0, 1, 2],
            "aggregate_id": [7, 7, 7],
            "length_km": [2.0, 2.0, 2.0],
        }
    )
    start = pd.DataFrame({"COMID": [1], "id_measure": [50.0]})
    end = pd.DataFrame({"id": ["3"], "id_measure": [50.0]})
    out = get_subpath(start, end, net)

    assert all(isinstance(i, str) for i in out["id"])
    pd.testing.assert_frame_equal(
        out, get_subpath(start.rename(columns={"COMID": "id"}), end, net)
    )
    # The same position by numeric and by text id gives the same pieces.
    pd.testing.assert_frame_equal(
        out,
        get_subpath(
            start.rename(columns={"COMID": "id"}).astype({"id": str}), end, net
        ),
    )


def test_zero_rows_are_typed():
    """Zero rows of from and to give zero rows with the seven columns (I-11)."""
    out = get_subpath(_ends([], []), _ends([], []), _net())

    assert list(out.columns) == COLUMNS
    assert len(out) == 0
    assert out["segment_order"].dtype == np.int32
    assert out["length_km"].dtype == np.float64
    assert out["reversed"].dtype == bool


def test_zero_rows_still_stop_on_x():
    """The stops on x hold whatever the rows of from and to."""
    with pytest.raises(HydroloomError) as info:
        get_subpath(_ends([], []), _ends([], []), _net().drop(columns="length_km"))
    assert str(info.value) == msg("aggregate_flowpath_length_required", function=NAME)


def test_geometry_is_cut_at_the_fractions_of_the_line():
    """A piece starts at fraction 1 - b / 100 of the line and ends at 1 - a / 100."""
    net = gpd.GeoDataFrame(
        _net().iloc[:3],
        geometry=[
            LineString([(1000, 0), (0, 0)]),
            LineString([(3000, 0), (2000, 0), (1000, 0)]),
            LineString([(6000, 0), (3000, 0)]),
        ],
        crs=5070,
    )
    out = get_subpath(
        _ends(["a3", "a1"], [75, 12.5]), _ends(["a1", "a2"], [50, 50]), net
    )

    assert isinstance(out, gpd.GeoDataFrame)
    assert out.crs == net.crs
    # The table is the plain one with a line for each piece (the coordinates
    # are checked by test_geometry_starts_and_ends_at_the_fractions).
    plain = get_subpath(
        _ends(["a3", "a1"], [75, 12.5]),
        _ends(["a1", "a2"], [50, 50]),
        pd.DataFrame(net.drop(columns="geometry")),
    )
    pd.testing.assert_frame_equal(pd.DataFrame(out.drop(columns="geometry")), plain)
    assert out.geom_type.eq("LineString").all()
    assert not out.geometry.is_empty.any()
    # A piece that runs the whole flowline is the flowline's line.
    whole = out["id_from_measure"].eq(0) & out["id_to_measure"].eq(100)
    for line, i in zip(out.geometry[whole], out["id"][whole], strict=True):
        assert line.equals(net.geometry[net["id"] == i].iloc[0])


def test_multipart_line_is_warned_and_an_empty_one_stops():
    """More than one part warns and joins; an empty line stops, naming the flowline."""
    net = gpd.GeoDataFrame(
        _net().iloc[:3],
        geometry=[
            LineString([(1000, 0), (0, 0)]),
            MultiLineString([[(3000, 0), (2000, 0)], [(2000, 0), (1000, 0)]]),
            LineString([(6000, 0), (3000, 0)]),
        ],
    )
    start, end = _ends(["a1"], [0]), _ends(["a3"], [100])
    with pytest.warns(HydroloomWarning) as record:
        out = get_subpath(start, end, net)
    assert str(record[0].message) == msg("lines_multipart_combined", rows="a2")
    assert out.geometry.iloc[1].length == 2000
    assert out.geometry.iloc[1].coords[0] == (3000, 0)
    assert out.geometry.iloc[1].coords[-1] == (1000, 0)

    net.loc[1, "geometry"] = LineString()
    with pytest.raises(HydroloomError) as info:
        get_subpath(start, end, net)
    assert str(info.value) == msg("subpath_geometry_invalid", rows="a2")

    # A flowline no piece is cut from is not read.
    get_subpath(_ends(["a1"], [0]), _ends(["a1"], [50]), net)


# Stops ---------------------------------------------------------------------


def test_stops_carry_their_text():
    """Each stop names the table and the values, from remedies.json (A-10)."""
    net = _net()
    start, end = _ends(["a1"], [25]), _ends(["a2"], [25])

    def stop(*args, **kwargs):
        with pytest.raises(HydroloomError) as info:
            get_subpath(*args, **kwargs)
        return str(info.value)

    assert stop(start, end, net, snap_m=np.nan) == msg("subpath_snap_invalid")
    for bad in (None, "5", [1.0], [1.0, 2.0], True):
        assert stop(start, end, net, snap_m=bad) == msg("subpath_snap_invalid")

    assert stop(start.drop(columns="id_measure"), end, net) == msg(
        "subpath_columns_missing", argument="from_", columns="id_measure"
    )
    assert stop(start, end.drop(columns=["id", "id_measure"]), net) == msg(
        "subpath_columns_missing", argument="to", columns=_join(["id", "id_measure"])
    )
    assert stop(start, _ends(["a1", "a2"], [1, 2]), net) == msg(
        "subpath_rows_differ", from_rows=1, to_rows=2
    )
    assert stop(
        _ends(["zz", "a1", "zz", "yy"], [1] * 4), _ends(["a1"] * 4, [1] * 4), net
    ) == msg("subpath_id_unknown", argument="from_", rows="zz, yy")
    assert stop(start, _ends(["nope"], [1]), net) == msg(
        "subpath_id_unknown", argument="to", rows="nope"
    )
    assert stop(_ends(["u1", "u1"], [1, 2]), _ends(["a1", "a1"], [1, 2]), net) == msg(
        "subpath_aggregate_id_missing", argument="from_", rows="u1"
    )
    assert stop(start, _ends(["u1"], [1]), net) == msg(
        "subpath_aggregate_id_missing", argument="to", rows="u1"
    )
    assert stop(
        _ends(["a1", "a1"], [0, -0.1]), _ends(["a1", "a1"], [1, 1]), net
    ) == msg("hydro_location_distance_measure_outside", argument="from_", rows="2")
    assert stop(
        _ends(["a1", "a2", "b1"], [1, 1, 1]), _ends(["a2", "b1", "b1"], [1, 1, 1]), net
    ) == msg("subpath_aggregate_flowpath_differs", rows="2")


def test_a_measure_less_than_the_tolerance_outside_is_the_nearer_end():
    """-0.05, 100.05, and 100.1 read as the nearer end; -0.1 stops."""
    out = get_subpath(_ends(["a1"], [-0.05]), _ends(["a3"], [100.05]), _net())
    same = get_subpath(_ends(["a1"], [0]), _ends(["a3"], [100]), _net())
    pd.testing.assert_frame_equal(out, same)

    out = get_subpath(_ends(["a1"], [0]), _ends(["a3"], [100.1]), _net())
    pd.testing.assert_frame_equal(out, same)

    with pytest.raises(HydroloomError):
        get_subpath(_ends(["a1"], [-0.1]), _ends(["a3"], [100]), _net())


def test_x_stops_name_this_function():
    """The stops of x and of the axis name get_subpath."""
    start, end = _ends(["a1"], [0]), _ends(["a2"], [0])

    with pytest.raises(HydroloomError) as info:
        get_subpath(start, end, _net().drop(columns="aggregate_id"))
    assert str(info.value) == msg(
        "aggregate_flowpath_aggregate_id_required", function=NAME
    )

    with pytest.raises(RepresentationError) as info:
        get_subpath(start, end, _net().drop(columns="toid"))
    assert str(info.value) == msg("needs_topo", function=NAME)

    flow = pd.DataFrame(
        {
            "id": ["z", "z", "x"],
            "toid": ["x", "y", ""],
            "aggregate_id": ["A"] * 3,
            "length_km": [1.0] * 3,
        }
    )
    with pytest.raises(RepresentationError) as info:
        get_subpath(start.iloc[0:0], end.iloc[0:0], flow)
    assert str(info.value) == msg("needs_one_toid", function=NAME, rows="z")

    missing = _net().assign(length_km=[1.0, np.nan, 3.0, 2.0, 1.0])
    with pytest.raises(HydroloomError) as info:
        get_subpath(start, end, missing)
    assert str(info.value) == msg(
        "aggregate_flowpath_length_missing", rows="a2", function=NAME
    )


def test_an_infinite_or_negative_length_stops_on_flowlines_with_an_aggregate_id():
    """Only a flowline with an aggregate_id is read for aggregate_flowpath_length_invalid."""
    start, end = _ends(["a1"], [0]), _ends(["a2"], [0])
    bad = _net().assign(length_km=[1.0, np.inf, -3.0, 2.0, np.inf])

    with pytest.raises(HydroloomError) as info:
        get_subpath(start, end, bad)
    assert str(info.value) == msg(
        "aggregate_flowpath_length_invalid", rows="a2, a3", function=NAME
    )

    fine = _net().assign(length_km=[1.0, 2.0, 3.0, 2.0, np.inf])
    assert len(get_subpath(start, end, fine)) == 1


def test_a_text_length_is_read_only_on_flowlines_with_an_aggregate_id():
    """A text length_km on a flowline with no aggregate_id stops nothing."""
    start, end = _ends(["a1"], [0]), _ends(["a2"], [50])
    text = _net().assign(
        length_km=pd.Series([1.0, 2.0, 3.0, 2.0, "minor"], dtype=object)
    )

    pd.testing.assert_frame_equal(
        get_subpath(start, end, text), get_subpath(start, end, _net())
    )
    # On a flowline with an aggregate_id the axis stops, as for a missing one.
    worse = text.assign(
        length_km=pd.Series([1.0, "minor", 3.0, 2.0, 1.0], dtype=object)
    )
    with pytest.raises(HydroloomError) as info:
        get_subpath(start, end, worse)
    assert str(info.value) == msg(
        "aggregate_flowpath_length_missing", rows="a2", function=NAME
    )


def test_a_missing_value_of_an_end_stops_nothing():
    """A gap in a position gives the one row of missing values, not a stop."""
    out = get_subpath(
        _ends(["a1", None, "a1"], [0, 5, np.nan]),
        _ends(["a2", "a2", "a2"], [0, 5, 5]),
        _net(),
    )

    assert out["segment_order"].tolist() == [1, 1, 1]
    assert _texts(out["id"]) == ["a1", None, None]
    assert out["length_km"].isna().tolist() == [False, True, True]


# Properties ----------------------------------------------------------------

LENGTHS = [0.5, 1.0, 2.0, 4.0]
MEASURES = [0.0, 12.5, 25.0, 50.0, 100.0]
SNAPS = [0.0, 100.0, 500.0, 1000.0, 2000.0]


@st.composite
def cases(draw):
    """Draw chains of flowlines and subpaths on them."""
    sizes = draw(st.lists(st.integers(1, 5), min_size=1, max_size=3))
    ids, toids, aggs, lengths = [], [], [], []
    for c, size in enumerate(sizes):
        for j in range(size):
            ids.append(f"c{c}_{j}")
            toids.append("" if j == 0 else f"c{c}_{j - 1}")
            aggs.append(f"agg{c}")
            lengths.append(draw(st.sampled_from([0.0, *LENGTHS])))
    net = pd.DataFrame(
        {"id": ids, "toid": toids, "aggregate_id": aggs, "length_km": lengths}
    )
    rows = []
    for _ in range(draw(st.integers(0, 8))):
        c = draw(st.integers(0, len(sizes) - 1))
        on = [f"c{c}_{j}" for j in range(sizes[c])]
        rows.append(
            (
                draw(st.sampled_from(on)),
                draw(st.sampled_from(MEASURES)),
                draw(st.sampled_from(on)),
                draw(st.sampled_from(MEASURES)),
            )
        )
    start = _ends([r[0] for r in rows], [r[1] for r in rows])
    end = _ends([r[2] for r in rows], [r[3] for r in rows])
    start["line_id"] = [f"p{i}" for i in range(len(rows))]

    return net, start, end


def _name(chain, j, m, snap_m):
    """Snap, then name a position (Definition), by flowline index from the bottom."""
    length = chain[j]
    if snap_m > 0:
        s = snap_m / 1000
        down, up = length * m / 100, length * (100 - m) / 100
        if down <= s and down <= up:
            m = 0.0
        elif up <= s:
            m = 100.0
    while True:
        if chain[j] == 0:
            m = 0.0
        if m == 0 and j > 0:
            j, m = j - 1, 100.0
            continue

        return j, m


def _reference(net, start, end, snap_m=0.0):
    """Return the pieces of every subpath by the Definition, one flowline at a time."""
    chains = {}
    for agg, group in net.groupby("aggregate_id", sort=False):
        order = {i: t for i, t in zip(group["id"], group["toid"], strict=True)}
        bottom = next(i for i, t in order.items() if t == "")
        ids = [bottom]
        while True:
            above = [i for i, t in order.items() if t == ids[-1]]
            if not above:
                break
            ids.append(above[0])
        chains[agg] = ids
    length = dict(zip(net["id"], net["length_km"], strict=True))
    where = {i: (agg, j) for agg, ids in chains.items() for j, i in enumerate(ids)}

    rows = []
    for i1, m1, i2, m2, line in zip(
        start["id"],
        start["id_measure"],
        end["id"],
        end["id_measure"],
        start["line_id"],
        strict=True,
    ):
        agg, j1 = where[i1]
        _, j2 = where[i2]
        chain = [length[i] for i in chains[agg]]
        e1 = _name(chain, j1, m1, snap_m)
        e2 = _name(chain, j2, m2, snap_m)
        up = e1 > e2
        lo, hi = (e2, e1) if up else (e1, e2)
        pieces = []
        if e1 != e2:
            for j in range(lo[0], hi[0] + 1):
                a = lo[1] if j == lo[0] else 0.0
                b = hi[1] if j == hi[0] else 100.0
                if b != a and chain[j] != 0:
                    pieces.append((chains[agg][j], a, b, chain[j] * (b - a) / 100))
        if up:
            pieces.reverse()
        if not pieces:
            rows.append((line, 1, None, np.nan, np.nan, 0.0, False))
        for s, (i, a, b, km) in enumerate(pieces, start=1):
            rows.append((line, s, i, a, b, km, up))

    return pd.DataFrame(rows, columns=COLUMNS)


def _same(out: pd.DataFrame, expected: pd.DataFrame) -> None:
    assert out["line_id"].tolist() == expected["line_id"].tolist()
    assert out["segment_order"].tolist() == expected["segment_order"].tolist()
    assert _texts(out["id"]) == _texts(expected["id"])
    for column in ("id_from_measure", "id_to_measure", "length_km"):
        np.testing.assert_array_equal(
            out[column].to_numpy(dtype=float), expected[column].to_numpy(dtype=float)
        )
    assert out["reversed"].tolist() == expected["reversed"].tolist()


@PROPERTY
@given(cases(), st.sampled_from(SNAPS))
def test_result_matches_the_definition(case, snap_m):
    """Each subpath is the Definition's, in subpath order and walk order."""
    net, start, end = case
    out = get_subpath(start, end, net, snap_m=snap_m)

    _same(out, _reference(net, start, end, snap_m))


@PROPERTY
@given(cases(), st.sampled_from(SNAPS))
def test_pieces_satisfy_the_postconditions(case, snap_m):
    """Pieces lie on one aggregate flowpath, have length, and sum to the distance."""
    net, start, end = case
    out = get_subpath(start, end, net, snap_m=snap_m)
    piece = out[out["id"].notna()]
    length = net.set_index("id")["length_km"]

    assert (piece["id_from_measure"] >= 0).all()
    assert (piece["id_from_measure"] < piece["id_to_measure"]).all()
    assert (piece["id_to_measure"] <= 100).all()
    np.testing.assert_array_equal(
        piece["length_km"].to_numpy(),
        (
            length[piece["id"]].to_numpy()
            * (piece["id_to_measure"] - piece["id_from_measure"]).to_numpy()
            / 100
        ),
    )
    assert (piece["length_km"] > 0).all()
    for _, group in piece.groupby("line_id", sort=False):
        assert group["id"].is_unique
        assert group["segment_order"].tolist() == list(range(1, len(group) + 1))
        assert (group["reversed"] == group["reversed"].iloc[0]).all()
        # Every piece but the two ends runs from 0 to 100.
        inner = group.iloc[1:-1]
        assert (inner["id_from_measure"] == 0).all()
        assert (inner["id_to_measure"] == 100).all()
    empty = out[out["id"].isna()]
    assert (empty["length_km"] == 0).all()
    assert not empty["reversed"].any()


@PROPERTY
@given(cases(), st.sampled_from(SNAPS))
def test_pieces_sum_to_the_distance_between_the_ends(case, snap_m):
    """Where neither end snaps, the lengths of a subpath's pieces sum to the km between its ends."""
    net, start, end = case
    out = get_subpath(start, end, net, snap_m=snap_m)
    length = dict(zip(net["id"], net["length_km"], strict=True))
    # Each flowline's km from the bottom of its chain to its downstream end;
    # the chains are built bottom first.
    below: dict[str, float] = {}
    for _, group in net.groupby("aggregate_id", sort=False):
        total = 0.0
        for i in group["id"]:
            below[i] = total
            total += length[i]
    sums = out.groupby("line_id", sort=False)["length_km"].sum()
    s = snap_m / 1000

    def snaps(i, m):
        down, up = length[i] * m / 100, length[i] * (100 - m) / 100

        return s > 0 and ((down <= s and down <= up) or up <= s)

    for line, i1, m1, i2, m2 in zip(
        start["line_id"],
        start["id"],
        start["id_measure"],
        end["id"],
        end["id_measure"],
        strict=True,
    ):
        if snaps(i1, m1) or snaps(i2, m2):
            continue
        k1 = below[i1] + length[i1] * m1 / 100
        k2 = below[i2] + length[i2] * m2 / 100
        assert sums[line] == abs(k1 - k2)


@PROPERTY
@given(cases())
def test_swapping_from_and_to_reverses_the_pieces(case):
    """The same pieces in the reverse order, with reversed negated."""
    net, start, end = case
    forward = get_subpath(start, end, net)
    swapped = get_subpath(end.assign(line_id=start["line_id"]), start, net)

    for line, group in forward.groupby("line_id", sort=False):
        other = swapped[swapped["line_id"] == line]
        if group["id"].isna().any():
            assert other["id"].isna().all()
            continue
        columns = ["id", "id_from_measure", "id_to_measure", "length_km"]
        pd.testing.assert_frame_equal(
            group[columns].reset_index(drop=True),
            other[columns].iloc[::-1].reset_index(drop=True),
        )
        assert (group["reversed"] != other["reversed"]).all()


@PROPERTY
@given(cases())
def test_a_larger_snap_never_splits_a_subpath_into_more_pieces(case):
    """The pieces per subpath do not increase with snap_m."""
    net, start, end = case
    previous = None
    for snap_m in SNAPS:
        out = get_subpath(start, end, net, snap_m=snap_m)
        counts = out[out["id"].notna()].groupby("line_id").size()
        counts = counts.reindex(start["line_id"], fill_value=0)
        if previous is not None:
            assert (counts.to_numpy() <= previous).all()
        previous = counts.to_numpy()


@PROPERTY
@given(cases())
def test_topo_and_node_forms_agree(case):
    """One network in two forms gives equal results."""
    net, start, end = case
    pd.testing.assert_frame_equal(
        get_subpath(start, end, _node_form(net)), get_subpath(start, end, net)
    )


@PROPERTY
@given(cases(), st.randoms(use_true_random=False))
def test_permutation_invariance(case, random):
    """Rows of x do not matter; rows of from and to together permute the groups (D-7)."""
    net, start, end = case
    out = get_subpath(start, end, net)

    order = list(range(len(net)))
    random.shuffle(order)
    pd.testing.assert_frame_equal(get_subpath(start, end, net.iloc[order]), out)

    rows = list(range(len(start)))
    random.shuffle(rows)
    moved = get_subpath(
        start.iloc[rows].reset_index(drop=True),
        end.iloc[rows].reset_index(drop=True),
        net,
    )
    pieces = [out[out["line_id"] == start["line_id"].iloc[r]] for r in rows]
    expected = pd.concat(pieces, ignore_index=True) if pieces else out
    pd.testing.assert_frame_equal(moved, expected)


@PROPERTY
@given(cases())
def test_source_names_in_from_and_to_give_the_same_result(case):
    """COMID in place of id reads the same."""
    net, start, end = case
    pd.testing.assert_frame_equal(
        get_subpath(
            start.rename(columns={"id": "COMID"}),
            end.rename(columns={"id": "COMID"}),
            net,
        ),
        get_subpath(start, end, net),
    )


@PROPERTY
@given(cases())
def test_geometry_starts_and_ends_at_the_fractions(case):
    """Each piece's line runs from 1 - to / 100 to 1 - from / 100 of its flowline's line."""
    net, start, end = case
    # Each flowline is a horizontal line of 1000 units whose first vertex is its upstream end.
    lines = [LineString([(1000, 0), (0, 0)]) for _ in range(len(net))]
    geo = gpd.GeoDataFrame(net, geometry=lines)
    out = get_subpath(start, end, geo)
    plain = get_subpath(start, end, net)

    assert isinstance(out, gpd.GeoDataFrame)
    pd.testing.assert_frame_equal(pd.DataFrame(out.drop(columns="geometry")), plain)
    for geometry, a, b, i in zip(
        out.geometry,
        out["id_from_measure"],
        out["id_to_measure"],
        out["id"],
        strict=True,
    ):
        if i is None:
            assert geometry.is_empty
            continue
        assert list(geometry.coords) == [(10 * b, 0.0), (10 * a, 0.0)]


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(get_subpath))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]


def test_doctest():
    """The hand-written example runs (A-13)."""
    assert run_doctest(get_subpath, NAME).failed == 0
