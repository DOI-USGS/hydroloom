"""navigate_hydro_network: the navigate_hydro kernel, stops, units, and properties.

Semantics live in the manifest cases. These tests check what the harness
cannot: the kernel's Signature, the full text of each stop (the harness matches
``{rows}`` and ``{column}`` as wildcards), the warning classes, the return type,
and the Postconditions of navigate_hydro_network.md as properties against walks
written from the Definition on edges alone, without the kernel's level-path
ranges.
"""

from __future__ import annotations

import inspect
import warnings
from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd
import pint
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate
from shapely.geometry import Point

import hydroloom
from conformance import UNITS, load_manifest, read_fixture
from hydroloom import capabilities, navigate_hydro_network
from hydroloom._kernels.sequential import navigate_hydro
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    UnitsAssumedWarning,
    msg,
)

PROPERTY = settings(derandomize=True, max_examples=300, deadline=None)

MANIFEST = load_manifest()
CASES = {
    c["id"]: c for c in MANIFEST["cases"] if c["function"] == "navigate_hydro_network"
}

MODES = ["UT", "UM", "DM", "DD"]


def _worked() -> pd.DataFrame:
    return read_fixture("navigate_hydro_network_worked_example.gpkg")


def _ids(net: pd.DataFrame, start, mode, **kw) -> list[str]:
    return navigate_hydro_network(net, start, mode=mode, **kw).tolist()


# Kernel --------------------------------------------------------------------


def test_kernel_signature():
    """The names and order are the description's Signature (K-6)."""
    names = list(inspect.signature(navigate_hydro).parameters)

    assert names == [
        "levelpath",
        "topo_sort",
        "dn",
        "dn_levelpath",
        "dn_minor",
        "pathlength",
        "length",
        "start",
        "mode",
        "distance",
    ]


def _arrays(net: pd.DataFrame):
    """Return the worked example as kernel arrays: positions are row positions."""
    codes, _ = pd.factorize(net["levelpath"])
    ts = net["topo_sort"].to_numpy(np.float64)
    where = {t: i for i, t in enumerate(ts)}

    def match(column):
        return np.asarray([where.get(t, -1) for t in net[column]], dtype=np.int64)

    lp_codes = {v: c for c, v in enumerate(pd.unique(net["levelpath"]))}
    dn_lp = np.asarray(
        [lp_codes.get(v, -1) for v in net["dn_levelpath"]], dtype=np.int64
    )

    return {
        "levelpath": codes.astype(np.int64),
        "topo_sort": ts,
        "dn": match("dn_topo_sort"),
        "dn_levelpath": dn_lp,
        "dn_minor": match("dn_minor_topo_sort"),
        "pathlength": net["pathlength_km"].to_numpy(np.float64),
        "length": net["length_km"].to_numpy(np.float64),
    }


def test_kernel_returns_ascending_int64():
    """The positions are ascending, which is input row order (D-14)."""
    a = _arrays(_worked().iloc[::-1].reset_index(drop=True))
    visit = navigate_hydro(**a, start=len(a["dn"]) - 1, mode="DD", distance=np.nan)

    assert visit.dtype == np.int64
    assert visit.tolist() == sorted(set(visit.tolist()))


def test_kernel_unread_arrays_hold_anything():
    """An array the mode does not read may hold anything of length n."""
    a = _arrays(_worked())
    n = len(a["dn"])
    junk = {
        "dn": np.full(n, 7, dtype=np.int64),
        "dn_levelpath": np.full(n, -5, dtype=np.int64),
        "dn_minor": np.full(n, 3, dtype=np.int64),
        "pathlength": np.full(n, np.nan),
        "length": np.full(n, 1e9),
    }
    clean = navigate_hydro(**a, start=3, mode="UM", distance=np.nan)
    noisy = navigate_hydro(**{**a, **junk}, start=3, mode="UM", distance=np.nan)

    assert clean.tolist() == noisy.tolist()


def test_kernel_sentinel_is_nan_not_zero():
    """A distance of 0 limits the walk; NaN does not (K-4)."""
    a = _arrays(_worked())
    none = navigate_hydro(**a, start=0, mode="DM", distance=np.nan)
    zero = navigate_hydro(**a, start=0, mode="DM", distance=0.0)

    assert len(none) > 1
    assert zero.tolist() == [0]


# Interface -----------------------------------------------------------------


def test_returns_text_index():
    """The return is a pandas Index of str named id, the start included (B-4)."""
    out = navigate_hydro_network(_worked(), "3", mode="UM")

    assert isinstance(out, pd.Index)
    assert out.dtype == object
    assert out.name == "id"
    assert all(type(v) is str for v in out)
    assert out.tolist() == ["5", "4", "3"]


def test_mode_is_keyword_only():
    """``mode`` has no default and is passed by keyword (Signature, A-9)."""
    with pytest.raises(TypeError):
        navigate_hydro_network(_worked(), "3", "UM")
    with pytest.raises(TypeError):
        navigate_hydro_network(_worked(), "3")


@pytest.mark.parametrize(
    ("long", "short"),
    [("up", "UT"), ("upmain", "UM"), ("downmain", "DM"), ("down", "DD")],
)
def test_long_modes_are_the_four_modes(long, short):
    """Each long name returns what its short name returns (Signature)."""
    net = _worked()

    assert _ids(net, "5", long) == _ids(net, "5", short)


def test_start_forms():
    """A string, a whole number, a whole float, and one-element lists are one start."""
    net = _worked()
    want = _ids(net, "3", "UM")

    assert _ids(net, 3, "UM") == want
    assert _ids(net, 3.0, "UM") == want
    assert _ids(net, np.int64(3), "UM") == want
    assert _ids(net, ["3"], "UM") == want
    assert _ids(net, pd.Series([3]), "UM") == want


def test_input_not_modified():
    """The input is not modified (A-8)."""
    net = _worked()
    before = net.copy()
    navigate_hydro_network(net, "5", mode="DD", distance=UNITS.Quantity(3, "km"))

    pd.testing.assert_frame_equal(net, before)


def test_nhdplus_names_are_read():
    """NHDPlus column names are aliases of the columns read (Preconditions)."""
    net = _worked()
    nhd = net.rename(
        columns={
            "id": "COMID",
            "topo_sort": "Hydroseq",
            "levelpath": "LevelPathI",
            "dn_topo_sort": "DnHydroseq",
            "dn_levelpath": "DnLevelPat",
            "dn_minor_topo_sort": "DnMinorHyd",
            "pathlength_km": "Pathlength",
            "length_km": "LENGTHKM",
        }
    )

    for mode in MODES:
        want = _ids(net, "5", mode, distance=UNITS.Quantity(3, "km"))
        got = _ids(nhd, "5", mode, distance=UNITS.Quantity(3, "km"))
        assert got == want


def test_geometry_is_not_read():
    """A GeoDataFrame is walked by its attributes; no CRS is checked (B-3)."""
    net = _worked()
    geo = gpd.GeoDataFrame(
        net, geometry=[Point(i, 0) for i in range(len(net))], crs=None
    )

    assert _ids(geo, "5", "DD") == _ids(net, "5", "DD")


def test_zero_rows_stop():
    """No start is in a zero-row network (I-11)."""
    net = _worked().iloc[:0]

    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "1", mode="DM")

    assert str(info.value) == msg("start_not_in_network", starts="1")


def test_plain_hy_table():
    """A table with an id, levelpath, and topo_sort and no topology is walked."""
    net = pd.DataFrame(
        {"id": ["a", "b"], "topo_sort": [1, 2], "levelpath": [1, 1]},
    )

    assert _ids(net, "a", "UM") == ["a", "b"]
    assert _ids(net, "b", "UM") == ["b"]


# Stops ---------------------------------------------------------------------


def test_mode_invalid_text():
    """A mode that is missing, not text, or not one of the eight stops."""
    net = _worked()
    text = msg("navigation_mode_invalid")

    for mode in ("XX", "ut", None, 1, ["UT"], ["UT", "UM"], ""):
        with pytest.raises(HydroloomError) as info:
            navigate_hydro_network(net, "3", mode=mode)
        assert str(info.value) == text


def test_start_not_single_text():
    """No start and two starts stop with start_not_single."""
    net = _worked()
    text = msg("start_not_single")

    for start in ([], ["3", "5"], (3, 5), pd.Series([3, 5])):
        with pytest.raises(HydroloomError) as info:
            navigate_hydro_network(net, start, mode="UM")
        assert str(info.value) == text


def test_start_not_in_network_text():
    """A missing start and an unknown start stop with start_not_in_network."""
    net = _worked()

    shown = (
        (None, "None"),
        (np.nan, "nan"),
        ([None], "None"),
        ("99", "99"),
        (99, "99"),
        (2.5, "2.5"),
        (True, "True"),
    )
    for start, written in shown:
        with pytest.raises(HydroloomError) as info:
            navigate_hydro_network(net, start, mode="UM")
        assert str(info.value) == msg("start_not_in_network", starts=written)


def test_distance_invalid_text():
    """A distance that is not one number of 0 or more stops (after conversion)."""
    net = _worked()
    text = msg("distance_invalid")

    bad = (-1, -0.5, np.nan, "3", [1, 2], [], True, UNITS.Quantity(-1, "km"))
    for distance in bad:
        with pytest.raises(HydroloomError) as info:
            navigate_hydro_network(net, "5", mode="DM", distance=distance)
        assert str(info.value) == text


def test_distance_zero_and_infinity_are_numbers():
    """0 and infinity are distances; 0 limits the walk, infinity does not."""
    net = _worked()
    km = UNITS.Quantity(1, "km")
    zero = UNITS.Quantity(0, "km")
    huge = UNITS.Quantity(np.inf, "km")

    assert _ids(net, "5", "DM", distance=zero) == ["5"]
    assert _ids(net, "5", "DM", distance=huge) == _ids(net, "5", "DM")
    assert _ids(net, "5", "DM", distance=km) == ["5"]


def test_mass_is_the_unit_librarys_error():
    """A dimension other than length is not a catalog stop (G-3)."""
    with pytest.raises(pint.DimensionalityError) as info:
        navigate_hydro_network(
            _worked(), "5", mode="DM", distance=UNITS.Quantity(2, "kg")
        )

    assert not isinstance(info.value, HydroloomError)


def test_bare_distance_warns_once():
    """A bare number is taken as km with one UnitsAssumedWarning per call (G-3)."""
    net = _worked()

    with pytest.warns(UnitsAssumedWarning) as record:
        navigate_hydro_network(net, "5", mode="DD", distance=3)

    assert len(record) == 1
    assert issubclass(UnitsAssumedWarning, HydroloomWarning)
    assert str(record[0].message) == msg("distance_units_assumed")
    assert Path(record[0].filename).samefile(__file__)


def test_quantity_and_no_distance_do_not_warn():
    """A value with units, and no distance, warn nothing (G-3)."""
    net = _worked()

    with warnings.catch_warnings():
        warnings.simplefilter("error")
        navigate_hydro_network(net, "5", mode="DD", distance=UNITS.Quantity(2, "mi"))
        navigate_hydro_network(net, "5", mode="DD")


def test_invalid_distance_does_not_warn():
    """A bare number that is not a distance stops with no warning first."""
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(HydroloomError):
            navigate_hydro_network(_worked(), "5", mode="DD", distance=-2)


def test_units_give_one_result():
    """Bare km, km, and miles are one distance (G-3)."""
    net = _worked()
    km = 3.218688

    with pytest.warns(UnitsAssumedWarning):
        bare = _ids(net, "5", "DM", distance=km)

    assert bare == _ids(net, "5", "DM", distance=UNITS.Quantity(km, "km"))
    assert bare == _ids(net, "5", "DM", distance=UNITS.Quantity(2, "mi"))
    assert bare == ["5", "4", "3"]


def test_columns_required_text():
    """Absent columns are listed by hydroloom name, as the mode reads them."""
    net = _worked().drop(columns=["dn_levelpath", "length_km"])
    text = msg(
        "navigation_columns_required",
        mode="DD",
        columns="levelpath, dn_levelpath, topo_sort, dn_topo_sort, dn_minor_topo_sort",
        missing="dn_levelpath",
    )

    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "5", mode="DD")
    assert str(info.value) == text

    text = msg(
        "navigation_columns_required",
        mode="UM",
        columns="levelpath, topo_sort, pathlength_km, length_km",
        missing="length_km",
    )
    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "5", mode="UM", distance=UNITS.Quantity(1, "km"))
    assert str(info.value) == text


def test_ut_without_dn_minor_raises_in_python():
    """UT reads dn_minor_topo_sort; Python raises where R warns (RULES B-5)."""
    net = _worked().drop(columns="dn_minor_topo_sort")

    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "3", mode="UT")

    assert "dn_minor_topo_sort" in str(info.value)
    assert _ids(net, "3", "UM") == ["5", "4", "3"]


def test_missing_value_names_the_first_column_as_given():
    """The first column of the mode's order with a gap is named as the caller gave it."""
    net = (
        _worked()
        .rename(columns={"topo_sort": "Hydroseq"})
        .astype({"dn_topo_sort": float, "Hydroseq": float})
    )
    net.loc[[11, 3], "Hydroseq"] = np.nan
    net.loc[[0], "dn_topo_sort"] = np.nan

    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "5", mode="DM")

    # Rows are listed by id, once each, in input row order.
    assert str(info.value) == msg(
        "navigation_value_missing", column="Hydroseq", rows="2, 12"
    )


def test_missing_value_in_a_column_the_mode_does_not_read():
    """A gap in a column the mode does not read is not an error (S-6)."""
    net = _worked().astype({"dn_minor_topo_sort": float, "pathlength_km": float})
    net.loc[0, "dn_minor_topo_sort"] = np.nan
    net.loc[1, "pathlength_km"] = np.nan

    assert _ids(net, "3", "DM") == ["3", "2", "1"]
    with pytest.raises(HydroloomError):
        navigate_hydro_network(net, "3", mode="DD")
    with pytest.raises(HydroloomError):
        navigate_hydro_network(net, "3", mode="DM", distance=UNITS.Quantity(1, "km"))


def test_missing_levelpath_value_stops():
    """A missing levelpath (an id-typed column) stops, naming the flowlines."""
    net = _worked()
    net["levelpath"] = net["levelpath"].astype(object)
    net.loc[4, "levelpath"] = None

    with pytest.raises(HydroloomError) as info:
        navigate_hydro_network(net, "3", mode="UM")

    assert str(info.value) == msg(
        "navigation_value_missing", column="levelpath", rows="1"
    )


def test_needs_leveled_text():
    """A missing levelpath or topo_sort, a flownetwork, a repeated id: guidance."""
    net = _worked()
    cases = {
        "levelpath": net.drop(columns="levelpath"),
        "topo_sort": net.drop(columns="topo_sort"),
        "flownetwork": pd.concat([net, net.iloc[[0]].assign(toid=99)]),
        "repeated": net.drop(columns="toid").iloc[[0, 0, 1]],
    }
    function = "navigate_hydro_network"
    texts = {
        "levelpath": msg(
            "needs_leveled",
            function=function,
            columns="topo_sort, levelpath",
            missing="levelpath",
        ),
        "topo_sort": msg(
            "needs_leveled",
            function=function,
            columns="topo_sort, levelpath",
            missing="topo_sort",
        ),
        "flownetwork": msg("needs_one_row_per_id", function=function),
        "repeated": msg("needs_one_row_per_id", function=function),
    }

    for name, table in cases.items():
        with pytest.raises(RepresentationError) as info:
            navigate_hydro_network(table, "5", mode="UM")
        assert str(info.value) == texts[name], name


def test_no_id_column():
    """A table with no id stops in Python (RULES B-5)."""
    with pytest.raises(RepresentationError):
        navigate_hydro_network(
            pd.DataFrame({"topo_sort": [1], "levelpath": [1]}), "1", mode="UM"
        )


def test_capabilities_row():
    """The registry row reads topo_sort and levelpath (A-4)."""
    net = _worked()
    row = capabilities(net).set_index("function").loc["navigate_hydro_network"]
    bare = capabilities(net.drop(columns="levelpath"))
    bare_row = bare.set_index("function").loc["navigate_hydro_network"]

    assert bool(row["available"])
    assert not bool(bare_row["available"])
    flow = capabilities(pd.DataFrame({"id": [1, 1], "toid": [2, 3]}))
    assert not bool(flow.set_index("function").loc["navigate_hydro_network"].available)


def test_docstring_validates():
    """The composed docstring validates (A-13)."""
    result = validate(get_doc_object(navigate_hydro_network))
    codes = {code for code, _ in result["errors"]}

    assert codes <= {"SA01"}, result["errors"]
    assert "navigate_hydro_network" in hydroloom.__all__


def test_zero_length_start_with_distance_zero():
    """A start of length 0 with distance 0 is not the start-only case (Edge cases).

    The start-only rule is a distance less than the start's length_km, and 0 is
    not less than 0; the rules of Definition apply as written.
    """
    net = pd.DataFrame(
        {
            "id": [1, 2],
            "topo_sort": [1, 2],
            "levelpath": [1, 1],
            "dn_topo_sort": [0, 1],
            "dn_levelpath": [0, 1],
            "dn_minor_topo_sort": [0, 0],
            "pathlength_km": [0.0, 0.0],
            "length_km": [0.0, 0.0],
        }
    )
    zero = UNITS.Quantity(0, "km")

    assert _ids(net, 1, "UM", distance=zero) == ["1", "2"]
    assert _ids(net, 2, "DM", distance=zero) == ["1", "2"]


# Properties ----------------------------------------------------------------


@st.composite
def networks(draw):
    """Draw a consistent NHDPlus-style network of up to nine flowlines.

    Flowline i drains to a lower number (or out), a minor connection goes to a
    different lower number, and one feeder of each flowline is its main
    upstream flowline, so a level path is a chain of main feeders whose
    ``topo_sort`` increases upstream. ``pathlength_km`` is the distance to the
    outlet along main connections. Lengths and distances are multiples of 0.5,
    so sums are exact. Rows are in a drawn order.
    """
    n = draw(st.integers(1, 9))
    down = [-1] * n
    minor = [-1] * n
    for i in range(1, n):
        down[i] = draw(st.integers(-1, i - 1))
        minor[i] = draw(st.integers(-1, i - 1))
        if minor[i] == down[i]:
            minor[i] = -1
    length = [draw(st.integers(1, 6)) / 2 for _ in range(n)]
    feeders: dict[int, list[int]] = {}
    for i in range(n):
        if down[i] >= 0:
            feeders.setdefault(down[i], []).append(i)
    main = {j: draw(st.sampled_from(f)) for j, f in sorted(feeders.items())}

    ts = [i + 1 for i in range(n)]
    lp = [0] * n
    pl = [0.0] * n
    for i in range(n):
        j = down[i]
        lp[i] = lp[j] if j >= 0 and main[j] == i else ts[i]
        pl[i] = pl[j] + length[j] if j >= 0 else 0.0
    ids = [100 + 7 * i for i in range(n)]
    order = draw(st.permutations(range(n)))

    def top(k):
        return ts[k] if k >= 0 else 0

    frame = pd.DataFrame(
        {
            "id": [ids[i] for i in order],
            "topo_sort": [ts[i] for i in order],
            "levelpath": [lp[i] for i in order],
            "dn_topo_sort": [top(down[i]) for i in order],
            "dn_levelpath": [lp[down[i]] if down[i] >= 0 else 0 for i in order],
            "dn_minor_topo_sort": [top(minor[i]) for i in order],
            "pathlength_km": [pl[i] for i in order],
            "length_km": [length[i] for i in order],
        }
    )
    graph = {
        "n": n,
        "down": down,
        "minor": minor,
        "main": main,
        "pl": pl,
        "length": length,
        "ids": ids,
        "order": list(order),
    }

    return frame, graph


def _up_reach(g, start, limit=None):
    """Flowlines from which a walk down main and minor connections reaches start.

    With ``limit``, a flowline joins only if its pathlength_km is at or below
    it (Definition, upstream distance).
    """
    into: dict[int, list[int]] = {}
    for i in range(g["n"]):
        for j in (g["down"][i], g["minor"][i]):
            if j >= 0:
                into.setdefault(j, []).append(i)
    found, frontier = {start}, [start]
    while frontier:
        u = frontier.pop()
        for i in into.get(u, []):
            if i not in found and (limit is None or g["pl"][i] <= limit):
                found.add(i)
                frontier.append(i)

    return found


def _down_reach(g, start, *, minor, stop=None):
    """Flowlines a walk down main (and minor) connections reaches from start.

    With ``stop``, the walk goes on only from a flowline whose pathlength_km is
    at or above it, and a flowline is kept when its upstream end is (Definition,
    downstream distance).
    """
    found, frontier = {start}, [start]
    while frontier:
        u = frontier.pop()
        if stop is not None and g["pl"][u] < stop:
            continue
        for j in (g["down"][u], g["minor"][u] if minor else -1):
            if j >= 0 and j not in found:
                found.add(j)
                frontier.append(j)
    if stop is not None:
        found = {p for p in found if g["pl"][p] + g["length"][p] >= stop}

    return found


def _expected(g, start, mode, distance):
    """Return the flowline numbers the Definition gives, from edges alone."""
    if distance is not None and distance < g["length"][start]:
        return {start}
    if mode in {"UM", "UT"}:
        limit = None if distance is None else g["pl"][start] + distance
        if mode == "UT":
            return _up_reach(g, start, limit)
        reached, u = {start}, start
        while u in g["main"]:
            u = g["main"][u]
            reached.add(u)
        return {p for p in reached if limit is None or g["pl"][p] <= limit}
    stop = None
    if distance is not None:
        stop = g["pl"][start] + g["length"][start] - distance

    return _down_reach(g, start, minor=mode == "DD", stop=stop)


def _in_row_order(g, found):
    return [str(g["ids"][i]) for i in g["order"] if i in found]


distances = st.none() | st.integers(0, 24).map(lambda k: k / 2)


@PROPERTY
@given(networks(), st.data(), st.sampled_from(MODES), distances)
def test_walk_matches_the_definition(net, data, mode, distance):
    """The result is the Definition's set, in input row order (Postconditions)."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    given_distance = None if distance is None else UNITS.Quantity(distance, "km")

    out = navigate_hydro_network(
        frame, g["ids"][start], mode=mode, distance=given_distance
    )

    assert out.tolist() == _in_row_order(g, _expected(g, start, mode, distance))
    assert out.name == "id"
    assert str(g["ids"][start]) in out.tolist()
    assert len(out) == len(set(out))


@PROPERTY
@given(networks(), st.data(), distances)
def test_nested_modes_and_distance(net, data, distance):
    """UM is within UT, DM within DD, and a distance only removes (Postconditions)."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    sid = g["ids"][start]
    limit = None if distance is None else UNITS.Quantity(distance, "km")

    def run(mode, limit):
        return set(navigate_hydro_network(frame, sid, mode=mode, distance=limit))

    assert run("UM", limit) <= run("UT", limit)
    assert run("DM", limit) <= run("DD", limit)
    for mode in MODES:
        assert run(mode, limit) <= run(mode, None)


@PROPERTY
@given(networks(), st.data(), st.sampled_from(MODES))
def test_distance_less_than_start_length_is_the_start(net, data, mode):
    """A distance below the start's length_km gives the start alone."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    short = g["length"][start] - 0.5

    out = navigate_hydro_network(
        frame, g["ids"][start], mode=mode, distance=UNITS.Quantity(short, "km")
    )

    assert out.tolist() == [str(g["ids"][start])]


@PROPERTY
@given(networks(), st.data())
def test_um_stays_on_the_start_level_path(net, data):
    """UM holds the start's levelpath and a topo_sort at or above the start's."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    out = navigate_hydro_network(frame, g["ids"][start], mode="UM")
    rows = frame.set_index(frame["id"].astype(str))
    first = rows.loc[str(g["ids"][start])]
    got = rows.loc[out]

    assert (got["levelpath"] == first["levelpath"]).all()
    assert (got["topo_sort"] >= first["topo_sort"]).all()


@PROPERTY
@given(networks(), st.data())
def test_ut_is_closed_upstream(net, data):
    """UT: a flowline draining by either connection into the result is in it."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    out = set(navigate_hydro_network(frame, g["ids"][start], mode="UT"))
    rows = frame.assign(id=frame["id"].astype(str))
    inside = set(rows.loc[rows["id"].isin(out), "topo_sort"])
    drains = rows["dn_topo_sort"].isin(inside) | rows["dn_minor_topo_sort"].isin(inside)

    assert set(rows.loc[drains, "id"]) <= out


@PROPERTY
@given(networks(), st.data())
def test_dm_is_the_start_level_path_then_the_exits(net, data):
    """DM: each exit's flowline is in the result (Postconditions)."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    out = set(navigate_hydro_network(frame, g["ids"][start], mode="DM"))
    rows = frame.assign(id=frame["id"].astype(str)).set_index("id")
    by_topo = {t: i for i, t in rows["topo_sort"].items()}

    for flowline in out:
        row = rows.loc[flowline]
        if row["dn_levelpath"] != row["levelpath"] and row["dn_topo_sort"] in by_topo:
            assert by_topo[row["dn_topo_sort"]] in out


@PROPERTY
@given(networks(), st.data(), st.sampled_from(MODES), distances)
def test_permuted_rows_give_the_same_identifiers(net, data, mode, distance):
    """Row-permuted input: the same identifiers in the permuted order (D-7, D-14)."""
    frame, g = net
    start = data.draw(st.integers(0, g["n"] - 1))
    perm = data.draw(st.permutations(range(len(frame))))
    limit = None if distance is None else UNITS.Quantity(distance, "km")
    shuffled = frame.iloc[perm].reset_index(drop=True)

    one = navigate_hydro_network(frame, g["ids"][start], mode=mode, distance=limit)
    two = navigate_hydro_network(shuffled, g["ids"][start], mode=mode, distance=limit)

    assert set(two) == set(one)
    assert two.tolist() == [i for i in shuffled["id"].astype(str) if i in set(one)]


def test_manifest_cases_named_in_the_description_exist():
    """The R-only and Python-only cases are by design (Edge cases)."""
    r_only = {k for k, c in CASES.items() if c["supported_by"] == ["r"]}
    py_only = {k for k, c in CASES.items() if c["supported_by"] == ["python"]}

    assert r_only == {
        "navigate_hydro_network_no_minor_ut",
        "navigate_hydro_network_no_minor_ut_warns",
    }
    assert py_only == {"navigate_hydro_network_no_minor_ut_python"}
