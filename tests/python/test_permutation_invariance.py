"""Permutation invariance over the conformance fixtures (SPEC D-7, VERIFICATION §4).

No computed value depends on input row order. Each manifest case that Python runs,
reads a fixture, and is not a raise case is run on the prepared fixture as the
harness reads it, and on the same rows reordered (index reset, so only row order
changes): once reversed, and by hypothesis-drawn permutations. Both returns go
through the harness converter (``result_to_layer``) and are compared with
``assert_layer_equal``, exactly, so no tolerance hides a difference. A violation
fails the test; per the harness rule it becomes a fixture and a manifest case.

- Frames from functions that do not sort: both layers sorted by ``id``, the
  manifest ``key``, then the other non-float columns (``toid`` where ``id``
  repeats), the D-7 sort. Where the return has one row per input row, the
  shuffled layer must also equal the unshuffled layer taken in the permutation's
  order, since a non-sorting function keeps input row order (D-14). Every such
  function reaches that check for at least one case, asserted at collection.
- ``sort_network``, ``add_topo_sort``: output order is contract (D-4), so the
  layers compare unsorted. So does ``make_node_topology`` on its dendritic
  route, which returns ``sort_network`` order; its ``add_div = TRUE`` route
  keeps each id's first input row and is checked as a non-sorting function.
- ``navigate_connected_paths``: one row per connected pair of outlets, in the pair
  order of its Algorithm step 1, which the outlets give and the network's row order
  does not change, so the layers compare unsorted.
- ``navigate_network_dfs``: the traversal layer holds identifiers with their
  ``start``, ``path`` and ``order`` (S-7, D-6); it compares on those columns, so
  visit order binds.
- ``make_index_ids``: the graph layer maps CSR positions back to identifiers
  (S-7); dense positions are not contract, neighbor order is (D-5), so the
  layers compare on the manifest key ``id, position, neighbor``.
- Scalars compare as their one-row layer.
"""

from __future__ import annotations

import functools
from collections.abc import Callable
from typing import Any

import numpy as np
import pandas as pd
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

import hydroloom
from conformance import (
    assert_layer_equal,
    case_args,
    load_manifest,
    prepare_args,
    python_name,
    read_case_fixture,
    result_to_layer,
    skip_reason,
)

PROPERTY = settings(derandomize=True, max_examples=10, deadline=None)

MANIFEST = load_manifest()
ORDERED = {
    "sort_network",
    "add_topo_sort",
    "navigate_network_dfs",
    "navigate_connected_paths",
}


def _ordered(case: dict[str, Any]) -> bool:
    """Whether output order is contract and invariant to input order.

    make_node_topology's dendritic route returns sort_network order
    (make_node_topology.md Postconditions, D-7); its add_div = TRUE route keeps
    each id's first input row, as a non-sorting function does.
    """
    if case["function"] == "make_node_topology":
        return (case.get("args") or {}).get("add_div") is not True

    return case["function"] in ORDERED


CASES = [
    c
    for c in MANIFEST["cases"]
    if "fixture" in c
    and "raises" not in c
    and skip_reason(c, hydroloom.__all__) is None
]
CASES_BY_ID = {c["id"]: c for c in CASES}

# Non-sorting frame functions that never reach the D-14 row-order check, with the
# reason their frames are not row-mapped.
NOT_ROW_MAPPED: dict[str, str] = {
    "hy_capabilities": "one row per @requires registry entry, not per input row "
    "(hy_capabilities.md Postconditions)",
    "index_points_to_lines": "one row per match, in point order, not per flowline "
    "(index_points_to_lines.md Signature)",
    "index_points_to_waterbodies": "one row per point, in point order, not per "
    "waterbody (index_points_to_waterbodies.md Signature)",
    "get_subpath": "one group of rows per row of from, in from row order, each "
    "group one row per piece (get_subpath.md Signature)",
    "fix_flowdir": "one geometry, the flowline's, not one row per flowline "
    "(fix_flowdir.md Signature)",
    "dissolve_polygons": "one row per group, in first-appearance order, not per "
    "polygon (dissolve_polygons.md Signature)",
    "coverage_log": "one row per (action, from, to, rule) of the log, not per "
    "feature (coverage_log.md Signature)",
    "coverage_gaps": "one row per kept gap, not per feature "
    "(coverage_gaps.md Signature)",
}

# Functions whose argument of that name is row-aligned with the fixture (the
# first table): it is reordered with the fixture, since row i of each is one
# unit (get_subpath.md Postconditions, D-7). clean_coverage's `fixed` is
# row-aligned where it is a list of flags, one per row, and a rank otherwise
# (clean_coverage.md Signature).
ROW_ALIGNED: dict[str, str] = {"get_subpath": "to", "clean_coverage": "fixed"}

# Cases with a column that numbers the rows of the fixture by design, which a
# permutation renumbers: the shuffled run's numbers are mapped back.
ROW_NUMBER_COLUMNS: dict[str, str] = {"get_subpath_no_line_id": "line_id"}

# Cases whose geometry follows input row order by design: compared with the
# shuffled input's first row per id, the other columns as for every case.
FIRST_ROW_GEOMETRY: dict[str, str] = {
    "make_node_topology_edge_list_geometry": "each flowline keeps the line of its "
    "first row, and the rows of 1 carry two lines (make_node_topology.md "
    "§Edge cases)",
    "subset_network_flownetwork_geometry": "each row takes the line of its "
    "flowline's first input row, and the rows of 1 carry two lines "
    "(subset_network.md §Edge cases)",
}


@st.composite
def _permutations(draw: Any, n: int) -> list[int]:
    """Draw a permutation of ``range(n)``: an optional full shuffle, then swaps.

    ``st.permutations`` draws one choice per row, too large a draw for the
    thousand-row fixtures. A seeded shuffle reaches every order; the swaps let a
    failure shrink to no shuffle and the fewest transpositions that still fail.
    """
    order = np.arange(n)
    seed = draw(st.none() | st.integers(0, 2**32 - 1), label="shuffle seed")
    if seed is not None:
        order = np.random.default_rng(seed).permutation(n)
    if n > 1:
        row = st.integers(0, n - 1)
        swaps = draw(st.lists(st.tuples(row, row), max_size=8), label="swaps")
        for i, j in swaps:
            order[[i, j]] = order[[j, i]]

    return order.tolist()


@functools.cache
def _fixture(case_id: str) -> pd.DataFrame:
    return read_case_fixture(CASES_BY_ID[case_id])


def _prepare(case: dict[str, Any], network: pd.DataFrame) -> Any:
    """Apply the case's ``prepare`` as the harness does."""
    if "prepare" in case:
        prepare = case["prepare"]
        fn = getattr(hydroloom, python_name(prepare["function"]))
        network = fn(network, **prepare_args(prepare))

    return network


def _target(case: dict[str, Any]) -> Callable[..., Any]:
    return getattr(hydroloom, python_name(case["function"]))


class CaseInput:
    """A manifest case with the fixture it reads and the input built from it.

    ``fixture`` is the frame the case reads; ``network`` is the function's input,
    the fixture after the case's ``prepare``. The scale harness builds one on a
    basin-scale frame and passes it to ``check_case``.
    """

    def __init__(self, case: dict[str, Any], fixture: pd.DataFrame) -> None:
        self.case = case
        self.fixture = fixture
        self.network = _prepare(case, fixture.copy())

    @property
    def rows(self) -> int:
        """The number of input rows a permutation reorders."""
        if isinstance(self.network, pd.DataFrame):
            return len(self.network)

        return len(self.fixture)

    def shuffled(self, perm: list[int]) -> Any:
        """Return the function's input with its rows in ``perm`` order.

        A frame input is shuffled after ``prepare``. An ``IndexIds`` input has no
        rows of its own, so the fixture rows are shuffled before ``prepare``
        builds it.
        """
        if isinstance(self.network, pd.DataFrame):
            return self.network.iloc[perm].reset_index(drop=True)
        fixture = self.fixture.iloc[perm].reset_index(drop=True)

        return _prepare(self.case, fixture)

    def unshuffled(self) -> Any:
        """Return the function's input in fixture order."""
        if isinstance(self.network, pd.DataFrame):
            return self.network.copy()

        return self.network

    def layer(
        self,
        network: Any,
        target: Callable[..., Any] | None = None,
        perm: list[int] | None = None,
    ) -> pd.DataFrame:
        """Run the case's function (or ``target``) on ``network`` as a layer.

        ``perm`` is the order ``network`` was put in; a row-aligned argument
        (``ROW_ALIGNED``) is put in the same order.
        """
        spec = MANIFEST["functions"][self.case["function"]]
        target = target or _target(self.case)
        args = case_args(self.case)
        aligned = ROW_ALIGNED.get(self.case["function"])
        if aligned is not None and perm is not None and aligned in args:
            value = args[aligned]
            if isinstance(value, list):
                args[aligned] = [value[i] for i in perm]
            elif isinstance(value, pd.DataFrame | pd.Series):
                args[aligned] = value.iloc[perm].reset_index(drop=True)
        result = target(network, **args)

        return result_to_layer(result, self.case, spec["returns"])

    @functools.cached_property
    def base(self) -> pd.DataFrame:
        """The layer the function returns on the fixture order."""
        return self.layer(self.unshuffled())

    def row_mapped(self, base: pd.DataFrame) -> bool:
        """Whether a non-sorting frame return has one row per input row (D-14)."""
        case = self.case
        spec = MANIFEST["functions"][case["function"]]

        return (
            not _ordered(case)
            and case["function"] not in NOT_ROW_MAPPED
            and spec["returns"] == "frame"
            and isinstance(self.network, pd.DataFrame)
            and len(base) == self.rows
        )


@functools.cache
def _input(case_id: str) -> CaseInput:
    return CaseInput(CASES_BY_ID[case_id], _fixture(case_id))


def _check_first_row_geometry(actual: pd.DataFrame, shuffled: pd.DataFrame) -> None:
    """Each flowline carries the line of its first row in the shuffled input."""
    first = shuffled.drop_duplicates("id")
    lines = dict(zip(first["id"].astype(str), first.geometry, strict=True))
    expected = [lines[i] for i in actual["id"].astype(str)]
    same = [a.equals(e) for a, e in zip(actual.geometry, expected, strict=True)]

    assert all(same), "a flowline does not carry its first row's line"


def check_case(
    inp: CaseInput, perm: list[int], target: Callable[..., Any] | None = None
) -> None:
    """Assert the case's return is invariant to input rows in ``perm`` order (D-7).

    ``target`` replaces the case's function, for the self-check.
    """
    case = inp.case
    shuffled = inp.shuffled(perm)
    actual = inp.layer(shuffled, target, perm)
    if target is None:
        base = inp.base
    else:
        base = inp.layer(inp.unshuffled(), target)
    spec = MANIFEST["functions"][case["function"]]
    returns = spec["returns"]
    compare = "values" if case["compare"] == "values" else "exact"
    # A union binds as a point set, so its geometry compares by area (S-4).
    point_set: dict[str, Any] = {}
    if case.get("geometry_compare"):
        compare = "tolerance"
        point_set = {
            "atol": case["atol"],
            "geometry_compare": case["geometry_compare"],
        }
    if case["id"] in ROW_NUMBER_COLUMNS:
        # The column counts rows of the shuffled fixture; the row of the
        # fixture it stands for is the number it had before the shuffle.
        column = ROW_NUMBER_COLUMNS[case["id"]]
        number = actual[column].to_numpy()
        actual[column] = (np.asarray(perm)[number - 1] + 1).astype(number.dtype)
    if case["id"] in FIRST_ROW_GEOMETRY:
        _check_first_row_geometry(actual, shuffled)
        actual = actual.drop(columns="geometry")
        base = base.drop(columns="geometry")

    if _ordered(case):
        key = ["start", "path", "order"] if returns == "traversal" else None
        assert_layer_equal(
            actual,
            base,
            returns=returns,
            key=key,
            compare=compare,
            order="exact",
            **point_set,
        )
        return

    assert_layer_equal(
        actual,
        base,
        returns=returns,
        key=spec.get("key"),
        compare=compare,
        order="ignore",
        **point_set,
    )
    if inp.row_mapped(base):
        # D-14: a non-sorting function keeps input row order.
        expected = base.iloc[perm].reset_index(drop=True)
        assert_layer_equal(
            actual,
            expected,
            returns=returns,
            compare=compare,
            order="exact",
            **point_set,
        )


def _check_row_order_reach() -> None:
    """Every non-sorting frame function reaches the D-14 check for some case."""
    frame_functions = {
        c["function"]
        for c in CASES
        if c["function"] not in ORDERED
        and MANIFEST["functions"][c["function"]]["returns"] == "frame"
    }
    reached = {
        c["function"]
        for c in CASES
        if c["function"] in frame_functions
        and _input(c["id"]).row_mapped(_input(c["id"]).base)
    }
    unreached = frame_functions - reached - set(NOT_ROW_MAPPED)
    if unreached:
        raise RuntimeError(
            f"no case reaches the D-14 row-order check for {sorted(unreached)}"
        )


_check_row_order_reach()


def _reversed(n: int) -> list[int]:
    return list(range(n - 1, -1, -1))


def _first_case(predicate: Callable[[dict[str, Any]], bool]) -> dict[str, Any]:
    return next(c for c in CASES if predicate(c))


def test_cases_cover_every_python_function_with_a_fixture():
    """Every exported function with a fixture case is in the property."""
    with_fixture = {
        python_name(c["function"])
        for c in MANIFEST["cases"]
        if "fixture" in c and skip_reason(c, hydroloom.__all__) is None
    }
    assert {python_name(c["function"]) for c in CASES} == with_fixture


def test_shuffled_reorders_rows():
    """``shuffled`` puts the input rows in a non-identity permutation's order."""
    case = _first_case(
        lambda c: (
            isinstance(_input(c["id"]).network, pd.DataFrame)
            and _input(c["id"]).rows >= 3
        )
    )
    inp = _input(case["id"])
    perm = _reversed(len(inp.network))
    shuffled = inp.shuffled(perm)

    assert not shuffled.equals(inp.network.reset_index(drop=True))
    pd.testing.assert_frame_equal(
        shuffled, inp.network.iloc[perm].reset_index(drop=True)
    )


def _frame_case() -> CaseInput:
    """Return a non-sorting frame case with all columns and one row per input row."""
    case = _first_case(
        lambda c: (
            _input(c["id"]).row_mapped(_input(c["id"]).base)
            and "columns" not in c
            and _input(c["id"]).rows >= 3
        )
    )

    return _input(case["id"])


def test_self_check_fails_a_position_column():
    """A column recording input row position fails the D-7 sorted comparison."""
    inp = _frame_case()
    real = _target(inp.case)

    def fake(network: Any, **kwargs: Any) -> Any:
        result = real(network, **kwargs)
        return result.assign(topo_sort=np.arange(len(result), dtype=np.int32))

    n = inp.rows
    check_case(inp, list(range(n)), fake)
    with pytest.raises(AssertionError):
        check_case(inp, _reversed(n), fake)


def test_self_check_fails_a_row_order_change():
    """Correct rows in an order not following the input fail the D-14 check."""
    inp = _frame_case()
    case = inp.case
    real = _target(case)

    def fake(network: Any, **kwargs: Any) -> Any:
        result = real(network, **kwargs)
        return result.iloc[::-1].reset_index(drop=True)

    n = inp.rows
    # A rotation: reversing the input would undo the fake's own reversal.
    perm = [*range(1, n), 0]
    check_case(inp, list(range(n)), fake)
    # The D-7 sorted comparison alone passes: the rows are right.
    assert_layer_equal(
        inp.layer(inp.shuffled(perm), fake),
        inp.layer(inp.unshuffled(), fake),
        key=MANIFEST["functions"][case["function"]].get("key"),
        order="ignore",
    )
    with pytest.raises(AssertionError):
        check_case(inp, perm, fake)


def test_self_check_fails_input_order_in_a_sorting_function():
    """A sort that follows input row order fails the unsorted D-4 comparison."""
    tag = "_input_row"

    def eligible(c: dict[str, Any]) -> bool:
        network = _input(c["id"]).network
        if (
            c["function"] != "sort_network"
            or "columns" in c
            or not isinstance(network, pd.DataFrame)
            or len(network) < 3
        ):
            return False
        tagged = network.assign(**{tag: np.arange(len(network))})
        result = _target(c)(tagged, **(c.get("args") or {}))
        return tag in result.columns and len(result) == len(network)

    inp = _input(_first_case(eligible)["id"])
    real = _target(inp.case)

    def fake(network: Any, **kwargs: Any) -> Any:
        tagged = network.assign(**{tag: np.arange(len(network))})
        result = real(tagged, **kwargs)
        return (
            result.sort_values(tag, kind="stable")
            .drop(columns=tag)
            .reset_index(drop=True)
        )

    n = inp.rows
    check_case(inp, list(range(n)), fake)
    with pytest.raises(AssertionError):
        check_case(inp, _reversed(n), fake)


PARAMS = [pytest.param(c, id=c["id"]) for c in CASES]


@pytest.mark.parametrize("case", PARAMS)
def test_permutation_invariance_reversed(case):
    """Input rows in reverse order give the same values as the fixture order (D-7)."""
    inp = _input(case["id"])
    check_case(inp, _reversed(inp.rows))


@pytest.mark.parametrize("case", PARAMS)
@PROPERTY
@given(data=st.data())
def test_permutation_invariance(case, data):
    """Shuffled input rows give the same values as the fixture order (D-7)."""
    inp = _input(case["id"])
    perm = data.draw(_permutations(inp.rows), label="permutation")
    check_case(inp, perm)
