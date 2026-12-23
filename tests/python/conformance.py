"""Conformance harness: manifest, vocabulary, converters, and layer comparison.

The manifest (SPEC S-4) drives one pytest item per case in ``test_conformance.py``.
This module holds what those items share: reading the manifest, the vocabulary, the
remedies catalog, fixtures and expectation layers; one converter per ``returns`` kind
(SPEC S-7); and the comparison after vocabulary-typed coercion with the D-13
tolerances and the D-14 order rule (VERIFICATION §2).
"""

from __future__ import annotations

import doctest
import functools
import importlib.resources
import json
import os
import re
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import geopandas as gpd
import numpy as np
import pandas as pd
import pint
import pyogrio
import pytest
import yaml

CONFORMANCE_DIR = (
    Path(__file__).resolve().parents[2] / "inst" / "extdata" / "conformance"
)
FIXTURES_DIR = CONFORMANCE_DIR / "fixtures"
EXPECTED_DIR = CONFORMANCE_DIR / "expected"
MANIFEST_PATH = CONFORMANCE_DIR / "manifest.yaml"

WRITE_ENV = "HYDROLOOM_WRITE_EXPECTED"

# The one unit registry; a quantity from another registry cannot be combined with
# these, so every quantity a test builds comes from here.
UNITS = pint.UnitRegistry()

# Python names that differ from the manifest's R export name (SPEC S-4); each is
# taken from the Signature section of the function's description.
PYTHON_NAMES = {
    "hy": "as_hy",
    "is.hy": "is_hy",
    "hy_network_type": "representation",
    "hy_capabilities": "capabilities",
    "hydroloom_names": "register_names",
    "hydroloom_name_definitions": "name_definitions",
}

# Column types of the long-table layers (SPEC S-7), in vocabulary type names.
GRAPH_TYPES = {
    "id": "id",
    "position": "count",
    "neighbor": "id",
    "main": "flag",
    "edge_id": "id",
    "mode": "text",
}
TRAVERSAL_TYPES = {"start": "id", "path": "count", "order": "count", "id": "id"}
# index_points_to_waterbodies.md Signature: the identifier columns of its
# result, which the vocabulary does not list; R returns them as integer or
# text, Python as text, and the harness compares text (S-7, I-1).
WATERBODY_TYPES = {
    "near_wbid": "id",
    "in_wbid": "id",
    "wb_outlet_id": "id",
    # navigate_connected_paths.md Signature: the outlet identifiers and the
    # path, identifiers joined by "," as text in the layer.
    "id_1": "id",
    "id_2": "id",
    "path": "text",
    # coverage_log.md Signature: `from` and `to` of the log have the type of
    # `id`; only that layer has the two columns.
    "from": "id",
    "to": "id",
}

TEXT_TYPES = {"id", "text"}
INTEGER_TYPES = {"count", "code"}
FLOAT_TYPES = {"measure", "length", "area", "fraction"}

# D-13: atol from meter-scale source precision, by vocabulary unit.
ATOL_BY_UNIT = {"km": 1e-3, "m": 1.0, "km2": 1e-6, "m2": 1.0}
# D-13: compared exactly after rounding to four decimals.
ROUNDED_MEASURES = {"aggregate_id_measure": 4}

INT32 = np.iinfo(np.int32)

# Functions whose input is a result table that no ingest types (pattern none,
# A-4), as `index_points_to_lines` returns it in Python: identifiers are text
# (I-1, I-2). `add_hydro_location_distance` returns its positions table with
# every column as given, so its fixture is read the same way, and so is that of
# `index_hydro_location_distance`, whose records are such a table; and
# `rename_geometry`, which takes any table and types nothing, so an `id` in its
# fixture passes through as text; `st_compatibalize` takes any table likewise, and so does `check_valid`.
# `clean_coverage` returns the rows it keeps with every column as given, and
# the cases of `coverage_log` and `coverage_gaps` read its result. The harness
# reads the identifier columns of their fixtures as decimal strings; every
# other column is read as the fixture stores it.
TEXT_IDENTIFIER_FIXTURES = {
    "disambiguate_indexes",
    "add_hydro_location_distance",
    "index_hydro_location_distance",
    "rename_geometry",
    "st_compatibalize",
    "check_valid",
    "clean_coverage",
    "coverage_log",
    "coverage_gaps",
}

# Functions whose result keeps the active geometry column's name (G-14), read
# from fixtures under the name the GeoPackage stores them with.
STORED_GEOMETRY_NAME = {"dissolve_polygons", "clean_coverage"}


# Shared artifacts ----------------------------------------------------------


@functools.cache
def load_manifest() -> dict[str, Any]:
    """Read the manifest (SPEC S-4).

    ``manifest.yaml`` holds ``suite_version`` and ``functions``; the cases come
    from ``manifest/<function>.yaml``, concatenated in ``functions`` order.
    """
    with MANIFEST_PATH.open(encoding="utf-8") as f:
        manifest = yaml.safe_load(f)
    cases: list[dict[str, Any]] = []
    for function in manifest["functions"]:
        path = MANIFEST_PATH.parent / "manifest" / f"{function}.yaml"
        if path.exists():
            with path.open(encoding="utf-8") as f:
                cases.extend(yaml.safe_load(f)["cases"])
    manifest["cases"] = cases
    return manifest


def _read_data_json(name: str) -> dict[str, Any]:
    text = importlib.resources.files("hydroloom.data").joinpath(name)
    return json.loads(text.read_text(encoding="utf-8"))


@functools.cache
def load_vocab() -> dict[str, dict[str, Any]]:
    """Read the vocabulary terms from the package copy (SPEC S-3)."""
    return _read_data_json("hy_vocab.json")["terms"]


@functools.cache
def load_remedies() -> dict[str, dict[str, Any]]:
    """Read the remedies catalog from the package copy (SPEC A-10)."""
    return _read_data_json("remedies.json")["remedies"]


def load_requires(function: str) -> dict[str, Any]:
    """Read the ``requires`` front matter of a description (SPEC A-4)."""
    path = CONFORMANCE_DIR / "algorithms" / f"{function}.md"
    front = path.read_text(encoding="utf-8").split("---\n", maxsplit=2)[1]

    return yaml.safe_load(front)["requires"]


def run_doctest(func: Callable[..., Any], name: str) -> doctest.TestResults:
    """Run the examples in ``func``'s docstring; assert there is at least one."""
    tests = doctest.DocTestFinder().find(func, name, globs={})
    runner = doctest.DocTestRunner()
    for test in tests:
        runner.run(test)

    assert tests and tests[0].examples

    return runner.summarize(verbose=False)


def python_name(function: str) -> str:
    """Return the Python name of a manifest function."""
    return PYTHON_NAMES.get(function, function)


def python_functions(manifest: Mapping[str, Any]) -> set[str]:
    """Return the Python names of functions with a case supported by Python (A-18)."""
    return {
        python_name(case["function"])
        for case in manifest["cases"]
        if "python" in case["supported_by"]
    }


def skip_reason(case: Mapping[str, Any], exported: Sequence[str]) -> str | None:
    """Return why a case cannot run in Python, or ``None`` when it can."""
    function = case["function"]
    name = python_name(function)
    if "python" not in case["supported_by"]:
        return f"{function}: python is not in supported_by"
    if name not in exported:
        return f"{function}: no Python implementation ({name} not in __all__)"

    return None


# Reading and writing layers ------------------------------------------------


def expected_path(case: Mapping[str, Any]) -> Path:
    """Return the expectation GeoPackage of a case (SPEC S-4 ``expected``)."""
    return EXPECTED_DIR / case.get("expected", f"{case['function']}.gpkg")


def read_layer(path: Path, layer: str, *, geometry: bool = False) -> pd.DataFrame:
    """Read one layer; attributes only unless ``geometry`` (SPEC S-5)."""
    return pyogrio.read_dataframe(path, layer=layer, read_geometry=geometry)


def read_expected(case: Mapping[str, Any]) -> pd.DataFrame:
    """Read the expectation layer of a case."""
    return read_layer(
        expected_path(case), case["id"], geometry=case.get("geometry", False)
    )


def read_fixture(fixture: str) -> pd.DataFrame:
    """Read a fixture GeoPackage, geometry included where it has one."""
    return pyogrio.read_dataframe(FIXTURES_DIR / fixture)


def read_args(args: Mapping[str, Any] | None) -> dict[str, Any]:
    """Return ``args`` with each fixture path read as its table (S-4).

    A ``{value, unit}`` map becomes a ``pint.Quantity`` from the module's one
    registry (S-4, G-3). The harness is test code; hydroloom imports no unit
    library.
    """
    args = dict(args or {})
    # `from` is a Python keyword; the function spells it `from_`
    # (rescale_measures.md Signature).
    if "from" in args:
        args["from_"] = args.pop("from")
    for name, value in args.items():
        if isinstance(value, str) and value.endswith(".gpkg"):
            args[name] = read_fixture(value)
        elif isinstance(value, Mapping) and set(value) == {"value", "unit"}:
            args[name] = UNITS.Quantity(value["value"], value["unit"])
        elif isinstance(value, Mapping):
            # A map of literals and fixture paths (S-4), as fix_flowdir's
            # fn_list: each fixture path is read as its table.
            args[name] = {
                key: read_fixture(item)
                if isinstance(item, str) and item.endswith(".gpkg")
                else item
                for key, item in value.items()
            }

    return args


def case_args(case: Mapping[str, Any]) -> dict[str, Any]:
    """Return a case's ``args``, each fixture path read as its table (S-4)."""
    return read_args(case.get("args"))


def prepare_args(prepare: Mapping[str, Any]) -> dict[str, Any]:
    """Return the ``args`` of a case's ``prepare`` step, read as ``case_args`` does."""
    return read_args(prepare.get("args"))


def write_layer(layer: pd.DataFrame, path: Path, name: str) -> None:
    """Write or replace one expectation layer (S-7, Python co-generator only)."""
    pyogrio.write_dataframe(
        layer, path, layer=name, driver="GPKG", layer_options={"OVERWRITE": "YES"}
    )


# Converters, one per returns kind (SPEC S-7) --------------------------------


@dataclass
class Graph:
    """A CSR graph with the fields of ``IndexIds`` (make_index_ids.md, SPEC K-3)."""

    indptr: np.ndarray
    indices: np.ndarray
    uniques: Sequence[str]
    mode: str | None = None
    main: np.ndarray | None = None
    edge_id: np.ndarray | None = None


def frame_to_layer(
    result: Any, *, columns: Sequence[str] | None = None, geometry: bool = False
) -> pd.DataFrame:
    """Convert a frame return to its layer.

    ``True`` becomes a scalar layer (D3-53); an id vector (a ``pd.Index`` named
    ``id``, RULES B-4) becomes a one-column ``id`` frame, as the R harness writes it
    (get_bridge_flowlines.md Signature); a per-row ``pd.Series`` of numbers becomes
    the one-column ``value`` frame in row order, as the R harness writes an unnamed
    double vector (accumulate_downstream.md Signature); a one-dimensional array
    becomes the same frame (rescale_measures.md Signature); a GeoSeries of
    points becomes the ``x``, ``y`` frame (get_hydro_location.md Signature), and a
    GeoSeries of lines the one-column ``geometry`` frame (fix_flowdir.md Signature).
    """
    if isinstance(result, bool | np.bool_):
        return scalar_to_layer(bool(result))
    if isinstance(result, gpd.GeoSeries):
        if result.geom_type.isin(["LineString", "MultiLineString"]).any():
            return lines_to_layer(result)
        return points_to_layer(result)
    if isinstance(result, pd.Series):
        return series_to_layer(result)
    if isinstance(result, np.ndarray):
        return pd.DataFrame({"value": result})
    if isinstance(result, pd.Index):
        ids = pd.Series(result.to_numpy(dtype=object), dtype=object)
        return pd.DataFrame({"id": ids})

    df = result
    if isinstance(df, pd.DataFrame) and "path" in df.columns:
        df = _join_paths(df)
    keep = list(columns) if columns else None
    if isinstance(df, gpd.GeoDataFrame):
        if geometry:
            if df.geometry.name != "geometry":
                df = df.rename_geometry("geometry")
            if keep is not None:
                keep.append("geometry")
        else:
            df = pd.DataFrame(df.drop(columns=df.geometry.name))
    if keep is not None:
        df = df[keep]

    return df.reset_index(drop=True)


def _join_paths(df: pd.DataFrame) -> pd.DataFrame:
    """Store a ``path`` column of lists as identifiers joined by ``,``.

    ``""`` is an empty path (navigate_connected_paths.md Signature); no
    identifier in a case fixture contains a comma.
    """
    cells = df["path"]
    if not cells.map(lambda cell: isinstance(cell, list)).all():
        return df
    out = df.copy()
    out["path"] = pd.Series(
        [",".join(str(i) for i in cell) for cell in cells], index=df.index, dtype=object
    )

    return out


def layer_to_frame(layer: pd.DataFrame) -> pd.DataFrame:
    """Return a frame layer as the frame it stores.

    The waterbody identifier columns, which R stores as integer or text as the
    waterbodies carry them, read as the text Python returns (I-1).
    """
    stored = [c for c in WATERBODY_TYPES if c in layer.columns]
    if not stored:
        return layer
    layer = layer.copy()
    for col in stored:
        layer[col] = _text(layer[col], col, "convert")

    return layer


def lines_to_layer(lines: gpd.GeoSeries) -> pd.DataFrame:
    """Convert a GeoSeries of lines to a one-column ``geometry`` layer.

    The R harness writes a geometry list of lines as a layer of that geometry
    (fix_flowdir.md Signature); the series' index and name are not stored.
    """
    return gpd.GeoDataFrame(
        {"geometry": lines.reset_index(drop=True)}, geometry="geometry", crs=lines.crs
    )


def points_to_layer(points: gpd.GeoSeries) -> pd.DataFrame:
    """Convert a point result to its ``x``, ``y`` layer, in row order.

    A missing or empty point is NaN in both columns, as the R harness writes
    ``POINT EMPTY`` (get_hydro_location.md Signature).
    """
    x = np.full(len(points), np.nan, dtype=np.float64)
    y = np.full(len(points), np.nan, dtype=np.float64)
    for i, point in enumerate(points.tolist()):
        if point is not None and not point.is_empty:
            x[i], y[i] = point.x, point.y

    return pd.DataFrame({"x": x, "y": y})


def series_to_layer(series: pd.Series) -> pd.DataFrame:
    """Convert a per-row Series to its one-column ``value`` layer, in row order.

    The Series' index and name are not stored (S-7; accumulate_downstream.md
    Signature).
    """
    return pd.DataFrame({"value": series.to_numpy()})


def layer_to_series(layer: pd.DataFrame) -> pd.Series:
    """Return the Series a ``value`` layer stores, on a fresh index."""
    if list(layer.columns) != ["value"]:
        raise AssertionError(
            f"series layer must be one column 'value', got {list(layer.columns)}"
        )

    return layer["value"].reset_index(drop=True)


def _graph_part(graph: Any) -> pd.DataFrame:
    indptr = np.asarray(graph.indptr, dtype=np.int64)
    indices = np.asarray(graph.indices, dtype=np.int64)
    uniques = np.asarray([str(u) for u in graph.uniques], dtype=object)
    counts = np.diff(indptr)
    rows = np.repeat(np.arange(len(uniques)), counts)
    position = np.arange(len(indices)) - np.repeat(indptr[:-1], counts)

    cols: dict[str, Any] = {
        "id": uniques[rows],
        "position": position.astype(np.int32),
        "neighbor": uniques[indices],
    }
    if graph.main is not None:
        cols["main"] = np.asarray(graph.main, dtype=bool)
    if graph.edge_id is not None:
        cols["edge_id"] = np.asarray([str(e) for e in graph.edge_id], dtype=object)

    return pd.DataFrame(cols)


def graph_to_layer(graph: Any) -> pd.DataFrame:
    """Convert a graph, or a ``(to, from)`` pair for mode both, to its layer."""
    if isinstance(graph, tuple):
        parts = [
            _graph_part(g).assign(mode=m)
            for g, m in zip(graph, ("to", "from"), strict=True)
        ]
        return pd.concat(parts, ignore_index=True)

    return _graph_part(graph)


def _as_text(series: pd.Series) -> np.ndarray:
    return series.astype(str).to_numpy(dtype=object)


def _layer_graph(part: pd.DataFrame, mode: str | None) -> Graph:
    # K-2: dense positions by factorize, then argsort, bincount, cumsum.
    n = len(part)
    both = np.concatenate([_as_text(part["id"]), _as_text(part["neighbor"])])
    codes, uniques = pd.factorize(both, sort=True)
    rank = codes[:n].astype(np.int64)
    sort = np.lexsort((part["position"].to_numpy(), rank))

    counts = np.bincount(rank, minlength=len(uniques))
    indptr = np.concatenate([[0], np.cumsum(counts)]).astype(np.int64)
    indices = codes[n:].astype(np.int64)[sort]
    main = part["main"].to_numpy(dtype=bool)[sort] if "main" in part else None
    edge_id = _as_text(part["edge_id"])[sort] if "edge_id" in part else None

    return Graph(indptr, indices, list(uniques), mode, main, edge_id)


def layer_to_graph(layer: pd.DataFrame) -> Graph | tuple[Graph, Graph]:
    """Convert a graph layer to a graph, or the ``(to, from)`` pair if it has ``mode``.

    The node set is the identifiers the layer holds; a terminal with no rows is
    absent, and dense positions follow identifier byte order (S-7: not contract).
    """
    if "mode" in layer.columns:
        return tuple(
            _layer_graph(layer[layer["mode"] == m].drop(columns="mode"), m)
            for m in ("to", "from")
        )  # type: ignore[return-value]

    return _layer_graph(layer, None)


def _unique_starts(starts: Any) -> list[str]:
    if isinstance(starts, str | int | np.integer):
        starts = [starts]
    return list(dict.fromkeys(str(s) for s in starts))


def traversal_to_layer(
    result: Sequence[Sequence[Sequence[Any]]], starts: Any
) -> pd.DataFrame:
    """Convert a traversal (one element per unique start, a list of paths) to a layer."""
    unique = _unique_starts(starts)
    if len(unique) != len(result):
        raise AssertionError(
            f"traversal has {len(result)} elements for {len(unique)} unique starts"
        )

    # One row per path, then one row per visited flowline; empty paths drop out.
    paths = pd.DataFrame({"start": unique, "id": list(result)}).explode("id")
    paths["path"] = paths.groupby(level=0).cumcount()
    visits = paths.explode("id").dropna(subset=["id"])
    visits["order"] = visits.groupby(level=0).cumcount()
    layer = visits[["start", "path", "order", "id"]].reset_index(drop=True)

    return layer.astype(
        {"start": object, "path": np.int32, "order": np.int32, "id": str}
    ).astype({"id": object})


def layer_to_traversal(layer: pd.DataFrame) -> tuple[list[str], list[list[list[str]]]]:
    """Convert a traversal layer to ``(starts, result)``.

    Starts with no visited flowline have no rows and are absent (S-7).
    """
    visits = pd.DataFrame(
        {
            "start": _as_text(layer["start"]),
            "path": layer["path"].to_numpy(np.int64),
            "order": layer["order"].to_numpy(np.int64),
            "id": _as_text(layer["id"]),
        }
    )
    starts = list(pd.unique(visits["start"]))
    by_path = (
        visits.sort_values("order", kind="stable")
        .groupby(["start", "path"], sort=True)["id"]
        .agg(list)
    )
    by_start = by_path.groupby(level="start", sort=False).agg(list)

    return starts, [by_start[s] for s in starts]


def scalar_to_layer(value: Any) -> pd.DataFrame:
    """Convert a scalar return to its one-row, one-column ``value`` layer."""
    return pd.DataFrame({"value": [value]})


def layer_to_scalar(layer: pd.DataFrame) -> Any:
    """Return the value a scalar layer stores."""
    if list(layer.columns) != ["value"] or len(layer) != 1:
        raise AssertionError(
            f"scalar layer must be one row of 'value', got {list(layer.columns)} "
            f"with {len(layer)} rows"
        )
    value = layer["value"].iloc[0]

    return value.item() if isinstance(value, np.generic) else value


def result_to_layer(result: Any, case: Mapping[str, Any], returns: str) -> pd.DataFrame:
    """Convert a return value to its expectation layer by ``returns`` kind."""
    if returns == "frame":
        return frame_to_layer(
            result, columns=case.get("columns"), geometry=case.get("geometry", False)
        )
    if returns == "graph":
        layer = graph_to_layer(result)
    elif returns == "traversal":
        layer = traversal_to_layer(result, (case.get("args") or {})["starts"])
    elif returns == "scalar":
        layer = scalar_to_layer(result)
    else:
        raise ValueError(f"unknown returns kind {returns!r}")
    if case.get("columns"):
        layer = layer[list(case["columns"])]

    return layer


# Comparison (SPEC S-7, D-13, D-14) -----------------------------------------


def column_types(columns: Sequence[str], returns: str = "frame") -> dict[str, str]:
    """Return the vocabulary type of each column that has one."""
    vocab = load_vocab()
    types = {c: vocab[c]["type"] for c in columns if vocab.get(c, {}).get("type")}
    types.update({c: t for c, t in WATERBODY_TYPES.items() if c in columns})
    if returns == "graph":
        types.update({c: t for c, t in GRAPH_TYPES.items() if c in columns})
    elif returns == "traversal":
        types.update({c: t for c, t in TRAVERSAL_TYPES.items() if c in columns})

    return types


def _decimal(value: Any) -> str:
    if isinstance(value, float | np.floating) and float(value).is_integer():
        return str(int(value))

    return str(value)


def _text(series: pd.Series, column: str, how: str) -> pd.Series:
    """Text as object dtype with ``None`` missing (I-13).

    ``how``: ``strict`` fails on a non-``str`` value (I-1), ``convert`` writes a
    number as its decimal string, ``keep`` leaves values as they are.
    """
    s = series.astype(object)
    na = s.isna()
    other = ~na & ~s.map(type).eq(str)
    if how == "strict" and other.any():
        value = s[other].iloc[0]
        raise AssertionError(
            f"column {column!r}: value {value!r} is {type(value).__name__}, "
            "not str (SPEC I-1)"
        )
    if how == "convert" and other.any():
        s = s.where(~other, s[other].map(_decimal))

    return s.where(~na, None)


@functools.cache
def _vocab_names() -> dict[str, str]:
    """Return each vocabulary term and alias, lower case, mapped to its term."""
    names: dict[str, str] = {}
    for term, entry in load_vocab().items():
        names[term.lower()] = term
        for alias in entry.get("aliases", []):
            names.setdefault(alias["name"].lower(), term)

    return names


def hydroloom_name(column: str) -> str:
    """Return the hydroloom name of a column, or the column as given.

    A vocabulary term or alias resolves to its term, ignoring case. A name
    that is an ``aggregate_id`` alias with ``_measure`` appended, the form a
    table input gets back (index_points_to_lines.md Signature), resolves to
    ``aggregate_id_measure``.
    """
    names = _vocab_names()
    key = column.lower()
    if key in names:
        return names[key]
    suffix = "_measure"
    if key.endswith(suffix) and names.get(key[: -len(suffix)]) == "aggregate_id":
        return "aggregate_id_measure"

    return column


def _flag_with_missing(series: pd.Series) -> bool:
    # Python's flag column with a missing value: object, True, False, and None
    # (get_subpath.md Signature, `reversed`).
    if series.dtype != object:
        return False
    values = series.tolist()

    return any(v is None for v in values) and all(
        v is None or isinstance(v, bool | np.bool_) for v in values
    )


def _is_texty(series: pd.Series) -> bool:
    return series.dtype == object or isinstance(series.dtype, pd.StringDtype)


def _cast_integer(actual: pd.Series, dtype: Any) -> pd.Series:
    # S-4 `compare: values`: an integer layer column with no missing value; a
    # cast that would change a value is not made, so the comparison fails.
    # A text column is not cast: text against an integer layer fails.
    if actual.isna().any() or pd.api.types.infer_dtype(actual) == "string":
        return actual
    try:
        cast = actual.astype(dtype)
    except (TypeError, ValueError, OverflowError):
        return actual
    if not (cast.astype(np.float64) == actual.astype(np.float64)).all():
        return actual

    return cast


def _unreadable_code(series: pd.Series) -> bool:
    # A text column of which some present value has no number reading.
    if not _is_texty(series):
        return False
    present = series.dropna()
    numbers = pd.to_numeric(present, errors="coerce")

    return bool(numbers.isna().any())


def _coerce(
    actual: pd.DataFrame,
    expected: pd.DataFrame,
    types: Mapping[str, str],
    *,
    stored_form: bool = False,
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Coerce the expectation to the vocabulary dtypes; text on both sides (S-7).

    ``stored_form`` (S-4 ``compare: values``, a function that types nothing)
    brings the actual frame to the layer's stored form instead of checking
    I-1: every identifier column and every column the layer stores as text
    becomes decimal strings, and an integer column with no missing value
    takes the layer's dtype.
    """
    actual = actual.copy()
    expected = expected.copy()
    for col in expected.columns:
        kind = types.get(col)
        if col == "geometry" or kind == "flag":
            continue
        if kind in TEXT_TYPES:
            expected[col] = _text(expected[col], col, "convert")
            # I-1 binds identifiers; a text column passes through as it arrives
            # (B-2) and is coerced to text like any other vocabulary type (S-7).
            how = "convert" if stored_form or kind == "text" else "strict"
            actual[col] = _text(actual[col], col, how)
        elif kind == "code" and _unreadable_code(expected[col]):
            # A code column holding text with no number reading stays text
            # (I-16: a label column mixed with other text); it is compared as
            # the text it is.
            expected[col] = _text(expected[col], col, "keep")
            actual[col] = _text(actual[col], col, "convert")
        elif kind in INTEGER_TYPES:
            values = expected[col].astype(np.float64)
            outside = ((values < INT32.min) | (values > INT32.max)).any()
            if outside:
                # I-15: a count or code outside the 32-bit range compares as double.
                expected[col] = values
                actual[col] = actual[col].astype(np.float64)
            elif values.isna().any():
                expected[col] = values
            else:
                expected[col] = expected[col].astype(np.int32)
        elif kind in FLOAT_TYPES:
            expected[col] = expected[col].astype(np.float64)
        else:
            if pd.api.types.is_float_dtype(expected[col]) and _flag_with_missing(
                actual[col]
            ):
                # A flag with a missing value is stored as 1.0, 0.0, and NaN.
                actual[col] = (
                    actual[col]
                    .map(lambda v: np.nan if v is None else float(v))
                    .astype(np.float64)
                )
            if _is_texty(expected[col]):
                expected[col] = _text(expected[col], col, "keep")
                if stored_form:
                    actual[col] = _text(actual[col], col, "convert")
            if _is_texty(actual[col]):
                actual[col] = _text(actual[col], col, "keep")
        if stored_form and pd.api.types.is_integer_dtype(expected[col]):
            actual[col] = _cast_integer(actual[col], expected[col].dtype)

    return actual, expected


def _atol(
    col: str, kind: str | None, expected: pd.DataFrame, atol: float | None
) -> float | np.ndarray:
    """Return the D-13 absolute tolerance of a column, per row for a measure."""
    if atol is not None:
        return atol
    unit = load_vocab().get(col, {}).get("unit")
    if kind in {"length", "area"} and unit in ATOL_BY_UNIT:
        return ATOL_BY_UNIT[unit]
    if kind == "measure":
        if "length_km" not in expected.columns:
            raise AssertionError(
                f"column {col!r}: measure tolerance needs length_km, which the "
                "layer does not have (SPEC D-13)"
            )
        # D-13: one meter along the flowline, 100 / length_m percent, per row.
        with np.errstate(divide="ignore"):
            return 100.0 / (expected["length_km"].to_numpy(np.float64) * 1000.0)

    return 0.0


def _assert_close(a: pd.Series, e: pd.Series, col: str, atol: Any, rtol: float) -> None:
    obj = f"column {col!r}"
    if np.ndim(atol) == 0:
        pd.testing.assert_series_equal(
            a, e, check_names=False, check_exact=False, rtol=rtol, atol=atol, obj=obj
        )
        return

    # Per-row atol (D-13 measure): pandas takes a scalar atol only.
    pd.testing.assert_series_equal(a.isna(), e.isna(), check_names=False, obj=obj)
    if a.dtype != e.dtype:
        raise AssertionError(f"{obj}: dtype {a.dtype}, expected {e.dtype}")
    av, ev = a.to_numpy(np.float64), e.to_numpy(np.float64)
    bad = np.abs(av - ev) > atol + rtol * np.abs(ev)
    if bad.any():
        i = int(np.flatnonzero(bad)[0])
        raise AssertionError(
            f"{obj}: {int(bad.sum())} of {len(bad)} rows differ beyond "
            f"tolerance; first at row {i}: {av[i]!r}, expected {ev[i]!r}"
        )


def _frame_sort(expected: pd.DataFrame, key: Sequence[str] | None) -> list[str]:
    """Return the sort columns of an ``order: ignore`` frame.

    ``id`` first (the D-7 sort), then ``key``, then the other non-float columns as
    tie breakers; every non-geometry column only when neither ``id`` nor ``key``
    is there.
    """
    cols = [c for c in expected.columns if c != "geometry"]
    head = ["id"] if "id" in cols else []
    head += [k for k in key or [] if k in cols and k not in head]
    if not head:
        return cols
    rest = [
        c
        for c in cols
        if c not in head and not pd.api.types.is_float_dtype(expected[c])
    ]

    return head + rest


def align_layers(
    actual: pd.DataFrame,
    expected: pd.DataFrame,
    *,
    returns: str = "frame",
    key: Sequence[str] | None = None,
    compare: str = "exact",
    order: str = "exact",
) -> tuple[pd.DataFrame, pd.DataFrame, dict[str, str]]:
    """Return the two layers as ``assert_layer_equal`` compares them.

    The actual columns are put in the expectation's order, both frames get a
    fresh index, both are coerced to the vocabulary dtypes (S-7), and both are
    sorted where the comparison sorts (D-14). The third value is the vocabulary
    type of each column that has one. The caller has checked that the column
    names and the row counts match.
    """
    actual = actual[list(expected.columns)].reset_index(drop=True)
    expected = expected.reset_index(drop=True)
    types = column_types(list(expected.columns), returns)
    actual, expected = _coerce(actual, expected, types, stored_form=compare == "values")

    if returns in {"graph", "traversal"}:
        by = list(key) if key else _frame_sort(expected, None)
    elif order == "ignore":
        by = _frame_sort(expected, key)
    else:
        by = []
    if by:
        actual = actual.sort_values(by, kind="stable").reset_index(drop=True)
        expected = expected.sort_values(by, kind="stable").reset_index(drop=True)
    elif order == "ignore" and list(expected.columns) == ["geometry"]:
        # A layer of geometry alone has no column to sort on (get_node.md
        # Signature): sort both on the geometry's WKB, which equal geometries
        # share.
        actual, expected = (_sort_geometry(f) for f in (actual, expected))

    return actual, expected, types


def _sort_geometry(frame: pd.DataFrame) -> pd.DataFrame:
    keys = gpd.GeoSeries(frame["geometry"]).to_wkb().to_numpy()
    order = np.argsort(keys, kind="stable")

    return frame.iloc[order].reset_index(drop=True)


def _assert_geometry_close(a: pd.Series, e: pd.Series, atol: float) -> None:
    """Assert two geometry columns agree, coordinates within ``atol`` (S-4).

    CRS, geometry type, Z presence, and coordinate count compare exactly; the
    coordinates compare within ``atol`` in the units of the CRS. A missing
    geometry matches only a missing geometry.
    """
    import shapely

    ga, ge = gpd.GeoSeries(a), gpd.GeoSeries(e)
    assert ga.crs == ge.crs, f"geometry CRS {ga.crs}, expected {ge.crs}"
    assert len(ga) == len(ge)
    xa, xe = ga.array, ge.array
    for name, fa, fe in (
        ("type", shapely.get_type_id(xa), shapely.get_type_id(xe)),
        ("Z", shapely.has_z(xa), shapely.has_z(xe)),
        (
            "coordinate count",
            shapely.get_num_coordinates(xa),
            shapely.get_num_coordinates(xe),
        ),
    ):
        bad = np.flatnonzero(fa != fe)
        if len(bad):
            raise AssertionError(
                f"geometry {name} differs at row {int(bad[0])}: "
                f"{fa[bad[0]]!r}, expected {fe[bad[0]]!r}"
            )
    ca = shapely.get_coordinates(xa, include_z=True)
    ce = shapely.get_coordinates(xe, include_z=True)
    diff = np.abs(ca - ce)
    bad = ~((diff <= atol) | (np.isnan(ca) & np.isnan(ce)))
    if bad.any():
        i = int(np.flatnonzero(bad.any(axis=1))[0])
        raise AssertionError(
            f"{int(bad.any(axis=1).sum())} coordinates differ beyond atol {atol}; "
            f"first: {ca[i].tolist()}, expected {ce[i].tolist()}"
        )


def _assert_geometry_area(a: pd.Series, e: pd.Series, atol: float) -> None:
    """Assert two geometry columns agree as point sets (S-4 ``geometry_compare: area``).

    CRS, geometry type, number of parts, and number of holes compare exactly;
    the planar area of each feature's symmetric difference with the stored
    feature is within ``atol``, in the square units of the CRS.
    """
    import shapely

    ga, ge = gpd.GeoSeries(a), gpd.GeoSeries(e)
    assert ga.crs == ge.crs, f"geometry CRS {ga.crs}, expected {ge.crs}"
    assert len(ga) == len(ge)
    xa, xe = ga.array.to_numpy(), ge.array.to_numpy()
    if shapely.is_missing(xa).any() or shapely.is_missing(xe).any():
        raise AssertionError("a geometry is missing")

    def holes(x: Any) -> np.ndarray:
        return np.array(
            [
                sum(
                    len(p.interiors)
                    for p in shapely.get_parts(g)
                    if p.geom_type == "Polygon"
                )
                for g in x
            ]
        )

    for name, fa, fe in (
        ("type", shapely.get_type_id(xa), shapely.get_type_id(xe)),
        ("parts", shapely.get_num_geometries(xa), shapely.get_num_geometries(xe)),
        ("holes", holes(xa), holes(xe)),
    ):
        bad = np.flatnonzero(fa != fe)
        if len(bad):
            raise AssertionError(
                f"geometry {name} differs at row {int(bad[0])}: "
                f"{fa[bad[0]]!r}, expected {fe[bad[0]]!r}"
            )
    area = shapely.area(shapely.symmetric_difference(xa, xe))
    bad = np.flatnonzero(~(area <= atol))
    if len(bad):
        raise AssertionError(
            f"{len(bad)} geometries differ beyond atol {atol} in area; "
            f"first at row {int(bad[0])}: {area[bad[0]]!r}"
        )


def assert_layer_equal(
    actual: pd.DataFrame,
    expected: pd.DataFrame,
    *,
    returns: str = "frame",
    key: Sequence[str] | None = None,
    compare: str = "exact",
    order: str = "exact",
    atol: float | None = None,
    rtol: float | None = None,
    geometry_compare: str | None = None,
) -> None:
    """Assert a result layer equals its expectation layer.

    Columns compare by name (D-14), after coercion to the vocabulary dtypes (S-7).
    ``compare="tolerance"`` applies the D-13 ``atol`` per type, or the case's
    ``atol``, with ``rtol`` 0 unless the case gives one. ``compare="values"``
    brings the actual frame to the layer's stored form in place of the I-1
    strict text check, then compares exactly (S-4). ``geometry_compare="area"``
    compares geometry as point sets within ``atol`` (S-4). Rows are sorted before
    comparison on ``key`` for a graph or traversal layer always, and for a frame
    when ``order="ignore"`` on ``id``, then ``key``, then the other non-float
    columns (all columns where there is neither ``id`` nor ``key``).
    """
    missing = [c for c in expected.columns if c not in actual.columns]
    extra = [c for c in actual.columns if c not in expected.columns]
    if missing or extra:
        raise AssertionError(f"columns missing: {missing}; columns extra: {extra}")
    if len(actual) != len(expected):
        raise AssertionError(f"{len(actual)} rows, expected {len(expected)}")

    actual, expected, types = align_layers(
        actual, expected, returns=returns, key=key, compare=compare, order=order
    )

    tolerance = compare == "tolerance"
    for col in expected.columns:
        a, e = actual[col], expected[col]
        kind = types.get(col)
        if col == "geometry":
            from geopandas.testing import assert_geoseries_equal

            if geometry_compare == "area":
                _assert_geometry_area(a, e, atol or 0.0)
            elif tolerance:
                _assert_geometry_close(a, e, atol or 0.0)
            else:
                assert_geoseries_equal(gpd.GeoSeries(a), gpd.GeoSeries(e))
        elif hydroloom_name(col) in ROUNDED_MEASURES and pd.api.types.is_float_dtype(e):
            places = ROUNDED_MEASURES[hydroloom_name(col)]
            pd.testing.assert_series_equal(
                a.round(places),
                e.round(places),
                check_names=False,
                check_exact=True,
                obj=f"column {col!r}",
            )
        elif tolerance and pd.api.types.is_float_dtype(e):
            _assert_close(a, e, col, _atol(col, kind, expected, atol), rtol or 0.0)
        else:
            pd.testing.assert_series_equal(
                a, e, check_names=False, check_exact=True, obj=f"column {col!r}"
            )


# Fixtures read as text identifiers -----------------------------------------


def identifiers_as_text(frame: pd.DataFrame) -> pd.DataFrame:
    """Return a fixture with each identifier column as decimal strings (I-2).

    A column is an identifier when its hydroloom name, an alias such as NHDPlus
    ``COMID`` included, has the vocabulary type ``id``.
    """
    vocab = load_vocab()
    out = frame.copy()
    for col in out.columns:
        if vocab.get(hydroloom_name(col), {}).get("type") == "id":
            out[col] = _text(out[col], col, "convert")

    return out


def read_case_fixture(case: Mapping[str, Any]) -> pd.DataFrame:
    """Read the fixture of a case as its function takes it (I-2).

    The fixture of a function in ``TEXT_IDENTIFIER_FIXTURES`` has its
    identifier columns as text; every other fixture is read as stored.
    """
    frame = read_fixture(case["fixture"])
    if case["function"] in STORED_GEOMETRY_NAME:
        # The function keeps the geometry column's name (G-14), which the
        # fixture stores as the case's `geometry_name` says; pyogrio reads
        # every geometry column as `geometry`.
        name = pyogrio.read_info(FIXTURES_DIR / case["fixture"])["geometry_name"]
        if name and isinstance(frame, gpd.GeoDataFrame) and name != frame.geometry.name:
            frame = frame.rename_geometry(name)
    if case["function"] in TEXT_IDENTIFIER_FIXTURES:
        return identifiers_as_text(frame)

    return frame


# Conditions (SPEC A-10) ----------------------------------------------------


def remedy_pattern(key: str) -> re.Pattern[str]:
    """Return a pattern matching the Python message of a remedies key.

    The template is ``message_python``, or ``message`` where the entry has no
    Python text; each ``str.format`` placeholder matches any text.
    """
    entry = load_remedies()[key]
    template = entry.get("message_python", entry["message"])
    parts = re.split(r"\{[A-Za-z_][^{}]*\}", template)
    literal = [re.escape(p.replace("{{", "{").replace("}}", "}")) for p in parts]

    return re.compile(".*?".join(literal), re.DOTALL)


def _message(condition: BaseException | Warning) -> str:
    args = getattr(condition, "args", ())
    return args[0] if args and isinstance(args[0], str) else str(condition)


def assert_raises(call: Callable[[], Any], case: Mapping[str, Any]) -> None:
    """Assert a call signals the case's condition with its remedies text (A-10)."""
    key = case.get("raises_key")
    pattern = remedy_pattern(key) if key is not None else None
    if case["raises"] == "error":
        with pytest.raises(Exception) as info:
            call()
        messages = [_message(info.value)]
    else:
        with pytest.warns(Warning) as record:
            call()
        messages = [_message(w.message) for w in record]
    if pattern is not None and not any(pattern.fullmatch(m) for m in messages):
        raise AssertionError(f"no condition matched remedies key {key!r}: {messages}")


# One case ------------------------------------------------------------------


def compare_args(case: Mapping[str, Any], spec: Mapping[str, Any]) -> dict[str, Any]:
    """Return the ``assert_layer_equal`` arguments of a case and its function spec.

    ``atol`` and ``rtol`` are ``None`` where the case does not give them (S-4, D-13).
    """
    return {
        "returns": spec["returns"],
        "key": spec.get("key"),
        "compare": case["compare"],
        "order": case["order"],
        "atol": case.get("atol"),
        "rtol": case.get("rtol"),
        "geometry_compare": case.get("geometry_compare"),
    }


def run_case(case: Mapping[str, Any], manifest: Mapping[str, Any]) -> None:
    """Run one manifest case through the Python package and compare."""
    import hydroloom

    spec = manifest["functions"][case["function"]]
    target = getattr(hydroloom, python_name(case["function"]))
    args = case_args(case)

    if "fixture" in case:
        network = read_case_fixture(case)
        if "prepare" in case:
            prepare = case["prepare"]
            fn = getattr(hydroloom, python_name(prepare["function"]))
            network = fn(network, **prepare_args(prepare))

        def call() -> Any:
            return target(network, **args)

    else:

        def call() -> Any:
            return target(**args) if callable(target) else target

    if "raises" in case:
        assert_raises(call, case)
        return

    result = call()
    if "geometry_name" in case:
        # S-4: neither harness stores the geometry column's name in the layer.
        assert result.geometry.name == case["geometry_name"]

    layer = result_to_layer(result, case, spec["returns"])
    if os.environ.get(WRITE_ENV) == "1" and "python" in case["generator"]:
        write_layer(layer, expected_path(case), case["id"])
        return

    assert_layer_equal(layer, read_expected(case), **compare_args(case, spec))
