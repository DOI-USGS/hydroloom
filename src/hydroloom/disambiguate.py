"""Choose one flowline index per point (SPEC G-9, G-16, D-10).

The candidates are the rows `index_points_to_lines` returns with
``max_matches`` above 1. Reading the tables, normalizing the names, and the
selection are here, above the kernel boundary; the score is the named kernel
`string_score` (K-6).
"""

from __future__ import annotations

import json
import re
import string
from importlib.resources import files
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import _align, _join
from hydroloom._kernels import string as string_kernel
from hydroloom.errors import HydroloomError, msg
from hydroloom.geometry import _TIE_TOL, _text_values
from hydroloom.index_ids import _byte_rank

__all__ = ["disambiguate_indexes"]

# G-16: a name scoring at least this matches; one scoring 1 matches exactly.
_CUTOFF = 0.6

# G-16 step 3: the 32 ASCII punctuation characters become spaces, and the six
# ASCII white-space characters are the only ones collapsed.
_PUNCTUATION = str.maketrans(dict.fromkeys(string.punctuation, " "))
_WHITE_SPACE = re.compile(r"[ \t\n\x0b\x0c\r]+")


def _abbreviations() -> dict[str, str]:
    # Read at each call, so a key added to the file applies (Algorithm step 3).
    resource = files("hydroloom.data").joinpath("abbreviations.json")
    table: dict[str, str] = json.loads(resource.read_text(encoding="utf-8"))[
        "abbreviations"
    ]

    return table


def _normalize(name: Any, table: dict[str, str]) -> str:
    """Return a name normalized as Algorithm step 3 states (G-16)."""
    if not isinstance(name, str):
        return ""
    text = name.lower().translate(_PUNCTUATION)
    text = _WHITE_SPACE.sub(" ", text).strip(" ")
    if not text:
        return ""

    return " ".join(table.get(word, word) for word in text.split(" "))


def _attributes(table: Any) -> pd.DataFrame:
    # The table without its geometry column, if it has one.
    frame = pd.DataFrame(table)
    if isinstance(table, gpd.GeoDataFrame):
        try:
            name = table.geometry.name
        except AttributeError:
            return frame

        return frame.drop(columns=name)

    return frame


def _kind(values: pd.Series) -> str | None:
    """Return ``"number"``, ``"text"``, or ``None`` for a value column (B-2)."""
    dtype = values.dtype
    types = pd.api.types
    if types.is_bool_dtype(dtype):
        return None
    if types.is_integer_dtype(dtype) or types.is_float_dtype(dtype):
        return "number"
    if dtype == object or isinstance(dtype, pd.StringDtype):
        present = values.dropna()
        if all(isinstance(v, str) for v in present):
            return "text"

    return None


def _repeated(keys: list[str | None]) -> list[str]:
    # Each key on more than one row, once, in the order of its second row.
    series = pd.Series(keys, dtype=object)
    twice = series.notna() & series.duplicated()

    return list(dict.fromkeys(series[twice].tolist()))


def _lookup(
    keys: list[str | None], values: pd.Series, wanted: NDArray[np.object_]
) -> pd.Series:
    """Return the value of each wanted key; missing where the key is absent (I-1)."""
    present = np.array([k is not None for k in keys], dtype=bool)
    index = pd.Index(np.asarray(keys, dtype=object)[present], dtype=object)
    table = pd.Series(values.to_numpy()[present], index=index)

    return table.reindex(wanted)


def _inlet_first(
    order: NDArray[np.int64],
    start: NDArray[np.bool_],
    rank: NDArray[np.float64],
    measure: NDArray[np.float64],
) -> NDArray[np.int64]:
    """Apply the boundary rule of Algorithm step 5 (G-9) to the ordered candidates.

    ``start`` marks the first candidate of each run of equal keys before byte
    order. Within a run and one rank, the candidates at the flowline outlet
    (``id_measure`` 0) go immediately after the first candidate at the inlet
    (``id_measure`` 100); every other candidate keeps its place.
    """
    inlet = measure == 100.0
    outlet = measure == 0.0
    if not (inlet.any() and outlet.any()):
        return order

    group = np.cumsum(start) - 1
    n_groups = int(group[-1]) + 1
    has_inlet = np.bincount(group[inlet[order]], minlength=n_groups) > 0
    has_outlet = np.bincount(group[outlet[order]], minlength=n_groups) > 0
    todo = np.flatnonzero(has_inlet & has_outlet)
    if len(todo) == 0:
        return order

    bounds = np.append(np.flatnonzero(start), len(order))
    result: NDArray[np.int64] = order.copy()
    for g in todo.tolist():
        low, high = int(bounds[g]), int(bounds[g + 1])
        members = result[low:high].tolist()
        for r in sorted({rank[m] for m in members}):
            same = [m for m in members if rank[m] == r]
            inlets = [m for m in same if inlet[m]]
            outlets = [m for m in same if outlet[m]]
            if not inlets or not outlets:
                continue
            moved = set(outlets)
            members = [m for m in members if m not in moved]
            at = members.index(inlets[0])
            members[at + 1 : at + 1] = outlets
        result[low:high] = members

    return result


def _disambiguate_indexes_impl(
    indexes: Any, flowpath: Any, hydro_location: Any
) -> pd.DataFrame:
    """Choose one candidate per point (disambiguate_indexes.md Algorithm).

    Checks, the join, the score or the difference, the order of each point's
    candidates, and the first of each.
    """
    frame = pd.DataFrame(indexes)

    # Step 1: names aligned for reading only; the result keeps the caller's.
    columns = list(frame.columns)
    renamed = _align(columns, {}, warn=False)
    aligned = {renamed.get(c, c): c for c in columns}
    missing = [c for c in ("point_id", "id", "offset") if c not in aligned]
    if missing:
        raise HydroloomError(
            msg("disambiguate_indexes_columns_missing", columns=_join(missing))
        )

    flow = _attributes(flowpath)
    point = _attributes(hydro_location)
    short = [
        name
        for name, table in (("flowpath", flow), ("hydro_location", point))
        if table.shape[1] != 2
    ]
    if short:
        raise HydroloomError(
            msg("disambiguate_two_columns", tables=" and ".join(short))
        )

    flow_kind = _kind(flow.iloc[:, 1])
    point_kind = _kind(point.iloc[:, 1])
    if flow_kind is None or flow_kind != point_kind:
        raise HydroloomError(msg("disambiguate_metric_types"))

    read = [aligned[c] for c in ("point_id", "id", "offset")]
    absent = np.flatnonzero(frame[read].isna().any(axis=1).to_numpy()) + 1
    if len(absent):
        raise HydroloomError(
            msg("disambiguate_indexes_value_missing", rows=_join(absent.tolist()))
        )

    flow_keys = _text_values(flow.iloc[:, 0].tolist())
    point_keys = _text_values(point.iloc[:, 0].tolist())
    again = _repeated(flow_keys)
    if again:
        raise HydroloomError(msg("disambiguate_flowpath_id_repeated", ids=_join(again)))
    again = _repeated(point_keys)
    if again:
        raise HydroloomError(
            msg("disambiguate_hydro_location_id_repeated", ids=_join(again))
        )

    n = len(frame)
    if n == 0:
        return frame.reset_index(drop=True)

    # Step 2: the join, identifiers as text (I-1).
    point_id = np.asarray(
        _text_values(frame[aligned["point_id"]].tolist()), dtype=object
    )
    line_id = np.asarray(_text_values(frame[aligned["id"]].tolist()), dtype=object)
    offset = pd.to_numeric(frame[aligned["offset"]]).to_numpy(dtype=np.float64)
    measure = np.full(n, np.nan, dtype=np.float64)
    if "id_measure" in aligned:
        measure = pd.to_numeric(frame[aligned["id_measure"]], errors="coerce").to_numpy(
            dtype=np.float64, na_value=np.nan
        )

    flow_value = _lookup(flow_keys, flow.iloc[:, 1], line_id)
    point_value = _lookup(point_keys, point.iloc[:, 1], point_id)

    # Positions and the byte-order rank of each identifier (D-1).
    point_code = pd.factorize(point_id)[0].astype(np.int64)
    codes, uniques = pd.factorize(line_id)
    byte = _byte_rank(uniques)[codes]

    if flow_kind == "number":
        # By magnitude: a missing value or a NaN difference is not ordered.
        with np.errstate(invalid="ignore"):
            gap = np.abs(
                flow_value.to_numpy(dtype=np.float64, na_value=np.nan)
                - point_value.to_numpy(dtype=np.float64, na_value=np.nan)
            )
        candidate = np.flatnonzero(~np.isnan(gap))
        gap = gap[candidate]
        rank = np.round(offset[candidate] / _TIE_TOL)
        first = point_code[candidate]
        order = np.lexsort((byte[candidate], gap, first)).astype(np.int64)
        key = [first[order], gap[order]]
    else:
        # By name: step 3 normalizes, step 4 scores, a match is first.
        table = _abbreviations()
        a = [_normalize(v, table) for v in flow_value.tolist()]
        b = [_normalize(v, table) for v in point_value.tolist()]
        score = string_kernel.string_score(a, b)
        candidate = np.arange(n, dtype=np.int64)
        rank = np.round(offset / _TIE_TOL)
        # Class 0 is an exact match (s = 1, compared exactly), 1 scores at
        # least the cutoff, 2 the rest (G-16).
        below = np.where(score == 1.0, 0, np.where(score >= _CUTOFF, 1, 2)).astype(
            np.int64
        )
        first = point_code
        order = np.lexsort((byte, rank, below, first)).astype(np.int64)
        key = [first[order], below[order], rank[order]]

    if len(order) == 0:
        return frame.iloc[0:0].reset_index(drop=True)

    # Step 5, the boundary rule: runs of equal keys before byte order.
    start = np.zeros(len(order), dtype=bool)
    start[0] = True
    for column in key:
        start[1:] |= column[1:] != column[:-1]
    order = _inlet_first(order, start, rank, measure[candidate])

    # The first of each point, in indexes row order (step 6).
    owner = first[order]
    head = np.ones(len(order), dtype=bool)
    head[1:] = owner[1:] != owner[:-1]
    kept = np.sort(candidate[order[head]])

    return frame.iloc[kept].reset_index(drop=True)


@doc("disambiguate_indexes")
def disambiguate_indexes(
    indexes: pd.DataFrame, flowpath: pd.DataFrame, hydro_location: pd.DataFrame
) -> pd.DataFrame:
    """Disambiguate indexes.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import disambiguate_indexes
    >>> indexes = pd.DataFrame(
    ...     {"point_id": [1, 1], "COMID": [12, 11], "offset": [30.0, 10.0]}
    ... )
    >>> flowpath = pd.DataFrame(
    ...     {"COMID": [12, 11], "GNIS_NAME": ["Big River", "Mill Creek"]}
    ... )
    >>> hydro_location = pd.DataFrame({"site": [1], "name": ["Big Rv."]})
    >>> disambiguate_indexes(indexes, flowpath, hydro_location).to_dict("list")
    {'point_id': [1], 'COMID': [12], 'offset': [30.0]}
    """
    # No input is a network (pattern none, A-4): no registry entry and no
    # route, and none goes through as_hy.
    return _disambiguate_indexes_impl(indexes, flowpath, hydro_location)
