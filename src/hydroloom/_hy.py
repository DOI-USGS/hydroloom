"""The hy frame layer: vocabulary names and representation checks.

`_as_hy` aligns a frame's column names with the vocabulary and types its
identifier and flag columns (I-2, I-3, I-5, I-12, M-18, G-14); it returns the
rename map as a local value, never as frame state (I-14), and `_hy_reverse`
takes it back. `representation` names the pattern a frame follows (A-2).
`requires` fills the registry `_route` reads to dispatch a public function on
that pattern (A-3, A-17). The naming block, `hy_reverse`, `is_hy`,
`align_names`, `name_definitions`, and `register_names`, renames columns, tests
names and identifier types, lists the vocabulary, and registers aliases,
without typing any value (A-5).
"""

from __future__ import annotations

import functools
import json
import math
import warnings
from collections.abc import Callable, Hashable, Mapping, Sequence
from contextlib import AbstractContextManager
from dataclasses import dataclass
from enum import Enum
from importlib.resources import files
from typing import Any, TypeVar

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    _stack_level,
    msg,
)

F = TypeVar("F", bound=Callable[..., Any])


class Representation(str, Enum):
    """The representation patterns of a network table (A-2)."""

    HY = "hy"
    TOPO = "hy_topo"
    LEVELED = "hy_leveled"
    NODE = "hy_node"
    FLOWNETWORK = "hy_flownetwork"


# Vocabulary ----------------------------------------------------------------


@functools.cache
def _terms() -> dict[str, dict[str, Any]]:
    # Concept entries are not columns (S-2).
    resource = files("hydroloom.data").joinpath("hy_vocab.json")
    terms: dict[str, dict[str, Any]]
    terms = json.loads(resource.read_text(encoding="utf-8"))["terms"]

    return {name: term for name, term in terms.items() if not term.get("concept")}


@functools.cache
def _vocab_alias_map() -> tuple[tuple[str, str], ...]:
    # (alias, hy name) in term order, then alias order (align_names.md).
    return tuple(
        (alias["name"].lower(), name)
        for name, term in _terms().items()
        for alias in term.get("aliases") or []
    )


@functools.cache
def _waterbody_alias_names() -> frozenset[str]:
    # The lowercased names a waterbody table's identifier column may carry: wbid
    # and its waterbody aliases (hy_vocab.json "waterbody_aliases"; RULES B-4).
    # The flowline alias map above does not read this key.
    resource = files("hydroloom.data").joinpath("hy_vocab.json")
    table: dict[str, list[dict[str, str]]]
    table = json.loads(resource.read_text(encoding="utf-8"))["waterbody_aliases"]

    return frozenset(
        {name.lower() for name in table}
        | {alias["name"].lower() for aliases in table.values() for alias in aliases}
    )


# The (alias, hy name) pairs register_names() adds, aliases lowercased, in
# registration order; one list per process (hydroloom_names.md Signature).
_REGISTERED: list[tuple[str, str]] = []


def _alias_map() -> tuple[tuple[str, str], ...]:
    # The vocabulary pairs, then the registered pairs (align_names.md).
    return _vocab_alias_map() + tuple(_REGISTERED)


def _terms_of_type(kind: str) -> tuple[str, ...]:
    return tuple(name for name, term in _terms().items() if term.get("type") == kind)


# Name alignment (hy.md step 2, align_names.md steps 2 to 7) ------------------


def _join(values: Sequence[Any]) -> str:
    return ", ".join(str(v) for v in values)


def _repeated_ids(df: pd.DataFrame) -> list[Any]:
    # The ids on more than one row, each once, in the order of its first row.
    ids = df["id"]
    twice = set(ids[ids.duplicated()])

    return [v for v in pd.unique(ids) if v in twice]


def _align(
    columns: Sequence[Any], forced: Mapping[str, Any], *, warn: bool = True
) -> dict[Any, str]:
    """Return ``{input column: hy name}`` for every column whose name changes.

    ``forced`` maps a hy name to the input column given for it (``id_col``,
    ``toid_col``); that column takes the name ahead of the alias lookup and
    the other candidates for the name keep their input names. ``warn=False``
    leaves the two-alias tie silent.
    """
    terms = _terms()
    lower = {}
    for position, column in enumerate(columns, start=1):
        name = str(column)
        if name == "":
            raise KeyError(msg("column_name_empty", position=position))
        lower[column] = name.lower()

    by_lower: dict[str, list[Any]] = {}
    for column, name in lower.items():
        by_lower.setdefault(name, []).append(column)
    for group in by_lower.values():
        if len(group) > 1:
            raise KeyError(msg("column_name_duplicate", columns=_join(group)))

    for column in forced.values():
        if column not in lower:
            raise KeyError(column)
    forced_columns = set(forced.values())

    # Candidates per hy name, in alias-map order (step 2). An alias with pairs
    # to two or more different hy names keeps only its latest pair (REVIEW_11032026 item 4).
    pairs = _alias_map()
    owners: dict[str, set[str]] = {}
    latest: dict[str, int] = {}
    for position, (alias, name) in enumerate(pairs):
        owners.setdefault(alias, set()).add(name)
        latest[alias] = position
    candidates: dict[str, list[tuple[str, Any]]] = {}
    for position, (alias, name) in enumerate(pairs):
        if len(owners[alias]) > 1 and position != latest[alias]:
            continue
        if name in forced:
            continue
        for column in by_lower.get(alias, []):
            if column not in forced_columns:
                candidates.setdefault(name, []).append((alias, column))

    # permanent_identifier drops out wherever any hy name has several
    # candidates, a column already holding the name counted among them, so a
    # second pass over aligned names gives the first pass's names.
    def count(name: str, found: list[tuple[str, Any]]) -> int:
        holder = name in by_lower and all(a != name for a, _ in found)
        return len(found) + holder

    if any(count(name, found) > 1 for name, found in candidates.items()):
        candidates = {
            name: [(a, c) for a, c in found if a != "permanent_identifier"]
            for name, found in candidates.items()
        }

    # Conflict: a column renames to a hy name another column already has.
    conflicts = [
        (column, name)
        for name, found in candidates.items()
        for alias, column in found
        if alias != name and name in by_lower
    ]
    conflicts += [
        (column, name)
        for name, column in forced.items()
        if name in by_lower and by_lower[name] != [column]
    ]
    if conflicts:
        raise KeyError(
            msg(
                "name_alias_conflict",
                columns=_join([c for c, _ in conflicts]),
                names=_join([n for _, n in conflicts]),
            )
        )

    for name, found in candidates.items():
        if len(found) > 2:
            raise KeyError(
                msg(
                    "name_alias_ambiguous",
                    columns=_join([c for _, c in found]),
                    name=name,
                )
            )

    renamed = {column: name for name, column in forced.items()}
    for name, found in candidates.items():
        if not found:
            continue
        if len(found) == 2 and warn:
            # The later alias in map order wins (step 5).
            warnings.warn(
                msg(
                    "name_alias_duplicate",
                    alias=found[-1][1],
                    aliases=_join([c for _, c in found]),
                ),
                HydroloomWarning,
                stacklevel=_stack_level(),
            )
        renamed[found[-1][1]] = name

    # A column whose lowercased name is a hy name keeps the lowercase form; any
    # other column keeps its input name (step 7).
    names = {}
    for column in columns:
        new = renamed.get(column)
        if new is None and lower[column] in terms:
            new = lower[column]
        if new is not None and new != column:
            names[column] = new

    return names


# Identifier and flag ingest (hy.md step 5, I-2, I-3, M-18) -------------------


def _missing(value: Any) -> bool:
    if value is None or value is pd.NA:
        return True

    return isinstance(value, float | np.floating) and math.isnan(value)


def _identifier_values(values: pd.Series, column: Any) -> list[str | None]:
    """Return each value as its exact decimal string, missing as ``None`` (I-2).

    A string passes unchanged. A column mixing strings and numbers raises
    ``TypeError`` (I-3); a float with a fractional part or an infinite float
    raises, naming the input column and the 1-based rows (D3-07, I2-3).
    Integer and float columns convert without a per-value loop.
    """
    dtype = values.dtype
    types = pd.api.types
    if types.is_integer_dtype(dtype):
        missing = values.isna().to_numpy()
        text = np.full(len(values), None, dtype=object)
        text[~missing] = values[~missing].astype(str).to_numpy()
        out_text: list[str | None] = text.tolist()
        return out_text
    if types.is_float_dtype(dtype):
        return _float_identifiers(values, column)

    items = values.tolist()
    out: list[str | None] = []
    text_rows, number_rows, fraction_rows, infinite_rows = [], [], [], []
    for row, value in enumerate(items, start=1):
        if _missing(value):
            out.append(None)
        elif isinstance(value, str):
            text_rows.append(row)
            out.append(value)
        else:
            number_rows.append(row)
            is_float = isinstance(value, float | np.floating)
            if is_float and math.isinf(value):
                infinite_rows.append(row)
                out.append(None)
            elif is_float and not float(value).is_integer():
                fraction_rows.append(row)
                out.append(None)
            else:
                out.append(str(int(value)))

    if text_rows and number_rows:
        first = min(text_rows[0], number_rows[0])
        other = number_rows if first == text_rows[0] else text_rows
        raise TypeError(msg("identifier_mixed_type", column=column, rows=_join(other)))
    if fraction_rows:
        raise HydroloomError(
            msg("identifier_not_whole", column=column, rows=_join(fraction_rows))
        )
    if infinite_rows:
        raise HydroloomError(
            msg("identifier_not_finite", column=column, rows=_join(infinite_rows))
        )

    return out


def _float_identifiers(values: pd.Series, column: Any) -> list[str | None]:
    # Vectorized I-2 ingest of a float column; NaN is missing.
    number = values.to_numpy(dtype=np.float64, na_value=np.nan)
    missing = np.isnan(number)
    infinite = np.isinf(number)
    finite = ~missing & ~infinite
    fraction = np.zeros(len(number), dtype=bool)
    fraction[finite] = np.mod(number[finite], 1) != 0
    if fraction.any():
        rows = np.flatnonzero(fraction) + 1
        raise HydroloomError(
            msg("identifier_not_whole", column=column, rows=_join(rows.tolist()))
        )
    if infinite.any():
        rows = np.flatnonzero(infinite) + 1
        raise HydroloomError(
            msg("identifier_not_finite", column=column, rows=_join(rows.tolist()))
        )

    whole = number[~missing]
    text = np.full(len(number), None, dtype=object)
    if np.all(np.abs(whole) < 2.0**63):
        text[~missing] = whole.astype(np.int64).astype(str).tolist()
    else:
        # Beyond int64, Python int gives the exact decimal string.
        text[~missing] = [str(int(v)) for v in whole]
    out: list[str | None] = text.tolist()

    return out


def _not_flag(number: NDArray[np.float64]) -> NDArray[np.bool_]:
    """Mark the values that are missing or not 0 or 1 (RULES B-1)."""
    bad: NDArray[np.bool_] = np.isnan(number) | ((number != 0) & (number != 1))

    return bad


def _flag_values(values: pd.Series, column: Any, ids: pd.Series) -> pd.Series:
    """Return a 0/1 or boolean flag column as plain ``bool`` (M-18).

    A flag is true or false on every row: a missing value or a value other
    than 0, 1, True, False raises ``flag_value_not_binary`` naming the rows
    (RULES B-1). A column of another type is returned as it arrives.
    """
    dtype = values.dtype
    types = pd.api.types
    if dtype == bool:
        return values
    readable = (
        types.is_integer_dtype(dtype)
        or types.is_float_dtype(dtype)
        or types.is_bool_dtype(dtype)
    )
    if not readable:
        return values

    number = values.to_numpy(dtype=np.float64, na_value=np.nan)
    bad = _not_flag(number)
    if bad.any():
        raise HydroloomError(
            msg(
                "flag_value_not_binary",
                column=column,
                rows=_join(ids[bad].tolist()),
            )
        )

    return pd.Series(number == 1, index=values.index)


def _code_values(values: pd.Series, labels: Mapping[str, str]) -> pd.Series:
    """Read the labels of a code column as their codes (SPEC I-16).

    ``labels`` is the vocabulary's ``values`` map, code to label. A text value
    equal to a label, exactly as written, is that label's code. A column whose
    every present value is a label becomes an integer column, ``float64`` with
    ``NaN`` where a value is missing; a column that also holds other text keeps
    it, each label replaced by its code's decimal text. A column with no label,
    a number column included, is returned as it arrives. No error is raised.
    """
    dtype = values.dtype
    types = pd.api.types
    if not (
        dtype == object
        or isinstance(dtype, pd.StringDtype)
        or isinstance(dtype, pd.CategoricalDtype)
    ):
        return values
    if types.is_numeric_dtype(dtype) or types.is_bool_dtype(dtype):
        return values

    code_of = {label: code for code, label in labels.items()}
    items = values.astype(object)
    present = ~items.isna()
    is_label = items.map(lambda v: isinstance(v, str) and v in code_of).to_numpy(
        dtype=bool
    )
    if not is_label.any():
        return values

    if bool((is_label | ~present.to_numpy()).all()):
        number = items.map(lambda v: float(code_of[v]) if v in code_of else np.nan)
        if bool(present.all()):
            return pd.Series(
                number.to_numpy(dtype=np.float64).astype(np.int32),
                index=values.index,
            )

        return pd.Series(number.to_numpy(dtype=np.float64), index=values.index)

    text = items.where(~is_label, items.map(lambda v: code_of.get(v)))

    return pd.Series(text.to_numpy(dtype=object), index=values.index, dtype=object)


def _true(values: pd.Series) -> NDArray[np.bool_]:
    return np.asarray(values.eq(True).fillna(False), dtype=bool)


def _geometry_name(network: pd.DataFrame) -> Hashable | None:
    if isinstance(network, gpd.GeoDataFrame):
        name: Hashable = network.geometry.name
        return name

    return None


def _align_frame(
    network: pd.DataFrame, forced: Mapping[str, Any]
) -> tuple[pd.DataFrame, dict[Any, str], Hashable | None]:
    """Align names and type ``id`` (hy.md steps 1, 2, 4, 5 on ``id``).

    Returns the attribute table with its index reset, the rename map, and the
    name of the geometry set aside (None for a plain frame). This is all
    `representation` checks (hy_network_type.md Algorithm step 1).
    """
    geometry = _geometry_name(network)
    attrs = pd.DataFrame(network, copy=True)
    if geometry is not None:
        attrs = attrs.drop(columns=geometry)

    names = _align(list(attrs.columns), forced)
    attrs = attrs.rename(columns=names).reset_index(drop=True)
    if "id" not in attrs.columns:
        raise RepresentationError(msg("no_id_column"))

    column = next((c for c, hy in names.items() if hy == "id"), "id")
    rows = np.flatnonzero(attrs["id"].isna().to_numpy()) + 1
    values = _identifier_values(attrs["id"], column)
    if rows.size:
        # B-1: after the fractional, infinite, and mixed-type checks (step 5).
        raise HydroloomError(
            msg("id_missing", column=column, rows=_join(rows.tolist()))
        )
    attrs["id"] = pd.Series(values, index=attrs.index)

    return attrs, names, geometry


def _as_hy(
    network: pd.DataFrame,
    *,
    id_col: Hashable | None = None,
    toid_col: Hashable | None = None,
    check_pairs: bool = True,
) -> tuple[pd.DataFrame, dict[Any, str]]:
    """Align names and ingest types; return the frame and the rename map.

    The map is ``{input column: hy name}`` for every column whose name
    changed, the value `_hy_reverse` takes back (A-17, I-14).
    ``check_pairs=False`` skips the repeated (id, toid) raise (S-6), for
    `check_hy_graph`, which lists those pairs (D3-166).
    """
    forced = {
        name: column
        for name, column in (("id", id_col), ("toid", toid_col))
        if column is not None
    }
    attrs, names, geometry = _align_frame(network, forced)

    inverse = {hy: column for column, hy in names.items()}
    for term in _terms_of_type("id"):
        if term in attrs.columns and term != "id":
            values = _identifier_values(attrs[term], inverse.get(term, term))
            if term == "toid":
                # I-5: a missing toid is the reserved outlet value.
                values = ["" if v is None else v for v in values]
            attrs[term] = pd.Series(values, index=attrs.index)

    for term in _terms_of_type("flag"):
        if term in attrs.columns:
            attrs[term] = _flag_values(
                attrs[term], inverse.get(term, term), attrs["id"]
            )

    # I-16: the labels of a code column are read as their codes, after the
    # flag ingest.
    for term, entry in _terms().items():
        if (
            entry.get("type") == "code"
            and entry.get("values")
            and term in attrs.columns
        ):
            attrs[term] = _code_values(attrs[term], entry["values"])

    if "toid" in attrs.columns:
        repeated = attrs.duplicated(["id", "toid"], keep=False)
        if check_pairs and repeated.any():
            rows = pd.unique(attrs.loc[repeated, "id"]).tolist()
            raise HydroloomError(msg("id_toid_pair_repeated", rows=_join(rows)))

        main = {"upmain", "downmain"} <= set(attrs.columns)
        if main and not attrs["id"].is_unique:
            # Each value once, in the order of its first row in the input.
            down = attrs.loc[_true(attrs["downmain"]), "id"]
            if down.duplicated().any():
                twice = set(down[down.duplicated()])
                rows = [v for v in pd.unique(attrs["id"]) if v in twice]
                raise HydroloomError(
                    msg("flownetwork_multiple_downmain", rows=_join(rows))
                )
            up = attrs.loc[_true(attrs["upmain"]), "toid"]
            if up.duplicated().any():
                twice = set(up[up.duplicated()])
                rows = [v for v in pd.unique(attrs["toid"]) if v in twice]
                raise HydroloomError(
                    msg("flownetwork_multiple_upmain", rows=_join(rows))
                )

    if geometry is None:
        return attrs, names

    # G-14: the active geometry column keeps its name and goes last.
    attrs[geometry] = network.geometry.array

    return gpd.GeoDataFrame(attrs, geometry=geometry), names


def _hy_reverse(out: pd.DataFrame, names: Mapping[Any, str]) -> pd.DataFrame:
    """Give the columns `_as_hy` renamed their input names back (I-14).

    A column `_as_hy` did not rename, such as one a function added, keeps its
    name.
    """
    inverse = {hy: column for column, hy in names.items()}

    return out.rename(columns={c: inverse[c] for c in out.columns if c in inverse})


# Representation and routing (A-2, A-3, A-17) ---------------------------------


def _classify(df: pd.DataFrame) -> Representation:
    """Return the pattern of an aligned frame; first match wins (hy.md step 9)."""
    columns = set(df.columns)
    if {"id", "toid"} <= columns:
        if not df["id"].is_unique:
            return Representation.FLOWNETWORK
        if {"topo_sort", "levelpath", "levelpath_outlet_id"} <= columns:
            return Representation.LEVELED
        return Representation.TOPO
    if {"id", "fromnode", "tonode"} <= columns and df["id"].is_unique:
        return Representation.NODE

    return Representation.HY


@dataclass(frozen=True)
class _Requirement:
    needs: tuple[Representation, ...]
    convert: Mapping[Representation, Callable[..., Any]]
    # Columns the function needs beyond its pattern's (A-4 `requires.columns`).
    columns: tuple[str, ...]
    # The remedies key `_route` raises; None when the function takes any table.
    key: str | None
    # Pattern -> name of the call `capabilities()` names to reach a needed
    # pattern (A-4 `requires.via`). A name only; `convert` holds the callable.
    via: Mapping[Representation, str]


# Public function name -> what it needs; filled by `requires` (A-3).
_REGISTRY: dict[str, _Requirement] = {}

# The remedies key raised when the first need is not met. A first need with no
# entry here fails at registration, on import, not on a user's call.
_NEEDS_KEY = {Representation.TOPO: "needs_topo", Representation.NODE: "needs_node"}

# A-3: a pattern that also satisfies a broader one, and that broader pattern.
_SATISFIES_ALSO = {Representation.LEVELED: Representation.TOPO}


def requires(
    *needs: Representation,
    convert: Mapping[Representation, Callable[..., Any]] | None = None,
    columns: Sequence[str] = (),
    via: Mapping[Representation, str] | None = None,
) -> Callable[[F], F]:
    """Register the patterns a public function needs (A-3).

    No ``needs`` means the function takes any table. ``convert`` maps a
    pattern to the call that turns it into one the function needs.
    ``columns`` lists the columns needed beyond the pattern's (A-4). ``via``
    maps a pattern to the name of the call `capabilities()` reports for it
    (A-4); it is stored as given and need not match ``convert``. A first
    need with no guidance key in `_NEEDS_KEY` raises ``KeyError`` here.
    """
    key = _NEEDS_KEY[needs[0]] if needs else None
    entry = _Requirement(
        tuple(needs), dict(convert or {}), tuple(columns), key, dict(via or {})
    )

    def register(fn: F) -> F:
        _REGISTRY[fn.__name__] = entry

        return fn

    return register


def _route(
    df: pd.DataFrame,
    fn: Callable[..., Any],
    native: Mapping[Representation, Callable[..., Any]],
    **kw: Any,
) -> Any:
    """Call the body of ``fn`` for the pattern of ``df`` (A-3).

    Applies the registered conversion first; a leveled frame takes the topo
    body when it has none of its own; a function with no needs takes the
    ``hy`` body for a pattern with no body of its own, since every frame
    `_as_hy` returns is a hy frame; any other pattern with no body raises
    `RepresentationError`.
    """
    entry = _REGISTRY[fn.__name__]
    current = _classify(df)
    if current in entry.convert:
        df = entry.convert[current](df)
        current = _classify(df)
    label = current
    if label in _SATISFIES_ALSO and label not in native:
        label = _SATISFIES_ALSO[label]
    if entry.key is None and label not in native:
        label = Representation.HY
    if entry.key is not None and (label not in entry.needs or label not in native):
        columns = set(df.columns)
        if (
            label is Representation.FLOWNETWORK
            and Representation.TOPO in entry.needs
            and Representation.FLOWNETWORK not in entry.needs
        ):
            # One downstream flowline per flowline: a flownetwork gives some
            # flowlines more than one toid.
            rows = _join(_repeated_ids(df))
            raise RepresentationError(
                msg("needs_one_toid", function=fn.__name__, rows=rows)
            )
        if (
            entry.key == "needs_node"
            and label is Representation.HY
            and {"fromnode", "tonode"} <= columns
            and "toid" not in columns
        ):
            # Nodes without toid, and an id on more than one row.
            raise RepresentationError(
                msg(
                    "node_rows_repeated",
                    function=fn.__name__,
                    rows=_join(_repeated_ids(df)),
                )
            )
        raise RepresentationError(msg(entry.key, function=fn.__name__))

    return native[label](df, **kw)


# Public functions -----------------------------------------------------------


@requires()
@doc("hy")
def as_hy(
    network: pd.DataFrame,
    *,
    id_col: Hashable | None = None,
    toid_col: Hashable | None = None,
) -> pd.DataFrame:
    """Align a table with hydroloom names and types.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import as_hy
    >>> net = as_hy(pd.DataFrame({"COMID": [1, 2], "ToCOMID": [2, None]}))
    >>> net.columns.tolist()
    ['id', 'toid']
    >>> net["toid"].tolist()
    ['2', '']
    """
    return _as_hy(network, id_col=id_col, toid_col=toid_col)[0]


@requires()
@doc("hy_network_type")
def representation(network: pd.DataFrame) -> str:
    """Name the representation pattern of a network.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import representation
    >>> representation(pd.DataFrame({"id": [1, 2], "toid": [2, None]}))
    'hy_topo'
    """
    df, _, _ = _align_frame(network, {})

    return _classify(df).value


def _is_dendritic_impl(net: pd.DataFrame, *, validate_data: bool) -> bool:
    """Apply the three tests of is_dendritic.md Definition to an aligned frame."""
    # Rule 1: a divergence of 2; a missing value is ignored (Edge cases).
    if "divergence" in net.columns:
        divergence = pd.to_numeric(net["divergence"], errors="coerce")
        if divergence.eq(2).any():
            return False

    # Rule 2: a repeated id beside toid, the flownetwork pattern (I-6).
    if validate_data and _classify(net) is Representation.FLOWNETWORK:
        return False

    # Rule 3: no divergence value is 2 (rule 1 has returned), and two flowlines
    # leave one fromnode. A missing fromnode is no node; a flowline repeated
    # from one node counts once.
    if validate_data and {"fromnode", "tonode"} <= set(net.columns):
        pairs = net[["id", "fromnode"]].drop_duplicates()
        if pairs["fromnode"].dropna().duplicated().any():
            return False

    return True


@requires()
@doc("is_dendritic")
def is_dendritic(network: pd.DataFrame, *, validate_data: bool = True) -> bool:
    """Test whether a network has no divergences.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import is_dendritic
    >>> net = pd.DataFrame({"id": [1, 1, 2, 3, 4], "toid": [2, 3, 4, 4, 0]})
    >>> is_dendritic(net)
    False
    >>> is_dendritic(net, validate_data=False)
    True
    """
    # An argument check, as in make_index_ids: it runs before alignment and
    # whether or not a divergence of 2 would end the test early.
    if not isinstance(validate_data, bool):
        raise HydroloomError(msg("validate_data_not_bool", value=repr(validate_data)))

    df, _ = _as_hy(network)
    native = {Representation.HY: _is_dendritic_impl}
    result: bool = _route(df, is_dendritic, native, validate_data=validate_data)

    return result


def _capability_input(network: Any) -> tuple[Representation | None, set[str]]:
    """Return the pattern of ``network`` and the hy column names it holds.

    The pattern is None for anything not a table and wherever reading the
    table's pattern fails, a table with no ``id`` included (D3-167): the
    caller never raises (Preconditions, B-1). ``geom`` stands for an active
    geometry column (G-14).
    """
    if not isinstance(network, pd.DataFrame):
        return None, set()
    try:
        geometry = _geometry_name(network)
    except Exception:
        # A GeoDataFrame with no active geometry.
        geometry = None
    present = {"geom"} if geometry is not None else set()

    try:
        attrs, _, _ = _align_frame(network, {})
        current = _classify(attrs)
    except Exception:
        columns = [c for c in network.columns if c != geometry]
        try:
            names = _align(columns, {}, warn=False)
        except Exception:
            names = {}
        return None, present | {str(names.get(c, c)) for c in columns}

    return current, present | {str(c) for c in attrs.columns}


def _satisfies(current: Representation | None, pattern: Representation) -> bool:
    if current is None:
        return False

    return current is pattern or _SATISFIES_ALSO.get(current) is pattern


@requires()
@doc("hy_capabilities")
def capabilities(network: Any) -> pd.DataFrame:
    """Report which hydroloom functions a network can be passed to.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import capabilities
    >>> node = pd.DataFrame({"id": [1, 2], "fromnode": [1, 2], "tonode": [2, 3]})
    >>> caps = capabilities(node)
    >>> caps.columns.tolist()
    ['function', 'available', 'via']
    >>> row = caps.set_index("function").loc["sort_network"]
    >>> bool(row["available"]), row["via"]
    (False, 'add_toids')
    """
    current, present = _capability_input(network)

    # One row per registry entry, by function name: the registry fills in
    # module import order, which does not fix the row order (A-4).
    functions = sorted(_REGISTRY)
    available, via = [], []
    for name in functions:
        entry = _REGISTRY[name]
        shape = not entry.needs or any(_satisfies(current, n) for n in entry.needs)
        direct = shape and all(c in present for c in entry.columns)
        route = next(
            (call for key, call in entry.via.items() if _satisfies(current, key)), ""
        )
        available.append(direct)
        via.append("" if direct else route)

    return pd.DataFrame(
        {
            "function": pd.Series(functions, dtype=object),
            "available": pd.Series(available, dtype=bool),
            "via": pd.Series(via, dtype=object),
        }
    )


# Naming block (A-5, A-16, I-14) ------------------------------------------------

# The S-2 alias sources, the `source` enum of hy_vocab.schema.json; a source may
# tag no alias (hydrofabric at vocabulary 1.0.0).
_SOURCES = ("nhdplus", "nhdplushr", "3dhp", "hydrofabric")

# The identifier columns is_hy reads (is.hy.md Definition condition 2).
_NETWORK_IDS = ("id", "toid", "fromnode", "tonode")


@functools.cache
def _source_names(source: str) -> dict[str, str]:
    # hy name -> its alias tagged `source`, lowercase (hy_reverse.md Edge cases).
    return {
        name: alias["name"].lower()
        for name, term in _terms().items()
        for alias in term.get("aliases") or []
        if alias.get("source") == source and alias["name"].lower() != name
    }


@requires()
@doc("hy_reverse")
def hy_reverse(network: pd.DataFrame, *, source: str | None = None) -> pd.DataFrame:
    """Reverse hy to original names.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import as_hy, hy_reverse
    >>> net = as_hy(pd.DataFrame({"COMID": [1, 2], "ToCOMID": [2, None]}))
    >>> hy_reverse(net, source="nhdplus").columns.tolist()
    ['comid', 'tocomid']
    >>> hy_reverse(net).columns.tolist()
    ['id', 'toid']
    """
    if source is None:
        # The latest registered alias of each hy name (hy_reverse.md tie rules);
        # an identity entry restores the name itself, an empty alias nothing.
        inverse = {name: alias for alias, name in _REGISTERED if alias}
    elif source not in _SOURCES:
        raise KeyError(msg("unknown_alias_source", source=source))
    else:
        inverse = _source_names(source)

    names = {c: inverse[c] for c in network.columns if c in inverse}
    kept = {str(c).lower(): c for c in network.columns if c not in names}
    for alias in names.values():
        if alias in kept:
            raise KeyError(
                msg("column_name_duplicate", columns=_join([kept[alias], alias]))
            )

    return network.rename(columns=names)


class _Registration(AbstractContextManager[None]):
    """The handle `register_names` returns; leaving ``with`` restores the registry."""

    def __init__(self, before: list[tuple[str, str]]) -> None:
        self._before = before

    def __enter__(self) -> None:
        return None

    def __exit__(self, *exc: object) -> None:
        _REGISTERED[:] = self._before


@doc("hydroloom_names", mapping="x", replace="clear")
def register_names(
    mapping: Mapping[str, str], *, replace: bool = False
) -> AbstractContextManager[None]:
    """Register column names as aliases of hydroloom names.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import align_names, register_names
    >>> net = pd.DataFrame({"FlowlineID": [1, 2], "Next_ID": [2, 0]})
    >>> with register_names({"FlowlineID": "id", "Next_ID": "toid"}):
    ...     align_names(net).columns.tolist()
    ['id', 'toid']
    >>> align_names(net).columns.tolist()
    ['FlowlineID', 'Next_ID']
    """
    terms = _terms()
    unknown = [
        f"{alias} = {value}"
        for alias, value in mapping.items()
        if not isinstance(value, str) or value not in terms
    ]
    if unknown:
        raise KeyError(msg("register_name_unknown", names=_join(unknown)))
    clash = [
        f"{alias} = {value}"
        for alias, value in mapping.items()
        if alias.lower() in terms and alias.lower() != value
    ]
    if clash:
        raise KeyError(msg("register_alias_is_name", names=_join(clash)))

    before = list(_REGISTERED)
    if replace:
        _REGISTERED.clear()
    _REGISTERED.extend((alias.lower(), value) for alias, value in mapping.items())

    return _Registration(before)


def _is_text_column(values: pd.Series, *, missing: bool) -> bool:
    # A string column: object or string dtype, every present value a str.
    dtype = values.dtype
    if not (dtype == object or isinstance(dtype, pd.StringDtype)):
        return False
    present = values.dropna()
    if not missing and len(present) < len(values):
        return False

    return pd.api.types.infer_dtype(present, skipna=True) in {"string", "empty"}


@requires()
@doc("is.hy")
def is_hy(network: Any) -> bool:
    """Test whether a table is in hydroloom names and identifier types.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import as_hy, is_hy
    >>> net = pd.DataFrame({"COMID": [1, 2], "ToCOMID": [2, None]})
    >>> is_hy(net)
    False
    >>> is_hy(as_hy(net))
    True
    """
    if not isinstance(network, pd.DataFrame) or not network.columns.is_unique:
        return False
    try:
        geometry = _geometry_name(network)
    except AttributeError:
        # A GeoDataFrame with no active geometry, which as_hy cannot read.
        return False
    columns = [c for c in network.columns if c != geometry]

    # A name as_hy would change, or a name problem it would raise on.
    try:
        if _align(columns, {}, warn=False):
            return False
    except KeyError:
        return False
    if "id" not in columns:
        return False

    # A missing id raises in as_hy; a missing toid, fromnode, or tonode does not.
    return all(
        _is_text_column(network[c], missing=c != "id")
        for c in _NETWORK_IDS
        if c in columns
    )


@requires()
@doc("align_names")
def align_names(network: pd.DataFrame) -> pd.DataFrame:
    """Align names to hydroloom convention.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import align_names
    >>> net = pd.DataFrame(
    ...     {"COMID": [101, 102], "ToCOMID": [102.0, None], "Notes": ["a", "b"]}
    ... )
    >>> out = align_names(net)
    >>> out.columns.tolist()
    ['id', 'toid', 'Notes']
    >>> out["id"].tolist()
    [101, 102]
    """
    geometry = _geometry_name(network)
    columns = [c for c in network.columns if c != geometry]

    return network.rename(columns=_align(columns, {}))


@doc("hydroloom_name_definitions")
def name_definitions() -> pd.DataFrame:
    """Hydroloom name definitions.

    Examples
    --------
    >>> from hydroloom import name_definitions
    >>> defs = name_definitions()
    >>> defs.columns.tolist()
    ['name', 'definition']
    >>> defs["name"].head(3).tolist()
    ['id', 'toid', 'fromnode']
    """
    terms = _terms()

    return pd.DataFrame(
        {
            "name": list(terms),
            "definition": [term["definition"] for term in terms.values()],
        }
    )
