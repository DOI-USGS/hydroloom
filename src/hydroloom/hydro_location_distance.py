"""Hydro locations on aggregate flowpaths (SPEC G-9, I-1, I-11, D-14)."""

from __future__ import annotations

import warnings
from dataclasses import dataclass
from typing import Any

import numpy as np
import pandas as pd  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _align,
    _as_hy,
    _geometry_name,
    _hy_reverse,
    _identifier_values,
    _join,
    _route,
    requires,
)
from hydroloom._kernels.axis import chain_axis
from hydroloom._kernels.nearest import nearest_in_group
from hydroloom._kernels.placement import place_on_axis
from hydroloom.errors import HydroloomError, HydroloomWarning, _stack_level, msg
from hydroloom.measures import _TOLERANCE
from hydroloom.network import _first_rows, _numbers, _put_column

__all__ = [
    "add_hydro_location_distance",
    "get_confluences",
    "index_hydro_location_distance",
]


@dataclass(frozen=True)
class _Axis:
    """The aggregate flowpath axis of a network (get_confluences.md Definition).

    Every array has one element per row of the table. ``codes`` numbers each
    aggregate flowpath in the order of its first row, -1 for a flowline with
    no ``aggregate_id``; ``link`` is the position of the next flowline down the
    aggregate flowpath, -1 for its bottom flowline and for a flowline on none;
    ``rank`` counts flowlines up from the bottom (0 at the bottom, -1 off the
    axis); ``from_km`` and ``to_km`` are the distances along the aggregate
    flowpath to the downstream and upstream end of the flowline, NaN off it.
    """

    agg: NDArray[np.object_]
    codes: NDArray[np.int64]
    link: NDArray[np.int64]
    rank: NDArray[np.int64]
    from_km: NDArray[np.float64]
    to_km: NDArray[np.float64]


def _text(values: pd.Series) -> NDArray[np.object_]:
    # Identifiers are text after `_as_hy`; a missing value is None.
    out: NDArray[np.object_] = np.array(values.to_numpy(dtype=object), dtype=object)
    out[pd.isna(out)] = None

    return out


def _floats(values: pd.Series) -> NDArray[np.float64]:
    # Strict: a value that is not a number raises. Only `get_subpath` reads
    # through this now; the functions of this module read `_numbers`.
    out: NDArray[np.float64] = pd.to_numeric(values).to_numpy(
        dtype=np.float64, na_value=np.nan
    )

    return out


def _not_number(values: pd.Series) -> NDArray[np.bool_]:
    # A value that is present and has no numeric reading, such as "minor". A
    # text that reads as a decimal number, "2" or "50", is that number
    # (`_numbers`); a missing value is not text.
    present = values.notna().to_numpy(dtype=bool)
    read = pd.to_numeric(values, errors="coerce").notna().to_numpy(dtype=bool)

    text: NDArray[np.bool_] = present & ~read

    return text


def _stop_on_text(
    values: pd.Series,
    ids: NDArray[np.object_],
    *,
    key: str = "hydro_location_distance_number_invalid",
    **placeholders: str,
) -> None:
    # A table value that is not a number stops the call with ``key``, naming
    # the rows by the identifier each carries, each once, in row order
    # (`_first_rows`); a row with no identifier is not named and is left to
    # the missing-value stop.
    text = _not_number(values) & pd.notna(ids)
    if text.any():
        rows = _join(_first_rows(pd.DataFrame({"id": ids}), text))
        raise HydroloomError(msg(key, rows=rows, **placeholders))


def _topo_links(net: pd.DataFrame, agg: NDArray[np.object_]) -> NDArray[np.int64]:
    # hy_topo: f's toid, where that is an id in the table carrying f's
    # aggregate_id; otherwise f has no link.
    n = len(net)
    target = pd.Index(net["id"]).get_indexer(net["toid"]).astype(np.int64)
    link = np.full(n, -1, dtype=np.int64)
    found = np.flatnonzero((target >= 0) & (agg != None))  # noqa: E711
    same = agg[target[found]] == agg[found]
    link[found[same]] = target[found[same]]

    return link


def _node_links(
    net: pd.DataFrame, agg: NDArray[np.object_]
) -> tuple[NDArray[np.int64], NDArray[np.bool_]]:
    # hy_node: the flowline g carrying f's aggregate_id whose fromnode is f's
    # tonode; a missing node links nothing. The second result marks the
    # flowlines with more than one such g.
    n = len(net)
    from_node = _text(net["fromnode"])
    to_node = _text(net["tonode"])
    has = agg != None  # noqa: E711
    down = np.flatnonzero(has & (to_node != None))  # noqa: E711
    start = np.flatnonzero(has & (from_node != None))  # noqa: E711
    left = pd.DataFrame({"f": down, "agg": agg[down], "node": to_node[down]})
    right = pd.DataFrame({"g": start, "agg": agg[start], "node": from_node[start]})
    joined = left.merge(right, on=["agg", "node"], how="inner")

    link = np.full(n, -1, dtype=np.int64)
    first = joined.drop_duplicates("f")
    link[first["f"].to_numpy(dtype=np.int64)] = first["g"].to_numpy(dtype=np.int64)
    split = np.bincount(joined["f"].to_numpy(dtype=np.int64), minlength=n) > 1

    return link, split


def _aggregate_flowpath_axis(net: pd.DataFrame, fun: str, *, node: bool) -> _Axis:
    """Build the aggregate flowpath axis, or stop (get_confluences.md Definition).

    ``net`` is a ``hy_topo`` frame, or a ``hy_node`` frame where ``node`` is
    true; ``fun`` is the name of the public function, for the messages. Four
    functions build the axis, so the checks of the Preconditions that belong to
    it are here: the columns, a missing ``length_km`` on a flowline with an
    ``aggregate_id``, an infinite or negative ``length_km`` on one, and an
    aggregate flowpath that is not one chain.
    """
    if "aggregate_id" not in net.columns:
        raise HydroloomError(
            msg("aggregate_flowpath_aggregate_id_required", function=fun)
        )
    if "length_km" not in net.columns:
        raise HydroloomError(msg("aggregate_flowpath_length_required", function=fun))

    n = len(net)
    agg = _text(net["aggregate_id"])
    has = agg != None  # noqa: E711
    # A length that is not a number reads as missing (`_numbers`), so it stops
    # on a flowline with an aggregate_id and is ignored on one without.
    length = _numbers(net["length_km"])

    absent = has & np.isnan(length)
    if absent.any():
        rows = _join(net["id"].to_numpy(dtype=object)[absent].tolist())
        raise HydroloomError(
            msg("aggregate_flowpath_length_missing", rows=rows, function=fun)
        )

    # An infinite or negative length stops here, before `chain_axis` turns an
    # infinite one to NaN above it; a length of 0 is read.
    with np.errstate(invalid="ignore"):
        invalid = has & (np.isinf(length) | (length < 0))
    if invalid.any():
        rows = _join(net["id"].to_numpy(dtype=object)[invalid].tolist())
        raise HydroloomError(
            msg("aggregate_flowpath_length_invalid", rows=rows, function=fun)
        )

    codes_raw, uniques = pd.factorize(pd.Series(agg, dtype=object))
    codes = np.asarray(codes_raw, dtype=np.int64)

    # The links, then the walk and the one-chain checks below the boundary.
    if node:
        link, split = _node_links(net, agg)
    else:
        link = _topo_links(net, agg)
        split = np.zeros(n, dtype=bool)
    # A topo_sort that is not a number reads as missing, which `chain_axis`
    # stops on (aggregate_flowpath_not_continuous).
    topo_sort = _numbers(net["topo_sort"]) if "topo_sort" in net.columns else None
    rank, from_km, to_km, bad = chain_axis(
        link, codes, length, split, topo_sort, len(uniques)
    )

    if bad.any():
        raise HydroloomError(
            msg(
                "aggregate_flowpath_not_continuous",
                aggregates=_join(uniques[np.flatnonzero(bad)].tolist()),
            )
        )

    return _Axis(agg, codes, link, rank, from_km, to_km)


def _topo_receivers(
    net: pd.DataFrame, axis: _Axis, bottoms: NDArray[np.int64]
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.int64]]:
    # The receiver of each bottom is its toid, where that is a flowline
    # carrying another aggregate_id; one on a minor path (divergence 2) gives
    # no row. Returns the bottoms with a receiver, the receivers, and the
    # bottoms dropped on divergence.
    agg = axis.agg
    target = pd.Index(net["id"]).get_indexer(net["toid"].iloc[bottoms])
    target = np.asarray(target, dtype=np.int64)
    inside = target >= 0
    safe = np.where(inside, target, 0)
    other = inside & (agg[safe] != None) & (agg[safe] != agg[bottoms])  # noqa: E711
    dropped = np.zeros(len(bottoms), dtype=bool)
    if "divergence" in net.columns:
        # A text with no numeric reading stopped the call before this
        # (`_get_confluences_impl`); a missing divergence is not 2
        # (get_confluences.md Definition).
        divergence = _numbers(net["divergence"])
        with np.errstate(invalid="ignore"):
            dropped = other & (divergence[safe] == 2)

    keep = other & ~dropped

    return bottoms[keep], target[keep], bottoms[dropped]


def _node_receivers(
    net: pd.DataFrame, axis: _Axis, bottoms: NDArray[np.int64]
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.int64]]:
    # The candidates of a bottom are the flowlines of other aggregate flowpaths
    # that start at its tonode. One that passes through the node (a flowline of
    # its aggregate flowpath ends there) is the receiver where it is the only
    # one; a lone candidate is the receiver; otherwise the receiver cannot be
    # told. Returns the bottoms with a receiver, the receivers, and the
    # bottoms whose receiver cannot be told.
    agg = axis.agg
    from_node = _text(net["fromnode"])
    to_node = _text(net["tonode"])
    has = agg != None  # noqa: E711

    tops = np.flatnonzero(has & (from_node != None))  # noqa: E711
    ends = np.flatnonzero(has & (to_node != None))  # noqa: E711
    through = (
        pd.DataFrame({"agg": agg[ends], "node": to_node[ends]})
        .drop_duplicates()
        .assign(through=1.0)
    )
    candidates = pd.DataFrame(
        {"c": tops, "agg": agg[tops], "node": from_node[tops]}
    ).merge(through, on=["agg", "node"], how="left")
    candidates["through"] = candidates["through"].notna()

    ask = bottoms[to_node[bottoms] != None]  # noqa: E711
    joined = pd.DataFrame({"b": ask, "bagg": agg[ask], "node": to_node[ask]}).merge(
        candidates, on="node", how="inner"
    )
    joined = joined[joined["agg"] != joined["bagg"]]
    grouped = joined.groupby("b", sort=False)
    joined["n"] = grouped["c"].transform("size")
    joined["n_through"] = grouped["through"].transform("sum")

    pick = joined[
        ((joined["n_through"] == 1) & joined["through"])
        | ((joined["n_through"] != 1) & (joined["n"] == 1))
    ]
    # `pick` keeps the order of `ask`, which is ascending: no sort is needed.
    told = pick
    unsure = joined[(joined["n"] > 1) & (joined["n_through"] != 1)]
    unsure_bottoms = np.unique(unsure["b"].to_numpy(dtype=np.int64))

    return (
        told["b"].to_numpy(dtype=np.int64),
        told["c"].to_numpy(dtype=np.int64),
        unsure_bottoms,
    )


def _get_confluences_impl(net: pd.DataFrame, *, node: bool) -> pd.DataFrame:
    """Return the confluences of the aggregate flowpaths (get_confluences.md).

    One row per tributary bottom flowline with a receiver, in the input order
    of the bottoms. The columns are hydroloom names.
    """
    axis = _aggregate_flowpath_axis(net, "get_confluences", node=node)

    # A divergence with no numeric reading stops an hy_topo call, on every
    # flowline; an hy_node table's divergence is not read.
    if not node and "divergence" in net.columns:
        text = _not_number(net["divergence"])
        if text.any():
            named = _join(net["id"].to_numpy(dtype=object)[text].tolist())
            raise HydroloomError(msg("confluences_divergence_not_number", rows=named))

    # Step 4: the bottoms, in input row order.
    bottoms = np.flatnonzero((axis.agg != None) & (axis.link < 0))  # noqa: E711

    # Step 5: the receiver of each, and the warnings.
    if node:
        rows, receivers, dropped = _node_receivers(net, axis, bottoms)
        key = "confluences_receiver_ambiguous"
    else:
        rows, receivers, dropped = _topo_receivers(net, axis, bottoms)
        key = "confluences_divergence_dropped"
    if len(dropped):
        warnings.warn(
            msg(key, rows=_join(net["id"].to_numpy(dtype=object)[dropped].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    aggregate = net["aggregate_id"]
    out = pd.DataFrame(
        {
            "aggregate_id": aggregate.iloc[receivers].reset_index(drop=True),
            "hydro_location_id": aggregate.iloc[rows].reset_index(drop=True),
            "id": net["id"].iloc[receivers].reset_index(drop=True),
            "id_measure": np.full(len(rows), 100.0, dtype=np.float64),
        }
    )

    return out


def _confluences_topo(net: pd.DataFrame) -> pd.DataFrame:
    return _get_confluences_impl(net, node=False)


def _confluences_node(net: pd.DataFrame) -> pd.DataFrame:
    return _get_confluences_impl(net, node=True)


@requires(
    Representation.TOPO,
    Representation.NODE,
    columns=["aggregate_id", "length_km"],
)
@doc("get_confluences")
def get_confluences(network: pd.DataFrame) -> pd.DataFrame:
    """Get confluences.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_confluences
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [0, 1, 2],
    ...         "aggregate_id": ["A", "A", "B"],
    ...         "length_km": [1.0, 2.0, 1.0],
    ...     }
    ... )
    >>> get_confluences(net).values.tolist()
    [['A', 'B', '2', 100.0]]
    """
    df, names = _as_hy(network)
    native: dict[Representation, Any] = {
        Representation.TOPO: _confluences_topo,
        Representation.NODE: _confluences_node,
    }
    out: pd.DataFrame = _route(df, get_confluences, native)

    return _hy_reverse(out, names)


# add_hydro_location_distance ---------------------------------------------------

_NAME = "add_hydro_location_distance"


@dataclass(frozen=True)
class _Table:
    """A table of positions or hydro locations, read through ``align_names``.

    ``frame`` is the table as given; ``aligned`` is it in hydroloom names
    without geometry; ``columns`` maps each hydroloom name the
    function writes or reads to the column of ``frame`` that carries it;
    ``id`` is the identifier of each row as text, ``None`` where missing, and
    ``measure`` is ``id_measure`` as float64, NaN where missing.
    """

    frame: pd.DataFrame
    columns: dict[str, Any]
    aligned: pd.DataFrame
    id: NDArray[np.object_]
    measure: NDArray[np.float64]
    name: NDArray[np.object_] | None


def _text_column(
    aligned: pd.DataFrame, columns: dict[str, Any], term: str
) -> NDArray[np.object_]:
    # Identifiers as text, None where missing (I-1).
    values = _identifier_values(aligned[term], columns.get(term, term))
    out = np.empty(len(values), dtype=object)
    out[:] = values

    return out


def _read_table(
    table: pd.DataFrame,
    argument: str,
    needed: tuple[str, ...],
    key: str = "hydro_location_distance_columns_missing",
) -> _Table:
    # Preconditions: the table is read through align_names, geometry is not
    # read; ``key`` is the stop for a column the function reads that the table
    # lacks. ``id``, ``id_measure``, and ``hydro_location_id`` are read only
    # where ``needed`` lists them, so a column the function does not read
    # cannot stop it; an unread ``id`` is None and an unread ``id_measure``
    # NaN on every row.
    geometry = _geometry_name(table)
    columns = [c for c in table.columns if c != geometry]
    names = _align(columns, {})
    aligned = pd.DataFrame(table.drop(columns=[] if geometry is None else [geometry]))
    aligned = aligned.rename(columns=names)

    absent = [c for c in needed if c not in aligned.columns]
    if absent:
        raise HydroloomError(msg(key, argument=argument, columns=_join(absent)))

    inverse = {hy: column for column, hy in names.items()}
    n = len(aligned)
    identifier = (
        _text_column(aligned, inverse, "id")
        if "id" in needed
        else np.full(n, None, dtype=object)
    )
    measure = (
        _numbers(aligned["id_measure"])
        if "id_measure" in needed
        else np.full(n, np.nan, dtype=np.float64)
    )
    name = (
        _text_column(aligned, inverse, "hydro_location_id")
        if "hydro_location_id" in needed
        else None
    )

    return _Table(table, inverse, aligned, identifier, measure, name)


def _rows(mask: NDArray[np.bool_]) -> str:
    # Positions in the messages count from 1.
    return _join((np.flatnonzero(mask) + 1).tolist())


def _on_axis(
    table: _Table,
    net: pd.DataFrame,
    argument: str,
    key: str = "hydro_location_distance_id_unknown",
) -> NDArray[np.int64]:
    # Step 3: each id matched to the axis as text; a flowline not in x stops
    # the call with ``key``. Returns the position of each row's flowline, -1
    # where the id is missing.
    given = np.array([v is not None for v in table.id], dtype=bool)
    pos = np.full(len(table.id), -1, dtype=np.int64)
    if given.any():
        pos[given] = pd.Index(net["id"]).get_indexer(table.id[given])
    unknown = given & (pos < 0)
    if unknown.any():
        rows = _join(list(dict.fromkeys(table.id[unknown].tolist())))
        raise HydroloomError(msg(key, argument=argument, rows=rows))

    return pos


def _clamped(table: _Table, argument: str) -> NDArray[np.float64]:
    # A value less than the rescale_measures tolerance outside 0 to 100 is the
    # nearer end; the comparisons are strict, on float64 differences.
    m = table.measure
    with np.errstate(invalid="ignore"):
        outside = ~np.isnan(m) & ((0 - m >= _TOLERANCE) | (m - 100 >= _TOLERANCE))
    if outside.any():
        raise HydroloomError(
            msg(
                "hydro_location_distance_measure_outside",
                argument=argument,
                rows=_rows(outside),
            )
        )
    clamped: NDArray[np.float64] = np.clip(m, 0, 100)

    return clamped


def _padded(values: NDArray[Any], fill: Any) -> NDArray[Any]:
    # One more element, so that position -1 reads the fill.
    return np.append(values, np.array([fill], dtype=values.dtype))


def _distance_impl(
    net: pd.DataFrame,
    *,
    node: bool,
    indexes: pd.DataFrame,
    hydro_locations: pd.DataFrame,
) -> pd.DataFrame:
    """Measure each position from its nearest hydro location (add_hydro_location_distance.md).

    ``net`` is a ``hy_topo`` frame, or a ``hy_node`` frame where ``node`` is
    true. Rows stay in the order of ``indexes`` (D-14).
    """
    axis = _aggregate_flowpath_axis(net, _NAME, node=node)

    # Step 2: read and check the two tables, ``indexes`` first.
    positions = _read_table(indexes, "indexes", ("id", "id_measure"))
    _stop_on_text(
        positions.aligned["id_measure"],
        positions.id,
        argument="indexes",
        column="id_measure",
        identifier="id",
    )
    holders = _read_table(
        hydro_locations, "hydro_locations", ("hydro_location_id", "id", "id_measure")
    )
    assert holders.name is not None
    _stop_on_text(
        holders.aligned["id_measure"],
        holders.name,
        key="hydro_location_measure_number_invalid",
    )
    position_on = _on_axis(positions, net, "indexes")
    holder_on = _on_axis(holders, net, "hydro_locations")
    position_m = _clamped(positions, "indexes")
    holder_m = _clamped(holders, "hydro_locations")

    assert holders.name is not None
    lacking = pd.isna(holders.id) | pd.isna(holders.name) | np.isnan(holders.measure)
    if lacking.any():
        raise HydroloomError(
            msg("hydro_location_distance_value_missing", rows=_rows(lacking))
        )

    # Step 3: k = from_km + (length_km * id_measure) / 100 in float64, NaN
    # where the row has no flowline on the axis or no measure. from_km is the
    # sum of the lengths below, rounded once (chain_axis).
    length = _padded(_numbers(net["length_km"]), np.nan)
    from_km = _padded(axis.from_km, np.nan)
    codes = _padded(axis.codes, -1)

    def km(on: NDArray[np.int64], m: NDArray[np.float64]) -> NDArray[np.float64]:
        k: NDArray[np.float64] = from_km[on] + (length[on] * m) / 100

        return k

    position_k = km(position_on, position_m)
    holder_k = km(holder_on, holder_m)

    # Steps 4 and 5: the nearest hydro location, ties on the byte order of
    # hydro_location_id (D-1, D-17); np.unique sorts by code point.
    rank = np.unique(holders.name, return_inverse=True)[1].astype(np.int64)
    chosen = nearest_in_group(
        codes[position_on], position_k, codes[holder_on], holder_k, rank
    )
    has = chosen >= 0
    at = np.where(has, chosen, 0)

    n = len(positions.id)
    aggregate = np.empty(n, dtype=object)
    aggregate[:] = _padded(axis.agg, None)[position_on].tolist()
    hydro_id = np.full(n, None, dtype=object)
    distance = np.full(n, np.nan, dtype=np.float64)
    if has.any():
        hydro_id[has] = holders.name[at[has]]
        distance[has] = position_k[has] - holder_k[at[has]]

    # Step 6: each term is written into the column of ``indexes`` that aligns
    # to it, or appended under its hydroloom name.
    out = indexes.copy()
    index = indexes.index
    for term, values in (
        ("aggregate_id", aggregate),
        ("hydro_location_id", hydro_id),
        ("distance_km", distance),
    ):
        name = positions.columns.get(term, term)
        out = _put_column(out, name, pd.Series(values, index=index))

    return out


def _distance_topo(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _distance_impl(net, node=False, **kw)


def _distance_node(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _distance_impl(net, node=True, **kw)


@requires(
    Representation.TOPO,
    Representation.NODE,
    columns=["aggregate_id", "length_km"],
)
@doc("add_hydro_location_distance")
def add_hydro_location_distance(
    indexes: pd.DataFrame, hydro_locations: pd.DataFrame, x: pd.DataFrame
) -> pd.DataFrame:
    """Add hydro location distance.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_hydro_location_distance, get_confluences
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [0, 1, 2],
    ...         "aggregate_id": ["A", "A", "B"],
    ...         "length_km": [1.0, 2.0, 1.0],
    ...     }
    ... )
    >>> points = pd.DataFrame({"id": [1, 2, 3], "id_measure": [50.0, 50.0, 50.0]})
    >>> out = add_hydro_location_distance(points, get_confluences(net), net)
    >>> out[["aggregate_id", "distance_km"]].values.tolist()
    [['A', -2.5], ['A', -1.0], ['B', nan]]
    >>> out["hydro_location_id"].fillna("none").tolist()
    ['B', 'B', 'none']
    """
    df, _ = _as_hy(x)
    native: dict[Representation, Any] = {
        Representation.TOPO: _distance_topo,
        Representation.NODE: _distance_node,
    }
    out: pd.DataFrame = _route(
        df,
        add_hydro_location_distance,
        native,
        indexes=indexes,
        hydro_locations=hydro_locations,
    )

    return out


# index_hydro_location_distance -------------------------------------------------

_PLACE = "index_hydro_location_distance"


def _place_impl(
    net: pd.DataFrame,
    *,
    node: bool,
    positions: pd.DataFrame,
    hydro_locations: pd.DataFrame,
) -> pd.DataFrame:
    """Place each record on the flowlines of ``net`` (index_hydro_location_distance.md).

    ``net`` is a ``hy_topo`` frame, or a ``hy_node`` frame where ``node`` is
    true. Rows stay in the order of ``positions`` (D-14).
    """
    # Step 1: the axis and its stops.
    axis = _aggregate_flowpath_axis(net, _PLACE, node=node)

    # Step 2: read and check the two tables, ``positions`` first.
    records = _read_table(
        positions,
        "positions",
        ("aggregate_id", "hydro_location_id", "distance_km"),
        "distance_placement_columns_missing",
    )
    holders = _read_table(
        hydro_locations,
        "hydro_locations",
        ("hydro_location_id", "id", "id_measure"),
        "distance_placement_columns_missing",
    )
    assert records.name is not None
    _stop_on_text(
        records.aligned["distance_km"],
        records.name,
        argument="positions",
        column="distance_km",
        identifier="hydro_location_id",
    )
    assert holders.name is not None
    _stop_on_text(
        holders.aligned["id_measure"],
        holders.name,
        key="hydro_location_measure_number_invalid",
    )
    held_id = holders.id
    held_name = holders.name

    given = np.array([v is not None for v in held_id], dtype=bool)
    on = np.full(len(held_id), -1, dtype=np.int64)
    if given.any():
        on[given] = pd.Index(net["id"]).get_indexer(held_id[given])
    unknown = given & (on < 0)
    if unknown.any():
        rows = _join(list(dict.fromkeys(held_id[unknown].tolist())))
        raise HydroloomError(msg("distance_placement_id_unknown", rows=rows))
    held_measure = _clamped(holders, "hydro_locations")
    lacking = ~given | pd.isna(held_name) | np.isnan(held_measure)
    if lacking.any():
        raise HydroloomError(
            msg("distance_placement_value_missing", rows=_rows(lacking))
        )

    # Step 3: k(h) and A(h) of each hydro location; a flowline with no
    # aggregate_id is on no aggregate flowpath. The pair check.
    length = _numbers(net["length_km"])
    padded_length = _padded(length, np.nan)
    padded_from = _padded(axis.from_km, np.nan)
    held_k = padded_from[on] + (padded_length[on] * held_measure) / 100
    held_group = _padded(axis.codes, -1)[on]
    held_agg = _padded(axis.agg, None)[on]
    ordered = held_group >= 0
    book = pd.DataFrame(
        {
            "a": held_agg[ordered],
            "h": held_name[ordered],
            "row": np.flatnonzero(ordered),
        }
    )
    repeated = book.duplicated(["a", "h"], keep=False).to_numpy()
    if repeated.any():
        rows = _join((book["row"].to_numpy()[repeated] + 1).tolist())
        raise HydroloomError(msg("distance_placement_pair_repeated", rows=rows))

    # Step 4: the hydro location each record names, by the pair as text.
    n = len(positions)
    record_agg = _text_column(records.aligned, records.columns, "aggregate_id")
    record_name = records.name
    distance = _numbers(records.aligned["distance_km"])
    asked = pd.DataFrame({"a": record_agg, "h": record_name, "r": np.arange(n)})
    asked = asked[asked["a"].notna() & asked["h"].notna()]
    joined = asked.merge(book, on=["a", "h"], how="inner")
    named = np.full(n, -1, dtype=np.int64)
    named[joined["r"].to_numpy(dtype=np.int64)] = joined["row"].to_numpy(dtype=np.int64)

    target = _padded(held_k, np.nan)[named] + distance
    group = _padded(held_group, -1)[named]

    # Step 5: the placement on the aggregate flowpath, below the boundary.
    flowline, measure, past, outcome = place_on_axis(
        axis.codes, axis.rank, axis.from_km, axis.to_km, length, group, target
    )

    status = np.full(n, None, dtype=object)
    status[named < 0] = "hydro_location_not_in_x"
    status[outcome == 0] = "placed"
    status[outcome == 1] = "past_end"
    placed_id = _padded(net["id"].to_numpy(dtype=object), None)[flowline]

    # Step 6: each term is written into the column of ``positions`` that
    # aligns to it, or appended under its hydroloom name.
    out = positions.copy()
    index = positions.index
    for term, values in (
        ("id", placed_id),
        ("id_measure", measure),
        ("past_end_km", past),
        ("status", status),
    ):
        name = records.columns.get(term, term)
        out = _put_column(out, name, pd.Series(values, index=index))

    return out


def _place_topo(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _place_impl(net, node=False, **kw)


def _place_node(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    return _place_impl(net, node=True, **kw)


@requires(
    Representation.TOPO,
    Representation.NODE,
    columns=["aggregate_id", "length_km"],
)
@doc("index_hydro_location_distance")
def index_hydro_location_distance(
    positions: pd.DataFrame, hydro_locations: pd.DataFrame, x: pd.DataFrame
) -> pd.DataFrame:
    """Index hydro location distance.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_confluences, index_hydro_location_distance
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [0, 1, 2],
    ...         "aggregate_id": ["A", "A", "B"],
    ...         "length_km": [1.0, 2.0, 1.0],
    ...     }
    ... )
    >>> records = pd.DataFrame(
    ...     {
    ...         "aggregate_id": ["A", "A"],
    ...         "hydro_location_id": ["B", "B"],
    ...         "distance_km": [-2.5, 0.5],
    ...     }
    ... )
    >>> out = index_hydro_location_distance(records, get_confluences(net), net)
    >>> out[["id", "id_measure", "past_end_km", "status"]].values.tolist()
    [['1', 50.0, 0.0, 'placed'], ['2', 100.0, 0.5, 'past_end']]
    """
    df, _ = _as_hy(x)
    native: dict[Representation, Any] = {
        Representation.TOPO: _place_topo,
        Representation.NODE: _place_node,
    }
    out: pd.DataFrame = _route(
        df,
        index_hydro_location_distance,
        native,
        positions=positions,
        hydro_locations=hydro_locations,
    )

    return out
