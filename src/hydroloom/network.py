"""Network functions over hy frames."""

from __future__ import annotations

import warnings
from collections.abc import Iterable, Mapping, Sequence
from typing import Any, Literal, cast

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _classify,
    _geometry_name,
    _hy_reverse,
    _identifier_values,
    _join,
    _missing,
    _not_flag,
    _repeated_ids,
    _route,
    _true,
    requires,
)
from hydroloom._kernels import (
    accumulate,
    csr,
    divergence,
    return_divergence,
    sequential,
    walk,
)
from hydroloom.errors import (
    HydroloomError,
    HydroloomWarning,
    RepresentationError,
    UnitsAssumedWarning,
    _stack_level,
    msg,
)
from hydroloom.index_ids import IndexIds, _byte_rank, _from_edges

_MODES = ("to", "from", "both")


def _main(
    df: pd.DataFrame, column: str, keep: NDArray[np.bool_]
) -> NDArray[np.bool_] | None:
    if column not in df.columns:
        return None

    flags: NDArray[np.bool_] = _true(df[column])[keep]

    return flags


def _caller(names: Mapping[Any, str] | None, term: str) -> str:
    # The column as the caller named it, from the rename map of `_as_hy`; the
    # hydroloom name where the column was not renamed.
    return str(next((k for k, v in (names or {}).items() if v == term), term))


def _needs_leveled(
    function: str, df: pd.DataFrame, reads: Sequence[str]
) -> RepresentationError:
    # The stop of a function that reads levelpath (and topo_sort) with one row
    # per id: needs_leveled where a column it reads is absent; needs_topo where
    # the table has one row per id and no toid or fromnode/tonode, so no
    # downstream connections (RULES B-2); else needs_one_row_per_id (a
    # flownetwork, or an id absent or repeated).
    missing = [c for c in reads if c not in df.columns]
    if not missing:
        columns = set(df.columns)
        if (
            "toid" not in columns
            and not {"fromnode", "tonode"} <= columns
            and "id" in columns
            and df["id"].is_unique
        ):
            return RepresentationError(msg("needs_topo", function=function))
        return RepresentationError(msg("needs_one_row_per_id", function=function))

    return RepresentationError(
        msg(
            "needs_leveled",
            function=function,
            columns=_join(list(reads)),
            missing=_join(missing),
        )
    )


def _node_stop(function: str, df: pd.DataFrame, nodes: bool) -> RepresentationError:
    # The stop of a function that reads fromnode and tonode: node_rows_repeated
    # where the table has them, no toid, and an id on more than one row;
    # needs_node_topology otherwise.
    if nodes and "toid" not in df.columns:
        return RepresentationError(
            msg("node_rows_repeated", function=function, rows=_join(_repeated_ids(df)))
        )

    return RepresentationError(msg("needs_node_topology", function=function))


def _on_cycle(
    source: NDArray[np.int64], target: NDArray[np.int64], n: int
) -> NDArray[np.bool_]:
    # Whether each edge, source[i] to target[i] over n nodes, lies on a cycle: its
    # ends are in one strongly connected component, a self-loop included (D-8).
    indptr, indices, _ = csr.from_edges(source, target, n, np.zeros(n, dtype=np.int64))
    labels = walk.strong_components(indptr, indices)
    on: NDArray[np.bool_] = labels[source] == labels[target]

    return on


def _make_index_ids_impl(
    net: pd.DataFrame, *, mode: str
) -> IndexIds | tuple[IndexIds, IndexIds]:
    """Build the index on a topo or flownetwork frame (make_index_ids.md).

    Identifiers are text after `_as_hy` (I-2), so no type check is needed, and
    a repeated (id, toid) pair has already raised there (S-6); one body serves
    both patterns. `make_index_ids` has checked ``mode``.
    """
    # Dense positions in first-appearance order; a toid that is no id is an
    # outlet and gives no edge (I-4).
    codes, uniques = pd.factorize(net["id"])
    target = uniques.get_indexer(net["toid"])
    keep = target >= 0
    source = codes[keep].astype(np.int64)
    target = target[keep].astype(np.int64)

    to = _from_edges(uniques, source, target, "to", _main(net, "downmain", keep))
    if walk.has_cycle(to.indptr, to.indices):
        # The flowlines on a cycle, each once, in first-row order (codes are
        # first-appearance positions).
        rows = uniques[np.unique(source[_on_cycle(source, target, len(uniques))])]
        raise HydroloomError(msg("network_cycle", rows=_join(rows.tolist())))
    if mode == "to":
        return to

    # "from" edges are the "to" edges reversed; main is the upmain of the row
    # that defines the edge (D3-43).
    up = _from_edges(uniques, target, source, "from", _main(net, "upmain", keep))
    if mode == "from":
        return up

    return to, up


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    via={Representation.NODE: "add_toids"},
)
@doc("make_index_ids")
def make_index_ids(
    network: pd.DataFrame, *, mode: str = "to"
) -> IndexIds | tuple[IndexIds, IndexIds]:
    """Make index ids.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import make_index_ids
    >>> net = pd.DataFrame({"id": [30, 4, 100, 10, 7], "toid": [10, 10, 10, 7, 0]})
    >>> up = make_index_ids(net, mode="from")
    >>> up.uniques.tolist()
    ['30', '4', '100', '10', '7']
    >>> node = up.uniques.get_loc("10")
    >>> up.uniques[up.indices[up.indptr[node] : up.indptr[node + 1]]].tolist()
    ['100', '30', '4']
    """
    if mode not in _MODES:
        raise ValueError(msg("index_mode_invalid"))

    df, _ = _as_hy(network)
    native = {
        Representation.TOPO: _make_index_ids_impl,
        Representation.FLOWNETWORK: _make_index_ids_impl,
    }
    result: IndexIds | tuple[IndexIds, IndexIds]
    result = _route(df, make_index_ids, native, mode=mode)

    return result


def _eligible(net: pd.DataFrame) -> NDArray[np.bool_]:
    """Check the divergence coding; return the rows that may be a target.

    add_toids.md Algorithm step 3: a missing divergence and a broken coding at
    a split stop before either tolerated-coding warning. A minor path at a
    split (divergence 2, its fromnode reached and shared) is not a target; a
    lone downstream flowline coded 2 stays one. The source attribute decides
    (D-9).
    """
    if "divergence" not in net.columns:
        raise HydroloomError(msg("divergence_required", function="add_toids"))

    ids = net["id"]
    divergence = pd.to_numeric(net["divergence"]).to_numpy(
        dtype=np.float64, na_value=np.nan
    )
    missing = np.isnan(divergence)
    if missing.any():
        raise HydroloomError(
            msg(
                "divergence_missing",
                function="add_toids",
                rows=_join(ids[missing].tolist()),
            )
        )

    fromnode = net["fromnode"]
    present = fromnode.notna().to_numpy()
    reached = present & fromnode.isin(net["tonode"].dropna()).to_numpy()
    counts = fromnode.map(fromnode.value_counts()).fillna(0).to_numpy()
    minor = divergence == 2
    split = reached & (counts >= 2)

    # Downstream flowlines not coded 2 at each node; one per split is valid.
    mains = (
        pd.Series(~minor, index=net.index)
        .groupby(fromnode, dropna=False)
        .transform("sum")
        .to_numpy()
    )
    broken = split & (mains != 1)
    if broken.any():
        raise HydroloomError(
            msg("divergence_coding_invalid", rows=_join(ids[broken].tolist()))
        )

    zero = split & (divergence == 0)
    if zero.any():
        warnings.warn(
            msg("divergence_zero_main_path", rows=_join(ids[zero].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )
    lone = reached & (counts == 1) & minor
    if lone.any():
        warnings.warn(
            msg("divergence_minor_only_path", rows=_join(ids[lone].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    eligible: NDArray[np.bool_] = ~(minor & split)

    return eligible


def _add_toids_impl(net: pd.DataFrame, *, return_dendritic: bool) -> pd.DataFrame:
    """Join each tonode to the eligible fromnodes (add_toids.md steps 3 to 7).

    One output row per match, in the input order of the upstream row and then
    of the downstream row (step 7); a row with no match, or a missing tonode,
    keeps its input position with the outlet value "" (I-5).
    """
    n = len(net)
    position = np.arange(n, dtype=np.int64)
    if return_dendritic:
        eligible = _eligible(net)
    else:
        eligible = np.ones(n, dtype=bool)

    fromnode, tonode = net["fromnode"], net["tonode"]
    target = eligible & fromnode.notna().to_numpy()
    has_to = tonode.notna().to_numpy()
    down = pd.DataFrame({"node": fromnode[target], "d": position[target]})
    up = pd.DataFrame({"node": tonode[has_to], "u": position[has_to]})
    pairs = up.merge(down, on="node", how="left")

    terminal = position[~has_to]
    u = np.concatenate([pairs["u"].to_numpy(dtype=np.int64), terminal])
    d = np.concatenate(
        [pairs["d"].to_numpy(dtype=np.float64), np.full(len(terminal), np.nan)]
    )
    order = np.lexsort((d, u))
    u, d = u[order], d[order]

    hit = ~np.isnan(d)
    toid = np.full(len(u), "", dtype=object)
    toid[hit] = net["id"].to_numpy(dtype=object)[d[hit].astype(np.int64)]

    out = net.iloc[u].reset_index(drop=True)

    return _insert_computed(out, "toid", pd.Series(toid, index=out.index, dtype=object))


@requires(Representation.NODE)
@doc("add_toids")
def add_toids(network: pd.DataFrame, *, return_dendritic: bool = True) -> pd.DataFrame:
    """Add toids.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_toids
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4],
    ...         "fromnode": [10, 20, 20, 30],
    ...         "tonode": [20, 30, 40, 50],
    ...         "divergence": [0, 1, 2, 0],
    ...     }
    ... )
    >>> add_toids(net)["toid"].tolist()
    ['2', '4', '', '']
    """
    if not return_dendritic:
        # Before every other check (add_toids.md Preconditions, A-11).
        warnings.warn(
            msg("return_dendritic_deprecated"),
            FutureWarning,
            stacklevel=_stack_level(),
        )

    df, names = _as_hy(network)
    if "toid" in df.columns:
        raise RepresentationError(msg("toid_already_present"))

    native = {Representation.NODE: _add_toids_impl}
    out: pd.DataFrame = _route(df, add_toids, native, return_dendritic=return_dendritic)

    return _hy_reverse(out, names)


def _node_to_topo(net: pd.DataFrame) -> pd.DataFrame:
    # The node route of sort_network and add_topo_sort: add_toids with its
    # default return_dendritic = True, silently (A-3, A-12).
    return _add_toids_impl(net, return_dendritic=True)


def _flownetwork_frame(
    ids: Any,
    toids: Any,
    flags: tuple[NDArray[np.bool_], NDArray[np.bool_]] | None = None,
) -> pd.DataFrame:
    # The to_flownetwork return: id, toid, then the (upmain, downmain) flags;
    # never geometry.
    data = {
        "id": pd.Series(np.asarray(ids, dtype=object), dtype=object),
        "toid": pd.Series(np.asarray(toids, dtype=object), dtype=object),
    }
    if flags is not None:
        upmain, downmain = flags
        data["upmain"] = pd.Series(upmain, dtype=bool)
        data["downmain"] = pd.Series(downmain, dtype=bool)

    return pd.DataFrame(data)


def _to_flownetwork_impl(
    net: pd.DataFrame, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Set upmain and downmain on an id/toid edge list (to_flownetwork.md steps 4 to 8).

    Rows stay in input order (D-14). Ids named in a stop follow their first
    row, the input order of the upstream flowline. ``labels`` is the rename map
    of `_as_hy`, for the column a stop gives as the caller named it.
    """
    if "divergence" not in net.columns:
        raise HydroloomError(msg("flownetwork_divergence_required"))
    if "levelpath" not in net.columns:
        raise HydroloomError(msg("flownetwork_levelpath_required"))

    n = len(net)
    ids = net["id"].to_numpy(dtype=object)
    toids = net["toid"].to_numpy(dtype=object)
    divergence = _numbers(net["divergence"])
    levelpath = net["levelpath"].to_numpy(dtype=object)

    # Step 5: one divergence and one levelpath per flowline.
    codes, uniques = pd.factorize(net["id"])
    k = len(uniques)
    values = pd.DataFrame({"code": codes, "d": divergence, "l": levelpath})
    distinct = values.groupby("code", sort=True)[["d", "l"]].nunique(dropna=False)
    for key, column in (("d", "divergence"), ("l", "levelpath")):
        differ = (distinct[key] > 1).to_numpy()
        if differ.any():
            rows = uniques[distinct.index.to_numpy()[differ]].tolist()
            raise HydroloomError(
                msg(
                    "flownetwork_attribute_inconsistent",
                    column=_caller(labels, column),
                    rows=_join(rows),
                )
            )
    _, first = np.unique(codes, return_index=True)
    id_divergence = divergence[first]
    id_levelpath = levelpath[first]
    id_levelpath_missing = pd.isna(id_levelpath).astype(bool)

    # Step 6: a connection is inside when its toid is an id (I-4).
    target = uniques.get_indexer(net["toid"])
    inside = target >= 0
    down = target[inside]
    levelpath_bad = np.zeros(k, dtype=bool)
    levelpath_bad[codes[inside][id_levelpath_missing[codes[inside]]]] = True
    levelpath_bad[down[id_levelpath_missing[down]]] = True
    if levelpath_bad.any():
        raise HydroloomError(
            msg("levelpath_missing", rows=_join(uniques[levelpath_bad].tolist()))
        )
    down_divergence = np.full(n, np.nan)
    down_divergence[inside] = id_divergence[down]
    divergence_bad = np.zeros(k, dtype=bool)
    divergence_bad[target[inside & np.isnan(down_divergence)]] = True
    if divergence_bad.any():
        rows = _join(uniques[divergence_bad].tolist())
        raise HydroloomError(msg("flownetwork_divergence_missing", rows=rows))

    # Step 7: downmain inside, then leaving the table; upmain inside only.
    downmain = np.zeros(n, dtype=bool)
    downmain[inside] = down_divergence[inside] != 2
    inside_main = np.bincount(codes[downmain], minlength=k)
    leaving = np.bincount(codes[~inside], minlength=k)
    out = codes[~inside]
    downmain[~inside] = (inside_main[out] == 0) & (leaving[out] == 1)
    upmain = np.zeros(n, dtype=bool)
    upmain[inside] = id_levelpath[codes[inside]] == id_levelpath[down]

    # Step 8: one main connection out of each id, one into each toid.
    per_id = np.bincount(codes[downmain], minlength=k)
    conflict = downmain & (per_id[codes] > 1)
    if conflict.any():
        rows = list(dict.fromkeys(toids[conflict].tolist()))
        raise HydroloomError(msg("downmain_divergence_conflict", rows=_join(rows)))
    per_toid = np.bincount(target[upmain], minlength=k)
    conflict = np.zeros(n, dtype=bool)
    conflict[upmain] = per_toid[target[upmain]] > 1
    if conflict.any():
        rows = list(dict.fromkeys(ids[conflict].tolist()))
        raise HydroloomError(msg("upmain_levelpath_conflict", rows=_join(rows)))

    return _flownetwork_frame(ids, toids, (upmain, downmain))


def _to_flownetwork_node(
    net: pd.DataFrame, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Convert a node table keeping every connection (to_flownetwork.md step 2)."""
    if not {"divergence", "levelpath"} <= set(net.columns):
        warnings.warn(
            msg("node_to_flownetwork_no_main"),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )
        nodes = pd.DataFrame(net[["id", "fromnode", "tonode"]])
        edges = _add_toids_impl(nodes, return_dendritic=False)
        return _flownetwork_frame(edges["id"], edges["toid"])

    columns = ["id", "fromnode", "tonode", "divergence", "levelpath"]
    edges = _add_toids_impl(pd.DataFrame(net[columns]), return_dendritic=False)

    return _to_flownetwork_impl(edges, labels)


def _to_flownetwork_topo(
    net: pd.DataFrame, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Read a unique-id toid table (to_flownetwork.md step 3)."""
    if "levelpath" not in net.columns:
        raise _needs_leveled("to_flownetwork", net, ("levelpath",))
    # Before any check of the edge list, so a call that stops has warned.
    warnings.warn(msg("toid_dendritic"), HydroloomWarning, stacklevel=_stack_level())

    return _to_flownetwork_impl(net, labels)


@requires(
    Representation.TOPO,
    Representation.NODE,
    Representation.FLOWNETWORK,
    columns=["divergence", "levelpath"],
)
@doc("to_flownetwork")
def to_flownetwork(network: pd.DataFrame) -> pd.DataFrame:
    """Convert a network to a flownetwork.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import to_flownetwork
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4, 5, 6],
    ...         "fromnode": [10, 20, 20, 30, 40, 50],
    ...         "tonode": [20, 30, 40, 50, 50, 60],
    ...         "divergence": [0, 1, 2, 0, 0, 0],
    ...         "levelpath": [6, 6, 5, 6, 5, 6],
    ...     }
    ... )
    >>> out = to_flownetwork(net)
    >>> out.columns.tolist()
    ['id', 'toid', 'upmain', 'downmain']
    >>> list(zip(out["id"], out["toid"]))
    [('1', '2'), ('1', '3'), ('2', '4'), ('3', '5'), ('4', '6'), ('5', '6'), ('6', '')]
    >>> out["upmain"].tolist()
    [True, False, True, True, True, False, False]
    >>> out["downmain"].tolist()
    [True, False, True, True, True, True, True]
    """
    df, names = _as_hy(network)
    if isinstance(df, gpd.GeoDataFrame):
        df = pd.DataFrame(df.drop(columns=df.geometry.name))
    current = _classify(df)
    if current is Representation.HY:
        raise _needs_leveled("to_flownetwork", df, ("levelpath",))

    native = {
        Representation.TOPO: _to_flownetwork_topo,
        Representation.NODE: _to_flownetwork_node,
        Representation.FLOWNETWORK: _to_flownetwork_impl,
    }
    out: pd.DataFrame = _route(df, to_flownetwork, native, labels=names)

    return out


def _insert_computed(out: pd.DataFrame, name: str, values: Any) -> pd.DataFrame:
    """Add a computed column after the inputs, geometry last (D-14).

    An input column of the same hy name is replaced (B-4).
    """
    out = out.drop(columns=name, errors="ignore")
    at = len(out.columns)
    if isinstance(out, gpd.GeoDataFrame):
        at = out.columns.get_loc(out.geometry.name)
    out.insert(at, name, values)

    return out


def _outlet_values(outlets: Any) -> list[str | None]:
    # One identifier, or a sequence of them, typed as id is on ingest (I-2).
    if isinstance(outlets, str | int | float | np.integer | np.floating):
        outlets = [outlets]

    return _identifier_values(pd.Series(list(outlets), dtype=object), "outlets")


def _sort_network_impl(net: pd.DataFrame, *, split: bool, outlets: Any) -> pd.DataFrame:
    """Sort a topo or flownetwork frame upstream to downstream (sort_network.md).

    The index build runs the D-8 cycle check (steps 2 and 3). Dense positions
    follow first appearance of each id; byte ranks give the D-4 tie rules.
    """
    up = cast(IndexIds, _make_index_ids_impl(net, mode="from"))
    uniques = up.uniques
    rank = _byte_rank(uniques)
    codes = uniques.get_indexer(net["id"])

    # Starts (step 4): an id with a row whose toid is no id (I-4), or the
    # named outlets, each once; order of `outlets` is not read (D3-50).
    if outlets is None:
        terminal = uniques.get_indexer(net["toid"]) < 0
        candidates = np.unique(codes[terminal])
    else:
        values = _outlet_values(outlets)
        found = uniques.get_indexer(pd.Index(values, dtype=object))
        absent = [v for v, f in zip(values, found, strict=True) if f < 0]
        if absent:
            names = _join(list(dict.fromkeys(absent)))
            raise HydroloomError(msg("outlet_not_in_network", outlets=names))
        candidates = np.unique(found)
    # Step 6: starts in descending byte order.
    starts = candidates[np.argsort(-rank[candidates], kind="stable")]

    # Step 5: one countdown per distinct (id, toid) pair, an outside toid
    # included (D3-155); as_hy has raised on a repeated pair, so a row is one.
    countdown = np.bincount(codes, minlength=len(uniques)).astype(np.int64)
    visits, walks = walk.topo_walk(up.indptr, up.indices, countdown, starts)

    # Step 7: each id at its last visit, latest first; rows of one id by toid
    # byte order, then input order (D-3).
    last = np.full(len(uniques), -1, dtype=np.int64)
    np.maximum.at(last, visits, np.arange(len(visits), dtype=np.int64))
    rows = np.flatnonzero(last[codes] >= 0)
    toid_rank = _byte_rank(net["toid"].to_numpy(dtype=object))
    order = rows[np.lexsort((toid_rank[rows], -last[codes[rows]]))]
    out = net.iloc[order].reset_index(drop=True)
    if not split:
        return out

    # Step 9: the start of the walk that visited each flowline.
    if len(np.unique(visits)) < len(visits):
        # The starts another start's walk visited lie upstream of that start,
        # named once in the order given (first-row order when none was given).
        inside = np.isin(visits, starts) & (starts[walks] != visits)
        flagged = np.zeros(len(uniques), dtype=bool)
        flagged[visits[inside]] = True
        if outlets is None:
            named = uniques[flagged].tolist()
        else:
            named = [
                v for v, f in zip(values, found, strict=True) if f >= 0 and flagged[f]
            ]
        raise HydroloomError(
            msg("split_outlets_overlap", outlets=_join(list(dict.fromkeys(named))))
        )
    start_of = np.full(len(uniques), -1, dtype=np.int64)
    start_of[visits] = starts[walks]
    ids = uniques.to_numpy(dtype=object)[start_of[codes[order]]]

    return _insert_computed(
        out, "terminal_id", pd.Series(ids, index=out.index, dtype=object)
    )


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _node_to_topo},
    via={Representation.NODE: "add_toids"},
)
@doc("sort_network")
def sort_network(
    network: pd.DataFrame,
    *,
    split: bool = False,
    outlets: str | int | Sequence[str | int] | None = None,
) -> pd.DataFrame:
    """Sort a network upstream to downstream.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import sort_network
    >>> net = pd.DataFrame({"id": [30, 2, 10, 4, 5], "toid": [4, 4, 4, 5, 0]})
    >>> sort_network(net)["id"].tolist()
    ['10', '2', '30', '4', '5']
    >>> sort_network(net, split=True)["terminal_id"].tolist()
    ['5', '5', '5', '5', '5']
    """
    df, names = _as_hy(network)
    native = {
        Representation.TOPO: _sort_network_impl,
        Representation.FLOWNETWORK: _sort_network_impl,
    }
    out: pd.DataFrame = _route(df, sort_network, native, split=split, outlets=outlets)

    return _hy_reverse(out, names)


def _add_topo_sort_impl(net: pd.DataFrame, *, outlets: Any) -> pd.DataFrame:
    """Give each sorted id its value, k down to 1 (add_topo_sort.md step 7)."""
    out = _sort_network_impl(net, split=False, outlets=outlets)
    # Distinct ids in output order; repeated-id rows share one value.
    codes, uniques = pd.factorize(out["id"])
    topo = (len(uniques) - codes).astype(np.int32)

    return _insert_computed(
        out, "topo_sort", pd.Series(topo, index=out.index, dtype=np.int32)
    )


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _node_to_topo},
    via={Representation.NODE: "add_toids"},
)
@doc("add_topo_sort")
def add_topo_sort(
    network: pd.DataFrame, *, outlets: str | int | Sequence[str | int] | None = None
) -> pd.DataFrame:
    """Add a topological sort column.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_topo_sort
    >>> net = pd.DataFrame(
    ...     {"id": [10, 9, 2, 3, 5, 7], "toid": [2, 2, 3, 0, 3, 0]}
    ... )
    >>> out = add_topo_sort(net)
    >>> out["id"].tolist()
    ['10', '9', '2', '5', '3', '7']
    >>> out["topo_sort"].tolist()
    [6, 5, 4, 3, 2, 1]
    """
    df, names = _as_hy(network)
    native = {
        Representation.TOPO: _add_topo_sort_impl,
        Representation.FLOWNETWORK: _add_topo_sort_impl,
    }
    out: pd.DataFrame = _route(df, add_topo_sort, native, outlets=outlets)

    return _hy_reverse(out, names)


_DIRECTIONS = ("down", "up", "downmain", "upmain")


def _start_items(starts: Any) -> list[Any]:
    # The starts as given, one scalar being one start.
    if isinstance(starts, str | int | float | np.integer | np.floating):
        return [starts]

    return list(starts)


def _start_values(starts: Any) -> list[str | None]:
    """Return each start as text, ``None`` where it cannot be an id.

    A start compares with ``id`` as text (navigate_network_dfs.md Algorithm
    step 3, I-1), so a whole number matches its decimal string; a missing,
    fractional, or non-finite value matches nothing.
    """
    out: list[str | None] = []
    for value in _start_items(starts):
        if _missing(value) or isinstance(value, bool | np.bool_):
            out.append(None)
        elif isinstance(value, str):
            out.append(value)
        elif isinstance(value, int | np.integer):
            out.append(str(int(value)))
        elif isinstance(value, float | np.floating) and float(value).is_integer():
            out.append(str(int(value)))
        else:
            out.append(None)

    return out


def _navigate_dfs_index(
    index: IndexIds, starts: Any, *, direction: str, reset: bool
) -> list[list[pd.Index]]:
    """Walk an index whose direction and main flags are checked (steps 3 to 7)."""
    uniques = pd.Index(index.uniques.astype(str), dtype=object)
    items = _start_items(starts)
    values = _start_values(items)
    found = uniques.get_indexer(pd.Index(values, dtype=object))
    if (found < 0).any():
        # Each start not found once, in the order given; a missing one as written.
        named = [
            str(item) if value is None else value
            for item, value, at in zip(items, values, found, strict=True)
            if at < 0
        ]
        raise HydroloomError(
            msg("start_not_in_network", starts=_join(list(dict.fromkeys(named))))
        )
    # Unique starts in first-appearance order (step 3).
    unique = np.asarray(list(dict.fromkeys(found.tolist())), dtype=np.int64)

    main = index.main if direction.endswith("main") else None
    visit, path, start_ptr = sequential.dfs_paths(
        index.indptr, index.indices, unique, main, reset
    )

    # Step 7: identifiers by dense position, split by path.
    ids = uniques.to_numpy(dtype=object)[visit]
    result: list[list[pd.Index]] = []
    for lo, hi in zip(start_ptr[:-1].tolist(), start_ptr[1:].tolist(), strict=True):
        cuts = np.flatnonzero(np.diff(path[lo:hi])) + 1
        result.append(
            [pd.Index(part, dtype=object) for part in np.split(ids[lo:hi], cuts)]
            if hi > lo
            else []
        )

    return result


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    via={Representation.NODE: "add_toids"},
)
@doc("navigate_network_dfs")
def navigate_network_dfs(
    network: pd.DataFrame | IndexIds,
    starts: str | int | Iterable[str | int | float],
    *,
    direction: Literal["down", "up", "downmain", "upmain"] = "down",
    reset: bool = False,
) -> list[list[pd.Index]]:
    """Navigate all paths depth first.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import navigate_network_dfs
    >>> net = pd.DataFrame({"id": [1, 1, 10, 9, 4], "toid": [10, 9, 4, 4, 0]})
    >>> [path.tolist() for path in navigate_network_dfs(net, ["1"])[0]]
    [['1', '10', '4'], ['9']]
    >>> up = navigate_network_dfs(net, ["4"], direction="up")
    >>> [path.tolist() for path in up[0]]
    [['4', '10', '1'], ['9']]
    """
    if direction not in _DIRECTIONS:
        raise ValueError(msg("direction_invalid", direction=direction))
    mode = "from" if direction.startswith("up") else "to"
    is_main = direction.endswith("main")

    if isinstance(network, IndexIds):
        # Checked against direction and used as is (Algorithm step 1).
        if network.mode != mode:
            needed = "down" if network.mode == "to" else "up"
            raise HydroloomError(
                msg("index_ids_direction_mismatch", needed=needed, mode=network.mode)
            )
        if is_main and network.main is None:
            raise HydroloomError(msg("index_ids_missing_main", direction=direction))
        return _navigate_dfs_index(network, starts, direction=direction, reset=reset)
    if not isinstance(network, pd.DataFrame):
        raise HydroloomError(msg("network_not_frame_or_index_ids"))

    df, _ = _as_hy(network)
    # A node table walked down or up converts silently with every connection
    # kept; in a main direction it converts with to_flownetwork (Preconditions).
    if _classify(df) is Representation.NODE:
        if is_main:
            df = _to_flownetwork_node(df)
        else:
            df = _add_toids_impl(df, return_dendritic=False)
    native = {
        Representation.TOPO: _make_index_ids_impl,
        Representation.FLOWNETWORK: _make_index_ids_impl,
    }
    index: IndexIds = _route(df, navigate_network_dfs, native, mode=mode)
    if is_main and index.main is None:
        raise HydroloomError(msg("main_path_required", direction=direction))

    return _navigate_dfs_index(index, starts, direction=direction, reset=reset)


# The long mode names are the same four modes (navigate_hydro_network.md
# Signature), not the graph walks of navigate_network_dfs (RULES B-4).
_NAV_MODES = {
    "UT": "UT",
    "UM": "UM",
    "DM": "DM",
    "DD": "DD",
    "up": "UT",
    "upmain": "UM",
    "downmain": "DM",
    "down": "DD",
}

# The columns each mode reads beyond id (Preconditions), and the order the
# missing-value check takes them.
_NAV_READS = {
    "UM": ("levelpath", "topo_sort"),
    "UT": ("levelpath", "topo_sort", "dn_topo_sort", "dn_minor_topo_sort"),
    "DM": ("levelpath", "dn_levelpath", "topo_sort", "dn_topo_sort"),
    "DD": (
        "levelpath",
        "dn_levelpath",
        "topo_sort",
        "dn_topo_sort",
        "dn_minor_topo_sort",
    ),
}
_NAV_DISTANCE_READS = ("pathlength_km", "length_km")
_NAV_ORDER = (
    "levelpath",
    "dn_levelpath",
    "topo_sort",
    "dn_topo_sort",
    "dn_minor_topo_sort",
    *_NAV_DISTANCE_READS,
)
# The id-typed columns; the others are numbers.
_NAV_TEXT = ("levelpath", "dn_levelpath")


def _nav_mode(mode: Any) -> str:
    # The long names resolve to the four modes before anything is read.
    if not isinstance(mode, str) or mode not in _NAV_MODES:
        raise HydroloomError(msg("navigation_mode_invalid"))

    return _NAV_MODES[mode]


def _nav_start(start: Any) -> tuple[str | None, str]:
    # One start, as text, None where it cannot be an id (a missing start is
    # found to be no id of the network later), and as written for the stop.
    scalar = start is None or isinstance(
        start, str | int | float | np.integer | np.floating | np.bool_
    )
    values = [start] if scalar else list(start)
    if len(values) != 1:
        raise HydroloomError(msg("start_not_single"))
    one = _start_values(values)[0]

    return one, str(values[0]) if one is None else one


def _nav_distance(distance: Any) -> float:
    """Return ``distance`` in km, NaN for none (navigate_hydro_network.md, G-3).

    A value with ``.to()`` and ``.magnitude`` is converted with no warning and
    the unit library's own error stands for a dimension other than length. A
    bare number is taken as km and warns once.
    """
    if distance is None:
        return float("nan")

    has_units = hasattr(distance, "to") and hasattr(distance, "magnitude")
    value = distance.to("km").magnitude if has_units else distance
    number = np.asarray(value)
    if number.size != 1 or number.dtype.kind not in "iuf":
        raise HydroloomError(msg("distance_invalid"))
    km = float(number.reshape(-1)[0])
    if np.isnan(km) or km < 0:
        raise HydroloomError(msg("distance_invalid"))
    if not has_units:
        warnings.warn(
            msg("distance_units_assumed"),
            UnitsAssumedWarning,
            stacklevel=_stack_level(),
        )

    return km


def _nav_match(
    unique: NDArray[np.float64], first: NDArray[np.int64], query: NDArray[np.float64]
) -> NDArray[np.int64]:
    # The position of the flowline whose topo_sort equals each query, the first
    # where it repeats (not checked), -1 where none does (K-4).
    at = np.searchsorted(unique, query)
    clipped = np.minimum(at, len(unique) - 1)
    hit = (at < len(unique)) & (unique[clipped] == query)
    found: NDArray[np.int64] = np.where(hit, first[clipped], -1).astype(np.int64)

    return found


def _navigate_hydro_impl(
    net: pd.DataFrame,
    *,
    start: str | None,
    shown: str,
    mode: str,
    distance: float,
    names: Mapping[Any, str],
) -> pd.Index:
    """Read the attribute arrays and call the kernel (navigate_hydro_network.md 3).

    The columns of the mode are checked for presence, then for missing values
    in the order the mode reads them, then the start among ``id``.
    """
    limited = not np.isnan(distance)
    reads = [
        c
        for c in _NAV_ORDER
        if c in _NAV_READS[mode] or (limited and c in _NAV_DISTANCE_READS)
    ]
    absent = [c for c in reads if c not in net.columns]
    given = {hy: column for column, hy in names.items()}
    if absent:
        raise HydroloomError(
            msg(
                "navigation_columns_required",
                mode=mode,
                columns=_join([given.get(c, c) for c in reads]),
                missing=_join(absent),
            )
        )

    numbers: dict[str, NDArray[np.float64]] = {}
    for column in reads:
        if column not in _NAV_TEXT:
            numbers[column] = _numbers_or_stop(
                net,
                column,
                key="navigation_value_missing",
                label=given.get(column, column),
            )
            continue
        missing = net[column].isna().to_numpy(dtype=bool)
        if missing.any():
            raise HydroloomError(
                msg(
                    "navigation_value_missing",
                    column=given.get(column, column),
                    rows=_join(_first_rows(net, missing)),
                )
            )

    ids = pd.Index(net["id"].to_numpy(dtype=object), dtype=object)
    position = int(ids.get_indexer([start])[0])
    if position < 0:
        raise HydroloomError(msg("start_not_in_network", starts=shown))

    n = len(net)
    codes, uniques = pd.factorize(net["levelpath"].to_numpy(dtype=object))
    topo_sort = numbers["topo_sort"]
    unique, first = np.unique(topo_sort, return_index=True)
    first = first.astype(np.int64)

    def down(column: str) -> NDArray[np.int64]:
        if column not in numbers:
            return np.full(n, -1, dtype=np.int64)

        return _nav_match(unique, first, numbers[column])

    dn_levelpath = np.full(n, -1, dtype=np.int64)
    if "dn_levelpath" in reads:
        found = pd.Index(uniques, dtype=object).get_indexer(
            net["dn_levelpath"].to_numpy(dtype=object)
        )
        dn_levelpath = found.astype(np.int64)

    nothing = np.full(n, np.nan, dtype=np.float64)
    visit = sequential.navigate_hydro(
        codes.astype(np.int64),
        topo_sort,
        down("dn_topo_sort"),
        dn_levelpath,
        down("dn_minor_topo_sort"),
        numbers.get("pathlength_km", nothing),
        numbers.get("length_km", nothing),
        position,
        mode,
        distance,
    )

    return pd.Index(ids.to_numpy(dtype=object)[visit], dtype=object, name="id")


@requires(
    Representation.TOPO,
    Representation.NODE,
    Representation.HY,
    columns=["topo_sort", "levelpath"],
)
@doc("navigate_hydro_network")
def navigate_hydro_network(
    network: pd.DataFrame,
    start: str | int | Iterable[str | int | float | None] | None,
    *,
    mode: str,
    distance: Any = None,
) -> pd.Index:
    """Navigate a network by its NHDPlus attributes.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import navigate_hydro_network
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4],
    ...         "topo_sort": [1, 2, 3, 4],
    ...         "levelpath": [1, 1, 1, 4],
    ...         "dn_topo_sort": [0, 1, 2, 2],
    ...         "dn_levelpath": [0, 1, 1, 1],
    ...         "dn_minor_topo_sort": [0, 0, 0, 0],
    ...     }
    ... )
    >>> navigate_hydro_network(net, 2, mode="UT").tolist()
    ['2', '3', '4']
    >>> navigate_hydro_network(net, 4, mode="down").tolist()
    ['1', '2', '4']
    """
    # The mode and the start are read before the table (Algorithm step 2).
    resolved = _nav_mode(mode)
    one, shown = _nav_start(start)

    df, names = _as_hy(network)
    current = _classify(df)
    # The walk reads one row per flowline: a flownetwork or a repeated id, or
    # no topo_sort or levelpath, stops with the representation guidance.
    reads = ("topo_sort", "levelpath")
    if (
        current is Representation.FLOWNETWORK
        or not df["id"].is_unique
        or not set(reads) <= set(df.columns)
    ):
        raise _needs_leveled("navigate_hydro_network", df, reads)

    km = _nav_distance(distance)
    native = {
        Representation.TOPO: _navigate_hydro_impl,
        Representation.NODE: _navigate_hydro_impl,
        Representation.HY: _navigate_hydro_impl,
    }
    out: pd.Index = _route(
        df,
        navigate_hydro_network,
        native,
        start=one,
        shown=shown,
        mode=resolved,
        distance=km,
        names=names,
    )

    return out


# The divergence_issue labels, in check order (check_hy_graph.md Definition).
_ISSUE_DIVERGENCE = "divergence not in {0, 1, 2}"
_ISSUE_NOT_ONE_MAIN = "node without exactly one divergence == 1"
_ISSUE_ZERO_AT_SPLIT = "divergence == 0 at a divergence"
_ISSUE_NO_SPLIT = "divergence of 1 or 2 where flow does not split"
_ISSUE_FRACTION = "divergence_fraction not in [0, 1]"
_ISSUE_FRACTION_SUM = "divergence_fraction does not sum to 1 at a node"
_ISSUE_ALL_FLOW = "divergence == 2 takes all flow"


def _numbers(values: pd.Series) -> NDArray[np.float64]:
    # A value that is not a number reads as missing.
    number: NDArray[np.float64] = pd.to_numeric(values, errors="coerce").to_numpy(
        dtype=np.float64, na_value=np.nan
    )

    return number


def _first_rows(net: pd.DataFrame, rows: NDArray[np.bool_]) -> list[Any]:
    # The flowlines of the selected rows, each once, in the order of its first
    # row in the input.
    ids: list[Any] = net["id"].to_numpy(dtype=object)[rows].tolist()

    return list(dict.fromkeys(ids))


def _not_number(values: pd.Series) -> NDArray[np.bool_]:
    # A value that is present and has no numeric reading, such as "minor". A
    # text that reads as a decimal number, "2" or "50", is that number
    # (`_numbers`); a missing value is not text.
    present = values.notna().to_numpy(dtype=bool)
    read = pd.to_numeric(values, errors="coerce").notna().to_numpy(dtype=bool)

    text: NDArray[np.bool_] = present & ~read

    return text


def _numbers_or_stop(
    net: pd.DataFrame,
    column: str,
    *,
    key: str,
    label: str,
    text_is_value: bool = False,
) -> NDArray[np.float64]:
    # The values of ``column``; a missing one stops the call with the catalog
    # message ``key``, listing each flowline once in input row order. A text
    # with no numeric reading reads as NaN, and is missing only unless
    # ``text_is_value``: a present text such as "None" is a value, left to the
    # caller to read or refuse.
    values = _numbers(net[column])
    if text_is_value:
        missing = net[column].isna().to_numpy(dtype=bool)
    else:
        missing = np.isnan(values)
    if missing.any():
        rows = _join(_first_rows(net, missing))
        raise HydroloomError(msg(key, column=label, rows=rows))

    return values


def _divergence_issues(
    net: pd.DataFrame, *, fraction_tol: float
) -> pd.DataFrame | None:
    """Return the rows failing a divergence check, or None (Definition checks 1 to 7).

    Features are grouped by ``fromnode``, each ``id`` once per group, its first
    row standing for it (D3-213); a missing ``fromnode`` is in no group.
    """
    absent = [c for c in ("fromnode", "divergence") if c not in net.columns]
    if absent:
        raise HydroloomError(
            msg("divergence_check_missing_columns", columns=_join(absent))
        )

    fromnode = net["fromnode"]
    present = fromnode.notna().to_numpy()
    divergence = _numbers(net["divergence"])
    has_fraction = "divergence_fraction" in net.columns
    fraction = (
        _numbers(net["divergence_fraction"])
        if has_fraction
        else np.full(len(net), np.nan)
    )

    features = pd.DataFrame(
        {
            "node": fromnode[present],
            "id": net.loc[present, "id"],
            "main": divergence[present] == 1,
            "fraction": fraction[present],
        }
    ).drop_duplicates(["node", "id"])
    groups = features.groupby("node", sort=False)
    count = fromnode.map(groups.size()).to_numpy(dtype=np.float64, na_value=np.nan)
    mains = fromnode.map(groups["main"].sum()).to_numpy(
        dtype=np.float64, na_value=np.nan
    )

    split = count > 1
    checks = [
        (~np.isin(divergence, [0, 1, 2]), _ISSUE_DIVERGENCE),
        (split & (mains != 1), _ISSUE_NOT_ONE_MAIN),
        (split & (divergence == 0), _ISSUE_ZERO_AT_SPLIT),
        ((count == 1) & np.isin(divergence, [1, 2]), _ISSUE_NO_SPLIT),
    ]
    if has_fraction:
        total = fromnode.map(groups["fraction"].sum()).to_numpy(
            dtype=np.float64, na_value=np.nan
        )
        checks += [
            (np.isnan(fraction) | (fraction < 0) | (fraction > 1), _ISSUE_FRACTION),
            (present & (np.abs(total - 1) > fraction_tol), _ISSUE_FRACTION_SUM),
            ((divergence == 2) & (fraction >= 1), _ISSUE_ALL_FLOW),
        ]

    flagged = np.zeros(len(net), dtype=bool)
    for failed, _ in checks:
        flagged |= failed
    rows = np.flatnonzero(flagged)
    if not rows.size:
        return None

    issues = ["; ".join(label for failed, label in checks if failed[i]) for i in rows]
    out = net.iloc[rows].reset_index(drop=True)

    return _insert_computed(
        out, "divergence_issue", pd.Series(issues, index=out.index, dtype=object)
    )


def _check_hy_graph_impl(net: pd.DataFrame) -> bool | pd.DataFrame:
    """List repeated (id, toid) pairs, then cycles (Algorithm steps 3 to 8)."""
    repeated = net.duplicated(["id", "toid"], keep=False).to_numpy()
    if repeated.any():
        pairs = pd.DataFrame(net.loc[repeated, ["id", "toid"]]).drop_duplicates()
        return pairs.reset_index(drop=True)

    # Dense positions; a toid that is no id gives no edge (I-4).
    codes, uniques = pd.factorize(net["id"])
    target = uniques.get_indexer(net["toid"])
    keep = target >= 0
    graph = _from_edges(
        uniques, codes[keep].astype(np.int64), target[keep].astype(np.int64), "to"
    )
    labels = walk.strong_components(graph.indptr, graph.indices)
    size = np.bincount(labels, minlength=len(uniques))

    # Step 6: a self-loop, or id and toid in one component of two or more.
    own = labels[codes]
    down = np.full(len(net), -1, dtype=np.int64)
    down[keep] = labels[target[keep]]
    marked = keep & ((codes == target) | ((own == down) & (size[own] > 1)))
    if not marked.any():
        return True

    # Step 8: components numbered by the byte order of their least id (D-1).
    rows = np.flatnonzero(marked)
    rank = _byte_rank(uniques)
    least = np.full(len(size), len(uniques), dtype=np.int64)
    np.minimum.at(least, labels, rank)
    found = np.unique(own[rows])
    number = np.zeros(len(size), dtype=np.int32)
    number[found[np.argsort(least[found], kind="stable")]] = np.arange(
        1, len(found) + 1, dtype=np.int32
    )

    out = net.iloc[rows].reset_index(drop=True)
    component = pd.Series(number[own[rows]], index=out.index, dtype=np.int32)
    reciprocal = pd.Series(size[own[rows]] == 2, index=out.index, dtype=bool)
    out = _insert_computed(out, "component", component)

    return _insert_computed(out, "reciprocal", reciprocal)


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    via={Representation.NODE: "add_toids"},
)
@doc("check_hy_graph")
def check_hy_graph(
    network: pd.DataFrame,
    *,
    divergence_check: bool = False,
    fraction_tol: float = 1e-6,
) -> bool | pd.DataFrame:
    """Check hy graph.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import check_hy_graph
    >>> net = pd.DataFrame({"id": [1, 2, 3, 4, 5], "toid": [2, 3, 4, 2, 0]})
    >>> check_hy_graph(net)
      id toid  component  reciprocal
    0  2    3          1       False
    1  3    4          1       False
    2  4    2          1       False
    >>> check_hy_graph(pd.DataFrame({"id": [1, 2], "toid": [2, 0]}))
    True
    """
    # The repeated-pair raise is skipped: step 3 lists those pairs (D3-166).
    df, _ = _as_hy(network, check_pairs=False)
    # Before the toid requirement, so a node table is checked too (Preconditions).
    if divergence_check:
        issues = _divergence_issues(df, fraction_tol=fraction_tol)
        if issues is not None:
            return issues

    native = {
        Representation.TOPO: _check_hy_graph_impl,
        Representation.FLOWNETWORK: _check_hy_graph_impl,
    }
    result: bool | pd.DataFrame = _route(df, check_hy_graph, native)

    return result


def _node_text(numbers: NDArray[np.int64]) -> pd.Series:
    # Node numbers are identifiers, decimal strings in Python (I-10).
    return pd.Series(numbers.astype(str).tolist(), dtype=object)


def _add_div_pairs(add_div: Any) -> tuple[list[str | None], list[str | None]]:
    """Read an add_div table by position: upstream, then downstream (Signature).

    Values are identifiers, typed as `as_hy` types ``id`` (I-1, I-2).
    """
    table = add_div if isinstance(add_div, pd.DataFrame) else pd.DataFrame(add_div)
    geometry = _geometry_name(table)
    if geometry is not None:
        table = pd.DataFrame(table.drop(columns=geometry))
    up, down = table.columns[0], table.columns[1]

    return (
        _identifier_values(table[up].reset_index(drop=True), up),
        _identifier_values(table[down].reset_index(drop=True), down),
    )


def _with_nodes(
    out: pd.DataFrame, fromnode: pd.Series, tonode: pd.Series
) -> pd.DataFrame:
    # fromnode and tonode after id and toid (Signature; position is not contract).
    out = out.reset_index(drop=True)
    at = out.columns.get_loc("toid" if "toid" in out.columns else "id") + 1
    out.insert(at, "fromnode", fromnode)
    out.insert(at + 1, "tonode", tonode)

    return out


def _dendritic_nodes(net: pd.DataFrame, *, add_div: Any, add: bool) -> pd.DataFrame:
    """Give each point of a unique-id toid table a number (Algorithm steps 4, 5)."""
    out = _sort_network_impl(net, split=False, outlets=None)
    n = len(out)
    ids = pd.Index(out["id"], dtype=object)
    target = ids.get_indexer(out["toid"])
    inside = target >= 0

    # Step 4: fromnode by position; an outlet ends at n + 1, n + 2, ...
    fromnode: NDArray[np.int64] = np.arange(1, n + 1, dtype=np.int64)
    tonode = np.zeros(n, dtype=np.int64)
    tonode[inside] = fromnode[target[inside]]
    tonode[~inside] = n + 1 + np.arange(int((~inside).sum()), dtype=np.int64)

    divergence = None
    if add_div is not None:
        fromnode, divergence = _add_div_nodes(
            out, add_div, fromnode=fromnode, tonode=tonode, target=target
        )

    nodes_from, nodes_to = _node_text(fromnode), _node_text(tonode)
    if not add:
        return pd.DataFrame(
            {
                "id": out["id"].reset_index(drop=True),
                "fromnode": nodes_from,
                "tonode": nodes_to,
            }
        )

    out = _with_nodes(out, nodes_from, nodes_to)
    if divergence is not None:
        out = _insert_computed(out, "divergence", divergence)

    return out


def _add_div_nodes(
    out: pd.DataFrame,
    add_div: Any,
    *,
    fromnode: NDArray[np.int64],
    tonode: NDArray[np.int64],
    target: NDArray[np.intp],
) -> tuple[NDArray[np.int64], pd.Series]:
    """Move each diverted flowline's fromnode and code divergence (step 5)."""
    n = len(out)
    ids = pd.Index(out["id"], dtype=object)
    inside = target >= 0
    fromnode = fromnode.copy()
    up_values, down_values = _add_div_pairs(add_div)
    pairs = pd.DataFrame(
        {
            "u": pd.Series(up_values, dtype=object),
            "d": pd.Series(down_values, dtype=object),
        }
    ).drop_duplicates()
    u = ids.get_indexer(pd.Index(pairs["u"], dtype=object))
    d = ids.get_indexer(pd.Index(pairs["d"], dtype=object))
    toids = out["toid"].to_numpy(dtype=object)
    held = np.zeros(len(pairs), dtype=bool)
    held[u >= 0] = toids[u[u >= 0]] == pairs["d"].to_numpy(dtype=object)[u >= 0]

    # Each diverted flowline d starts where its upstream flowlines end, through
    # add_div or toid, and no other flowline ends there.
    both = (u >= 0) & (d >= 0)
    moved = np.unique(d[both])
    is_moved = np.zeros(n, dtype=bool)
    is_moved[moved] = True
    toid_up = np.flatnonzero(inside & is_moved[np.maximum(target, 0)])
    into = pd.DataFrame(
        {
            "u": np.concatenate([u[both], toid_up]),
            "d": np.concatenate([d[both], target[toid_up]]),
        }
    ).drop_duplicates()
    ends = tonode[into["u"].to_numpy(dtype=np.int64)]
    into["t"] = ends
    groups = into.groupby("d", sort=True)["t"]
    low, high, size = groups.min(), groups.max(), groups.size()
    sharing = np.bincount(tonode, minlength=2 * n + 2)
    bad = (low != high) | (sharing[low.to_numpy(dtype=np.int64)] != size)
    if bad.any():
        rows = ids[bad.index.to_numpy()[bad.to_numpy()]].tolist()
        raise HydroloomError(msg("add_div_unrepresentable", rows=_join(rows)))
    fromnode[low.index.to_numpy(dtype=np.int64)] = low.to_numpy(dtype=np.int64)

    # Definition: 2 on a diverted flowline, 1 on the main path below the
    # divergence; a row toid holds is a main connection and codes nothing.
    code = np.zeros(n, dtype=np.int32)
    diverted = ~held
    main_up = u[diverted & (u >= 0)]
    main = target[main_up]
    code[main[main >= 0]] = 1
    code[d[diverted & (d >= 0)]] = 2

    return fromnode, pd.Series(code, dtype=np.int32)


def _junctions(
    net: pd.DataFrame, *, key: str, function: str | None = None
) -> tuple[NDArray[np.intp], pd.Index, NDArray[np.int64], NDArray[np.int64]]:
    """Give each flowline of an edge list its junction numbers, from id and toid.

    make_node_topology.md Algorithm step 6, which get_bridge_flowlines.md
    Algorithm step 2 also uses.

    Returns the dense position of each row's flowline, the flowlines in
    first-row order, and each flowline's fromnode and tonode, numbered from 1.
    ``key`` is the remedies key of the stop where no junction can start a
    flowline; ``function`` fills its placeholder of that name, where it has one.
    """
    codes, uniques = pd.factorize(net["id"])
    k = len(uniques)
    target = uniques.get_indexer(net["toid"])
    inside = target >= 0
    source, down = codes[inside], target[inside]

    # Each flowline's downstream set, as the sorted dense positions it holds; a
    # flowline with none holds a marker of its own, -1 - its position.
    empty = np.setdiff1d(np.arange(k, dtype=np.int64), source)
    keyed_by = np.concatenate([source, empty])
    keyed = np.concatenate([down, -1 - empty])
    order = np.lexsort((keyed, keyed_by))
    sets = pd.Series(keyed[order]).groupby(keyed_by[order], sort=True).agg(tuple)

    # Walk in identifier byte order (D-1): a new set takes the next number, an
    # empty set a number of its own.
    rank = _byte_rank(uniques)
    walk_order = np.argsort(rank, kind="stable")
    walk_codes, walk_sets = pd.factorize(sets.to_numpy(dtype=object)[walk_order])
    tonode = np.zeros(k, dtype=np.int64)
    tonode[walk_order] = walk_codes + 1
    count = len(walk_sets)

    # A flowline starts where the flowlines draining to it end; they must
    # share one set.
    low = np.full(k, count + 1, dtype=np.int64)
    high = np.zeros(k, dtype=np.int64)
    np.minimum.at(low, down, tonode[source])
    np.maximum.at(high, down, tonode[source])
    reached = np.zeros(k, dtype=bool)
    reached[down] = True
    bad = reached & (low != high)
    if bad.any():
        rows = uniques[bad].tolist()
        fields = {} if function is None else {"function": function}
        raise HydroloomError(msg(key, rows=_join(rows), **fields))
    fromnode = np.where(reached, low, 0)
    head = walk_order[~reached[walk_order]]
    fromnode[head] = count + 1 + np.arange(len(head), dtype=np.int64)

    return codes, uniques, fromnode, tonode


def _nondendritic_nodes(
    net: pd.DataFrame, *, add: bool, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Give each point of an edge list that keeps every connection a number (step 6)."""
    codes, uniques, fromnode, tonode = _junctions(
        net, key="node_topology_unrepresentable"
    )

    nodes = pd.DataFrame(
        {
            "id": pd.Series(uniques.to_numpy(dtype=object), dtype=object),
            "fromnode": _node_text(fromnode),
            "tonode": _node_text(tonode),
        }
    )
    if not add:
        return nodes

    # Step 7: one row per flowline from the columns that describe it.
    geometry = _geometry_name(net)
    drop = [c for c in ("toid", "upmain", "downmain", geometry) if c in net.columns]
    attrs = pd.DataFrame(net.drop(columns=drop)).drop_duplicates()
    differ = attrs["id"].duplicated(keep=False).to_numpy()
    if differ.any():
        # The first column, other than id, whose rows disagree within an id;
        # the flowlines in output row order, as the caller named the column.
        for column in attrs.columns.drop("id"):
            distinct = attrs.groupby("id", sort=False)[column].nunique(dropna=False)
            if (distinct > 1).any():
                rows = distinct.index[(distinct > 1).to_numpy()].tolist()
                raise HydroloomError(
                    msg(
                        "node_topology_rows_differ",
                        column=_caller(labels, str(column)),
                        rows=_join(rows),
                    )
                )
    attrs = attrs.reset_index(drop=True)
    out = _with_nodes(attrs, nodes["fromnode"], nodes["tonode"])
    if geometry is None:
        return out

    _, first = np.unique(codes, return_index=True)
    out[geometry] = net.geometry.array[first]

    return gpd.GeoDataFrame(out, geometry=geometry)


def _make_node_topology_impl(
    net: pd.DataFrame,
    *,
    add_div: Any,
    add: bool,
    labels: Mapping[Any, str] | None = None,
) -> pd.DataFrame:
    """Choose the route (Algorithm step 3)."""
    if add_div is True:
        return _nondendritic_nodes(net, add=add, labels=labels)
    if not net["id"].is_unique:
        raise HydroloomError(msg("add_div_true_required"))

    return _dendritic_nodes(net, add_div=add_div, add=add)


@requires(Representation.TOPO, Representation.FLOWNETWORK)
@doc("make_node_topology")
def make_node_topology(
    network: pd.DataFrame,
    *,
    add_div: pd.DataFrame | bool | None = None,
    add: bool = True,
) -> pd.DataFrame:
    """Make node topology.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import make_node_topology
    >>> net = pd.DataFrame({"id": [1, 2, 3, 4], "toid": [2, 4, 4, 0]})
    >>> out = make_node_topology(net, add=False)
    >>> out.to_numpy().tolist()
    [['1', '1', '2'], ['2', '2', '4'], ['3', '3', '4'], ['4', '4', '5']]
    >>> edges = pd.DataFrame({"id": [1, 1, 2, 3], "toid": [2, 3, 0, 0]})
    >>> make_node_topology(edges, add_div=True).to_numpy().tolist()
    [['1', '4', '1'], ['2', '1', '2'], ['3', '1', '3']]
    """
    # Step 2: False is absent; a bool-like True takes the edge-list route.
    if isinstance(add_div, bool | np.bool_):
        add_div = True if add_div else None

    df, names = _as_hy(network)
    current = _classify(df)
    if current is Representation.NODE or (
        current is not Representation.HY and {"fromnode", "tonode"} & set(df.columns)
    ):
        raise RepresentationError(msg("node_topology_present"))
    if not add and isinstance(df, gpd.GeoDataFrame):
        df = pd.DataFrame(df.drop(columns=df.geometry.name))

    native = {
        Representation.TOPO: _make_node_topology_impl,
        Representation.FLOWNETWORK: _make_node_topology_impl,
    }
    out: pd.DataFrame = _route(
        df, make_node_topology, native, add_div=add_div, add=add, labels=names
    )

    return _hy_reverse(out, names)


def _get_bridge_flowlines_impl(
    net: pd.DataFrame, function: str = "get_bridge_flowlines"
) -> pd.Index:
    """Return the bridge flowlines of an id/toid table (get_bridge_flowlines.md).

    Junctions come from id and toid alone (Algorithm step 2); each flowline is
    one undirected edge between its start and end junction (step 4).
    ``function`` is the function called, for the stop on junctions that cannot
    be built.
    """
    _, uniques, fromnode, tonode = _junctions(
        net, key="bridge_junctions_unrepresentable", function=function
    )
    k = len(uniques)
    if k == 0:
        return pd.Index([], dtype=object, name="id")

    # Junction numbers start at 1; dense positions at 0.
    start, end = fromnode - 1, tonode - 1
    owner = np.concatenate([start, end])
    p = int(owner.max()) + 1
    edges = np.arange(k, dtype=np.int64)
    indptr, indices, order = csr.from_edges(
        owner, np.concatenate([end, start]), p, np.zeros(p, dtype=np.int64)
    )
    edge_id = np.concatenate([edges, edges])[order]
    bridges = sequential.find_bridges(indptr, indices, edge_id, np.int64(k))

    return pd.Index(uniques.to_numpy(dtype=object)[bridges], dtype=object, name="id")


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _to_flownetwork_node},
    via={Representation.NODE: "to_flownetwork"},
)
@doc("get_bridge_flowlines")
def get_bridge_flowlines(network: pd.DataFrame) -> pd.Index:
    """Get bridge flowlines.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import get_bridge_flowlines
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 1, 2, 3, 4, 6, 7, 5],
    ...         "toid": [2, 6, 4, 4, 5, 7, 5, 0],
    ...     }
    ... )
    >>> get_bridge_flowlines(net).tolist()
    ['1', '3', '5']
    """
    df, _ = _as_hy(network)
    native = {
        Representation.TOPO: _get_bridge_flowlines_impl,
        Representation.FLOWNETWORK: _get_bridge_flowlines_impl,
    }
    out: pd.Index = _route(df, get_bridge_flowlines, native)

    return out


def _reach(index: IndexIds, starts: NDArray[np.bool_]) -> NDArray[np.bool_]:
    """Flowlines a walk from every start reaches, starts included (Definition).

    Only the set is read, so sibling order (D-5, D-6) does not reach the result.
    """
    visit, _, _ = sequential.dfs_paths(
        index.indptr,
        index.indices,
        np.flatnonzero(starts).astype(np.int64),
        main=None,
        reset=False,
    )
    reached = np.zeros(len(starts), dtype=bool)
    reached[visit] = True

    return reached


def _kept(
    o: int,
    *,
    down: IndexIds,
    up: IndexIds,
    terminal: NDArray[np.bool_],
    codes: NDArray[np.intp],
    fromnode: pd.Series,
    tonode: pd.Series,
    only_up: bool,
) -> NDArray[np.bool_]:
    """K(o) for one outlet (Algorithm steps 4 and 5, Postconditions)."""
    k = len(terminal)
    start = np.zeros(k, dtype=bool)
    start[o] = True
    kept = _reach(up, start)
    if only_up:
        return kept

    # Flowlines starting where the outlet ends are below it.
    outlet_ends = tonode[codes == o].dropna()
    has_from = fromnode.notna().to_numpy()
    below_outlet = fromnode.isin(outlet_ends).to_numpy()
    while True:
        rows = kept[codes]
        ends = tonode[rows].dropna()
        missed_rows = ~rows & has_from & fromnode.isin(ends).to_numpy() & ~below_outlet
        if not missed_rows.any():
            return kept
        missed = np.zeros(k, dtype=bool)
        missed[codes[missed_rows]] = True
        # M taken whole: every terminal its walk reaches, M's own included.
        kept |= _reach(up, _reach(down, missed) & terminal)


def _subset_network_impl(
    net: pd.DataFrame, *, outlet: Any, only_up: bool
) -> pd.DataFrame:
    """Keep the flowlines of each outlet, in input row order (subset_network.md)."""
    # Step 2: every outlet an id; each value named once, in the order given.
    # A missing scalar is one missing outlet, as [None] is (Preconditions).
    if outlet is None or outlet is pd.NA:
        outlet = [outlet]
    values = _outlet_values(outlet)
    ids = set(net["id"])
    absent = [v for v in values if v not in ids]
    if absent:
        names = _join(list(dict.fromkeys(absent)))
        raise HydroloomError(msg("outlet_not_in_network", outlets=names))

    # Step 3: toid gives the connections where present; else every node
    # connection, each path leaving a divergence kept.
    if "toid" in net.columns:
        edges = pd.DataFrame(net[["id", "toid"]])
    else:
        nodes = pd.DataFrame(net[["id", "fromnode", "tonode"]])
        edges = _add_toids_impl(nodes, return_dendritic=False)[["id", "toid"]]
    down, up = cast(tuple[IndexIds, IndexIds], _make_index_ids_impl(edges, mode="both"))
    uniques = down.uniques
    codes = uniques.get_indexer(net["id"])

    # A terminal: a flowline with a row whose toid is no id (I-4).
    edge_codes = uniques.get_indexer(edges["id"])
    leaves = uniques.get_indexer(edges["toid"]) < 0
    terminal = np.zeros(len(uniques), dtype=bool)
    terminal[edge_codes[leaves]] = True

    # Steps 4 and 5: each distinct outlet alone, then the union.
    fromnode = net["fromnode"].reset_index(drop=True)
    tonode = net["tonode"].reset_index(drop=True)
    kept = np.zeros(len(uniques), dtype=bool)
    for o in np.unique(uniques.get_indexer(pd.Index(values, dtype=object))):
        kept |= _kept(
            int(o),
            down=down,
            up=up,
            terminal=terminal,
            codes=codes,
            fromnode=fromnode,
            tonode=tonode,
            only_up=only_up,
        )

    # Step 6: each row takes the line of its flowline's first row (G-14).
    geometry = _geometry_name(net)
    rows = np.flatnonzero(kept[codes])
    out = net.iloc[rows].reset_index(drop=True)
    if geometry is not None and len(net):
        _, first = np.unique(codes, return_index=True)
        out[geometry] = net.geometry.array[first[codes[rows]]]

    return out


@requires(
    Representation.NODE,
    via={
        Representation.TOPO: "make_node_topology",
        Representation.FLOWNETWORK: "make_node_topology",
    },
)
@doc("subset_network")
def subset_network(
    network: pd.DataFrame,
    outlet: str | int | Sequence[str | int],
    *,
    only_up: bool = False,
) -> pd.DataFrame:
    """Subset a network upstream of an outlet.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import subset_network
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4, 5, 6],
    ...         "fromnode": [10, 20, 20, 30, 40, 50],
    ...         "tonode": [20, 30, 40, 40, 50, 60],
    ...     }
    ... )
    >>> subset_network(net, 4, only_up=True)["id"].tolist()
    ['1', '2', '4']
    >>> subset_network(net, 4)["id"].tolist()
    ['1', '2', '3', '4', '5', '6']
    """
    df, names = _as_hy(network)
    current = _classify(df)
    nodes = {"fromnode", "tonode"} <= set(df.columns)
    if current is Representation.NODE:
        native = {Representation.NODE: _subset_network_impl}
        out: pd.DataFrame = _route(
            df, subset_network, native, outlet=outlet, only_up=only_up
        )
    elif current is not Representation.HY and nodes:
        # A toid table or flownetwork carrying nodes: walked on its own toid,
        # the node downcast of Preconditions (D3-32). Called outside _route
        # because the registry needs NODE only, so capabilities reports the
        # make_node_topology via for these (hy_capabilities.md code table);
        # _route would raise needs_node here.
        out = _subset_network_impl(df, outlet=outlet, only_up=only_up)
    else:
        raise _node_stop("subset_network", df, nodes)

    return _hy_reverse(out, names)


# The values that are no name (add_levelpaths.md Algorithm step 4).
_NO_NAME = ("", " ", "-1", -1)


def _name_codes(values: pd.Series) -> NDArray[np.int64]:
    """Give each distinct name a code, -1 where there is no name (step 4).

    A missing value, ``""``, ``" "`` and ``-1`` (text or number) are no name;
    every other value is a name, compared by value.
    """
    names = values.astype(object)
    codes, _ = pd.factorize(names.mask(names.isna() | names.isin(_NO_NAME)))
    result: NDArray[np.int64] = codes.astype(np.int64)

    return result


def _main_rows(net: pd.DataFrame) -> NDArray[np.bool_]:
    """Return the rows that are a flowline's main downstream connection (step 5).

    A connection is minor where its ``toid`` is a flowline coded ``divergence``
    greater than 1; a missing ``divergence`` is not minor. A flowline with two
    or more rows keeps the one that is not minor, and stops if there is not
    exactly one. A flowline with one row keeps it and warns when it is minor.
    """
    codes, uniques = pd.factorize(net["id"])
    k = len(uniques)
    target = uniques.get_indexer(net["toid"])
    inside = target >= 0
    _, first = np.unique(codes, return_index=True)
    by_id = _numbers(net["divergence"])[first]

    down = np.full(len(net), np.nan)
    down[inside] = by_id[target[inside]]
    with np.errstate(invalid="ignore"):
        minor = down > 1

    rows = np.bincount(codes, minlength=k)[codes]
    mains = np.bincount(codes[~minor], minlength=k)[codes]
    toids = net["toid"].to_numpy(dtype=object)

    def named(chosen: NDArray[np.bool_]) -> str:
        return _join([t for t in dict.fromkeys(toids[chosen].tolist()) if t != ""])

    invalid = (rows >= 2) & (mains != 1)
    if invalid.any():
        raise HydroloomError(msg("divergence_coding_invalid", rows=named(invalid)))
    lone = minor & (rows == 1)
    if lone.any():
        warnings.warn(
            msg("divergence_minor_only_path", rows=named(lone)),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    keep: NDArray[np.bool_] = ~(minor & (rows >= 2))

    return keep


def _put_column(out: pd.DataFrame, name: str, values: pd.Series) -> pd.DataFrame:
    # An input column of the name is replaced in its place; a new one is
    # appended before the geometry (D-14).
    if name in out.columns:
        out[name] = values

        return out

    return _insert_computed(out, name, values)


def _levelpath_topo_sort(net: pd.DataFrame) -> NDArray[np.int32]:
    # add_topo_sort on the input as given, a flownetwork included; the value
    # of each flowline from its first sorted row (step 5).
    pair = net[["id", "toid"]]
    ordered = _add_topo_sort_impl(pair, outlets=None).drop_duplicates("id")
    at = pd.Index(ordered["id"]).get_indexer(net["id"])
    values: NDArray[np.int32] = ordered["topo_sort"].to_numpy(dtype=np.int32)[at]

    return values


def _as_count(values: pd.Series) -> pd.Series:
    # A supplied topo_sort of whole numbers within 32 bits is a count, int32
    # (I-9); any other column is returned as it arrived.
    types = pd.api.types
    if not types.is_numeric_dtype(values) or types.is_bool_dtype(values):
        return values
    number = values.to_numpy(dtype=np.float64, na_value=np.nan)
    whole = np.isfinite(number).all() and (np.mod(number, 1) == 0).all()
    if whole and (np.abs(number) <= np.iinfo(np.int32).max).all():
        return values.astype(np.int32)

    return values


def _zero_row_levelpaths(net: pd.DataFrame) -> pd.DataFrame:
    # Step 2: the three columns, typed, with no rows (I-11).
    out = net.reset_index(drop=True)
    empty = pd.Series([], index=out.index, dtype=object)
    out = _put_column(out, "levelpath_outlet_id", empty)
    if "topo_sort" not in out.columns:
        out = _put_column(
            out, "topo_sort", pd.Series([], index=out.index, dtype=np.int32)
        )
    else:
        out = _put_column(out, "topo_sort", _as_count(out["topo_sort"]))

    return _put_column(out, "levelpath", empty)


def _add_levelpaths_impl(
    net: pd.DataFrame,
    *,
    name_col: str,
    weight_col: str,
    weight_label: str,
    override_factor: float | None,
) -> pd.DataFrame:
    """Assign level paths on a topo or flownetwork frame (add_levelpaths.md).

    Rows come back in input order (D-14), the main connection of a flowline
    only where ``id`` repeats.
    """
    # Step 3: divergence first, then the weights.
    if not net["id"].is_unique and "divergence" not in net.columns:
        raise HydroloomError(msg("divergence_required", function="add_levelpaths"))
    weight = _numbers_or_stop(net, weight_col, key="weight_missing", label=weight_label)
    if len(net) == 0:
        return _zero_row_levelpaths(net)

    # Step 5: topo_sort, then the dendritic network, one row per flowline.
    computed = "topo_sort" not in net.columns
    topo: Any = _levelpath_topo_sort(net) if computed else net["topo_sort"].to_numpy()
    keep = np.ones(len(net), dtype=bool) if net["id"].is_unique else _main_rows(net)
    rows = np.flatnonzero(keep)
    out = net.iloc[rows].reset_index(drop=True)
    topo, weight = topo[rows], weight[rows]

    # Priority: the name against the name of the flowline it drains to.
    n = len(out)
    ids = out["id"].to_numpy(dtype=object)
    down = pd.Index(ids).get_indexer(out["toid"])
    inside = down >= 0
    code = _name_codes(out[name_col])
    priority = np.full(n, 3, dtype=np.int64)
    priority[code >= 0] = 2
    priority[inside & (code >= 0) & (code == code[np.maximum(down, 0)])] = 1

    # Step 6.
    if override_factor is not None:
        weight[priority == 1] *= float(override_factor)
        priority[:] = 1

    # Steps 7 and 8: the upstream CSR, ranked by identifier byte order.
    rank = _byte_rank(ids)
    indptr, indices, _ = csr.from_edges(
        down[inside].astype(np.int64),
        np.flatnonzero(inside).astype(np.int64),
        n,
        rank,
    )
    outlet = sequential.level_paths(indptr, indices, priority, weight, rank)

    # Step 9: the topo_sort and id of each level path's outlet.
    text = np.asarray(_identifier_values(pd.Series(topo), "topo_sort"), dtype=object)
    outlet_id = pd.Series(ids[outlet], index=out.index, dtype=object)
    levelpath = pd.Series(text[outlet], index=out.index, dtype=object)
    out = _put_column(out, "levelpath_outlet_id", outlet_id)
    if computed:
        out = _put_column(
            out, "topo_sort", pd.Series(topo, index=out.index, dtype=np.int32)
        )
    else:
        out = _put_column(out, "topo_sort", _as_count(out["topo_sort"]))

    return _put_column(out, "levelpath", levelpath)


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _node_to_topo},
    via={Representation.NODE: "add_toids"},
)
@doc("add_levelpaths")
def add_levelpaths(
    network: pd.DataFrame,
    name_attribute: str,
    weight_attribute: str,
    *,
    override_factor: float | None = None,
) -> pd.DataFrame:
    """Add level paths.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_levelpaths
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [3, 3, 0],
    ...         "topo_sort": [3, 2, 1],
    ...         "name": ["A", "B", "A"],
    ...         "weight": [1.0, 5.0, 9.0],
    ...     }
    ... )
    >>> out = add_levelpaths(net, "name", "weight")
    >>> out["levelpath"].tolist()
    ['1', '2', '1']
    >>> out["levelpath_outlet_id"].tolist()
    ['3', '2', '3']
    """
    df, names = _as_hy(network)
    # The attributes align as the table does (Signature); an alias or a hy
    # name reads the same column.
    name_col = names.get(name_attribute, name_attribute)
    weight_col = names.get(weight_attribute, weight_attribute)
    if name_col not in df.columns:
        raise KeyError(name_attribute)
    if weight_col not in df.columns:
        raise KeyError(weight_attribute)

    native = {
        Representation.TOPO: _add_levelpaths_impl,
        Representation.FLOWNETWORK: _add_levelpaths_impl,
    }
    out: pd.DataFrame = _route(
        df,
        add_levelpaths,
        native,
        name_col=name_col,
        weight_col=weight_col,
        weight_label=weight_attribute,
        override_factor=override_factor,
    )

    return _hy_reverse(out, names)


def _pfafstetter_columns(
    net: pd.DataFrame, labels: dict[str, str]
) -> dict[str, NDArray[Any]]:
    """Check the three columns the codes read and return them as arrays.

    add_pfafstetter.md Algorithm step 2: the drainage area column, then a
    missing value in ``topo_sort``, ``levelpath``, ``total_da_sqkm``, in that
    order, the first one that has one named as the caller gave it.
    """
    if "total_da_sqkm" not in net.columns:
        raise HydroloomError(msg("drainage_area_required"))

    key = "pfafstetter_value_missing"
    topo = _numbers_or_stop(net, "topo_sort", key=key, label=labels["topo_sort"])
    # levelpath is not numeric, so its gap is read here.
    level = net["levelpath"].to_numpy(dtype=object)
    gap = np.asarray(pd.isna(level), dtype=bool)
    if gap.any():
        rows = _join(_first_rows(net, gap))
        raise HydroloomError(msg(key, column=labels["levelpath"], rows=rows))

    area = _numbers_or_stop(
        net, "total_da_sqkm", key=key, label=labels["total_da_sqkm"]
    )

    return {"topo_sort": topo, "levelpath": level, "total_da_sqkm": area}


def _add_pfafstetter_impl(
    net: pd.DataFrame, *, max_level: int, labels: dict[str, str]
) -> pd.DataFrame:
    """Add the Pfafstetter code columns to a topo frame (add_pfafstetter.md).

    Rows stay in input order (D-14). The codes are ``float64`` (Signature); an
    input column of a code name is replaced in its place (B-4).
    """
    values = _pfafstetter_columns(net, labels)
    n = len(net)
    if n == 0:
        codes: NDArray[np.int64] = np.zeros((0, max_level), dtype=np.int64)
    else:
        # Step 4: dense positions, the upstream CSR, the level path outlets
        # and the byte rank of each id.
        ids = net["id"].to_numpy(dtype=object)
        rank = _byte_rank(ids)
        down = pd.Index(ids).get_indexer(net["toid"]).astype(np.int64)
        inside = down >= 0
        indptr, indices, _ = csr.from_edges(
            down[inside], np.flatnonzero(inside).astype(np.int64), n, rank
        )
        topo = values["topo_sort"].astype(np.int64)
        path, _ = pd.factorize(values["levelpath"])
        path = path.astype(np.int64)
        order = np.lexsort((topo, path))
        first = np.ones(n, dtype=bool)
        first[1:] = path[order][1:] != path[order][:-1]
        outlet = order[first][path]

        # Step 5.
        codes = sequential.pfafstetter(
            indptr, indices, outlet, topo, values["total_da_sqkm"], rank, max_level
        )

    out = net
    for level in range(1, max_level + 1):
        column = pd.Series(codes[:, level - 1], index=out.index, dtype=np.float64)
        out = _put_column(out, f"pf_level_{level}", column)

    return out


@requires(
    Representation.TOPO,
    convert={Representation.NODE: _node_to_topo},
    columns=["topo_sort", "levelpath", "total_da_sqkm"],
    via={Representation.NODE: "add_toids"},
)
@doc("add_pfafstetter")
def add_pfafstetter(network: pd.DataFrame, *, max_level: int = 2) -> pd.DataFrame:
    """Add Pfafstetter codes.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_pfafstetter
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4],
    ...         "toid": [0, 1, 2, 2],
    ...         "topo_sort": [1, 2, 3, 4],
    ...         "levelpath": [1, 1, 1, 4],
    ...         "total_da_sqkm": [10.0, 9.0, 5.0, 3.0],
    ...     }
    ... )
    >>> out = add_pfafstetter(net, max_level=2)
    >>> out["pf_level_1"].tolist()
    [1.0, 1.0, 3.0, 2.0]
    >>> out["pf_level_2"].tolist()
    [11.0, 11.0, 31.0, 21.0]
    """
    if (
        isinstance(max_level, bool)
        or not isinstance(max_level, int | np.integer)
        or max_level < 1
    ):
        raise HydroloomError(msg("max_level_invalid"))

    df, names = _as_hy(network)
    current = _classify(df)
    # A hy table and a flownetwork have no single downstream flowline to
    # follow; a table without the pair add_levelpaths returns has no river.
    reads = ("topo_sort", "levelpath")
    if current in (Representation.HY, Representation.FLOWNETWORK) or not set(
        reads
    ) <= set(df.columns):
        raise _needs_leveled("add_pfafstetter", df, reads)

    # The stops give a column as the caller named it.
    labels = {
        column: next((k for k, v in names.items() if v == column), column)
        for column in ("topo_sort", "levelpath", "total_da_sqkm")
    }
    native = {Representation.TOPO: _add_pfafstetter_impl}
    out: pd.DataFrame = _route(
        df, add_pfafstetter, native, max_level=int(max_level), labels=labels
    )
    if "toid" not in df.columns:
        # The toid a node table's conversion built is not returned (B-2).
        out = out.drop(columns="toid")

    return _hy_reverse(out, names)


def _add_pathlength_impl(
    net: pd.DataFrame, *, length_label: str = "length_km"
) -> pd.DataFrame:
    """Sum the lengths downstream of each flowline (add_pathlength.md steps 2 to 6).

    Rows stay in input order (D-14). A ``toid`` that is no ``id`` is terminal
    (I-4) and the flowline an outlet, path length 0. A flowline with no length
    stops the call, whether or not any flowline lies upstream of it (S-6).
    """
    if "length_km" not in net.columns:
        raise KeyError("length_km")

    n = len(net)
    length = _numbers_or_stop(
        net, "length_km", key="length_missing", label=length_label
    )
    if n == 0:
        total: NDArray[np.float64] = np.zeros(0, dtype=np.float64)
    else:
        # Step 3: the sort stops on a cycle; reversed, each flowline follows
        # the flowline it drains to.
        ids = pd.Index(net["id"])
        pair = net[["id", "toid"]]
        ordered = _sort_network_impl(pair, split=False, outlets=None)
        order = ids.get_indexer(ordered["id"])[::-1].astype(np.int64)

        # Step 4: the downstream position, -1 where toid is terminal.
        down = ids.get_indexer(net["toid"]).astype(np.int64)
        total = accumulate.downstream_sum(down, length, order)

    return _put_column(
        net, "pathlength_km", pd.Series(total, index=net.index, dtype=np.float64)
    )


@requires(
    Representation.TOPO,
    convert={Representation.NODE: _node_to_topo},
    columns=["length_km"],
    via={Representation.NODE: "add_toids"},
)
@doc("add_pathlength")
def add_pathlength(network: pd.DataFrame) -> pd.DataFrame:
    """Add path length.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_pathlength
    >>> net = pd.DataFrame(
    ...     {"id": [1, 2, 3], "toid": [2, 3, 0], "length_km": [1.5, 2.0, 4.0]}
    ... )
    >>> add_pathlength(net)["pathlength_km"].tolist()
    [6.0, 4.0, 0.0]
    """
    df, names = _as_hy(network)
    # The stop on a missing length gives the column as the caller named it.
    label = next((k for k, v in names.items() if v == "length_km"), "length_km")
    native = {Representation.TOPO: _add_pathlength_impl}
    out: pd.DataFrame = _route(df, add_pathlength, native, length_label=label)

    return _hy_reverse(out, names)


def _node_to_edges(net: pd.DataFrame) -> pd.DataFrame:
    # The node route of accumulate_downstream: add_toids keeping every
    # downstream connection, with no message (A-3, A-12).
    return _add_toids_impl(net, return_dendritic=False)


def _accumulate_downstream_impl(
    net: pd.DataFrame,
    *,
    var: str,
    labels: Mapping[str, str],
    total: bool,
) -> pd.Series:
    """Accumulate ``var`` per flowline (accumulate_downstream.md steps 2 to 6).

    Returns the value of each flowline, indexed by ``id`` in first-row order.
    The caller joins it to the input rows (step 7). A missing value or a
    disagreement stops the call before the sort, so before a cycle (S-6).
    """
    n = len(net)
    if n == 0:
        return pd.Series([], index=pd.Index([], dtype=object), dtype=np.float64)

    # Step 3: the route, and the columns it reads.
    splits = not net["id"].is_unique
    # Total routing reads neither divergence nor divergence_fraction; beside
    # divergence_fraction the divergence column is not read, so not required.
    if (
        splits
        and not total
        and "divergence" not in net.columns
        and "divergence_fraction" not in net.columns
    ):
        raise KeyError("divergence")
    read = [var]
    if splits and not total:
        # Beside divergence_fraction, f(i) is the fraction and divergence is
        # not read, so it passes through unchecked (RULES B-2).
        if "divergence_fraction" in net.columns:
            read.append("divergence_fraction")
        else:
            read.append("divergence")
    # A divergence that is present text is not missing: it is read below or
    # refused, and "None" is a value, not a missing one (SPEC I-16).
    values = {
        column: _numbers_or_stop(
            net,
            column,
            key="accumulate_value_missing",
            label=labels[column],
            text_is_value=column == "divergence",
        )
        for column in read
    }

    # A divergence with no numeric reading, read only where it decides f(i).
    if "divergence" in read:
        text = _not_number(net["divergence"])
        if text.any():
            raise HydroloomError(
                msg(
                    "accumulate_divergence_not_number",
                    column=labels["divergence"],
                    rows=_join(_first_rows(net, text)),
                )
            )

    codes, uniques = pd.factorize(net["id"])
    k = len(uniques)
    if splits:
        for column in read:
            distinct = pd.Series(values[column]).groupby(codes).nunique()
            bad = (distinct > 1).to_numpy()
            if bad.any():
                rows = _join(uniques[bad].tolist())
                raise HydroloomError(
                    msg(
                        "accumulate_value_inconsistent",
                        column=labels[column],
                        rows=rows,
                    )
                )

    # One row per flowline from here, the first of its rows.
    first = np.unique(codes, return_index=True)[1]
    value = values[var][first]
    factor: NDArray[np.float64] = np.ones(k, dtype=np.float64)
    if splits and not total:
        if "divergence_fraction" in values:
            factor = values["divergence_fraction"][first]
        else:
            factor = np.where(values["divergence"][first] == 2, 0.0, 1.0)

    # Step 4: the sort stops on a cycle; the index lists who drains to whom.
    pair = pd.DataFrame(net[["id", "toid"]])
    ordered = _sort_network_impl(pair, split=False, outlets=None)
    order = pd.unique(uniques.get_indexer(ordered["id"])).astype(np.int64)
    up = cast(IndexIds, _make_index_ids_impl(pair, mode="from"))

    # Steps 5 and 6. On the dendritic route every flowline is a bridge, so
    # total routing is the apportioned sum there.
    result: NDArray[np.float64]
    if total and splits:
        bridge = np.zeros(k, dtype=np.int64)
        bridge[
            uniques.get_indexer(
                _get_bridge_flowlines_impl(pair, "accumulate_downstream")
            )
        ] = 1
        result = accumulate.upstream_total(up.indptr, up.indices, value, bridge, order)
    else:
        result = accumulate.upstream_sum(up.indptr, up.indices, value, factor, order)

    return pd.Series(result, index=pd.Index(uniques, dtype=object), dtype=np.float64)


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _node_to_edges},
    via={Representation.NODE: "add_toids"},
)
@doc("accumulate_downstream")
def accumulate_downstream(
    network: pd.DataFrame, var: str, *, total: bool = False
) -> pd.Series:
    """Accumulate a variable downstream.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import accumulate_downstream
    >>> net = pd.DataFrame(
    ...     {"id": [1, 2, 3, 4], "toid": [3, 3, 4, 0], "da_sqkm": [1.0, 2.0, 3.0, 4.0]}
    ... )
    >>> accumulate_downstream(net, "da_sqkm").tolist()
    [1.0, 2.0, 6.0, 10.0]
    """
    # A column the caller's table does not have, before name alignment.
    if var not in network.columns:
        raise KeyError(var)

    df, names = _as_hy(network)
    hy_var = names.get(var, var)

    def caller(term: str) -> str:
        # The stops give a column as the caller named it.
        return next((k for k, v in names.items() if v == term), term)

    labels = {
        hy_var: var,
        "divergence": caller("divergence"),
        "divergence_fraction": caller("divergence_fraction"),
    }
    native = {
        Representation.TOPO: _accumulate_downstream_impl,
        Representation.FLOWNETWORK: _accumulate_downstream_impl,
    }
    totals: pd.Series = _route(
        df, accumulate_downstream, native, var=hy_var, labels=labels, total=bool(total)
    )

    # Step 7: each input row takes the value of its flowline.
    values = totals.reindex(pd.Index(df["id"], dtype=object)).to_numpy(dtype=np.float64)

    return pd.Series(values, index=network.index, name=var, dtype=np.float64)


def _check_one_pair(ends: pd.DataFrame, uniques: pd.Index) -> None:
    # A flowline has one pair of ends: stop naming the flowlines whose rows
    # give more than one, each once, in first-row order. ``ends`` holds the
    # distinct (u, from, to) rows in input order, u a position in ``uniques``.
    several = ends["u"].duplicated(keep=False).to_numpy()
    if several.any():
        rows = uniques[pd.unique(ends["u"].to_numpy()[several])].tolist()
        raise RepresentationError(msg("node_id_repeated", rows=_join(rows)))


def _stream_connections(
    net: pd.DataFrame, codes: NDArray[np.int64], uniques: pd.Index
) -> tuple[NDArray[np.int64], NDArray[np.int64], NDArray[np.object_]]:
    """Return every downstream connection as (upstream, downstream, label).

    Positions are the flowline codes of ``uniques``; the downstream position is
    -1 for a connection that leaves the table (the outlet value included), and
    the label is the id (or the outside ``toid``) it reaches. A table that carries ``fromnode`` and
    ``tonode`` is read through its nodes, in the order of the upstream
    flowline and then the downstream one; any other table through the ``toid``
    of each row, in row order (add_streamorder.md Preconditions, Algorithm
    step 1).
    """
    names = uniques.to_numpy(dtype=object)
    if {"fromnode", "tonode"} <= set(net.columns):
        nodes = pd.DataFrame(
            {"u": codes, "from": net["fromnode"], "to": net["tonode"]}
        ).drop_duplicates()
        # A flowline has one pair of ends (add_streamorder.md Preconditions).
        _check_one_pair(nodes, uniques)
        up = nodes.loc[nodes["to"].notna(), ["u", "to"]]
        down = nodes.loc[nodes["from"].notna(), ["u", "from"]]
        pairs = up.merge(down, left_on="to", right_on="from", suffixes=("_up", "_down"))
        pairs = (
            pairs[["u_up", "u_down"]]
            .drop_duplicates()
            .sort_values(["u_up", "u_down"], kind="stable")
        )
        source = pairs["u_up"].to_numpy(dtype=np.int64)
        target = pairs["u_down"].to_numpy(dtype=np.int64)

        return source, target, names[target]

    # Every row is a connection; one whose toid is not an id in the table, the
    # outlet value included, leaves the table.
    toids = net["toid"].to_numpy(dtype=object)
    target = uniques.get_indexer(net["toid"]).astype(np.int64)

    return codes, target, toids


def _flowline_divergence(
    net: pd.DataFrame,
    codes: NDArray[np.int64],
    uniques: pd.Index,
    labels: Mapping[Any, str] | None = None,
) -> NDArray[np.float64]:
    # One value per flowline; a flowline whose rows disagree stops the call
    # (a missing value is one of the values).
    value = _numbers(net["divergence"])
    distinct = (
        pd.DataFrame({"code": codes, "d": value})
        .groupby("code", sort=True)["d"]
        .nunique(dropna=False)
        .to_numpy()
    )
    if (distinct > 1).any():
        rows = uniques[distinct > 1].tolist()
        raise HydroloomError(
            msg(
                "flownetwork_attribute_inconsistent",
                column=_caller(labels, "divergence"),
                rows=_join(rows),
            )
        )
    _, first = np.unique(codes, return_index=True)
    flowline: NDArray[np.float64] = value[first]

    return flowline


def _check_stream_divergence(
    divergence: NDArray[np.float64],
    uniques: pd.Index,
    source: NDArray[np.int64],
    target: NDArray[np.int64],
    label: NDArray[np.object_],
    degree: NDArray[np.int64],
) -> None:
    """Stop on a divergence the order cannot be formed from (Preconditions).

    The inconsistent-rows stop has been raised; here the values are one per
    flowline, and ``degree`` counts the connections leaving each flowline. In
    check order: a value outside 0, 1, 2; a missing value on a flowline that
    leaves a split; a split without exactly one main path.
    """
    k = len(uniques)
    present = ~np.isnan(divergence)
    invalid = present & ~np.isin(divergence, [0, 1, 2])
    if invalid.any():
        raise HydroloomError(
            msg("divergence_value_invalid", rows=_join(uniques[invalid].tolist()))
        )

    split = degree >= 2
    inside = target >= 0
    reached = np.zeros(k, dtype=bool)
    reached[target[inside & split[source]]] = True
    missing = reached & ~present
    if missing.any():
        raise HydroloomError(
            msg(
                "stream_order_divergence_missing", rows=_join(uniques[missing].tolist())
            )
        )

    # Exactly one main path (divergence other than 2) among the flowlines in
    # the table that leave the split. With none inside, the connections that
    # leave the table stand in for it, so a split stops only with two or more
    # main paths inside, or with none inside and none leaving. Only
    # flowlines inside the table are listed.
    main = np.zeros(len(target), dtype=bool)
    main[inside] = divergence[target[inside]] != 2
    mains = np.bincount(source[main], minlength=k)
    leaving = np.bincount(source[~inside], minlength=k)
    bad = split & ((mains > 1) | ((mains == 0) & (leaving == 0)))
    if bad.any():
        rows = list(dict.fromkeys(label[bad[source] & inside].tolist()))
        raise HydroloomError(msg("divergence_coding_invalid", rows=_join(rows)))


def _add_streamorder_impl(
    net: pd.DataFrame, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Add stream_order and stream_calculator (add_streamorder.md Algorithm).

    Rows come back in input order (D-14), every row of a flowline carrying the
    flowline's values. Input columns of the two names are replaced (B-4).
    """
    n = len(net)
    if n == 0:
        empty = pd.Series([], index=net.index, dtype=np.int32)
        out = _put_column(net, "stream_order", empty)

        return _put_column(out, "stream_calculator", empty)

    # Step 1: the connections, as positions of the flowlines (first appearance).
    codes, uniques = pd.factorize(net["id"])
    codes = codes.astype(np.int64)
    k = len(uniques)
    source, target, label = _stream_connections(net, codes, uniques)
    inside = target >= 0
    degree = np.bincount(source, minlength=k)

    # Step 2: the checks, in order.
    divergence: NDArray[np.float64] = np.full(k, np.nan)
    if "divergence" in net.columns or (degree >= 2).any():
        if "divergence" not in net.columns:
            raise HydroloomError(msg("stream_order_divergence_required"))
        divergence = _flowline_divergence(net, codes, uniques, labels)
        _check_stream_divergence(divergence, uniques, source, target, label, degree)

    # Step 3: the sort stops on a cycle; a flowline with no connection is an
    # outlet (toid ""), the rest take a row per connection.
    ends = degree == 0
    names = uniques.to_numpy(dtype=object)
    edges = pd.DataFrame(
        {
            "id": np.concatenate([names[source], names[ends]]),
            "toid": np.concatenate([label, np.full(int(ends.sum()), "", dtype=object)]),
        }
    )
    ordered = _sort_network_impl(edges, split=False, outlets=None)
    visit = uniques.get_indexer(pd.unique(ordered["id"])).astype(np.int64)

    # Steps 4 to 6: the upstream CSR and one pass.
    indptr, indices, _ = csr.from_edges(
        target[inside], source[inside], k, np.zeros(k, dtype=np.int64)
    )
    minor = (divergence == 2).astype(np.int64)
    rank, calculator = accumulate.stream_order(indptr, indices, minor, visit)

    # Step 7: each input row takes the values of its flowline.
    out = _put_column(
        net,
        "stream_order",
        pd.Series(rank[codes], index=net.index, dtype=np.int32),
    )

    return _put_column(
        out,
        "stream_calculator",
        pd.Series(calculator[codes], index=net.index, dtype=np.int32),
    )


@requires(Representation.TOPO, Representation.NODE, Representation.FLOWNETWORK)
@doc("add_streamorder")
def add_streamorder(network: pd.DataFrame) -> pd.DataFrame:
    """Add stream order.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_streamorder
    >>> net = pd.DataFrame({"id": [1, 2, 3], "toid": [3, 3, 0]})
    >>> out = add_streamorder(net)
    >>> out["stream_order"].tolist()
    [1, 1, 2]
    >>> out["stream_calculator"].tolist()
    [1, 1, 2]
    """
    df, names = _as_hy(network)
    native = {
        Representation.TOPO: _add_streamorder_impl,
        Representation.NODE: _add_streamorder_impl,
        Representation.FLOWNETWORK: _add_streamorder_impl,
    }
    out: pd.DataFrame = _route(df, add_streamorder, native, labels=names)

    return _hy_reverse(out, names)


def _flag_number(value: Any) -> float:
    # One element of an object column: a bool or a real number is a flag
    # candidate; None, NaN, and every other type is missing.
    numeric = (bool, np.bool_, int, float, np.integer, np.floating)
    if isinstance(value, numeric):
        return float(value)

    return float("nan")


def _coastal_flags(net: pd.DataFrame, column: str, label: str) -> NDArray[np.bool_]:
    # The coastal flag of every row, read or not: a missing value or one other
    # than 0, 1, True, False stops the call. An object column is read value by
    # value, so text stops on every row (add_streamlevel.md Preconditions).
    values = net[column]
    types = pd.api.types
    if types.is_bool_dtype(values.dtype) or types.is_numeric_dtype(values.dtype):
        number = _numbers(values)
    else:
        number = values.map(_flag_number).to_numpy(dtype=np.float64)
    bad = _not_flag(number)
    if bad.any():
        raise HydroloomError(
            msg(
                "flag_value_not_binary",
                column=label,
                rows=_join(_first_rows(net, bad)),
            )
        )

    flags: NDArray[np.bool_] = number == 1

    return flags


def _dn_levelpath(net: pd.DataFrame, *, flownetwork: bool) -> NDArray[np.object_]:
    # The level path each row's flowline drains to: the column where the table
    # has it, else, on a flownetwork, the levelpath of the downmain toid, else
    # of the toid.
    if "dn_levelpath" in net.columns:
        given: NDArray[np.object_] = net["dn_levelpath"].to_numpy(dtype=object)

        return given

    if flownetwork:
        main = net.loc[_true(net["downmain"]), ["id", "toid"]].drop_duplicates("id")
        lookup = dict(zip(main["id"], main["toid"], strict=True))
        toid = net["id"].map(lookup).to_numpy(dtype=object)
    else:
        toid = net["toid"].to_numpy(dtype=object)

    flowlines = net.drop_duplicates("id")
    at = pd.Index(flowlines["id"]).get_indexer(toid)
    levelpath = flowlines["levelpath"].to_numpy(dtype=object)
    inside = at >= 0
    down = np.full(len(net), None, dtype=object)
    down[inside] = levelpath[at[inside]]

    return down


def _add_streamlevel_impl(
    net: pd.DataFrame,
    *,
    coastal_col: str | None,
    coastal_label: str | None,
    flownetwork: bool = False,
) -> pd.DataFrame:
    """Add stream_level to a frame with levelpath (add_streamlevel.md steps 2 to 6).

    Rows stay in input order (D-14); every row of a level path carries its
    value. An input ``stream_level`` is replaced (B-4).
    """
    # Preconditions, in check order.
    flag = None
    if coastal_col is not None:
        if coastal_col not in net.columns:
            raise KeyError(coastal_label)
        flag = _coastal_flags(net, coastal_col, str(coastal_label))
    absent = net["levelpath"].isna().to_numpy()
    if absent.any():
        raise HydroloomError(
            msg("stream_level_levelpath_missing", rows=_join(_first_rows(net, absent)))
        )
    if len(net) == 0:
        empty = pd.Series([], index=net.index, dtype=np.int32)

        return _put_column(net, "stream_level", empty)

    # Step 2: a row leaves its level path where its dn names another level
    # path or none in the table; the leaving rows give one value per level path.
    codes, uniques = pd.factorize(net["levelpath"])
    codes = codes.astype(np.int64)
    k = len(uniques)
    down_levelpath = _dn_levelpath(net, flownetwork=flownetwork)
    target = uniques.get_indexer(down_levelpath).astype(np.int64)
    leave = target != codes
    pairs = pd.DataFrame({"code": codes[leave], "to": target[leave]}).drop_duplicates()
    several = pairs["code"].duplicated(keep=False).to_numpy()
    if several.any():
        split = np.zeros(k, dtype=bool)
        split[pairs["code"].to_numpy()[several]] = True
        rows = leave & split[codes]
        raise HydroloomError(
            msg("dn_levelpath_inconsistent", rows=_join(_first_rows(net, rows)))
        )
    down = np.full(k, -1, dtype=np.int64)
    down[pairs["code"].to_numpy()] = pairs["to"].to_numpy()

    # Step 3: start values. A terminal level path is read on its terminal rows
    # (rows whose dn is terminal), or on every row where it has none; no row of
    # another level path is read. Rows that disagree stop the call.
    start: NDArray[np.int64] = np.ones(k, dtype=np.int64)
    if flag is not None:
        terminal = target < 0
        reached = np.bincount(codes[terminal], minlength=k) > 0
        read = (terminal | ~reached[codes]) & (down[codes] < 0)
        some_true = np.bincount(codes[read & flag], minlength=k) > 0
        some_false = np.bincount(codes[read & ~flag], minlength=k) > 0
        mixed = some_true & some_false
        if mixed.any():
            raise HydroloomError(
                msg(
                    "coastal_flag_inconsistent",
                    column=coastal_label,
                    levelpaths=_join(uniques[mixed].tolist()),
                    rows=_join(_first_rows(net, read & mixed[codes])),
                )
            )
        start = np.where(some_true, 1, 4).astype(np.int64)

    # Step 4: a cycle among level paths stops the call; otherwise the sort runs
    # on the level paths and, reversed, each follows the level path it drains to.
    names = uniques.to_numpy(dtype=object)
    drains = np.flatnonzero(down >= 0)
    around = drains[_on_cycle(drains, down[drains], k)]
    if around.size:
        raise HydroloomError(
            msg("levelpath_cycle", levelpaths=_join(names[np.sort(around)].tolist()))
        )
    toids = np.full(k, "", dtype=object)
    toids[down >= 0] = names[down[down >= 0]]
    edges = pd.DataFrame({"id": names, "toid": toids})
    ordered = _sort_network_impl(edges, split=False, outlets=None)
    order = uniques.get_indexer(ordered["id"])[::-1].astype(np.int64)

    # Steps 5 and 6.
    level = accumulate.stream_level(down, start, order)

    return _put_column(
        net,
        "stream_level",
        pd.Series(level[codes].astype(np.int32), index=net.index, dtype=np.int32),
    )


def _add_streamlevel_flownetwork(net: pd.DataFrame, **kw: Any) -> pd.DataFrame:
    # A flowline with two toid gives one downstream level path only through
    # downmain (add_streamlevel.md Preconditions).
    if "downmain" not in net.columns:
        raise HydroloomError(msg("dn_levelpath_required"))

    return _add_streamlevel_impl(net, flownetwork=True, **kw)


@requires(
    Representation.TOPO,
    Representation.FLOWNETWORK,
    convert={Representation.NODE: _node_to_topo},
    columns=["levelpath"],
    via={Representation.NODE: "add_toids"},
)
@doc("add_streamlevel")
def add_streamlevel(
    network: pd.DataFrame, *, coastal: str | None = None
) -> pd.DataFrame:
    """Add stream level.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_streamlevel
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3],
    ...         "toid": [3, 3, 0],
    ...         "levelpath": [1, 2, 1],
    ...         "dn_levelpath": [1, 1, 0],
    ...     }
    ... )
    >>> add_streamlevel(net)["stream_level"].tolist()
    [1, 2, 1]
    """
    df, names = _as_hy(network)
    kind = _classify(df)
    columns = set(df.columns)

    # A table carrying both level-path columns is read as it stands, whatever
    # its representation; any other needs toid or downmain to give dn_levelpath.
    has_dn = "dn_levelpath" in columns
    if "levelpath" not in columns or (kind is Representation.HY and not has_dn):
        raise _needs_leveled("add_streamlevel", df, ("levelpath",))
    column = None if coastal is None else names.get(coastal, coastal)
    native = {
        Representation.TOPO: _add_streamlevel_impl,
        Representation.FLOWNETWORK: _add_streamlevel_flownetwork,
    }
    out: pd.DataFrame
    if has_dn:
        out = _add_streamlevel_impl(df, coastal_col=column, coastal_label=coastal)
    else:
        out = _route(
            df, add_streamlevel, native, coastal_col=column, coastal_label=coastal
        )
    # The node route reads a toid it built; the input did not carry one (B-2).
    if "toid" in out.columns and "toid" not in df.columns:
        out = out.drop(columns="toid")

    return _hy_reverse(out, names)


def _text(value: Any) -> str | None:
    # An attribute value as text, None where it is missing; a whole number
    # reads as its decimal string (add_divergence.md Algorithm step 2).
    if _missing(value):
        return None
    if isinstance(value, str):
        return value
    if isinstance(value, float | np.floating) and float(value).is_integer():
        return str(int(value))

    return str(value)


def _outlet_ids(outlets: Any) -> list[str]:
    # Outlet identifiers compare with id as text (add_divergence.md Signature).
    return [v for v in _start_values(outlets) if v is not None]


def _flowline_rows(
    net: pd.DataFrame,
    name_col: str,
    type_col: str,
    labels: Mapping[Any, str] | None = None,
) -> tuple[NDArray[np.int64], pd.Index, NDArray[np.int64]]:
    """Return each row's flowline, the flowlines, and the first row of each.

    A flowline has one pair of ends and one name and type across its rows
    (add_divergence.md Preconditions); a flowline with rows that differ stops
    the call. Flowlines are in the order of their first rows. ``labels`` is
    the rename map of `_as_hy`, for the columns a stop gives as the caller
    named them.
    """
    codes, uniques = pd.factorize(net["id"])
    codes = codes.astype(np.int64)

    ends = pd.DataFrame(
        {"u": codes, "f": net["fromnode"], "t": net["tonode"]}
    ).drop_duplicates()
    _check_one_pair(ends, uniques)

    attributes = pd.DataFrame(
        {"u": codes, "n": net[name_col], "t": net[type_col]}
    ).drop_duplicates()
    differ = attributes["u"].duplicated(keep=False).to_numpy()
    if differ.any():
        rows = uniques[np.unique(attributes["u"].to_numpy()[differ])].tolist()
        columns = _join(
            [
                _caller(labels, c)
                for c in dict.fromkeys((name_col, type_col))
                if pd.DataFrame({"u": codes, "x": net[c]})
                .drop_duplicates()["u"]
                .duplicated()
                .any()
            ]
        )
        raise HydroloomError(
            msg("divergence_attribute_inconsistent", columns=columns, rows=_join(rows))
        )

    _, first = np.unique(codes, return_index=True)

    return codes, uniques, first.astype(np.int64)


def _add_divergence_impl(
    net: pd.DataFrame,
    *,
    name_col: str,
    type_col: str,
    coastal_outlet_ids: Any,
    inland_outlet_ids: Any,
    major_types: Any,
    labels: Mapping[Any, str] | None = None,
) -> pd.DataFrame:
    """Code each flowline 0, 1, or 2 by its place at a split (add_divergence.md).

    Rows come back in input order (D-14), every row of a flowline carrying the
    flowline's value. A ``toid`` on a table with one row per flowline is
    dropped; an input ``divergence`` is replaced (B-4).
    """
    codes, uniques, first = _flowline_rows(net, name_col, type_col, labels)
    if "toid" in net.columns and _classify(net) is not Representation.FLOWNETWORK:
        net = net.drop(columns="toid")
    if len(net) == 0:
        empty = pd.Series([], index=net.index, dtype=np.int32)

        return _put_column(net, "divergence", empty)

    # Step 2: the flowlines' ends, names, and types.
    k = len(uniques)
    lines = net.iloc[first]
    ids = uniques.to_numpy(dtype=object)
    pair = np.concatenate(
        [
            lines["fromnode"].to_numpy(dtype=object),
            lines["tonode"].to_numpy(dtype=object),
        ]
    )
    node_codes, nodes = pd.factorize(pair)
    fromnode, tonode = node_codes[:k].astype(np.int64), node_codes[k:].astype(np.int64)
    m = len(nodes)

    texts = [_text(v) for v in lines[name_col]]
    names = np.array(
        [v if v is not None and v.strip() else None for v in texts], dtype=object
    )
    name = pd.factorize(pd.Series(names, dtype=object))[0].astype(np.int64)
    if isinstance(major_types, str) or not hasattr(major_types, "__iter__"):
        major_types = [major_types]
    majors = {t for t in map(_text, major_types) if t is not None}
    major = np.array([_text(v) in majors for v in lines[type_col]], dtype=bool)

    # Preconditions: a terminal has no flowline leaving its tonode.
    starts = np.zeros(m + 1, dtype=bool)
    starts[fromnode[fromnode >= 0]] = True
    terminal = (tonode < 0) | ~starts[np.maximum(tonode, 0)]
    coastal_ids, inland_ids = (
        _outlet_ids(coastal_outlet_ids),
        _outlet_ids(inland_outlet_ids),
    )
    in_coastal, in_inland = np.isin(ids, coastal_ids), np.isin(ids, inland_ids)
    unlisted = terminal & ~in_coastal & ~in_inland
    if unlisted.any():
        raise HydroloomError(
            msg("divergence_outlets_unlisted", rows=_join(ids[unlisted].tolist()))
        )
    both = terminal & in_coastal & in_inland
    if both.any():
        raise HydroloomError(
            msg("divergence_outlets_overlap", rows=_join(ids[both].tolist()))
        )

    # The cycle check runs on the nodes: flowlines drain in a cycle where
    # their nodes do (D-8).
    joined = (fromnode >= 0) & (tonode >= 0)
    indptr, indices, _ = csr.from_edges(
        fromnode[joined], tonode[joined], m, np.zeros(m, dtype=np.int64)
    )
    if walk.has_cycle(indptr, indices):
        # The flowlines whose ends lie on a cycle of nodes, in first-row order.
        around = _on_cycle(fromnode[joined], tonode[joined], m)
        rows = ids[np.flatnonzero(joined)[around]]
        raise HydroloomError(msg("network_cycle", rows=_join(rows.tolist())))

    # Steps 3 to 6.
    coastal = divergence.coastal_reach(fromnode, tonode, terminal & in_coastal)
    values = divergence.divergence_codes(
        fromnode, tonode, name, major, coastal, _byte_rank(ids)
    )

    return _put_column(
        net,
        "divergence",
        pd.Series(values[codes], index=net.index, dtype=np.int32),
    )


@requires(
    Representation.NODE,
    via={
        Representation.TOPO: "make_node_topology",
        Representation.FLOWNETWORK: "make_node_topology",
    },
)
@doc("add_divergence")
def add_divergence(
    network: pd.DataFrame,
    *,
    coastal_outlet_ids: Sequence[str | int],
    inland_outlet_ids: Sequence[str | int],
    name_attr: str,
    type_attr: str,
    major_types: Sequence[Any],
) -> pd.DataFrame:
    """Add divergence.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_divergence
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4, 5, 6, 7],
    ...         "fromnode": [1, 3, 2, 2, 4, 5, 5],
    ...         "tonode": [2, 2, 4, 5, 6, 7, 4],
    ...         "name": ["Main", "Trib", "Main", None, "Main", None, None],
    ...         "type": ["river", "river", "river", "canal", "river", "canal", "canal"],
    ...     }
    ... )
    >>> out = add_divergence(
    ...     net,
    ...     coastal_outlet_ids=["5"],
    ...     inland_outlet_ids=["6"],
    ...     name_attr="name",
    ...     type_attr="type",
    ...     major_types=["river"],
    ... )
    >>> out["divergence"].tolist()
    [0, 0, 1, 2, 0, 2, 1]
    """
    df, names = _as_hy(network)
    current = _classify(df)
    nodes = {"fromnode", "tonode"} <= set(df.columns)
    if current is Representation.HY or not nodes:
        raise _node_stop("add_divergence", df, nodes)

    # The attributes align as the table does (Signature).
    name_col = names.get(name_attr, name_attr)
    type_col = names.get(type_attr, type_attr)
    if name_col not in df.columns:
        raise KeyError(name_attr)
    if type_col not in df.columns:
        raise KeyError(type_attr)

    kw: dict[str, Any] = {
        "name_col": name_col,
        "type_col": type_col,
        "coastal_outlet_ids": coastal_outlet_ids,
        "inland_outlet_ids": inland_outlet_ids,
        "major_types": major_types,
        "labels": names,
    }
    out: pd.DataFrame
    if current is Representation.NODE:
        out = _route(
            df, add_divergence, {Representation.NODE: _add_divergence_impl}, **kw
        )
    else:
        # A toid table or flownetwork carrying nodes is read through them, the
        # node downcast of Preconditions (D3-32); called outside _route as
        # subset_network does, since the registry needs NODE only.
        out = _add_divergence_impl(df, **kw)

    return _hy_reverse(out, names)


def _add_return_divergence_impl(
    net: pd.DataFrame, labels: Mapping[Any, str] | None = None
) -> pd.DataFrame:
    """Mark the flowlines below each return junction (add_return_divergence.md).

    Rows come back in input order (D-14), every row of a flowline carrying the
    flowline's value. A ``toid`` is carried unchanged and not read; an input
    ``return_divergence`` is replaced (B-4).
    """
    # Preconditions, in check order: the column, then the rows of a flowline.
    if "divergence" not in net.columns:
        raise KeyError("divergence")
    if len(net) == 0:
        empty = pd.Series([], index=net.index, dtype=bool)

        return _put_column(net, "return_divergence", empty)

    codes, uniques = pd.factorize(net["id"])
    codes = codes.astype(np.int64)
    k = len(uniques)
    ends = pd.DataFrame(
        {"u": codes, "f": net["fromnode"], "t": net["tonode"]}
    ).drop_duplicates()
    _check_one_pair(ends, uniques)
    div = _flowline_divergence(net, codes, uniques, labels)

    # Step 2: the flowlines' ends as node codes, -1 where missing (K-4).
    _, first = np.unique(codes, return_index=True)
    lines = net.iloc[first]
    ids = uniques.to_numpy(dtype=object)
    start = lines["fromnode"].to_numpy(dtype=object)
    finish = lines["tonode"].to_numpy(dtype=object)
    node_codes, nodes = pd.factorize(np.concatenate([start, finish]))
    fromnode = node_codes[:k].astype(np.int64)
    tonode = node_codes[k:].astype(np.int64)

    # A split is a fromnode two or more flowlines carry; a missing one is none.
    held = fromnode >= 0
    leaving = np.bincount(fromnode[held], minlength=max(len(nodes), 1))
    split = held & (leaving[np.maximum(fromnode, 0)] >= 2)

    # Divergence is read on the flowlines that leave a split, and only there.
    unreadable = split & ~np.isin(div, [0, 1, 2])
    if unreadable.any():
        raise HydroloomError(
            msg("divergence_split_unreadable", rows=_join(ids[unreadable].tolist()))
        )
    minor = split & (div == 2)
    mains = np.bincount(fromnode[split & ~minor], minlength=max(len(nodes), 1))
    invalid = split & (mains[np.maximum(fromnode, 0)] != 1)
    if invalid.any():
        raise HydroloomError(
            msg("divergence_coding_invalid", rows=_join(ids[invalid].tolist()))
        )

    # Step 3: the sort of every connection stops on a cycle; its values are
    # not read.
    frame = pd.DataFrame({"id": ids, "fromnode": start, "tonode": finish})
    edges = _add_toids_impl(frame, return_dendritic=False)
    pairs = pd.DataFrame(edges[["id", "toid"]])
    _add_topo_sort_impl(pairs, outlets=None)
    zero = split & (div == 0)
    if zero.any():
        warnings.warn(
            msg("divergence_zero_main_path", rows=_join(ids[zero].tolist())),
            HydroloomWarning,
            stacklevel=_stack_level(),
        )

    # Steps 4 and 5: every return junction of every split; each row takes the
    # value of its flowline.
    marked = return_divergence.return_flags(fromnode, tonode, minor)

    return _put_column(
        net,
        "return_divergence",
        pd.Series(marked[codes], index=net.index, dtype=bool),
    )


@requires(
    Representation.NODE,
    columns=["divergence"],
    via={
        Representation.TOPO: "make_node_topology",
        Representation.FLOWNETWORK: "make_node_topology",
    },
)
@doc("add_return_divergence")
def add_return_divergence(network: pd.DataFrame) -> pd.DataFrame:
    """Add return divergence.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import add_return_divergence
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4, 5, 6],
    ...         "fromnode": [10, 20, 20, 30, 40, 50],
    ...         "tonode": [20, 30, 40, 50, 50, 60],
    ...         "divergence": [0, 1, 2, 0, 0, 0],
    ...     }
    ... )
    >>> add_return_divergence(net)["return_divergence"].tolist()
    [False, False, False, False, False, True]
    """
    df, names = _as_hy(network)
    current = _classify(df)
    nodes = {"fromnode", "tonode"} <= set(df.columns)
    if current is Representation.HY or not nodes:
        raise _node_stop("add_return_divergence", df, nodes)

    out: pd.DataFrame
    if current is Representation.NODE:
        native = {Representation.NODE: _add_return_divergence_impl}
        out = _route(df, add_return_divergence, native, labels=names)
    else:
        # A toid table or flownetwork carrying nodes is read through them, the
        # node downcast of Preconditions (D3-32); called outside _route as
        # add_divergence does, since the registry needs NODE only.
        out = _add_return_divergence_impl(df, names)

    return _hy_reverse(out, names)


def _outlet_text(values: Any) -> list[str | None]:
    # Outlets typed as `id` is on ingest (I-2); a missing outlet is None.
    return _identifier_values(pd.Series(list(values), dtype=object), "outlets")


def _is_outlet_scalar(value: Any) -> bool:
    return isinstance(value, str | int | float | np.integer | np.floating) or _missing(
        value
    )


def _is_outlet_vector(value: Any) -> bool:
    if isinstance(value, pd.Series | pd.Index):
        return True
    if isinstance(value, np.ndarray):
        return value.ndim == 1
    if isinstance(value, list | tuple):
        return all(_is_outlet_scalar(v) for v in value)

    return False


def _connected_outlets(
    outlets: Any,
) -> tuple[list[str | None], list[str | None], list[str | None]]:
    """Read the forms of ``outlets`` (navigate_connected_paths.md Preconditions).

    Returns every value given, in the order given, then the first and second
    outlet of each pair in the order of Algorithm step 1.
    """
    form = HydroloomError(msg("connected_paths_outlets_form"))
    if isinstance(outlets, pd.DataFrame):
        geometry = _geometry_name(outlets)
        table = outlets if geometry is None else outlets.drop(columns=geometry)
        if table.shape[1] != 2:
            raise form
        first = _outlet_text(table.iloc[:, 0])
        second = _outlet_text(table.iloc[:, 1])

        return first + second, first, second
    if outlets is None or isinstance(outlets, Mapping):
        raise form
    if _is_outlet_scalar(outlets):
        outlets = [outlets]
    if _is_outlet_vector(outlets):
        # Every pair of the unique values, as R's combn(k, 2) gives them.
        values = _outlet_text(outlets)
        unique = list(dict.fromkeys(values))
        pairs = [
            (unique[i], unique[j])
            for i in range(len(unique))
            for j in range(i + 1, len(unique))
        ]

        return values, [a for a, _ in pairs], [b for _, b in pairs]
    if (
        isinstance(outlets, list | tuple)
        and len(outlets) == 2
        and all(_is_outlet_vector(v) for v in outlets)
    ):
        first = _outlet_text(outlets[0])
        second = _outlet_text(outlets[1])
        if len(first) == len(second):
            return first + second, first, second
        # Every from with every to, the first varying fastest (R's expand.grid).
        grid = [(a, b) for b in second for a in first]

        return first + second, [a for a, _ in grid], [b for _, b in grid]

    raise form


def _connected_paths_impl(net: pd.DataFrame, *, outlets: Any) -> pd.DataFrame:
    """Measure the path between pairs of outlets (navigate_connected_paths.md).

    The index build is the D-8 cycle check. Dense positions follow first
    appearance of each id, and a table with one row per id has one downstream
    flowline per flowline, so position i is row i.
    """
    if "length_km" not in net.columns:
        raise HydroloomError(msg("connected_paths_length_required"))

    length = _numbers_or_stop(
        net, "length_km", key="connected_paths_length_missing", label="length_km"
    )
    down = cast(IndexIds, _make_index_ids_impl(net[["id", "toid"]], mode="to"))
    uniques = down.uniques

    values, first, second = _connected_outlets(outlets)
    found = uniques.get_indexer(pd.Index(values, dtype=object))
    absent = [v for v, f in zip(values, found, strict=True) if f < 0]
    if absent:
        raise HydroloomError(
            msg("outlet_not_in_network", outlets=_join(list(dict.fromkeys(absent))))
        )

    p = len(first)
    if p == 0:
        keep: NDArray[np.bool_] = np.zeros(0, dtype=bool)
        ids = uniques.to_numpy(dtype=object)
        path_ptr: NDArray[np.int64] = np.zeros(1, dtype=np.int64)
        path_nodes: NDArray[np.int64] = np.zeros(0, dtype=np.int64)
        a = b = np.zeros(0, dtype=np.int64)
    else:
        a = uniques.get_indexer(pd.Index(first, dtype=object)).astype(np.int64)
        b = uniques.get_indexer(pd.Index(second, dtype=object)).astype(np.int64)
        starts, inverse = np.unique(np.concatenate([a, b]), return_inverse=True)
        inverse = inverse.astype(np.int64)
        keep, path_ptr, path_nodes = walk.connected_paths(
            down.indptr, down.indices, starts, inverse[:p], inverse[p:]
        )
        ids = uniques.to_numpy(dtype=object)

    q = len(path_ptr) - 1
    segment = np.repeat(np.arange(q, dtype=np.int64), np.diff(path_ptr))
    distance = np.bincount(segment, weights=length[path_nodes], minlength=q)
    path_ids = ids[path_nodes]
    paths = [path_ids[path_ptr[i] : path_ptr[i + 1]].tolist() for i in range(q)]

    return pd.DataFrame(
        {
            "id_1": pd.Series(ids[a[keep]], dtype=object),
            "id_2": pd.Series(ids[b[keep]], dtype=object),
            "network_distance_km": pd.Series(distance, dtype=np.float64),
            "path": pd.Series(paths, dtype=object),
        }
    )


@requires(
    Representation.TOPO,
    convert={Representation.NODE: _node_to_topo},
    columns=["length_km"],
    via={Representation.NODE: "add_toids"},
)
@doc("navigate_connected_paths")
def navigate_connected_paths(network: pd.DataFrame, outlets: Any) -> pd.DataFrame:
    """Navigate connected paths.

    Examples
    --------
    >>> import pandas as pd
    >>> from hydroloom import navigate_connected_paths
    >>> net = pd.DataFrame(
    ...     {
    ...         "id": [1, 2, 3, 4, 5, 6],
    ...         "toid": [3, 3, 5, 5, 0, 0],
    ...         "length_km": [1.0, 2.0, 3.0, 4.0, 5.0, 6.0],
    ...     }
    ... )
    >>> out = navigate_connected_paths(net, [5, 1, 4])
    >>> list(zip(out["id_1"], out["id_2"], out["network_distance_km"], out["path"]))
    [('5', '1', 8.0, ['5', '3']), ('5', '4', 5.0, ['5']), ('1', '4', 3.0, ['3'])]
    """
    df, _ = _as_hy(network)
    if "id" in df.columns and not df["id"].is_unique:
        raise HydroloomError(
            msg("connected_paths_not_dendritic", rows=_join(_repeated_ids(df)))
        )

    native = {Representation.TOPO: _connected_paths_impl}
    out: pd.DataFrame = _route(df, navigate_connected_paths, native, outlets=outlets)

    return out
