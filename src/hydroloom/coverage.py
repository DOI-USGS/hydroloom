"""Clean a polygon coverage (clean_coverage.md, coverage_log.md, coverage_gaps.md)."""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass, field
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _identifier_values,
    _join,
    _route,
    requires,
)
from hydroloom.errors import HydroloomError, RepresentationError, msg
from hydroloom.geometry import _is_number, _meters_per_unit
from hydroloom.utils import _active_geometry_name

__all__ = ["clean_coverage", "coverage_gaps", "coverage_log"]

_POLYGONS = ("Polygon", "MultiPolygon")
_CRITERIA = ("smallest_area", "largest_area", "longest_boundary", "lowest_id")
# Step 2 tolerances: the `area` type's atol (D-13) and 1e-3 m on lengths.
_AREA_TOL = 1.0
_LENGTH_TOL = 1e-3
# The buffer of a piece by `tol`, 30 segments per quarter circle (step 2).
_QUAD_SEGS = 30
# Step 7: passes of taking back.
_RESTORE_PASSES = 4
# Step 14: the order of the log's actions.
_ACTIONS = (
    "repaired",
    "deleted",
    "restored",
    "overlap",
    "dropped",
    "gap",
    "remnant",
    "remnant_kept",
    "part",
)
# The actions whose `share` is over the input area of `from` alone.
_SHARE_FROM = {"remnant", "remnant_kept", "part"}
_LOG_COLUMNS = ("action", "from", "to", "area", "share", "rule")


class _Held:
    """A table held in ``attrs`` (clean_coverage.md Signature).

    pandas compares the ``attrs`` of the tables it concatenates with ``==``; a
    table as the value raises there. Two holders are equal only when they are
    one object, so ``pd.concat`` of two results drops the log and the gaps.
    A deep copy, which pandas makes of ``attrs`` on most calls, is the same
    holder: the accessors return copies, and the table is never changed.
    """

    __slots__ = ("table",)

    def __init__(self, table: pd.DataFrame) -> None:
        self.table = table

    def __eq__(self, other: object) -> bool:
        return self is other

    __hash__ = object.__hash__

    def __deepcopy__(self, memo: dict[int, Any]) -> _Held:
        return self

    def __repr__(self) -> str:
        return f"<{len(self.table)} rows>"


# Checks (Preconditions) -----------------------------------------------------


def _check_numbers(**numbers: Any) -> None:
    # Each argument in turn: missing, not one number, out of range; the first
    # failure names its argument.
    for argument, value in numbers.items():
        if value is None or value is pd.NA:
            raise HydroloomError(msg("coverage_number_missing", argument=argument))
        if not _is_number(value):
            raise HydroloomError(msg("coverage_number_invalid", argument=argument))
        if math.isnan(value):
            raise HydroloomError(msg("coverage_number_missing", argument=argument))
        if value < 0 or (argument == "erode_frac" and value > 1):
            bound = "from 0 to 1" if argument == "erode_frac" else "0 or more"
            raise HydroloomError(
                msg(
                    "coverage_number_range", argument=argument, value=value, bound=bound
                )
            )


def _rule(argument: str, value: Any) -> tuple[str, ...]:
    # A single string is a rule list of one.
    items = [value] if isinstance(value, str) else value
    try:
        rule = tuple(items)
    except TypeError:
        rule = (value,)
    if not rule or any(not isinstance(r, str) or r not in _CRITERIA for r in rule):
        values = ", ".join(str(r) for r in rule) if rule else "nothing"
        raise HydroloomError(
            msg("coverage_rule_invalid", argument=argument, values=values)
        )

    return rule


def _is_flag(value: Any) -> bool:
    return isinstance(value, bool | np.bool_)


def _fixed_flags(fixed: Any, rows: int) -> NDArray[Any] | None:
    # `fixed` as one flag per row; None where it is a rank or not given. A lone
    # True or False is a sequence of one.
    if fixed is None or (_is_number(fixed) and not _is_flag(fixed)):
        return None
    values = [fixed] if _is_flag(fixed) else list(np.asarray(fixed, dtype=object))
    if len(values) != rows or not all(_is_flag(v) for v in values):
        raise HydroloomError(msg("coverage_fixed_rows", given=len(values), rows=rows))

    return np.array([bool(v) for v in values], dtype=bool)


def _main_parts(main_part: Any, rows: int) -> NDArray[Any] | None:
    # One geometry, or None, for each row.
    if main_part is None:
        return None
    if isinstance(main_part, gpd.GeoSeries):
        values = main_part.array.to_numpy()
    else:
        try:
            values = np.asarray(main_part, dtype=object).ravel()
        except (TypeError, ValueError):
            values = np.array([main_part], dtype=object)
        if isinstance(main_part, str | bytes) or not all(
            v is None or isinstance(v, shapely.Geometry) for v in values
        ):
            raise HydroloomError(
                msg(
                    "coverage_main_part_invalid",
                    given=type(main_part).__name__,
                    rows=rows,
                )
            )
    if len(values) != rows:
        raise HydroloomError(
            msg("coverage_main_part_invalid", given=len(values), rows=rows)
        )

    out: NDArray[Any] = np.asarray(values, dtype=object)

    return out


def _ids_text(values: pd.Series, column: str) -> list[str | None]:
    return _identifier_values(values.reset_index(drop=True), column)


@dataclass
class _Overrides:
    # Rows of `overrides`: the features they delete, and the pairs that give
    # an overlap to an owner, with each row's position counting from 1.
    deleted: list[int] = field(default_factory=list)
    pairs: list[tuple[int, int, int, int]] = field(default_factory=list)


def _read_overrides(overrides: Any, ids: list[str]) -> _Overrides:
    out = _Overrides()
    if overrides is None:
        return out
    if not isinstance(overrides, pd.DataFrame):
        raise HydroloomError(
            msg("coverage_overrides_columns", missing="id, other, owner")
        )
    missing = [c for c in ("id", "other", "owner") if c not in overrides.columns]
    if missing:
        raise HydroloomError(
            msg("coverage_overrides_columns", missing=", ".join(missing))
        )
    if len(overrides) == 0:
        return out

    position = {v: i for i, v in enumerate(ids)}
    one = _ids_text(overrides["id"], "id")
    other = _ids_text(overrides["other"], "other")
    owner = _ids_text(overrides["owner"], "owner")
    bad: list[int] = []
    owners: dict[frozenset[str], set[str]] = {}
    for row, (a, b, o) in enumerate(zip(one, other, owner, strict=True), start=1):
        if a not in position or (b is None) != (o is None):
            bad.append(row)
        elif b is None:
            out.deleted.append(position[a])
        elif b not in position or o not in (a, b):
            bad.append(row)
        else:
            owners.setdefault(frozenset((a, b)), set()).add(o)
    # A pair given a second time with a different owner: every row of it.
    for row, (a, b, o) in enumerate(zip(one, other, owner, strict=True), start=1):
        if row in bad or a is None or b is None or o is None:
            continue
        if len(owners[frozenset((a, b))]) > 1:
            bad.append(row)
        else:
            out.pairs.append((row, position[a], position[b], position[o]))
    if bad:
        raise HydroloomError(msg("coverage_overrides_invalid", rows=_join(sorted(bad))))
    out.deleted = sorted(set(out.deleted))

    return out


# The coverage ---------------------------------------------------------------


@dataclass
class _Coverage:
    """What the steps share: features by input row position, and the faces."""

    ids: list[str]
    base: NDArray[Any]  # the input geometry of step 3
    area: NDArray[Any]  # the input area, square meters
    rank: NDArray[Any]
    fixed: NDArray[Any]
    protected: NDArray[Any]
    factor: float  # meters per CRS unit
    tol: float  # tol in CRS units
    grid: float | None  # the precision grid in CRS units, or None
    rows: list[dict[str, Any]] = field(default_factory=list)

    def m2(self, geometry: Any) -> Any:
        return shapely.area(geometry) * self.factor**2

    def along(self, candidates: Sequence[int], piece: Any, geoms: Any) -> NDArray[Any]:
        # The length of each candidate's boundary within `tol` of the piece.
        zone = shapely.buffer(piece, self.tol, quad_segs=_QUAD_SEGS)
        lines = shapely.boundary(np.array([geoms[c] for c in candidates], dtype=object))

        return (
            np.asarray(shapely.length(shapely.intersection(lines, zone))) * self.factor
        )

    def choose(
        self,
        candidates: Sequence[int],
        piece: Any,
        rule: Sequence[str],
        geoms: Any,
        *,
        rank: bool,
    ) -> tuple[int, str]:
        """Step 2: one candidate and the label of the step that decided."""
        keep = list(candidates)
        label = "only_candidate"
        if rank and len(keep) > 1:
            best = max(self.rank[c] for c in keep)
            top = [c for c in keep if self.rank[c] == best]
            if len(top) < len(keep):
                keep, label = top, "priority"
        for criterion in rule:
            if len(keep) <= 1:
                break
            if criterion == "lowest_id":
                top = [min(keep, key=lambda c: self.ids[c])]
            elif criterion == "longest_boundary":
                score = self.along(keep, piece, geoms)
                top = [
                    c
                    for c, s in zip(keep, score, strict=True)
                    if s >= score.max() - _LENGTH_TOL
                ]
            else:
                score = self.area[keep]
                if criterion == "smallest_area":
                    top = [
                        c
                        for c, s in zip(keep, score, strict=True)
                        if s <= score.min() + _AREA_TOL
                    ]
                else:
                    top = [
                        c
                        for c, s in zip(keep, score, strict=True)
                        if s >= score.max() - _AREA_TOL
                    ]
            if len(top) < len(keep):
                keep, label = top, criterion
        if len(keep) > 1:
            keep, label = [min(keep, key=lambda c: self.ids[c])], "lowest_id"

        return keep[0], label

    def union(self, a: Any, b: Any) -> Any:
        return shapely.union(a, b, grid_size=self.grid)

    def join(self, feature: Any, piece: Any) -> Any:
        """Step 13: a piece joins a feature by union, snapped where it splits."""
        out = self.union(feature, piece)
        if shapely.get_num_geometries(out) > shapely.get_num_geometries(feature):
            out = self.union(shapely.snap(feature, piece, self.tol), piece)

        return out

    def log(
        self, action: str, src: int | None, dst: int | None, area: float, rule: str
    ) -> None:
        self.rows.append(
            {"action": action, "from": src, "to": dst, "area": area, "rule": rule}
        )


def _round_and_repair(
    geoms: NDArray[Any], grid: float | None
) -> tuple[NDArray[Any], NDArray[Any]]:
    # Step 3: round each coordinate to the grid, then repair what GEOS finds
    # invalid to the union of its polygons. Returns the geometry and which
    # features were repaired.
    out = shapely.force_2d(geoms)
    if grid is not None:
        out = shapely.set_precision(out, grid, mode="pointwise")
    invalid = ~shapely.is_valid(out)
    for i in np.flatnonzero(invalid):
        fixed = shapely.make_valid(out[i], method="structure", keep_collapsed=False)
        parts = [p for p in shapely.get_parts(fixed) if p.geom_type in _POLYGONS]
        parts = [q for p in parts for q in shapely.get_parts(p)]
        out[i] = shapely.union_all(parts) if parts else shapely.Polygon()

    return out, invalid


def _faces(geoms: NDArray[Any], grid: float | None) -> NDArray[Any]:
    # Step 5: node every ring together, on the grid where there is one, and
    # polygonize the noded lines into the bounded faces.
    rings = shapely.boundary(geoms)
    noded = shapely.union_all(rings, grid_size=grid)
    faces = shapely.get_parts(shapely.polygonize(shapely.get_parts(noded)))

    return np.asarray(faces, dtype=object)


def _union_faces(faces: Any) -> Any:
    # Step 9: the faces of one feature form a coverage; the coverage union is
    # kept where it is valid, else they are unioned again.
    if len(faces) == 1:
        return faces[0]
    try:
        out = shapely.coverage_union_all(faces)
        if shapely.is_valid(out):
            return out
    except shapely.errors.GEOSException:
        pass

    return shapely.union_all(faces)


def _main_part(parts: NDArray[Any], line: Any, cov: _Coverage) -> int:
    # Step 12: among the parts that meet `main_part`, or all, the one of
    # greatest area; within 1 m2 of it, the smallest minimum x, then y, then
    # the first stored.
    pool: NDArray[Any] = np.arange(len(parts))
    if line is not None and not shapely.is_empty(line):
        meets = np.flatnonzero(shapely.intersects(parts, line))
        if len(meets):
            pool = meets
    area = cov.m2(parts[pool])
    near = pool[area >= area.max() - _AREA_TOL]
    bounds = shapely.bounds(parts[near])
    order = np.lexsort((near, bounds[:, 1], bounds[:, 0]))

    return int(near[order[0]])


def _one_part(geometry: Any) -> Any:
    if shapely.get_type_id(geometry) == 6 and shapely.get_num_geometries(geometry) == 1:
        return shapely.get_geometry(geometry, 0)
    if geometry.geom_type == "Polygon" or shapely.get_type_id(geometry) == 6:
        return geometry
    parts = [p for p in shapely.get_parts(geometry) if p.geom_type in _POLYGONS]

    return _one_part(shapely.union_all(parts))


def _log_table(cov: _Coverage) -> pd.DataFrame:
    # Step 14: add up the rows, give each its share, and order them.
    totals: dict[tuple[str, int | None, int | None, str], float] = {}
    single: list[tuple[str, int | None, int | None, str, float]] = []
    for row in cov.rows:
        key = (row["action"], row["from"], row["to"], row["rule"])
        if row["action"] in ("overlap", "gap", "remnant", "part"):
            totals[key] = totals.get(key, 0.0) + row["area"]
        else:
            single.append((*key, row["area"]))
    entries = [(*k, a) for k, a in totals.items()] + single

    def position(i: int | None) -> int:
        return -1 if i is None else i

    entries.sort(
        key=lambda e: (
            _ACTIONS.index(e[0]),
            position(e[1]),
            position(e[2]),
            e[3].encode(),
        )
    )
    share: list[float] = []
    for action, src, dst, _, area in entries:
        if action == "overlap":
            share.append(float(area / min(cov.area[src], cov.area[dst])))
        elif action in _SHARE_FROM:
            share.append(float(area / cov.area[src]))
        else:
            share.append(np.nan)

    def ids(values: list[int | None]) -> pd.Series:
        return pd.Series(
            [None if v is None else cov.ids[v] for v in values], dtype=object
        )

    return pd.DataFrame(
        {
            "action": pd.Series([e[0] for e in entries], dtype=object),
            "from": ids([e[1] for e in entries]),
            "to": ids([e[2] for e in entries]),
            "area": pd.Series([e[4] for e in entries], dtype=np.float64),
            "share": pd.Series(share, dtype=np.float64),
            "rule": pd.Series([e[3] for e in entries], dtype=object),
        }
    )


def _gaps_table(gaps: list[Any], cov: _Coverage, crs: Any) -> gpd.GeoDataFrame:
    geometry = [shapely.MultiPolygon([g]) for g in gaps]

    return gpd.GeoDataFrame(
        {"area": pd.Series([float(cov.m2(g)) for g in gaps], dtype=np.float64)},
        geometry=gpd.GeoSeries(geometry, crs=crs),
    )


def _clean_impl(
    df: pd.DataFrame,
    *,
    polygons: gpd.GeoDataFrame,
    ids: list[str],
    rank: NDArray[Any],
    fixed: NDArray[Any],
    protected: NDArray[Any],
    rules: dict[str, tuple[str, ...]],
    numbers: dict[str, float],
    factor: float,
    main_part: NDArray[Any] | None,
    overrides: _Overrides,
    settings: dict[str, Any],
) -> gpd.GeoDataFrame:
    """Clean the coverage (clean_coverage.md steps 3 to 14).

    `clean_coverage` has made the checks of step 1, read the ranks, the fixed
    and protected features, and the overrides.
    """
    del df
    n = len(ids)
    name = polygons.geometry.name
    crs = polygons.crs
    precision = numbers["precision"]
    grid = precision / factor if precision > 0 else None
    tol = (precision if precision > 0 else 1e-6) / factor
    min_area, max_gap = numbers["min_area"], numbers["max_gap"]

    # Step 3.
    base, repaired = _round_and_repair(polygons.geometry.to_numpy(), grid)
    empty = shapely.is_empty(base) | (shapely.area(base) <= 0)
    if empty.any():
        bad = [ids[i] for i in np.flatnonzero(empty)]
        raise HydroloomError(msg("coverage_geometry_collapsed", ids=_join(bad)))
    cov = _Coverage(
        ids=ids,
        base=base,
        area=shapely.area(base) * factor**2,
        rank=rank,
        fixed=fixed,
        protected=protected,
        factor=factor,
        tol=tol,
        grid=grid,
    )
    for i in np.flatnonzero(repaired):
        cov.log("repaired", int(i), None, float(cov.area[i]), "invalid")

    # Step 4.
    alive = np.ones(n, dtype=bool)
    for d in overrides.deleted:
        alive[d] = False
        cov.log("deleted", d, None, float(cov.area[d]), "override")
    live = np.flatnonzero(alive)

    # Step 5: faces and their cover sets.
    faces = _faces(base[live], grid) if len(live) else np.array([], dtype=object)
    face_area = cov.m2(faces) if len(faces) else np.array([])
    cover: list[list[int]] = [[] for _ in faces]
    if len(faces):
        tree = shapely.STRtree(base[live])
        f_idx, g_idx = tree.query(
            shapely.point_on_surface(faces), predicate="intersects"
        )
        for f, g in zip(f_idx, g_idx, strict=True):
            cover[f].append(int(live[g]))
        for members in cover:
            members.sort()
    owner = np.full(len(faces), -1, dtype=np.int64)
    rule = np.full(len(faces), "", dtype=object)
    for f, members in enumerate(cover):
        if len(members) == 1:
            owner[f] = members[0]

    # Step 6: the stops first, then an owner for each overlap face.
    overlap = [f for f, c in enumerate(cover) if len(c) > 1]
    # The pairs in input row order, each once.
    pairs: set[tuple[int, int]] = set()
    for f in overlap:
        held = [c for c in cover[f] if fixed[c]]
        if len(held) > 1 and face_area[f] >= min_area:
            pairs.update((a, b) for a in held for b in held if a < b)
    if pairs:
        text = ", ".join(f"{ids[a]}-{ids[b]}" for a, b in sorted(pairs))
        raise HydroloomError(msg("coverage_fixed_overlap", pairs=text))
    covered = {
        frozenset((a, b)) for f in overlap for a in cover[f] for b in cover[f] if a != b
    }
    unmet = [
        row for row, a, b, _ in overrides.pairs if frozenset((a, b)) not in covered
    ]
    if unmet:
        raise HydroloomError(msg("coverage_overrides_no_overlap", rows=_join(unmet)))

    for f in overlap:
        held = [c for c in cover[f] if fixed[c]]
        if len(held) == 1:
            owner[f], rule[f] = held[0], "fixed"
            continue
        candidates = held or list(cover[f])
        removed = {
            (b if o == a else a)
            for _, a, b, o in overrides.pairs
            if a in candidates and b in candidates
        }
        overridden = bool(removed) and not set(candidates) <= removed
        if overridden:
            candidates = [c for c in candidates if c not in removed]
        owner[f], label = cov.choose(
            candidates, faces[f], rules["overlap_rule"], base, rank=True
        )
        rule[f] = "override" if label == "only_candidate" and overridden else label

    # Step 7: a protected feature that owns no face takes back what it covers.
    # The features are listed at the start of a pass; one emptied during the
    # pass waits for the next.
    restored: list[int] = []
    for _ in range(_RESTORE_PASSES):
        empty_owners = [i for i in live if protected[i] and not (owner == i).any()]
        if not empty_owners:
            break
        for i in empty_owners:
            for f in overlap:
                if i in cover[f] and not fixed[owner[f]]:
                    owner[f], rule[f] = i, "restore"
            if i not in restored:
                restored.append(int(i))
    left = [ids[i] for i in live if protected[i] and not (owner == i).any()]
    if left:
        raise HydroloomError(msg("coverage_protected_empty", ids=_join(left)))
    for k in sorted(restored):
        area = float(face_area[owner == k].sum())
        cov.log("restored", None, k, area, "protect")

    # Step 8: gaps take an owner from the faces beside them as step 7 left them.
    gap = [f for f, c in enumerate(cover) if not c]
    kept: list[Any] = []
    filled: dict[int, tuple[int, str]] = {}
    if gap:
        tree = shapely.STRtree(faces)
    for f in gap:
        if not face_area[f] <= max_gap:
            kept.append(faces[f])
            continue
        near = tree.query(faces[f], predicate="intersects")
        near = [int(g) for g in near if g != f and owner[g] >= 0]
        edge = [
            g for g in near if shapely.relate_pattern(faces[f], faces[g], "****1****")
        ]
        candidates = sorted({int(owner[g]) for g in edge if not fixed[owner[g]]})
        if not candidates:
            kept.append(faces[f])
            continue
        filled[f] = cov.choose(
            candidates, faces[f], rules["gap_rule"], base, rank=False
        )
    for f, (j, label) in filled.items():
        owner[f], rule[f] = j, label

    # The faces of the log: overlap and gap faces of min_area or more.
    for f in range(len(faces)):
        if face_area[f] < min_area or owner[f] < 0:
            continue
        if f in filled:
            cov.log("gap", None, int(owner[f]), float(face_area[f]), rule[f])
        elif len(cover[f]) > 1:
            for c in cover[f]:
                if c != owner[f]:
                    cov.log("overlap", c, int(owner[f]), float(face_area[f]), rule[f])

    # Step 9 and step 10.
    geoms = np.full(n, None, dtype=object)
    for i in live:
        mine = faces[owner == i]
        if len(mine):
            geoms[i] = _union_faces(mine)
        else:
            alive[i] = False
            cov.log("dropped", int(i), None, float(cov.area[i]), "covered")

    # Step 11: remnants, matched against the geometry before any merge.
    if numbers["erode_frac"] > 0:
        now = np.array([cov.m2(g) if g is not None else 0.0 for g in geoms])
        remnant = alive & ~protected & (now < numbers["erode_frac"] * cov.area)
        merges: list[tuple[int, int]] = []
        for r in np.flatnonzero(remnant):
            candidates = [
                int(c)
                for c in np.flatnonzero(alive & ~fixed & ~remnant)
                if shapely.dwithin(geoms[c], geoms[r], tol)
            ]
            share_area = float(now[r])
            if not candidates:
                cov.log("remnant_kept", int(r), None, share_area, "no_neighbour")
                continue
            to, label = cov.choose(
                candidates, geoms[r], rules["merge_rule"], geoms, rank=False
            )
            cov.log("remnant", int(r), to, share_area, label)
            merges.append((int(r), to))
        for src, dst in merges:
            geoms[dst] = cov.join(geoms[dst], geoms[src])
            alive[src] = False
            geoms[src] = None

    # Step 12: stray parts.
    if numbers["part_max"] > 0:
        strays: list[tuple[int, Any]] = []
        for i in np.flatnonzero(alive & ~fixed):
            parts = shapely.get_parts(geoms[i])
            if len(parts) < 2:
                continue
            line = main_part[i] if main_part is not None else None
            main = _main_part(parts, line, cov)
            small = [
                k
                for k in range(len(parts))
                if k != main and cov.m2(parts[k]) <= numbers["part_max"]
            ]
            if not small:
                continue
            strays.extend((int(i), parts[k]) for k in small)
            keep = [parts[k] for k in range(len(parts)) if k not in small]
            geoms[i] = keep[0] if len(keep) == 1 else shapely.MultiPolygon(keep)
        joins: list[tuple[int, Any]] = []
        for home, part in strays:
            candidates = [
                int(c)
                for c in np.flatnonzero(alive & ~fixed)
                if c != home and shapely.dwithin(geoms[c], part, tol)
            ]
            if not candidates:
                joins.append((home, part))
                continue
            to, label = cov.choose(
                candidates, part, rules["merge_rule"], geoms, rank=False
            )
            cov.log("part", home, to, float(cov.m2(part)), label)
            joins.append((to, part))
        for dst, part in joins:
            geoms[dst] = cov.join(geoms[dst], part)

    # Step 13: the features left, in input row order, one part as POLYGON.
    keep_rows = np.flatnonzero(alive)
    out_geoms = [_one_part(geoms[i]) for i in keep_rows]
    result = polygons.iloc[keep_rows].copy()
    result[name] = gpd.GeoSeries(out_geoms, index=result.index, crs=crs)

    log = _log_table(cov)
    log.attrs["settings"] = settings
    result.attrs["coverage_log"] = _Held(log)
    result.attrs["coverage_gaps"] = _Held(_gaps_table(kept, cov, crs))

    return result


@requires(
    Representation.TOPO,
    Representation.HY,
    Representation.NODE,
    columns=["geom"],
)
@doc("clean_coverage", polygons="x")
def clean_coverage(
    polygons: gpd.GeoDataFrame,
    *,
    max_gap: float = 1e6,
    priority: str | None = None,
    protect: int | None = None,
    fixed: Any = None,
    overlap_rule: str | Sequence[str] = ("smallest_area", "longest_boundary"),
    gap_rule: str | Sequence[str] | None = None,
    merge_rule: str | Sequence[str] = "longest_boundary",
    erode_frac: float = 0.5,
    part_max: float = 2e5,
    main_part: Any = None,
    overrides: pd.DataFrame | None = None,
    precision: float = 1e-6,
    min_area: float = 1.0,
) -> gpd.GeoDataFrame:
    """Clean a polygon coverage.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import box
    >>> from hydroloom import clean_coverage, coverage_gaps, coverage_log
    >>> squares = gpd.GeoDataFrame(
    ...     {"id": [1, 2]},
    ...     geometry=[box(0, 0, 1000, 1000), box(900, 0, 2500, 1000)],
    ...     crs=5070,
    ... )
    >>> out = clean_coverage(squares)
    >>> out.area.tolist()
    [1000000.0, 1500000.0]
    >>> coverage_log(out)[["action", "from", "to", "area", "rule"]].to_numpy().tolist()
    [['overlap', '2', '1', 100000.0, 'smallest_area']]
    >>> len(coverage_gaps(out))
    0
    """
    if (
        not isinstance(polygons, gpd.GeoDataFrame)
        or _active_geometry_name(polygons) is None
    ):
        raise RepresentationError(msg("coverage_geometry_required"))
    numbers = {
        "max_gap": max_gap,
        "part_max": part_max,
        "min_area": min_area,
        "erode_frac": erode_frac,
        "precision": precision,
    }
    _check_numbers(**numbers)
    rules = {"overlap_rule": _rule("overlap_rule", overlap_rule)}
    rules["gap_rule"] = (
        rules["overlap_rule"] if gap_rule is None else _rule("gap_rule", gap_rule)
    )
    rules["merge_rule"] = _rule("merge_rule", merge_rule)
    factor = _meters_per_unit(
        polygons.crs,
        geographic="coverage_crs_geographic",
        missing="coverage_crs_missing",
    )

    df, _ = _as_hy(polygons)
    ids: list[str] = df["id"].tolist()
    repeated = df["id"][df["id"].duplicated()]
    if len(repeated):
        raise HydroloomError(
            msg("coverage_id_repeated", ids=_join(pd.unique(repeated).tolist()))
        )
    geometry = polygons.geometry
    bad = (
        geometry.isna().to_numpy()
        | ~geometry.geom_type.isin(_POLYGONS).to_numpy()
        | geometry.is_empty.to_numpy()
    )
    if bad.any():
        raise HydroloomError(
            msg(
                "coverage_geometry_invalid",
                ids=_join([ids[i] for i in np.flatnonzero(bad)]),
            )
        )

    n = len(polygons)
    flags = _fixed_flags(fixed, n)
    if priority is None and (
        protect is not None or (fixed is not None and flags is None)
    ):
        raise HydroloomError(msg("coverage_priority_required"))
    if priority is None:
        rank = np.zeros(n, dtype=np.float64)
    else:
        if priority not in polygons.columns:
            raise KeyError(priority)
        column = polygons[priority]
        missing = column.isna().to_numpy()
        if missing.any():
            raise HydroloomError(
                msg(
                    "coverage_priority_missing",
                    priority=priority,
                    ids=_join([ids[i] for i in np.flatnonzero(missing)]),
                )
            )
        rank = column.to_numpy(dtype=np.float64)
    if flags is not None:
        is_fixed = flags
    elif fixed is not None:
        is_fixed = rank >= fixed
    else:
        is_fixed = np.zeros(n, dtype=bool)
    is_protected = is_fixed | (rank >= protect if protect is not None else False)
    parts = _main_parts(main_part, n)
    read = _read_overrides(overrides, ids)

    settings = {
        "max_gap": max_gap,
        "priority": priority,
        "protect": protect,
        "fixed": tuple(bool(v) for v in flags) if flags is not None else fixed,
        "overlap_rule": rules["overlap_rule"],
        "gap_rule": rules["gap_rule"],
        "merge_rule": rules["merge_rule"],
        "erode_frac": erode_frac,
        "part_max": part_max,
        "main_part": main_part is not None,
        "overrides": overrides is not None,
        "precision": precision,
        "min_area": min_area,
    }
    native = {
        Representation.HY: _clean_impl,
        Representation.TOPO: _clean_impl,
        Representation.NODE: _clean_impl,
    }
    out: gpd.GeoDataFrame = _route(
        df,
        clean_coverage,
        native,
        polygons=polygons,
        ids=ids,
        rank=rank,
        fixed=is_fixed,
        protected=is_protected,
        rules=rules,
        numbers={k: float(v) for k, v in numbers.items()},
        factor=factor,
        main_part=parts,
        overrides=read,
        settings=settings,
    )

    return out


def _stored(polygons: Any, which: str) -> Any:
    # coverage_log.md and coverage_gaps.md, step 1.
    attrs = getattr(polygons, "attrs", None)
    held = attrs.get(which) if isinstance(attrs, dict) else None
    if isinstance(held, _Held):
        held = held.table
    if not isinstance(held, pd.DataFrame):
        raise HydroloomError(msg("coverage_result_required", which=which))

    return held.copy()


@requires()
@doc("coverage_log", polygons="x")
def coverage_log(polygons: gpd.GeoDataFrame) -> pd.DataFrame:
    """Read the log of a cleaned coverage.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import box
    >>> from hydroloom import clean_coverage, coverage_log
    >>> squares = gpd.GeoDataFrame(
    ...     {"id": [1, 2]},
    ...     geometry=[box(0, 0, 1000, 1000), box(0, 0, 1000, 1000)],
    ...     crs=5070,
    ... )
    >>> coverage_log(clean_coverage(squares))[["action", "from", "to", "rule"]]
        action from    to       rule
    0  overlap    2     1  lowest_id
    1  dropped    2  None    covered
    """
    out: pd.DataFrame = _stored(polygons, "coverage_log")

    return out


@requires()
@doc("coverage_gaps", polygons="x")
def coverage_gaps(polygons: gpd.GeoDataFrame) -> gpd.GeoDataFrame:
    """Read the gaps a cleaned coverage kept.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import box
    >>> from hydroloom import clean_coverage, coverage_gaps
    >>> ring = gpd.GeoDataFrame(
    ...     {"id": [1, 2, 3, 4]},
    ...     geometry=[
    ...         box(0, 0, 1000, 2100),
    ...         box(1100, 0, 2100, 2100),
    ...         box(1000, 0, 1100, 1000),
    ...         box(1000, 1100, 1100, 2100),
    ...     ],
    ...     crs=5070,
    ... )
    >>> gaps = coverage_gaps(clean_coverage(ring, max_gap=5000))
    >>> gaps["area"].tolist(), gaps.geom_type.tolist()
    ([10000.0], ['MultiPolygon'])
    """
    out: gpd.GeoDataFrame = _stored(polygons, "coverage_gaps")

    return out
