---
requires:
  pattern: [hy_topo, hy_node]
  columns: [aggregate_id, length_km]
  via: {}
---

# get_subpath

## Signature

R: `get_subpath(from, to, x, snap_m = 0)`, dispatching on `x`, with methods for
`data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`. Python (ROADMAP §2, phase 3;
SPEC A-9): `get_subpath(from_, to, x, *, snap_m=0)`. `from` is a Python keyword, so Python
spells the first argument `from_`, as `rescale_measures` does (A-9). The first argument is a
table of positions, not R's network `x`, so the A-9 exemption for the first positional
argument does not apply and `x` keeps R's name, as in `index_hydro_location_distance.md`
Signature. `from_`, `to`, and `x` are data arguments and positional; `snap_m` is an option
and keyword-only in Python (A-9: data first, then keyword-only). R has no argument Python
drops (RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `from` / `from_` | table of positions, one end of each subpath per row, carrying `id` and `id_measure`, as `index_points_to_lines` returns them, and optionally `line_id` (R data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `to` | table of positions, the other end of each subpath, row-aligned with `from`, carrying `id` and `id_measure` | required |
| `x` | table of flowlines with `id`, `aggregate_id`, `length_km`, and either `toid` (`hy_topo`) or `fromnode` and `tonode` (`hy_node`); optionally `topo_sort`, and line geometry (R sf; Python GeoDataFrame) | required |
| `snap_m` | number, meters (S-2 unit `m`; G-2) | 0 |

Return: one row per piece of each subpath, the subpaths in the row order of `from`, the
pieces of each in walk order from its `from` end to its `to` end (Definition):

| column | type | meaning |
| --- | --- | --- |
| `line_id` | the type of `from`'s `line_id` where it has one; otherwise R `integer`, Python `int64` | the subpath: `from`'s `line_id`, or the row number of `from` counting from 1 |
| `segment_order` | R `integer`, Python `int64` | the place of the piece in the walk, 1 at the `from` end |
| `id` | `id`, the type of `x`'s `id` (I-1) | the flowline the piece is on; missing on the one row of an empty or missing subpath |
| `id_from_measure` | `measure`, percent (S-2 unit `percent`): R `double`, Python `float64` | the downstream end of the piece on its flowline (G-9) |
| `id_to_measure` | `measure`, percent: R `double`, Python `float64` | the upstream end of the piece; greater than `id_from_measure` |
| `length_km` | `length`, km (S-2 unit `km`): R `double`, Python `float64` | the length of the piece along `length_km`; 0 on an empty subpath's row, missing on a missing one's |
| `reversed` | flag: R `logical`, Python `bool` | true where the `from` end lies upstream of the `to` end; false on an empty subpath's row, missing on a missing one's (Python: the column is `object` with `None` there) |

The columns always have these names: no input column is written, so no names are restored.
Where `x` has line geometry, the result also carries each piece's geometry (Definition, "The
cut"), in the CRS of `x`, under `geometry`: R an sf, when the lwgeom package is installed;
Python a GeoDataFrame. Otherwise R returns a tibble and Python a DataFrame. Python's result
has a fresh `RangeIndex`, since a subpath gives one row or many (RULES B-4). Zero rows of
`from` and `to` give zero rows with the seven columns, typed (I-11). The row order binds and
the cases compare under `order: exact`. The expectation layer stores the seven columns,
identifiers as text (S-7), and geometry only in the cases that compare the cut (P-3).

Roxygen gives the argument and return prose (A-13): `from` "One end of each subpath, with `id`
and `id_measure`; the subpath is walked from this end to `to`, either of which may be upstream",
`to` "The other end, row-aligned with `from`",
`snap_m` "An end within this many meters of an end of its flowline snaps to it".

No named kernel (K-6): K-6's list does not include the aggregate flowpath axis or a walk along
it, and no tie rule here sorts numbers across languages. The axis is the one
`get_confluences.md` defines (Definition, "The aggregate flowpath axis"), built by each
language with its own code below the boundary (K-1); this function reads its chain order and
`length_km` and none of its km. No CSR index is built: the work is a join by identifier and a
run along each subpath's flowlines in chain order.

## Preconditions

R: the `data.frame` method calls `hy()` on `x` and dispatches; the `hy` method classifies and
dispatches or stops. Python: `as_hy` on `x`, then the representation (A-2). `hy()` and `as_hy`
raise their own conditions. A table with `toid` is read as `hy_topo`, whatever node columns it
also carries, and `hy_leveled` as `hy_topo` (A-3); a table with `fromnode` and `tonode` and no
`toid` is read as `hy_node`. Of `x` the function reads `id`, `aggregate_id`, `toid`
(`hy_topo`) or `fromnode` and `tonode` (`hy_node`), `topo_sort` where the table has it,
`length_km`, and its geometry where it has one, and nothing else. The A-4 code table row
`none(c("hy_topo", "hy_node"), aggregate_flowpath)` is this `requires`.

`from` and `to` are plain tables, each read through `align_names` (RULES B-4: every function
aligns names before it reads them), so NHDPlus `COMID` is `id`; their geometry is not read. Of
each the function reads `id` and `id_measure`, and of `from` its `line_id` where it has one,
as `add_hydro_location_distance` reads its `indexes`. An `aggregate_id` column of either, as
`index_points_to_lines` returns with `aggregate_ids`, is not read: the aggregate flowpath of
each end is that of its flowline in `x`. `align_names` raises its own conditions
(`name_alias_conflict` among them).

What is raised, in both languages unless marked; which comes first on an input with two of
these problems does not bind. The stops on `x` hold whatever the rows of `from` and `to`, zero
rows included:

- An `id` on more than one row of `x` with `toid` (a flownetwork, A-2 `hy_flownetwork`): stop
  with `needs_one_toid`, a representation error, naming those ids, each once, in the order of
  each one's first row. R 1.3.0 recursed until "evaluation nested too deeply" (accident, RULES
  B-3).
- No `toid` and no `fromnode` and `tonode` in `x` (A-2 `hy`): stop with `needs_topo`, a
  representation error.
- The stops of the aggregate flowpath axis (`get_confluences.md` Preconditions and
  Definition), each naming this function: `aggregate_flowpath_aggregate_id_required`,
  `aggregate_flowpath_length_required`, `aggregate_flowpath_length_missing` (ROADMAP §4, the
  missing `length_km` row; NEWS), and `aggregate_flowpath_not_continuous`. R only: an sf `x`
  with no `length_km` runs, with `length_km` measured from its geometry in km
  (`sf::st_length()`), as 1.3.0 did; Python reads `length_km` only and stops (RULES B-5,
  `get_subpath_geometry_length_python`). R 1.3.0 named `aggregate_flowpath_axis()` in these
  texts in place of the function called (accident, B-3).
- A flowline of `x` with an `aggregate_id` whose `length_km` is infinite or below 0: stop with
  `aggregate_flowpath_length_invalid`, naming those flowlines by `id` in input row order
  (RULES B-1). A piece of such a flowline has no length, and on the axis an infinite length
  makes the km of every flowline above it infinite or NaN and a negative one makes the km
  decrease up the chain (`get_confluences.md` Definition, the aggregate flowpath axis, whose
  stop this is). A flowline with no `aggregate_id` is not read. R 1.3.0 raised an internal
  `foverlaps` error on an infinite length and returned an empty row on a negative one
  (accident, B-3).
- `snap_m` missing, not a number, or more than one value: stop with `subpath_snap_invalid`. R
  1.3.0 raised "missing value where TRUE/FALSE needed" (accident, B-3).
- `from` or `to` without `id` or `id_measure`, after `align_names`: stop with
  `subpath_columns_missing`, naming the table and the columns it lacks. R 1.3.0 read the
  columns with `$`, so a table in source names stopped with a text that named no column
  (accident, B-3).
- `from` and `to` with different numbers of rows: stop with `subpath_rows_differ`.
- An `id` of `from` or `to` that is present and not an `id` of `x`, compared as text (I-1):
  stop with `subpath_id_unknown`, naming the table and those values, each once, in row order
  (RULES B-1: an input that refers to an identifier the other does not carry).
- An `id` of `from` or `to` whose flowline in `x` has no `aggregate_id`: stop with
  `subpath_aggregate_id_missing`, naming the table and those values, each once, in row order.
  The flowline is on no aggregate flowpath (`get_confluences.md` Definition).
- A row of `from` or `to` whose `id` is present and whose `id_measure` is present and has no
  numeric reading, such as the text "fifty": stop with
  `hydro_location_distance_number_invalid`, with `{argument}` `from` (Python `from_`) or
  `to`, `{column}` `id_measure`, and `{identifier}` `id`, naming the `id` of those rows, each
  once, in row order (RULES B-1: read as missing, the subpath would come back as the missing
  row where a position was given; B-2: a coding with no physical reading is refused). A row
  whose `id` is missing is the missing row whatever its `id_measure` holds, so its
  `id_measure` is not read and stops nothing. A text that reads as a decimal number, such as
  "50", is that number (B-2: it has one physical reading; B-4: the type is the meaning, not
  the source's coding), exactly as `add_hydro_location_distance.md` Preconditions read the
  `id_measure` of `indexes`. How other text forms read, such as surrounding spaces,
  hexadecimal, or "Inf", does not bind. R 1.3.0 stopped on any text `id_measure`, "50"
  included, with "non-numeric argument to binary operator" (accident, B-3; NEWS).
- An `id_measure` of `from` or `to` that is present and lies 0.1 or more below 0 or above 100:
  stop with `hydro_location_distance_measure_outside`, `{argument}` `from` or `to`, naming the
  rows by position counting from 1. A value less than 0.1 outside is read as the nearer end,
  `min(max(id_measure, 0), 100)`, exactly as `add_hydro_location_distance.md` and
  `index_hydro_location_distance.md` Preconditions read a position (RULES B-4). R 1.3.0
  measured past the flowline's end (ROADMAP §4, `get_subpath` row).
- A row of `from` and `to` whose two ends are both present and on flowlines of different
  `aggregate_id` values: stop with `subpath_aggregate_flowpath_differs`, naming the rows by
  position counting from 1. A stretch that crosses a confluence is two calls, one on each
  aggregate flowpath, split at the confluence (roxygen); `get_confluences` gives the place
  on the receiving aggregate flowpath, and the tributary's end is the bottom of its bottom
  flowline. As in 1.3.0.
- Geometry, where `x` has it (R: with lwgeom installed): a flowline a piece is cut from whose
  geometry is empty or not a `LINESTRING` or `MULTILINESTRING`: stop with
  `subpath_geometry_invalid`, naming those flowlines by `id`, each once, in the row order of
  `x` (SPEC G-10). One with more than one part: warn `lines_multipart_combined`, naming them
  the same way, and cut it as its parts joined end to end in stored order, as
  `index_points_to_lines` and `get_hydro_location` read such a line (RULES B-4). R 1.3.0
  stopped in lwgeom with "geometry should be of LINE type" on any `MULTILINESTRING`
  (accident, B-3).

A missing `id` or `id_measure` on a row of `from` or `to` is a gap in the positions the caller
holds: that subpath's one row has missing values (Definition) and nothing stops, as
`add_hydro_location_distance` returns missing values for a position with no `id_measure`
(RULES B-1: a missing value on a known row gives a missing result; B-4). R 1.3.0 dropped the
subpath and returned no row for it (accident, B-3). No message is printed. In both languages
the text of every stop and warning comes from `remedies.json` by key (A-10).

## Definition

Roxygen: returns the subpath between two positions on one aggregate flowpath, the flowlines
between them with the two end flowlines cut at the positions' measures; "how to pull a
stretch of river, such as the river between a gage and a confluence, out of any network that
carries `aggregate_id`".

### Positions on an aggregate flowpath

The aggregate flowpaths of `x` and their flowlines in chain order f(1), f(2), … from the
bottom are the aggregate flowpath axis (`get_confluences.md` Definition, "The aggregate
flowpath axis"). A position (`id`, `id_measure`) is a point on the flowline `id`, `id_measure`
0 at its downstream end and 100 at its upstream end (G-9), read with the 0.1 tolerance of
Preconditions. Along the flowline it lies `length_km` · `id_measure` / 100 km above the
downstream end and `length_km` · (100 − `id_measure`) / 100 km below the upstream end, each
computed in that order in float64. That is the same place on the axis as
`add_hydro_location_distance` gives the position, `from_km` + `length_km` · `id_measure` /
100; this function compares positions by flowline and measure, and no km of the axis enters
a comparison or an output.

Snapping, where `snap_m` is above 0: with s = `snap_m` / 1000 km, one float64 division, a
position on a flowline of `length_km` L with d_down = L · m / 100 and d_up = L · (100 − m) /
100 moves to `id_measure` 0 where d_down ≤ s and d_down ≤ d_up; otherwise to 100 where d_up ≤
s; otherwise it stays. Both comparisons include equality, so a position exactly `snap_m` from
an end moves, and one as far from both ends, both within reach, moves to the downstream end,
the lower flowline's side of G-9. The nearest flowline end to a point on a flowline is always
one of its own two ends, so this is the snap to the nearest flowline boundary of the
aggregate flowpath that 1.3.0 made in km. `snap_m` is a distance along `length_km`, in meters
at the API boundary (G-2) and converted to km by 1000; no geometry is measured and no CRS is
read, as `get_partial_length.md` reads `length_km`. `snap_m` 0 or below snaps nothing.

Then, after snapping, one place has one name (G-9: a position on a flowline boundary belongs
to the lower flowline at `id_measure` 100):

- A position on a flowline of `length_km` 0 is that flowline's one point, its downstream end,
  `id_measure` 0.
- A position at `id_measure` 0 on f(j), j > 1, is f(j − 1) at 100.

Applied in turn until neither holds, so a position on or below a run of zero-length flowlines
moves to the first flowline below them with a length, at 100. The bottom flowline f(1) keeps
its 0. Two positions are the same point exactly where they have one name, and one position p
lies below another q on their aggregate flowpath where p's flowline comes before q's in chain
order, or both are on one flowline and p's measure is smaller.

### The subpath

For a row of `from` and `to` with both ends present and on one aggregate flowpath, let lo be
the lower end and hi the upper, each by its name above, and `reversed` true exactly where the
`from` end is hi and the two differ.

- The two ends are one point: one row, `segment_order` 1, `id`, `id_from_measure`, and
  `id_to_measure` missing, `length_km` 0, `reversed` false.
- Otherwise the pieces are the flowlines f(j) from lo's flowline to hi's in chain order. The
  piece on f(j) runs from a = lo's measure where f(j) is lo's flowline, else 0, to b = hi's
  measure where f(j) is hi's flowline, else 100, with `id_from_measure` a, `id_to_measure` b,
  and `length_km` = L · (b − a) / 100, in that order in float64. A piece with b equal to a, or
  on a flowline of `length_km` 0, has no length and is dropped. The rest are listed in walk
  order from the `from` end, up the chain where `reversed` is false and down it where it is
  true, and numbered from 1 (RULES B-4: a path between two flowlines lists their identifiers
  in walk order from the first to the second; `navigate_connected_paths.md` Definition). R
  1.3.0 listed every subpath from downstream to upstream (ROADMAP §4, `get_subpath` row).

For a row with a missing `id` or `id_measure` at either end: one row, `segment_order` 1, `id`,
`id_from_measure`, `id_to_measure`, `length_km`, and `reversed` missing.

So a piece's measures are the positions' own, after the tolerance and snapping, or 0 and 100;
`id_from_measure` is always the downstream end of the piece and `id_to_measure` the upstream
end, whichever way the walk goes, the convention of NHDPlus `FromMeas` and `ToMeas` that G-9
adopts (RULES B-4). `reversed` says which way the walk goes. A whole flowline, from its 0 to
its 100, gives that flowline alone at 0 to 100. R 1.3.0 placed both ends on the axis in km
and cut the pieces from the km span, so where the `to_km` of one flowline and the `from_km` of
the next differ in the last place (`get_confluences.md` Definition) a subpath along whole
flowlines picked up a piece of about 1e-15 km on a neighbour (86 of the 679 flowlines of
`new_hope` with an `aggregate_id`, taken from 0 to 100), and the end measures came back from
km arithmetic rather than as given (accident, B-1, B-3; the piece lengths and measures of
every other subpath are unchanged up to that rounding).

A stretch across a confluence is two subpaths, one on each aggregate flowpath (Preconditions);
in walk order from the tributary down, the tributary's pieces come first and the receiving
aggregate flowpath's next, so the two results concatenate in flow order.

### The cut

Where `x` has line geometry (R: and lwgeom is installed), each piece's geometry is cut from its
flowline's line. A `MULTILINESTRING` of one part is that part (G-10); one of more parts is its
parts' vertices joined end to end in stored order, with the warning. Z and M are dropped. The
line is taken as digitized from its upstream end, `id_measure` 100 at its first vertex and 0
at its last (G-9; `get_hydro_location.md` Definition), so the piece runs from the fraction
1 − b / 100 to 1 − a / 100 of the line's length from its first vertex, each one float64
division and one subtraction. The fractions are of the line's own planar length in the units
of its coordinates, as GEOS `LengthIndexedLine` measures it (G-11), so they do not depend on
the CRS's unit, and in a geographic CRS they are fractions of a length in degrees; neither
language warns, since no distance in meters is measured (G-4 binds only where a function
measures one). R cuts with `lwgeom::st_linesubstring(line, 1 - b / 100, 1 - a / 100)`, Python
with `shapely.ops.substring(line, 1 - b / 100, 1 - a / 100, normalized=True)`. The piece keeps
the flowline's vertex order, upstream to downstream, whichever way the walk goes, and its cut
vertices are inserted at those fractions, not snapped to a vertex (G-11). The empty and missing
rows have an empty `LINESTRING`.

The two libraries interpolate a cut vertex each with their own arithmetic. On the 679
flowlines of `new_hope` with an `aggregate_id`, each cut between two random measures, the two
gave identical coordinates on every piece, and the geometry cases compare exactly. The
description binds the cut vertices to within 1e-9 of the line's coordinate units (1e-9 m in
EPSG:5070); no case needs that tolerance.

The piece is a fraction of `length_km` and of the line's length at once, so where the line's
length differs from the flowline's `length_km` the cut sits at the same fraction of each, not
at the same distance.

## Algorithm

1. Route and check `x`, and build its aggregate flowpath axis with its stops (Preconditions;
   `get_confluences.md` Definition). R: the `hy_flownetwork` method stops; the `hy_topo` and
   `hy_node` methods run the body. Python: `as_hy`, the representation, the axis. The
   `length_km` and `snap_m` stops.
2. Read `from` and `to` through `align_names`, and check them (Preconditions).
3. Each end: its flowline matched to the axis by an exact match of identifiers compared as
   text (I-1), giving its aggregate flowpath, its place in chain order, and its `length_km`;
   its measure clamped, snapped, and named (Definition). The aggregate flowpath check.
4. Each subpath: lo, hi, and `reversed`; the pieces from lo's flowline to hi's in chain order,
   cut, measured, filtered, and listed in walk order; or the one row of an empty or missing
   subpath.
5. The rows of every subpath, in the row order of `from`, then `segment_order`; `line_id`
   from `from`'s `line_id` or the row number.
6. Where `x` has line geometry, the cut of each piece (Definition) and the geometry checks.

Binding: the reading of `x`, `from`, `to`, and `snap_m`, with their stops, the 0.1 tolerance,
and the warning; the snapping rule with its two comparisons, both including equality, its
tie to the downstream end, and its arithmetic; the naming of a place by its lower flowline
(G-9) and the zero-length rule; the order of positions by chain order and measure; the pieces,
their measures, the formula and order of operations of `length_km`, and the dropping of
pieces with no length; the walk order and `segment_order`; the empty and missing rows; the
columns, their names and types; the row order (D-14); and the cut, its fractions, its vertex
order, and its 1e-9 bound. Tie rules: a position as far from both ends of its flowline,
within `snap_m` of both, snaps to the downstream end; a place on a flowline boundary is named
on the lower flowline at 100, so two ends at one boundary, named from either side, are one
point. No string sort binds the output, so D-1 is not relied on. There is no sentinel (K-4):
a subpath with no pieces has one row with a missing `id`.

## Postconditions

- The rows are grouped by subpath in the row order of `from`, one group per row, each group
  with `segment_order` 1, 2, … and its `from` row's `line_id`, or the row number.
- On every piece row `id` is a flowline of `x` on the aggregate flowpath of both ends,
  0 ≤ `id_from_measure` < `id_to_measure` ≤ 100, and `length_km` = `length_km` of `id` ·
  (`id_to_measure` − `id_from_measure`) / 100 > 0.
- The pieces of one subpath are on distinct flowlines, consecutive in chain order, every one
  but the two end pieces at 0 to 100; listed by chain order they increase where `reversed` is
  false and decrease where it is true.
- Where neither end snaps, the pieces' end measures are the ends' measures, clamped, or 0 or
  100 at a flowline boundary named on the other side; the sum of `length_km` over a
  subpath's pieces equals the distance between its ends along the axis up to float64
  rounding.
- Swapping `from` and `to` on a row gives the same pieces in the reverse order, with
  `reversed` negated, except on an empty or missing subpath's row.
- A row is an empty subpath (missing `id`, `length_km` 0) exactly where its two ends name one
  point after snapping, and a missing one (missing `id` and `length_km`) exactly where an end
  has a missing `id` or `id_measure`.
- A larger `snap_m` never splits a subpath into more pieces.
- D-7: permuting the rows of `x` leaves the result unchanged; permuting the rows of `from` and
  `to` together permutes the groups the same way.
- The `hy_topo` and `hy_node` forms of one network, which give one axis, give equal results.
- `from` and `to` in source names give the result of the same tables in hydroloom names.
- Where `x` has line geometry, each piece's geometry starts at fraction 1 − `id_to_measure` /
  100 and ends at 1 − `id_from_measure` / 100 of its flowline's line, in its vertex order.
- The inputs are not modified (A-8).
- Zero rows of `from` and `to` give zero rows with the seven columns, typed (I-11).
- The call stops with `subpath_id_unknown` exactly where some present `id` of `from` or `to`
  is not an `id` of `x`, with `subpath_aggregate_id_missing` exactly where some present `id`
  names a flowline with no `aggregate_id`, with `hydro_location_distance_number_invalid`
  exactly where some row with a present `id` has a present `id_measure` with no numeric
  reading, with `hydro_location_distance_measure_outside`
  exactly where some present `id_measure` lies 0.1 or more outside 0 to 100, with
  `subpath_aggregate_flowpath_differs` exactly where some row's two present ends are on
  different aggregate flowpaths, and with `aggregate_flowpath_length_invalid` exactly where
  some flowline with an `aggregate_id` has an infinite or negative `length_km`.

## Complexity

O(N log N) for the axis of N flowlines (`get_confluences.md` Complexity), O(n) to read n
subpaths, and O(n + P) to list P pieces; O(N + n + P) space. The cut is one call per piece.

## Edge cases

- The worked example (`get_subpath_worked_example`): twelve subpaths on the worked example
  network of `get_confluences`, each kind of row of Definition among them. Its node form
  gives the same rows (`_node`), and so do its network with the rows reversed (`_permuted`,
  D-7), a `topo_sort` (`_topo_sort`), and `from` with `id` as NHDPlus `COMID`
  (`_source_names`; R 1.3.0 stopped saying the position was not on a flowline with an
  `aggregate_id`). Without `line_id`, the row numbers 1 to 12 (`_no_line_id`). Zero rows:
  zero rows, typed (`_zero_rows`, I-11).
- One point: a1 at 100 and a2 at 0, the top and bottom of one boundary (p4); the top of A
  (p7); the bottom (p8): the empty row. A subpath from a2 at 0 starts on a2 (p5): a2 at 0 is
  a1 at 100, and a1's piece from 100 to 100 is dropped.
- A missing `id` (p9) or `id_measure` (p10): the missing row.
- The tolerance: a1 at −0.05 and a3 at 100.05 read as 0 and 100 (p11), and a3 at 100.1,
  whose difference from 100 is 0.09999999999999432 in float64, as 100 (p12); a1 at −0.1, whose
  difference from 0 is 0.1 exactly, stops (`_measure_outside`), so a wider or narrower
  tolerance, or a strict comparison, fails one of them.
- Snapping (`_snap`, `snap_m` 20): a1 (1 km) at 2 and at 98, and a2 (2 km) at 1 and 99, are
  each 0.02 km from an end, exactly `snap_m` / 1000, and move to it; a1 at 3 does not. At
  `snap_m` 19.999 none of them moves (`_snap_below`). At `snap_m` 500, a1 at 50 is 0.5 km from
  both ends and moves to the downstream one, a1 at 60 to the upstream one, and a1 at 40 and 45
  both to the bottom, one point, the empty row; a1 at 3 and a1 at 50 both reach the bottom too
  (`_snap_tie`). A negative `snap_m` snaps nothing (`_snap_negative`); a missing one stops
  (`_snap_invalid`). A position within `snap_m` of the far end of a short flowline but not of
  the near one cannot occur: the near end is nearer.
- Zero-length flowlines (`_zero_length`, chain Z of `index_hydro_location_distance`: z1 1 km,
  z2 0, z3 2, z4 0 at the top): z2 at 50 is the top of z1, so z2 at 50 to z3 at 50 is z3 from
  0 to 50 alone; z4 at 30, the top of z3, down to z1 at 50 is z3 whole then z1 from 50 to 100,
  z2 dropped; z3 at 0 and z2 at 50 are both the top of z1, the empty row.
- Geometry (`_geometry`, chain A in EPSG:5070 with integer vertices): cuts at dyadic fractions,
  `reversed` pieces with the flowline's vertex order, and empty geometry on the empty and
  missing rows. a2 in two parts gives the same rows and geometry (`_geometry_multipart`) with
  `lines_multipart_combined` (`_geometry_multipart_warning`); a2 with empty geometry stops
  (`_geometry_empty`). R without lwgeom returns the rows with no geometry; no case runs it.
- A flownetwork, no topology, no `aggregate_id`, no `length_km`, a missing `length_km`, an
  infinite or negative `length_km`, an aggregate flowpath that is not one chain: stop
  (`_flownetwork`, `_no_topology`, `_no_aggregate_id`, `_no_length`, `_length_missing`,
  `_length_infinite`, `_length_negative`, `_not_continuous`). An sf `x` without `length_km`:
  R measures its lines, each 1 km on that fixture, and runs; Python stops
  (`_geometry_length`, `_geometry_length_python`).
- `from` and `to` of different lengths, a table without `id_measure`, an `id` not in `x`, an
  end on a flowline with no `aggregate_id`, and the two ends on A and B, across B's
  confluence: stop (`_rows_differ`, `_columns_missing`, `_id_unknown`, `_off_axis`,
  `_aggregate_flowpath_differs`).
- A text `id_measure` on `from`: p1 and p4 on a1 and p3 on a2 with no numeric reading stop,
  naming a1 once and a2; p9, whose `id` is missing, holds text too and is not named
  (`_number_invalid`). Every value of the worked example's `from` a decimal number as text,
  -0.05 and 100.1 among them, gives the worked example's rows (`_text_number`).
- A text `length_km`: the worked example's network with `length_km` as text and "unknown" on
  u1 and u2, off the axis, gives the worked example's rows (`_length_text`); a flowline with
  no `aggregate_id` is not read. R before 1.3.x stopped inside dplyr, fixed as an accident
  (B-3).
- `new_hope` in NHDPlus names (`_new_hope`): the 75 flowlines of the New Hope River (mainstem
  2408056) each from 0 to 100 give themselves alone, and twelve subpaths on it and Morgan
  Creek (2408909), half given from above, give their pieces in walk order with their cut
  geometry; `to` names `COMID` as text, matched to the integer `COMID` of `x` as text (I-1).
- One flowline: its subpaths are pieces of it. A duplicated row of `from` and `to`: two equal
  groups. A missing `length_km` weight stops (Preconditions). Empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| an `id` on more than one row of `x` with `toid` (a flownetwork) | `needs_one_toid` |
| no `toid` and no `fromnode` and `tonode` in `x` | `needs_topo` |
| no `aggregate_id` column in `x` | `aggregate_flowpath_aggregate_id_required` |
| no `length_km` column in `x` (R: and not sf) | `aggregate_flowpath_length_required` |
| a flowline of `x` with an `aggregate_id` and no `length_km` value | `aggregate_flowpath_length_missing` |
| an aggregate flowpath of `x` that is not one chain | `aggregate_flowpath_not_continuous` |
| a flowline of `x` with an `aggregate_id` and an infinite or negative `length_km` | `aggregate_flowpath_length_invalid` |
| `snap_m` missing, not a number, or more than one value | `subpath_snap_invalid` |
| `from` or `to` without `id` or `id_measure` | `subpath_columns_missing` |
| `from` and `to` with different numbers of rows | `subpath_rows_differ` |
| an `id` of `from` or `to` not in `x` | `subpath_id_unknown` |
| an `id` of `from` or `to` on a flowline with no `aggregate_id` | `subpath_aggregate_id_missing` |
| an `id_measure` of `from` or `to` with no numeric reading, on a row with an `id` | `hydro_location_distance_number_invalid` |
| an `id_measure` of `from` or `to` 0.1 or more outside 0 to 100 | `hydro_location_distance_measure_outside` |
| the two ends of a subpath on different aggregate flowpaths | `subpath_aggregate_flowpath_differs` |
| a flowline a piece is cut from with no line geometry | `subpath_geometry_invalid` |
| a flowline a piece is cut from with more than one part (warning) | `lines_multipart_combined` |

`aggregate_flowpath_length_invalid` and the six `subpath_` keys were drafted for these
conditions (agent-drafted, for the M6 read; RULES P-4). `aggregate_flowpath_length_invalid`
names the function called, and the three other functions of the group raise it too, since it
is a stop of the axis (`get_confluences.md` Remedies). `needs_one_toid`, `needs_topo`, the
four other `aggregate_flowpath_` keys, `hydro_location_distance_measure_outside`, and
`lines_multipart_combined` gain `get_subpath` in `raised_by`. So does
`hydro_location_distance_number_invalid` (M6h run 3 unit 5), whose text is true of `from` and
`to`: a missing `id_measure` there gives the missing row, as on `indexes`.

## References

- R source: `R/get_subpath.R` (`get_subpath` and its methods, `get_subpath_impl`,
  `subpath_table`, `subpath_position`, `subpath_pieces`, `attach_piece_geometry`);
  `R/hydro_location_distance.R` (`aggregate_flowpath_axis` and the axis functions
  `get_confluences.md` lists); `R/hy_classes.R` (the A-4 code table, `hy_requires`).
- Tests: `tests/testthat/test_get_subpath.R` (a flowline's own two ends, a span across three
  flowlines, from above to, coincident ends, snapping, `line_id`, the NHDPlusV2 flowlines of
  the New Hope River indexed onto 3DHP, piece end points against `get_hydro_location`).
- The mainstem referencing article,
  https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html: one flowline's
  subpath on a second network, and a stretch across a confluence as two calls.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on
  HY_Features concepts, https://docs.ogc.org/per/25-045.html: §9.1 Three Classes of
  HY_Flowpath, a mainstem as an aggregate of flowlines.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromMeas` and `ToMeas`, the measures
  of a flowline's downstream and upstream ends on its reach, 0 downstream and 100 upstream, the
  convention G-9 adopts and `id_from_measure` and `id_to_measure` follow on a piece;
  `LENGTHKM`, in km, the length a piece is a fraction of.
- GEOS `LengthIndexedLine` (SPEC G-11) and `shapely.ops.substring`; liblwgeom
  `lwline_substring`, which `lwgeom::st_linesubstring()` calls: a substring of a line between
  two fractions of its length.
- Descriptions: `algorithms/get_confluences.md` (the aggregate flowpath axis, its chain order,
  the confluence a stretch across two aggregate flowpaths is split at),
  `algorithms/add_hydro_location_distance.md` and `algorithms/index_hydro_location_distance.md`
  (positions on the axis, the 0.1 `id_measure` tolerance, a missing `id_measure` giving
  missing values), `algorithms/navigate_connected_paths.md` (a path in walk order from the
  first to the second), `algorithms/get_partial_length.md` (`length_km` read in km, no
  geometry), `algorithms/index_points_to_lines.md` (the positions, `id_measure` 0 at the
  downstream end; multipart lines joined in stored order), `algorithms/get_hydro_location.md`
  (`id_measure` 100 at the first vertex), `algorithms/rescale_measures.md` (`from_`).
- SPEC G-2, G-4, G-9, G-10, G-11, D-7, D-14, I-1, I-11, K-1, K-4, K-6, A-2, A-3, A-4, A-8, A-9,
  A-10, A-13, S-2, S-7; RULES B-1, B-3, B-4, B-5, P-3, P-4; ROADMAP §4 (the missing
  `length_km` row; the `get_subpath` row).

## Worked example

Network `fixtures/get_confluences_worked_example.gpkg` (`get_confluences.md` Worked example):
A is a3 → a2 → a1 with `length_km` 3, 2, 1; B is b2 → b1 with `length_km` 1, 2. `from`
(`fixtures/get_subpath_worked_example_from.gpkg`) and `to`
(`fixtures/get_subpath_worked_example_to.gpkg`):

| line_id | from | to |
| --- | --- | --- |
| p1 | a1 50 | a3 50 |
| p2 | a3 50 | a1 50 |
| p3 | a2 25 | a2 75 |
| p4 | a1 100 | a2 0 |
| p5 | a2 0 | a3 100 |
| p6 | b1 0 | b2 100 |
| p7 | a3 100 | a3 100 |
| p8 | a1 0 | a1 0 |
| p9 | NA 50 | a2 50 |
| p10 | a2 NA | a2 50 |
| p11 | a1 −0.05 | a3 100.05 |
| p12 | a3 100.1 | a2 50 |

Result (`get_subpath_worked_example`), with `snap_m` 0:

| line_id | segment_order | id | id_from_measure | id_to_measure | length_km | reversed |
| --- | --- | --- | --- | --- | --- | --- |
| p1 | 1 | a1 | 50 | 100 | 0.5 | FALSE |
| p1 | 2 | a2 | 0 | 100 | 2 | FALSE |
| p1 | 3 | a3 | 0 | 50 | 1.5 | FALSE |
| p2 | 1 | a3 | 0 | 50 | 1.5 | TRUE |
| p2 | 2 | a2 | 0 | 100 | 2 | TRUE |
| p2 | 3 | a1 | 50 | 100 | 0.5 | TRUE |
| p3 | 1 | a2 | 25 | 75 | 1 | FALSE |
| p4 | 1 | NA | NA | NA | 0 | FALSE |
| p5 | 1 | a2 | 0 | 100 | 2 | FALSE |
| p5 | 2 | a3 | 0 | 100 | 3 | FALSE |
| p6 | 1 | b1 | 0 | 100 | 2 | FALSE |
| p6 | 2 | b2 | 0 | 100 | 1 | FALSE |
| p7 | 1 | NA | NA | NA | 0 | FALSE |
| p8 | 1 | NA | NA | NA | 0 | FALSE |
| p9 | 1 | NA | NA | NA | NA | NA |
| p10 | 1 | NA | NA | NA | NA | NA |
| p11 | 1 | a1 | 0 | 100 | 1 | FALSE |
| p11 | 2 | a2 | 0 | 100 | 2 | FALSE |
| p11 | 3 | a3 | 0 | 100 | 3 | FALSE |
| p12 | 1 | a3 | 0 | 100 | 3 | TRUE |
| p12 | 2 | a2 | 50 | 100 | 1 | TRUE |

p2 is p1 walked from the top: the same pieces in the reverse order, each still with its
downstream measure in `id_from_measure`. In p4 a1 at 100 and a2 at 0 are one point, named a1
at 100. In p5 a2 at 0 is a1 at 100 too, so the subpath starts on a2. p12 reads a3 at 100.1 as
100 and walks down from the top of A to the middle of a2.
