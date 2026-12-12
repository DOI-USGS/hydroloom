---
requires:
  pattern: [hy_topo, hy_node]
  columns: [aggregate_id, length_km]
  via: {}
---

# index_hydro_location_distance

## Signature

R: `index_hydro_location_distance(positions, hydro_locations, x)`, dispatching on `x`, with
methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`. Python (ROADMAP
§2, phase 3; SPEC A-9): `index_hydro_location_distance(positions, hydro_locations, x)`. The
first argument is a table of records, not R's network `x`, so the A-9 exemption for the first
positional argument does not apply and all three keep R's names, as in
`add_hydro_location_distance.md` Signature. All three are data arguments and positional in
both languages; Python adds no keyword-only argument, and R has no argument Python drops
(RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `positions` | table of records, one per row, carrying `aggregate_id`, `hydro_location_id`, and `distance_km`, as `add_hydro_location_distance` returns (R data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `hydro_locations` | table of hydro locations on `x`, one per row, carrying `hydro_location_id`, `id`, and `id_measure`, as `get_confluences(x)` returns (R data.frame or tibble; Python DataFrame) | required |
| `x` | table of flowlines with `id`, `aggregate_id`, `length_km`, and either `toid` (`hy_topo`) or `fromnode` and `tonode` (`hy_node`); optionally `topo_sort` (R data.frame or sf; Python DataFrame or GeoDataFrame) | required |

Return: `positions`, every row and every column as given, in row order, with four columns
set:

| column | type | meaning |
| --- | --- | --- |
| `id` | `id`, the type of `x`'s `id` (I-1) | the flowline of `x` the record is placed on |
| `id_measure` | `measure`, percent (S-2 unit `percent`): R `double`, Python `float64` | the position along that flowline, 0 at its downstream end and 100 at its upstream end (G-9) |
| `past_end_km` | `length`, km (S-2 unit `km`): R `double`, Python `float64` | how far the record's km lies past an end of its aggregate flowpath in `x`, positive at either end and not signed by G-9: past the bottom where `id_measure` is 0, past the top where it is 100; 0 on a `placed` record; missing where `id` is missing (Definition) |
| `status` | text: R `character`, Python `str` | `placed`, `past_end`, `hydro_location_not_in_x`, or missing (Definition) |

`id` and `id_measure` are written into the column of `positions` that `align_names` reads as
each term, under the caller's name and where it stands, as `add_hydro_location_distance.md`
Signature writes its three columns (RULES B-4: a function that recomputes a term replaces the
column): on records in NHDPlus names, as `add_hydro_location_distance` returns them for
positions from `index_points_to_lines`, `id` is written into `COMID`; on a table in hydroloom
names, into `id`. The records keep their own names when they move to another fabric, so
records made on NHDPlusV2 and placed on a 3DHP `x` get 3DHP flowline identifiers, text,
written into `COMID`: the column then names flowlines of `x`, not NHDPlusV2 COMIDs, and takes
the type of `x`'s `id`. A term no column aligns to is appended under its hydroloom name, in
the order of the table (D-14). `past_end_km` has no source alias in the vocabulary and `status`
is not a vocabulary term, so both are appended or replaced under those names. R returns
`positions` in its own class (data.frame, tibble, or sf, with its geometry); Python returns a
copy of `positions`, a DataFrame or GeoDataFrame on its index (RULES B-4: one row per input
row). Zero rows of `positions` give zero rows with the four columns, typed (I-11). The row
order binds and the cases compare under `order: exact`. The expectation layer stores the
columns of the result without geometry, identifiers as text (S-7); the real-network cases keep
the record's identifier and the four columns, under the names written (P-3).

Roxygen gives the argument and return prose (A-13): `positions` "Records with `aggregate_id`,
`hydro_location_id` and `distance_km`", `hydro_locations` "Hydro locations to measure from,
with `hydro_location_id`, `id` and `id_measure`, on `x` (for example the output of
`get_confluences(x)`)", returns "`positions` with `id`, `id_measure`, `past_end_km` and
`status` added".

No named kernel (K-6): K-6's list does not include the aggregate flowpath axis or a search
along it. The axis is the one `get_confluences.md` defines (Definition, "The aggregate
flowpath axis"), built by each language with its own code below the boundary (K-1), with the
arithmetic of Definition below. No CSR index is built: the work is two joins by identifier and
one sorted search of the axis per record.

## Preconditions

R: the `data.frame` method calls `hy()` on `x` and dispatches; the `hy` method classifies and
dispatches or stops. `positions` is returned in its own names, so no names are restored.
Python: `as_hy` on `x`, then the representation (A-2). `hy()` and `as_hy` raise their own
conditions. A table with `toid` is read as `hy_topo`, whatever node columns it also carries,
and `hy_leveled` as `hy_topo` (A-3); a table with `fromnode` and `tonode` and no `toid` is read
as `hy_node`. Of `x` the function reads `id`, `aggregate_id`, `toid` (`hy_topo`) or
`fromnode` and `tonode` (`hy_node`), `topo_sort` where the table has it, and `length_km`, and
nothing else. The A-4 code table row `none(c("hy_topo", "hy_node"), aggregate_flowpath)` is
this `requires`.

`positions` and `hydro_locations` are plain tables, each read through `align_names`, so
`mainstemid` is `aggregate_id` and NHDPlus `COMID` is `id`; geometry is not read. Of
`positions` the function reads `aggregate_id`, `hydro_location_id`, and `distance_km`; the
columns it reads as `id` and `id_measure`, where there are, are written over and not read, so
a record's flowline on the network it was recorded on is never compared with `x`. Of
`hydro_locations` it reads `hydro_location_id`, `id`, and `id_measure`; an `aggregate_id`
column, as `get_confluences` returns, is not read, since the axis says which aggregate
flowpath each hydro location's flowline is on (Definition), as `add_hydro_location_distance`
reads the same table. `align_names` raises its own conditions (`name_alias_conflict` among
them).

What is raised, in both languages unless marked; which comes first on an input with two of
these problems does not bind. The stops on `x` hold whatever the rows of `positions` and
`hydro_locations`, zero rows included:

- An `id` on more than one row of `x` with `toid` (a flownetwork, A-2 `hy_flownetwork`): stop
  with `needs_one_toid`, a representation error, naming those ids, each once, in the order of
  each one's first row. R 1.3.0 recursed until "evaluation nested too deeply" (accident, RULES
  B-3).
- No `toid` and no `fromnode` and `tonode` in `x` (A-2 `hy`): stop with `needs_topo`, a
  representation error.
- The stops of the aggregate flowpath axis (`get_confluences.md` Preconditions and
  Definition), each naming this function: `aggregate_flowpath_aggregate_id_required`,
  `aggregate_flowpath_length_required`, `aggregate_flowpath_length_missing` (ROADMAP §4, the
  missing `length_km` row; NEWS), `aggregate_flowpath_length_invalid` on a flowline with an
  `aggregate_id` and an infinite or negative `length_km` (ROADMAP §4, the infinite or
  negative `length_km` row; NEWS; R 1.3.0 placed records on infinite, NaN, or decreasing
  km), and `aggregate_flowpath_not_continuous`. R only: an sf `x`
  with no `length_km` runs, with `length_km` measured from its geometry in km
  (`sf::st_length()`), as 1.3.0 did; Python reads `length_km` only and stops (RULES B-5,
  `index_hydro_location_distance_geometry_python`). R 1.3.0 named `aggregate_flowpath_axis()`
  in these texts in place of the function called (accident, B-3).
- `positions` without `aggregate_id`, `hydro_location_id`, or `distance_km`, or
  `hydro_locations` without `hydro_location_id`, `id`, or `id_measure`: stop with
  `distance_placement_columns_missing`, naming the table and the columns it lacks. R 1.3.0
  read the columns with `$`, so a table in source names gave `hydro_location_not_in_x` or an
  internal error (accident, B-3).
- A row of `hydro_locations` whose `id` is not missing and is not an `id` of `x`, compared as
  text (I-1): stop with `distance_placement_id_unknown`, naming those values, each once, in
  row order (RULES B-1: an input that refers to an identifier the other does not carry). The
  hydro locations are on `x`; the records are not and carry no flowline of `x`. R 1.3.0 gave
  the records that named such a hydro location `hydro_location_not_in_x` (ROADMAP §4,
  `index_hydro_location_distance` row).
- A row of `hydro_locations` whose `id_measure` is present and lies 0.1 or more below 0 or
  above 100: stop with `hydro_location_distance_measure_outside`, `{argument}`
  `hydro_locations`, naming the rows by position counting from 1. A value less than 0.1
  outside is read as the nearer end and the value read is `min(max(id_measure, 0), 100)`,
  exactly as `add_hydro_location_distance.md` Preconditions read the same table (RULES B-4:
  two functions that read one table agree on it). R 1.3.0 measured past the flowline's end
  (ROADMAP §4).
- A row of `hydro_locations` with a missing `hydro_location_id`, `id`, or `id_measure`: stop
  with `distance_placement_value_missing`, naming the rows by position counting from 1 (RULES
  B-1: a record that names it would get a status that is not its own; B-4: the stop
  `add_hydro_location_distance` makes on the same table).
- Two or more rows of `hydro_locations` with one pair (A(h), `hydro_location_id`), A(h) the
  aggregate flowpath of the row's flowline on the axis (Definition) and both compared as
  text: stop with `distance_placement_pair_repeated`, naming every such row by position
  counting from 1 (RULES B-1; D-7: which row a record took would follow row order). A row
  whose flowline has no `aggregate_id` is on no aggregate flowpath and is not compared. R
  1.3.0 took the first row.
- A record whose `distance_km` is present and has no numeric reading, such as the text "far":
  stop with `hydro_location_distance_number_invalid`, with `{argument}` `positions`,
  `{column}` `distance_km`, and `{identifier}` `hydro_location_id`, naming the
  `hydro_location_id` of those records, each once, in input row order (RULES B-1: read as
  missing, the record would come back with no position where a distance was given; B-2: a
  coding with no physical reading is refused, and the record is named by the identifier the
  table carries, as `positions` has no `id` that is read). A text that reads as a decimal
  number, such as "0.5", is that number (B-2: it has one physical reading; B-4: the type is
  the meaning, not the source's coding), and `positions` is returned with that column as
  given. How other text forms read, such as surrounding spaces, hexadecimal, or "Inf", does
  not bind. R 1.3.0 stopped on any text `distance_km`, "0.5" included, with "non-numeric
  argument to binary operator" (accident, B-3; NEWS).
- A row of `hydro_locations` whose `hydro_location_id` is present and whose `id_measure` is
  present and has no numeric reading: stop with `hydro_location_measure_number_invalid`,
  naming the `hydro_location_id` of those rows, each once, in input row order, exactly as
  `add_hydro_location_distance.md` Preconditions read the same table (RULES B-4: two functions
  that read one table agree on it; B-1, B-2). A row whose `hydro_location_id` is missing stops
  with `distance_placement_value_missing` and is not named. A text that reads as a decimal
  number, such as "100", is that number (B-2, B-4); how other text forms read does not bind.
  R 1.3.0 stopped on any text `id_measure` of `hydro_locations`, "100" included, with
  "non-numeric argument to binary operator" (accident, B-3; NEWS).

A missing `aggregate_id`, `hydro_location_id`, or `distance_km` on a record is a gap in the
record the caller holds, and its row is returned with missing values (Definition); it stops
nothing. No message is printed. In both languages the text of every stop comes from
`remedies.json` by key (A-10).

## Definition

Roxygen: places distances from hydro locations on the flowlines of `x`, the inverse of
`add_hydro_location_distance()`.

### The km on the axis

The aggregate flowpaths of `x`, their flowlines in chain order f(1), f(2), … from the bottom,
and their km are the aggregate flowpath axis (`get_confluences.md` Definition, "The aggregate
flowpath axis"), with `from_km` and `to_km` as that Definition gives them: the float64
recurrence summed from the bottom, so `from_km` of f(j + 1) is `to_km` of f(j). This function
compares a km with the km of flowline ends, so that arithmetic binds here. The exact sum of
the lengths rounded once differs from the recurrence by at most 2e-14 km on `new_hope`, whose
longest aggregate flowpath is 53 km (133 of 679 axis rows differ), and by about 1e-13 km on a
1000 km mainstem, far below the meter precision of `LENGTHKM` and the 1e-9 km boundary
tolerance below. Such a difference changes the flowline or `status` only of a target within
that distance of a flowline boundary plus 1e-9 km, and the real-network cases compare at atol
1e-9; the sums of every synthetic network of this function's cases are exact in binary. The bottom of an aggregate flowpath is at 0 and its top at the largest
`to_km` of its flowlines.

- A hydro location h, a row of `hydro_locations` whose flowline is on the axis, lies on
  aggregate flowpath A(h), the `aggregate_id` of its flowline, at k(h) = `from_km` +
  (`length_km` · `id_measure`) / 100, the measure read as Preconditions state, the order of
  operations as `add_hydro_location_distance.md` Algorithm step 3 gives it. A row whose
  flowline has no `aggregate_id` is on no aggregate flowpath.

### Placing a record

A record r names the hydro location h with A(h) equal to its `aggregate_id` and the same
`hydro_location_id`, both compared as text (I-1), so an integer `hydro_location_id` 10 is
named by "10". Preconditions make that h unique where it exists. Its target is t =
k(h) + `distance_km`, one float64 addition, in km. The sign is G-9's and
`add_hydro_location_distance`'s: negative toward the outlet, positive toward the head, so a
record that function wrote as k(p) − k(h) has t at k(p) up to rounding. The distance is along
the flowlines of the aggregate flowpath, a sum of `length_km`, and no geometry is read, so
G-2's meters do not apply.

On aggregate flowpath A with bottom flowline b, top flowline u (the first in chain order with
the largest `to_km`), and top km T:

- t < 0: below the bottom of A in `x`. r is placed on b at `id_measure` 0, `past_end_km` =
  0 − t, `status` `past_end`.
- t > T: above the top. r is placed on u at `id_measure` 100, `past_end_km` = t − T, `status`
  `past_end`.
- 0 ≤ t ≤ T: the flowline f is the one with the largest `from_km` that is at most t − 1e-9,
  the subtraction in float64; among flowlines with that same `from_km`, which only a flowline
  of `length_km` 0 gives, the last in chain order; where none qualifies, b. Then `id_measure`
  = ((t − `from_km` of f) / `length_km` of f) · 100, in that order, `past_end_km` 0, `status`
  `placed`. The measure is not clamped.

The 1e-9 km (1 µm) is the G-9 boundary rule with room for rounding: a target at the
boundary between f(j) and f(j + 1), or less than 1e-9 km above it, goes to the lower flowline
f(j), at `id_measure` 100 or a little above it (1 + 5e-10 km on the worked example gives a1 at
100.00000005), where `get_confluences` puts a confluence and `add_hydro_location_distance`
places a position at that boundary. A target 1e-9 km or more above the boundary goes to
f(j + 1). Below the boundary nothing is nudged: the lower flowline holds the target at a
measure just under 100. A target at 0 goes to b at 0, and one at T to u at about 100.

The outcomes, one per record:

| the record | `id` | `id_measure` | `past_end_km` | `status` |
| --- | --- | --- | --- | --- |
| names a hydro location of `x`, t from 0 to T | f | as above | 0 | `placed` |
| names one, t below 0 | b | 0 | 0 − t | `past_end` |
| names one, t above T | u | 100 | t − T | `past_end` |
| names none: no row of `hydro_locations` has its pair on the axis, or its `aggregate_id` or `hydro_location_id` is missing | missing | missing | missing | `hydro_location_not_in_x` |
| names one, `distance_km` missing | missing | missing | missing | missing |

A record with no placement has no end to be past, so its `past_end_km` is missing, not 0
(RULES B-1).

`hydro_location_not_in_x` covers a pair absent from `hydro_locations`, a hydro location on a
flowline with no `aggregate_id`, and a record whose `aggregate_id` is not the aggregate
flowpath its hydro location's flowline is on in `x`. A `past_end` record is placed at the end
of the flowlines present: a truncated network, or a receiving network whose lengths are
shorter than those the record was made on (roxygen; the mainstem referencing article).

The record carries over exactly in which side of the hydro location it lies on and only
approximately in km (`add_hydro_location_distance.md` Definition): placed on another network
that carries the same aggregate flowpaths and confluences, the same `distance_km` is a sum of
that network's own `length_km` (NHDPlusV2 `LENGTHKM` against NHDPlus HR or 3DHP), so it lands
on the same side of the confluence and at about, not exactly, the same point on the ground.
That holds only where `aggregate_id` names a mainstem both networks carry, such as the
`mainstemid` of the reference mainstems, and `hydro_location_id` with it where it is a
tributary's `aggregate_id`, as `get_confluences` writes it (OGC 25-045 §9.1 and §9.2: only
mainstems carry identifiers across datasets). An NHDPlus `LevelPathI` or `REACHCODE` is
internal to its fabric and names another river or none on NHDPlus HR or 3DHP, so a record in
those terms comes back `hydro_location_not_in_x`, or on the wrong river where the values
collide.

### Round trip

On one `x` and one `hydro_locations`, a position p of `add_hydro_location_distance` output
with a `hydro_location_id` comes back on its own flowline at its own `id_measure`, up to
float64 rounding of t = k(h) + (k(p) − k(h)), with `status` `placed` and `past_end_km` 0
(`index_hydro_location_distance_round_trip`; `_new_hope`, ten points; `_new_hope_midpoints`,
the 399 midpoints with a hydro location, within 6e-12 of 50). Two kinds of position come back
on another name for the same place: one at `id_measure` 0 on a flowline other than the bottom
of its aggregate flowpath, or within 1e-9 km above that end, comes back on the flowline below
at about 100 (G-9; `index_hydro_location_distance_round_trip_boundary`), and one read through
the 0.1 tolerance comes back at the end it was read as. A position with no
`hydro_location_id` comes back `hydro_location_not_in_x`, its `id` and `id_measure` written
over with missing values and its `past_end_km` missing.

## Algorithm

1. Route and check `x`, and build its aggregate flowpath axis with its stops (Preconditions;
   `get_confluences.md` Definition), with `from_km` and `to_km` as Definition gives them. R:
   the `hy_flownetwork` method stops; the `hy_topo` and `hy_node` methods run the body.
   Python: `as_hy`, the representation, the axis.
2. Read `positions` and `hydro_locations` through `align_names`, and check them
   (Preconditions).
3. The km k(h) and aggregate flowpath A(h) of each hydro location: its `id` matched to the
   axis by an exact match of identifiers compared as text (I-1), `id_measure` clamped first.
   The pair check of Preconditions.
4. For each record, the hydro location its pair names (Definition), by an exact match of the
   pair as text; t = k(h) + `distance_km`.
5. For each record with a t, its placement on A (Definition), by a search of A's flowlines in
   chain order for the largest `from_km` at most t − 1e-9.
6. Set the four columns on `positions`, `id` and `id_measure` in the columns `align_names`
   reads as them or appended, `past_end_km` and `status` under those names (Signature), in its
   row order, and return it.

Binding: the reading of `x` and of the two tables, with their stops and the 0.1 tolerance on
`id_measure`; the km arithmetic of Definition, `from_km` as the float64 recurrence, `to_km` as
one addition, and k(h) and t in their order of operations; the match of a record to its hydro
location by the pair compared as text; the three placement branches, their strict and
non-strict comparisons, and the 1e-9 km tolerance on the boundary; the measure formula in its
order of operations; the outcomes of the Definition's table; the columns, their names, types,
and the column each is written into; and the row order (D-14). Tie rule: a target on a
flowline boundary, or less than 1e-9 km above it, takes the lower flowline (G-9); among
flowlines with one `from_km`, the last in chain order; and the top flowline u, of those with
the largest `to_km`, the first in chain order (both compared in `_zero_length`). No string
sort binds the output, so
D-1 is not relied on, and the D-17 tie of `add_hydro_location_distance` does not apply: a
record names its hydro location. There is no sentinel (K-4): a record with no position has
missing values.

## Postconditions

- The result has one row per row of `positions`, in its order (Python: on its index), and
  every column of `positions` other than the four the function writes (Signature) is
  unchanged.
- `status` is `placed`, `past_end`, `hydro_location_not_in_x`, or missing, by the Definition's
  table; `id`, `id_measure`, and `past_end_km` are missing exactly where `status` is
  `hydro_location_not_in_x` or missing; `past_end_km` is 0 on a `placed` row and positive on
  a `past_end` row.
- Where `status` is `placed`, `id` is a flowline of the record's aggregate flowpath and
  `from_km` + (`length_km` · `id_measure`) / 100 of that flowline equals t up to float64
  rounding; where it is `past_end`, `id` is the bottom flowline at 0 or the top flowline at
  100 and t is `past_end_km` below 0 or above the top.
- A larger `distance_km` from one hydro location never places a record lower on the
  aggregate flowpath: its (chain position of `id`, `id_measure`) does not decrease.
- D-7: permuting the rows of `positions` permutes the result the same way; permuting the rows
  of `hydro_locations` or of `x` leaves it unchanged.
- The `hy_topo` and `hy_node` forms of one network, which give one axis, give equal results.
- The round trip of Definition holds on `add_hydro_location_distance` output.
- An `aggregate_id` column of `hydro_locations` does not change the result.
- The inputs are not modified (A-8).
- Zero rows of `positions` give zero rows with the four columns, typed (I-11); zero rows of
  `hydro_locations` give every record with a pair `hydro_location_not_in_x`.
- The call stops with `distance_placement_id_unknown` exactly where some present `id` of
  `hydro_locations` is not an `id` of `x`, with `hydro_location_distance_measure_outside`
  exactly where some present `id_measure` of it lies 0.1 or more outside 0 to 100, with
  `distance_placement_value_missing` exactly where some row of it has a missing
  `hydro_location_id`, `id`, or `id_measure`, with `hydro_location_measure_number_invalid`
  exactly where some row of it with a present `hydro_location_id` has a present `id_measure`
  with no numeric reading, and with `distance_placement_pair_repeated`
  exactly where two of its rows on the axis share a pair.

## Complexity

O(N log N) for the axis of N flowlines (`get_confluences.md` Complexity), O(h) to read h
hydro locations, and O(n log N) to place n records; O(N + n + h) space.

## Edge cases

- The worked example (`index_hydro_location_distance_worked_example`): sixteen records on the
  confluences of `get_confluences`' worked example network, each outcome of the Definition's
  table among them. Its node form gives the same result (`_node`), and so do its network and
  hydro locations with their rows reversed (`_permuted`, D-7), its hydro locations with every
  `aggregate_id` set to another value (`_aggregate_id_not_read`; R 1.3.0 matched on that
  column and gave every record `hydro_location_not_in_x`), and G read at `id_measure` 100.05
  (`_tolerance`, B-4) and at 100.1, whose difference from 100 is 0.09999999999999432 in
  float64 (`_tolerance_edge`). G at `id_measure` −0.1, whose difference from 0 is 0.1
  exactly, stops (`_measure_outside_edge`), so a wider or narrower tolerance, or a strict
  comparison, fails one of them.
- A target at a flowline boundary: the lower flowline at 100 (records 3, 6, 11 of the worked
  example); within 1e-9 km above it, the lower flowline just above 100; 1e-9 km or more above
  it, the upper flowline (`_boundary_tolerance`, compared at 1e-9).
- Past either end: the end flowline at 0 or 100 with `past_end_km` (records 9, 10, 12); at the
  bottom or top exactly, `placed` (records 1, 8).
- A pair not in `hydro_locations`, a pair on another aggregate flowpath, a missing
  `aggregate_id` (records 13 to 15), and a hydro location on a flowline with no
  `aggregate_id` (`_off_axis`): `hydro_location_not_in_x`, with `id`, `id_measure`, and
  `past_end_km` missing. Two hydro locations with one `hydro_location_id`, U, on u1 and u2,
  neither with an `aggregate_id`, are on no aggregate flowpath and are not compared, so the
  call does not stop (`_pair_off_axis`). A missing `distance_km` on a record that names a
  hydro location: `id`, `id_measure`, `past_end_km`, and `status` missing (record 16). No
  hydro locations: every record `hydro_location_not_in_x` (`_no_hydro_locations`). Zero
  records: zero rows, the four columns typed (`_zero_rows`, I-11).
- Integer `hydro_location_id` named as text: (10, −1) on t3 at 50, (9, 0.5) on the t2/t3
  boundary, t2 at 100, and (9, −2) past the bottom (`_integer`, I-1).
- Round trips: `add_hydro_location_distance`'s worked example output (`_round_trip`), its
  boundary positions, a2 at 100 and a3 at 0 both a2 at 100, a1 at 100 and a2 at 0 both a1 at
  100 (`_round_trip_boundary`), and on `new_hope` in NHDPlus names, `COMID` and `mainstemid`
  (`_new_hope`, `_new_hope_midpoints`), `id` written into `COMID`. R 1.3.0 read
  `positions$aggregate_id` and gave records in those names `hydro_location_not_in_x`.
- A flownetwork, no topology, no `aggregate_id`, no `length_km`, a missing `length_km`, an
  infinite or negative `length_km`, an aggregate flowpath that is not one chain: stop
  (`_flownetwork`, `_no_topology`, `_no_aggregate_id`, `_no_length`, `_length_missing`,
  `_length_infinite`, `_length_negative`, `_not_continuous`). An sf `x` without
  `length_km`: R measures its lines, each 1 km on that fixture, and runs; Python stops
  (`_geometry`, `_geometry_python`).
- A table without the columns read, a hydro location `id` not in `x`, an `id_measure` 0.1 or
  more outside 0 to 100, a hydro location with a missing value, and one pair on two rows: stop
  (`_positions_columns_missing`, `_hydro_locations_columns_missing`, `_id_unknown`,
  `_measure_outside`, `_value_missing`, `_value_missing_id`,
  `_value_missing_hydro_location_id`, `_pair_repeated`).
- A text `distance_km` on `positions`: records 2, 4, and 6, measured from G, G, and F, with no
  numeric reading stop, naming G once and F (`_number_invalid`); every value a decimal
  number as text gives the worked example's placements, with the `distance_km` column
  returned as text, as given, and not stored (`_text_number`).
- A text `id_measure` on `hydro_locations`: G and B with no numeric reading stop, naming G
  and B (`_hydro_location_number_invalid`); every value the decimal number 100 as text gives
  the worked example's placements (`_hydro_location_text_number`).
- A flowline with `length_km` 0 holds no target inside the axis, and the two tie rules of
  Algorithm decide between it and its neighbor (`_zero_length`, on chain Z: z1 1 km, z2 0 km,
  z3 2 km, z4 0 km at the top, from a hydro location at the bottom of z1). A target at 2 km
  has z2 and z3 at `from_km` 1, and the last in chain order, z3, holds it at 50; a port that
  took the first would divide by z2's length 0. A target at 3 km, the top, is z3 at 100,
  since z4's `from_km` 3 is above 3 − 1e-9. A target at 4 km is past the top on z3, the first
  of z3 and z4 with the largest `to_km` 3, at 100 with `past_end_km` 1. Where the bottom
  flowline has length 0 and t is under 1e-9, the bottom holds it and its measure is t/0: NaN
  at t = 0 and infinite above it, in both languages; this does not bind and no case compares
  it. An infinite `distance_km` gives `past_end` with an infinite `past_end_km`. A duplicated
  record: two equal rows. Empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| an `id` on more than one row of `x` with `toid` (a flownetwork) | `needs_one_toid` |
| no `toid` and no `fromnode` and `tonode` in `x` | `needs_topo` |
| no `aggregate_id` column in `x` | `aggregate_flowpath_aggregate_id_required` |
| no `length_km` column in `x` (R: and not sf) | `aggregate_flowpath_length_required` |
| a flowline of `x` with an `aggregate_id` and no `length_km` value | `aggregate_flowpath_length_missing` |
| a flowline of `x` with an `aggregate_id` and an infinite or negative `length_km` | `aggregate_flowpath_length_invalid` |
| an aggregate flowpath of `x` that is not one chain | `aggregate_flowpath_not_continuous` |
| `positions` or `hydro_locations` without the columns read | `distance_placement_columns_missing` |
| an `id` of `hydro_locations` not in `x` | `distance_placement_id_unknown` |
| an `id_measure` of `hydro_locations` 0.1 or more outside 0 to 100 | `hydro_location_distance_measure_outside` |
| a row of `hydro_locations` with a missing `hydro_location_id`, `id`, or `id_measure` | `distance_placement_value_missing` |
| one aggregate flowpath and `hydro_location_id` pair on two rows of `hydro_locations` | `distance_placement_pair_repeated` |
| a `distance_km` of `positions` with no numeric reading | `hydro_location_distance_number_invalid` |
| an `id_measure` of `hydro_locations` with no numeric reading, on a row with a `hydro_location_id` | `hydro_location_measure_number_invalid` |

The four `distance_placement_` keys were drafted for these conditions (agent-drafted, for the
M6 read; RULES P-4). `needs_one_toid`, `needs_topo`, the five `aggregate_flowpath_` keys, and
`hydro_location_distance_measure_outside` gain `index_hydro_location_distance` in
`raised_by`, `aggregate_flowpath_length_invalid`, drafted for `get_subpath`, with its text
reused. `hydro_location_distance_number_invalid` was drafted in M6h run 2 unit 1
(agent-drafted, RULES P-4) for this function and `add_hydro_location_distance`.
`hydro_location_measure_number_invalid` was drafted in M6h run 3 unit 5 (agent-drafted,
RULES P-4) for the `hydro_locations` table both functions read.

## References

- R source: `R/hydro_location_distance.R` (`index_hydro_location_distance` and its methods,
  `index_hydro_location_dist_impl`, `distance_placement_table`,
  `hydro_location_distance_check`, `position_to_km`, `km_to_position`, and the axis functions
  `get_confluences.md` lists); `R/hy_classes.R` (the A-4 code table, `hy_requires`).
- Tests: `tests/testthat/test_hydro_location_distance.R` (the round trip on NHDPlusV2, the
  transfer to 3DHP, a truncated network, a missing hydro location).
- The mainstem referencing article,
  https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html: a distance from a
  confluence placed on another network.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on
  HY_Features concepts, https://docs.ogc.org/per/25-045.html: the `hydrolocation` feature type
  and §9.1 Three Classes of HY_Flowpath; §9.2, identifiers that persist across datasets
  carried by mainstems.
- HY_Features (OGC 14-111r6, Blodgett and Dornblut, eds., 2018), HY_DistanceDescription:
  upstream and downstream as the two directions of a distance along a flowpath from a
  referent.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `LENGTHKM`, in km, the length the
  axis sums; `FromMeas` and `ToMeas`, the measures of a flowline's downstream and upstream
  ends on its reach (`ReachCode`), 0 at the reach's downstream end and 100 at its upstream
  end, the convention G-9 adopts and `id_measure` follows on one flowline.
- Descriptions: `algorithms/get_confluences.md` (the aggregate flowpath axis, the confluence
  rows), `algorithms/add_hydro_location_distance.md` (the record this function places, its
  sign, the hydro location table and its 0.1 tolerance, the column write), 
  `algorithms/index_points_to_lines.md` (`id_measure` 0 at the downstream end, the positions
  the records start from), `algorithms/get_hydro_location.md` (`id_measure` read within 0.1 of
  0 to 100, the inverse that turns a placed record into a point).
- SPEC G-2, G-9, D-7, D-14, I-1, I-11, K-1, K-4, K-6, A-2, A-3, A-4, A-8, A-9, A-10, A-13, S-2,
  S-7; RULES B-1, B-3, B-4, B-5, P-3, P-4; ROADMAP §4 (the missing `length_km` row; the
  `index_hydro_location_distance` row).

## Worked example

Network `fixtures/get_confluences_worked_example.gpkg` (`get_confluences.md` Worked example):
A is a3 → a2 → a1, with `from_km` 0, 1, 3 and `to_km` 1, 3, 6; B is b2 → b1 with `from_km` 0,
2 and `to_km` 2, 3. The hydro locations,
`fixtures/add_hydro_location_distance_worked_example_confluences.gpkg`, are `get_confluences`
of that network: G at 1 km on A, F and B at 3 km on A, and C at 3 km on B. The records,
`fixtures/index_hydro_location_distance_worked_example_positions.gpkg`, carry `record`,
`aggregate_id`, `hydro_location_id`, and `distance_km`:

| record | aggregate_id | hydro_location_id | distance_km | t | id | id_measure | past_end_km | status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | A | G | −1 | 0 | a1 | 0 | 0 | placed |
| 2 | A | G | −0.5 | 0.5 | a1 | 50 | 0 | placed |
| 3 | A | G | 0 | 1 | a1 | 100 | 0 | placed |
| 4 | A | G | 0.5 | 1.5 | a2 | 25 | 0 | placed |
| 5 | A | B | −1 | 2 | a2 | 50 | 0 | placed |
| 6 | A | F | 0 | 3 | a2 | 100 | 0 | placed |
| 7 | A | B | 1.5 | 4.5 | a3 | 50 | 0 | placed |
| 8 | A | B | 3 | 6 | a3 | 100 | 0 | placed |
| 9 | A | B | 4 | 7 | a3 | 100 | 1 | past_end |
| 10 | A | G | −1.5 | −0.5 | a1 | 0 | 0.5 | past_end |
| 11 | B | C | −1 | 2 | b1 | 100 | 0 | placed |
| 12 | B | C | 0.5 | 3.5 | b2 | 100 | 0.5 | past_end |
| 13 | A | Z | 0 | | missing | missing | missing | hydro_location_not_in_x |
| 14 | B | G | 0 | | missing | missing | missing | hydro_location_not_in_x |
| 15 | missing | G | 0 | | missing | missing | missing | hydro_location_not_in_x |
| 16 | A | B | missing | | missing | missing | missing | missing |

Records 3, 6, and 11 land on a boundary and take the lower flowline at 100. Record 6 names F,
which shares B's km. Record 14 names G on B, where there is no G. Record 1 lands on the bottom
of A and record 8 on its top, both `placed`; records 9, 10, and 12 run past an end.
