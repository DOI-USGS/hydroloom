---
requires:
  pattern: [hy_topo, hy_node]
  columns: [aggregate_id, length_km]
  via: {}
---

# add_hydro_location_distance

## Signature

R: `add_hydro_location_distance(indexes, hydro_locations, x)`, dispatching on `x`, with
methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`. Python (ROADMAP
§2, phase 3; SPEC A-9): `add_hydro_location_distance(indexes, hydro_locations, x)`. The first
argument is a table of positions, not R's network `x`, so the A-9 exemption for the first
positional argument does not apply and all three keep R's names, `x` among them, as
`get_hydro_location` keeps `flowpath`. All three are data arguments and positional in both
languages; Python adds no keyword-only argument, and R has no argument Python drops (RULES
B-5).

| argument | type | default |
| --- | --- | --- |
| `indexes` | table of positions on flowlines, one per row, carrying `id` and `id_measure`, as `index_points_to_lines` returns (R data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `hydro_locations` | table of hydro locations, one per row, carrying `hydro_location_id`, `id`, and `id_measure`, as `get_confluences` returns (R data.frame or tibble; Python DataFrame) | required |
| `x` | table of flowlines with `id`, `aggregate_id`, `length_km`, and either `toid` (`hy_topo`) or `fromnode` and `tonode` (`hy_node`); optionally `topo_sort` (R data.frame or sf; Python DataFrame or GeoDataFrame) | required |

Return: `indexes`, every row and every column as given, in row order, with three columns
set:

| column | type | meaning |
| --- | --- | --- |
| `aggregate_id` | `id`, the type of `x`'s `aggregate_id` (I-1) | the aggregate flowpath the position's flowline is on |
| `hydro_location_id` | `id`: R `character`, whatever the type of `hydro_locations`' column; Python `str` | the nearest hydro location on that aggregate flowpath (Definition) |
| `distance_km` | `length`, km (S-2 unit `km`): R `double`, Python `float64` | signed distance along the aggregate flowpath from that hydro location to the position, negative toward the outlet, positive toward the head (G-9) |

Each of the three is written into the column of `indexes` that `align_names` reads as its
term, under the caller's name and where it stands (RULES B-4: a function that recomputes a
term replaces the column), as `get_confluences.md` Signature returns `aggregate_id` under the
caller's name. On `indexes` in NHDPlus names, as `index_points_to_lines` returns them for a
network in source names, `aggregate_id` is written into `mainstemid` or `REACHCODE`; on a table
in hydroloom names, into `aggregate_id`. A term no column of `indexes` aligns to is appended
under its hydroloom name, in the order of the table (D-14). Of the three only `aggregate_id`
has source aliases in the vocabulary, so `hydro_location_id` and `distance_km` are appended
or replaced under those names unless the caller registers an alias for them
(`hydroloom_names`). The result is read through `align_names` as its input was, so a second
call on it runs and writes the same three values over them (RULES B-1: a name-aligning
function does not raise on its own output; `add_hydro_location_distance_new_hope_twice`). R
1.3.0 appended `aggregate_id` beside a source-named column (ROADMAP §4,
`add_hydro_location_distance` row). R returns `indexes` in its own class
(data.frame, tibble, or sf, with its geometry); Python returns a copy of `indexes`, a
DataFrame or GeoDataFrame on the index of `indexes` (RULES B-4: one row per input row). Zero
rows of `indexes` give zero rows with the three columns, typed (I-11). The row order binds and
the cases compare under `order: exact`. The expectation layer stores the columns of the
result without geometry, identifiers as text (S-7); the real-network cases keep the
position's identifier and the three columns the function writes, under the names it writes
them (P-3).

Roxygen gives the argument and return prose (A-13): `indexes` "Positions with `id` and
`id_measure`, on `x`", `hydro_locations` "Hydro locations to measure from, with
`hydro_location_id`, `id` and `id_measure`, on `x` (for example the output of
`get_confluences()`)", returns "`indexes` with `aggregate_id`, `hydro_location_id` and
`distance_km` added".

No named kernel (K-6): K-6's list does not include the aggregate flowpath axis or a nearest
search along it. The axis is the one `get_confluences.md` defines (Definition, "The aggregate
flowpath axis"), built by each language with its own code below the boundary (K-1). No CSR
index is built: the work is two joins by identifier, a sort of the hydro locations of each
aggregate flowpath, and a search of that sorted list for each position.

## Preconditions

R: the `data.frame` method calls `hy()` on `x` and dispatches; the `hy` method classifies and
dispatches or stops. `indexes` is returned in its own names, so no names are restored.
Python: `as_hy` on `x`, then the representation (A-2). `hy()` and `as_hy` raise their own
conditions (`no_id_column`, `id_missing`, the identifier and flag checks). A table with `toid`
is read as `hy_topo`, whatever node columns it also carries, and `hy_leveled` as `hy_topo`
(A-3); a table with `fromnode` and `tonode` and no `toid` is read as `hy_node`. Of `x` the
function reads `id`, `aggregate_id`, `toid` (`hy_topo`) or `fromnode` and `tonode`
(`hy_node`), `topo_sort` where the table has it, and `length_km`, and nothing else.

`indexes` and `hydro_locations` are plain tables, each read through `align_names`, so NHDPlus
`COMID` is `id`, as `index_points_to_lines` and `get_confluences` return it on a table in
source names; geometry is not read. Of `indexes` the function reads `id` and `id_measure`;
its other columns, `point_id`, `offset`, and `aggregate_id_measure` among them, are not read,
and the column it reads as `aggregate_id`, where there is one, is written over and not read
(Signature). Of `hydro_locations` it reads `hydro_location_id`, `id`, and
`id_measure`; an `aggregate_id` column, as `get_confluences` returns, is not read, since the
axis says which aggregate flowpath the hydro location's flowline is on. `align_names` raises
its own conditions (`name_alias_conflict` among them).

What is raised, in both languages unless marked; which comes first on an input with two of
these problems does not bind. The stops on `x` hold whatever the rows of `indexes` and
`hydro_locations`, zero rows included:

- An `id` on more than one row of `x` with `toid` (a flownetwork, A-2 `hy_flownetwork`): stop
  with `needs_one_toid`, a representation error, naming those ids, each once, in the order of
  each one's first row. R 1.3.0 recursed until "evaluation nested too deeply" (accident, RULES
  B-3).
- No `toid` and no `fromnode` and `tonode` in `x` (A-2 `hy`): stop with `needs_topo`, a
  representation error.
- The stops of the aggregate flowpath axis (`get_confluences.md` Preconditions and
  Definition), each naming this function: no `aggregate_id` column,
  `aggregate_flowpath_aggregate_id_required`; no `length_km` column,
  `aggregate_flowpath_length_required`; a flowline with an `aggregate_id` and no `length_km`
  value, `aggregate_flowpath_length_missing` (ROADMAP §4, the missing `length_km` row; NEWS);
  a flowline with an `aggregate_id` and an infinite or negative `length_km`,
  `aggregate_flowpath_length_invalid` (ROADMAP §4, the infinite or negative `length_km` row;
  NEWS), where R 1.3.0 returned distances from infinite, NaN, or decreasing km;
  an aggregate flowpath that is not one chain, `aggregate_flowpath_not_continuous`. R only: an
  sf `x` with no `length_km` runs, with `length_km` measured from its geometry in km
  (`sf::st_length()`), as 1.3.0 did; Python reads `length_km` only and stops (RULES B-5,
  `add_hydro_location_distance_geometry_python`). R 1.3.0 named `aggregate_flowpath_axis()` in
  these texts in place of the function called.
- `indexes` without `id` or `id_measure`, or `hydro_locations` without `hydro_location_id`,
  `id`, or `id_measure`: stop with `hydro_location_distance_columns_missing`, naming the table
  and the columns it lacks. R 1.3.0 stopped with "replacement has 0 rows" on some of these and,
  on `indexes` in NHDPlus names, read `id_measure` as `id` by partial matching and returned
  missing values (accident, B-3).
- A row of `indexes` or of `hydro_locations` whose `id` is not missing and is not an `id` of
  `x`, compared as text (I-1): stop with `hydro_location_distance_id_unknown`, naming the
  table and those values, each once, in its row order, `indexes` checked first (RULES B-1: an
  input that refers to an identifier the other does not carry). R 1.3.0 returned missing
  values for such an index and left such a hydro location out (ROADMAP §4,
  `add_hydro_location_distance` row).
- A row of `indexes` whose `id_measure` is present and has no numeric reading, such as the
  text "fifty": stop with `hydro_location_distance_number_invalid`, with `{argument}`
  `indexes`, `{column}` `id_measure`, and `{identifier}` `id`, naming the `id` of those rows,
  each once, in input row order (RULES B-1: read as missing, the row would come back with
  missing values where a value was given; B-2: a coding with no physical reading is refused,
  and the row is named by the identifier the table carries). A text that reads as a decimal
  number, such as "50", is that number (B-2: it has one physical reading; B-4: the type is the
  meaning, not the source's coding), and `indexes` is returned with that column as given. How
  other text forms read, such as surrounding spaces, hexadecimal, or "Inf", does not bind. R
  1.3.0 stopped on any text `id_measure` of `indexes`, "50" included, with "non-numeric
  argument to binary operator" (accident, B-3; NEWS).
- A row of `hydro_locations` whose `hydro_location_id` is present and whose `id_measure` is
  present and has no numeric reading, such as the text "top": stop with
  `hydro_location_measure_number_invalid`, naming the `hydro_location_id` of those rows, each
  once, in input row order (RULES B-1: read as missing, the row would stop with
  `hydro_location_distance_value_missing`, whose text says no value was given; B-2: a coding
  with no physical reading is refused, and the row is named by the identifier the table
  carries). A row whose `hydro_location_id` is missing stops with
  `hydro_location_distance_value_missing` and is not named. A text that reads as a decimal
  number, such as "100", is that number (B-2, B-4), as on `indexes`; how other text forms
  read does not bind. `hydro_location_distance_number_invalid` is not raised here: its text
  says a row may be left empty, and an empty `id_measure` of `hydro_locations` stops (B-2: a
  raise site raises the key whose condition describes its input). R 1.3.0 stopped on any
  text `id_measure` of `hydro_locations`, "100" included, with "non-numeric argument to
  binary operator" (accident, B-3; NEWS).
- A row of `indexes` or of `hydro_locations` whose `id_measure` is present and lies 0.1 or
  more below 0 or above 100: stop with `hydro_location_distance_measure_outside`, naming the
  table and those rows by position counting from 1, `indexes` checked first. `id_measure` is
  a percent along the flowline, 0 at its downstream end and 100 at its upstream end (G-9), so
  such a row is not on its flowline. A value less than 0.1 outside 0 to 100 is read as the
  nearer end, 0 or 100, as `get_hydro_location` reads `id_measure` (`get_hydro_location.md`
  Definition) through the `rescale_measures` tolerance (`rescale_measures.md` Definition and
  Algorithm): the comparisons are strict and on the float64 differences, `0 - id_measure <
  0.1` and `id_measure - 100 < 0.1` keep a row, so 100.05 and 100.1 (whose difference from 100
  is 0.09999999999999432 in float64) read as 100 and 100.2 stops. The value read is
  `id_measure` clamped to 0 to 100, `min(max(id_measure, 0), 100)`, and inside 0 to 100 is
  `id_measure` itself, with no arithmetic on it. One rule for one quantity (RULES B-4): two
  functions that read one `indexes` table agree on which positions are on their flowlines. R
  1.3.0 measured past the flowline's end (ROADMAP §4).
- A row of `hydro_locations` with a missing `hydro_location_id`, `id`, or `id_measure`: stop
  with `hydro_location_distance_value_missing`, naming the rows by position counting from 1
  (RULES B-1: a hydro location that cannot be placed or named is a candidate whose attribute
  is missing, and leaving it out could change which one is nearest). R 1.3.0 left it out
  (ROADMAP §4).

A missing `id` or `id_measure` on a row of `indexes` is a gap in a position the caller holds,
and its row is returned with missing values (Definition); it stops nothing.

R prints "some positions are on an aggregate flowpath with no hydro location; distance_km is
NA there." with `message()` where a position with a km on the axis is on an aggregate flowpath
with no hydro location (no key; A-12). R 1.3.0 said "on a mainstem" and printed it also where
a position had no km (accident, B-3; NEWS). Python prints nothing. In both languages the text of every stop
comes from `remedies.json` by key (A-10).

## Definition

Roxygen: records each position as a signed distance along its aggregate flowpath from the
nearest of a set of hydro locations, such as the confluences returned by `get_confluences()`.

The aggregate flowpaths, their flowlines, and the km of every flowline on them are the
aggregate flowpath axis of `x` (`get_confluences.md` Definition, "The aggregate flowpath
axis"). A row (`id`, `id_measure`) whose `id` is a flowline on the axis lies on that
flowline's aggregate flowpath at k = `from_km` + `length_km` · `id_measure` / 100, from 0 at
the downstream end of the lowest flowline of the aggregate flowpath in `x`, with `id_measure`
as read (Preconditions: a value less than 0.1 outside 0 to 100 is the nearer end). A hydro
location h
is such a row of `hydro_locations`, on aggregate flowpath A(h) at km k(h); a position p is such
a row of `indexes`, on A(p) at k(p). A hydro location whose flowline has no `aggregate_id` is
on no aggregate flowpath and measures no position.

With the confluences of `get_confluences` as the hydro locations, a mainstem that no other
mainstem joins has none: G-9 puts each confluence on the receiving aggregate flowpath and
never on the tributary, so a headwater mainstem, the most common kind in a real network, is
measured from nothing, and every position on it has `aggregate_id` and no
`hydro_location_id` or `distance_km` (the second row of the table below; c1 and g1 of the
worked example, `add_hydro_location_distance_headwater`). Such a position is recorded only by
its `aggregate_id`, or from other hydro locations, such as gages, passed with the
confluences.

The hydro locations that measure p are those with A(h) = A(p). Of these, p takes the nearest,
the one with the smallest |k(p) − k(h)|. Where two or more are equally near, p takes the one
with the smallest `hydro_location_id` compared as a string in byte order (D-17, D-1), so an
integer `hydro_location_id` is compared as its decimal text and 10 comes before 9. Hydro
locations at one km, such as two confluences on one receiving flowline, are equally near every
position, and the smallest of them is the only one any position takes. Then:

- `aggregate_id` is A(p);
- `hydro_location_id` is h's, as text;
- `distance_km` = k(p) − k(h), in km: negative where p is downstream of h, toward the outlet,
  positive where p is upstream of h, toward the head, and 0 where p is at h (G-9; HY_Features
  HY_DistanceDescription names the same two directions as downstream and upstream). The
  distance is along the flowlines of the aggregate flowpath, a sum of `length_km`, and no
  geometry is read, so G-2's meters do not apply.

The nearest hydro location may be below or above p, so a position below the lowest hydro
location of its aggregate flowpath has a negative distance from that one and a position above
the highest a positive distance from that one. A position on its flowline's range, `id_measure`
0 to 100, is never outside its aggregate flowpath's range on the axis; a measure 0.1 or more
outside it stops (Preconditions). A position at the boundary between two flowlines of one
aggregate flowpath, `id_measure` 100 on the lower or 0 on the upper, is one place on the
river, and its two km agree up to float64 rounding: step 3 computes the lower row's k as
`from_km` + (`length_km` · 100) / 100, and (`length_km` · 100) / 100 is not always
`length_km` (0.007 gives 0.007000000000000001), while the upper row's
k is the upper flowline's `from_km`, the running sum of the axis. Where the lengths and their sums
are exact in binary, as on the worked example, the two rows give one result
(`add_hydro_location_distance_boundary`); elsewhere they can differ by that rounding in
`distance_km`, and where step 5 meets an exact tie at that place, in the hydro location
taken. G-9 places such a position on the lower flowline, where `get_confluences` puts a
confluence, at `id_measure` 100 of the first flowline below the junction.

The function returns no status column. Each row of `indexes` has one of these outcomes:

| the row | `aggregate_id` | `hydro_location_id` | `distance_km` |
| --- | --- | --- | --- |
| on a flowline of an aggregate flowpath with a hydro location | A(p) | the nearest | k(p) − k(h) |
| on a flowline of an aggregate flowpath with no hydro location (R: the message) | A(p) | missing | missing |
| on a flowline with no `aggregate_id` | missing | missing | missing |
| a missing `id_measure` | the `aggregate_id` of its flowline, missing where it has none | missing | missing |
| a missing `id` | missing | missing | missing |

The km of one position depend on where the table cuts its aggregate flowpath, and the distance
between a position and a hydro location both above the cut does not (`get_confluences.md`
Definition). A distance from a confluence is therefore the record `index_hydro_location_distance`
places on another network that carries the same aggregate flowpaths and confluences (roxygen;
the mainstem referencing article). That record carries over exactly in which side of the
confluence the position lies on and only approximately in km: `distance_km` is a sum of the
`length_km` of this `x`, and another fabric gives the same stretch of river its own lengths
(NHDPlusV2 `LENGTHKM` against NHDPlus HR or 3DHP), so the receiving network places the
position at the same side of its own confluence and at about the same distance from it (the
mainstem referencing article).

## Algorithm

1. Route and check `x`, and build its aggregate flowpath axis with its stops (Preconditions;
   `get_confluences.md` Definition). R: the `hy_flownetwork` method stops; the `hy_topo` and
   `hy_node` methods run the body. Python: `as_hy`, the representation, the axis.
2. Read `indexes` and `hydro_locations` through `align_names`, and check them
   (Preconditions).
3. The km of each position and hydro location: its `id` matched to the axis by an exact match
   of identifiers compared as text (I-1); a row whose `id` is not on the axis, or whose `id` or
   `id_measure` is missing, has no km. `id_measure` is clamped to 0 to 100 first
   (Preconditions). `from_km` is the float64 recurrence of the axis, summed from the bottom
   of the aggregate flowpath (`get_confluences.md` Definition, "The aggregate flowpath
   axis"). k = `from_km` + (`length_km` · `id_measure`) / 100.
4. For each aggregate flowpath, its hydro locations sorted by km and then by
   `hydro_location_id` as a string in byte order (D-1); of the hydro locations at one km only
   the first is kept.
5. For each position with a km, on the kept hydro locations of its aggregate flowpath: the one
   with the largest km at or below k(p) and the one with the smallest km at or above it. Where
   there is one, it is the nearest; where there are two, the one with the smaller |k(p) − k|,
   and on equal values, compared exactly, the one with the smaller `hydro_location_id` in byte
   order; where there is none, the row has no hydro location. `distance_km` = k(p) − k(h).
6. Set the three columns on `indexes`, each in the column `align_names` reads as its term or
   appended under its hydroloom name (Signature), in its row order, and return it. R: the
   message of Preconditions.

Binding: the reading of `x` and of the two tables, with their stops and the 0.1 tolerance on
`id_measure`; the km of step 3 and its order of operations, since the tie of step 5 compares
the distances exactly; the candidates,
one aggregate flowpath and every hydro location on it; the nearest rule; the tie rule, smaller
`hydro_location_id` as a string in byte order (D-17, D-1), between hydro locations at one km
and between one below and one above; the sign, k(p) − k(h); the outcomes of the Definition's
table; the columns, their names, types, and the column each is written into; and
the row order (D-14). There is no sentinel (K-4): a row with no answer has missing values. The
sort of step 4 and the search of step 5 are one way to find the nearest; any search that
returns the same hydro location does not change the result.

## Postconditions

- The result has one row per row of `indexes`, in its order (Python: on its index), and every
  column of `indexes` other than the three the function writes (Signature: the column
  `align_names` reads as `aggregate_id`, `hydro_location_id`, or `distance_km`, under the
  caller's name) is unchanged; a term with no such column is appended under its hydroloom
  name. Below, `aggregate_id`, `hydro_location_id`, and `distance_km` name the columns
  written.
- `aggregate_id` is the `aggregate_id` of the flowline of `x` the row's `id` names, and missing
  where `id` is missing or that flowline has none.
- `hydro_location_id` is missing exactly where `aggregate_id` is missing, `id_measure` is
  missing, or no hydro location of `hydro_locations` is on that aggregate flowpath; and
  `distance_km` is missing exactly where `hydro_location_id` is.
- Where `hydro_location_id` is present it names a row h of `hydro_locations` on the same
  aggregate flowpath, `distance_km` = k(p) − k(h), and for every other hydro location h′ on
  that aggregate flowpath |`distance_km`| ≤ |k(p) − k(h′)|, with the `hydro_location_id` of h
  no greater than that of h′ in byte order where the two are equal.
- `distance_km` is positive exactly where the position is upstream of its hydro location on
  the axis, negative exactly where it is downstream, and 0 where the two have one km.
- D-7: permuting the rows of `indexes` permutes the result the same way; permuting the rows of
  `hydro_locations` or of `x` leaves it unchanged.
- The `hy_topo` and `hy_node` forms of one network, which give one axis
  (`get_confluences.md` Definition), give equal results.
- The inputs are not modified (A-8).
- Calling the function again on its result, with the same `hydro_locations` and `x`, returns
  the result unchanged (B-1, B-4).
- Zero rows of `indexes` give zero rows with the three columns, typed (I-11); zero rows of
  `hydro_locations` give every `hydro_location_id` and `distance_km` missing.
- The call stops with `hydro_location_distance_id_unknown` exactly where some present `id` of
  either table is not an `id` of `x`, with `hydro_location_distance_measure_outside` exactly
  where some present `id_measure` of either table lies 0.1 or more outside 0 to 100, with
  `hydro_location_measure_number_invalid` exactly where some row of `hydro_locations` with a
  present `hydro_location_id` has a present `id_measure` with no numeric reading, and with
  `hydro_location_distance_value_missing` exactly where some row of `hydro_locations` has a
  missing `hydro_location_id`, `id`, or `id_measure`.

## Complexity

O(N log N) for the axis of N flowlines (`get_confluences.md` Complexity), then O(h log h) to
sort h hydro locations and O(n log h) to search for n positions; O(N + n + h) space.

## Edge cases

- The worked example (`add_hydro_location_distance_worked_example`): confluences from
  `get_confluences` on its worked example network, positions as `index_points_to_lines`
  returns them, with a negative and a positive distance, a position at a confluence (0), one
  above the highest hydro location of its aggregate flowpath, a tie between a hydro location
  below and two above, a position on a flowline with no `aggregate_id`, and one on an
  aggregate flowpath with no hydro location. Its node form gives the same result
  (`add_hydro_location_distance_node`), and so do its network and hydro locations with their
  rows reversed (`add_hydro_location_distance_permuted`, D-7).
- Two hydro locations equally near, one below and one above: the smaller `hydro_location_id`
  in byte order, `B` before `a`, where a collation that ignores case would take `a`
  (`add_hydro_location_distance_tie`). R 1.3.0 compared the two in the session's collation
  (accident, D-1, B-3).
- Hydro locations at one km: the smallest of them, whether they lie below the position or
  above it, and among four equally near, two below and two above, the smallest of the four
  (`add_hydro_location_distance_coincident`). R 1.3.0 took the largest of those below a
  position, as at the two confluences at the top of New Hope flowline 8893218, where the
  midpoints of 8893198, 8893172, and 8893176 now take the smaller
  (`add_hydro_location_distance_new_hope_midpoints`; a change under D-17, ROADMAP §4,
  `add_hydro_location_distance` row).
- Integer `hydro_location_id`: compared as text, so 10 is taken over 9 at one distance, and
  returned as text (`add_hydro_location_distance_tie_integer`).
- A missing `id` or `id_measure` on a row of `indexes`: missing values on that row, with
  `aggregate_id` where the `id` names a flowline that has one
  (`add_hydro_location_distance_missing`).
- A text `id_measure` on `indexes`: points 1 and 2 on a1 and point 5 on a3 with no numeric
  reading stop, naming a1 once and a3 (`add_hydro_location_distance_number_invalid`); every
  value a decimal number as text gives the worked example's distances, the `id_measure`
  column returned as text, as given, and not stored (`add_hydro_location_distance_text_number`).
- A text `id_measure` on `hydro_locations`: G and B with no numeric reading stop, naming G and
  B (`add_hydro_location_distance_hydro_location_number_invalid`); every value the decimal
  number 100 as text gives the worked example's distances
  (`add_hydro_location_distance_hydro_location_text_number`).
- A hydro location on a flowline with no `aggregate_id`: no position takes it
  (`add_hydro_location_distance_off_axis`).
- No hydro locations: every `hydro_location_id` and `distance_km` missing
  (`add_hydro_location_distance_no_hydro_locations`). Zero rows of `indexes`: zero rows, the
  three columns typed (`add_hydro_location_distance_zero_rows`, I-11).
- A flownetwork, no topology, no `aggregate_id`, no `length_km`, a missing `length_km`, an
  infinite or negative `length_km`, an aggregate flowpath that is not one chain: stop
  (`add_hydro_location_distance_flownetwork`, `_no_topology`, `_no_aggregate_id`,
  `_no_length`, `_length_missing`, `_length_infinite`, `_length_negative`,
  `_not_continuous`). An sf `x` without `length_km`: R measures its lines and runs; Python
  stops
  (`add_hydro_location_distance_geometry`, `_geometry_python`).
- A table without the columns read, an `id` not in `x`, an `id_measure` 0.1 or more outside 0
  to 100, and a hydro location with a missing `id_measure`, `id`, or `hydro_location_id`:
  stop (`add_hydro_location_distance_indexes_columns_missing`,
  `_hydro_locations_columns_missing`, `_id_unknown`, `_hydro_location_id_unknown`,
  `_measure_outside`, `_measure_outside_near`, `_hydro_location_measure_outside`,
  `_value_missing`, `_value_missing_id`, `_value_missing_hydro_location_id`).
- An `id_measure` less than 0.1 outside 0 to 100, −0.05 on a1 and 100.05 and 100.1 on a3:
  read as 0 and 100, the results of points 1 and 6 (`add_hydro_location_distance_tolerance`);
  100.2 stops (`_measure_outside_near`).
- A headwater mainstem, which no other mainstem joins and so has no confluence: positions on
  c1 and g1 give (C, missing, missing) and (G, missing, missing)
  (`add_hydro_location_distance_headwater`).
- A position at the boundary between two flowlines named both ways: a2 at 100 and a3 at 0
  (3 km, (A, B, 0)), a1 at 100 and a2 at 0 (1 km, (A, G, 0)); one result within each pair
  (`add_hydro_location_distance_boundary`).
- Lengths not exact in binary: chain r4 → r3 → r2 → r1 of 0.4, 0.3, 0.2, 0.1 km, one hydro
  location O at `id_measure` 0 of r1. A position at `id_measure` 0 of r4 is at
  0.6000000000000001 km, the float64 recurrence of the axis, where the exact sum of the
  lengths below r4 rounds to 0.6, and one at 100 of r4 is at 1; compared exactly
  (`add_hydro_location_distance_axis_recurrence`; `get_confluences.md` Definition).
- Real network: `new_hope`, a node table in NHDPlus names with `mainstemid`, its 172
  confluences from `get_confluences`, and thirteen points indexed on it with
  `index_points_to_lines`, in NHDPlus names (`COMID`, `mainstemid`): ten on an aggregate
  flowpath with a hydro location, three on one with none, the aggregate flowpath written into
  `mainstemid` (`add_hydro_location_distance_new_hope`); that result passed again, which runs
  and gives the same rows (`add_hydro_location_distance_new_hope_twice`, B-1, B-4); the
  midpoint of each of its 746 flowlines, in `COMID` alone, with `aggregate_id` appended
  (`add_hydro_location_distance_new_hope_midpoints`).
- One flowline: a position on it takes the nearest hydro location on it. A duplicated row of
  `indexes`: two equal rows. Missing weight: a missing `length_km` on a flowline with an
  `aggregate_id` stops (Preconditions). Zero-length line: a flowline with `length_km` 0 puts
  every measure on it at one km. Empty name: not read.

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
| `indexes` or `hydro_locations` without the columns read | `hydro_location_distance_columns_missing` |
| an `id` of `indexes` or `hydro_locations` not in `x` | `hydro_location_distance_id_unknown` |
| an `id_measure` of `indexes` or `hydro_locations` 0.1 or more outside 0 to 100 | `hydro_location_distance_measure_outside` |
| an `id_measure` of `indexes` with no numeric reading | `hydro_location_distance_number_invalid` |
| an `id_measure` of `hydro_locations` with no numeric reading, on a row with a `hydro_location_id` | `hydro_location_measure_number_invalid` |
| a row of `hydro_locations` with a missing `hydro_location_id`, `id`, or `id_measure` | `hydro_location_distance_value_missing` |

The four `hydro_location_distance_` keys were drafted for these conditions (agent-drafted,
for the M6 read; RULES P-4); each names the table in `{argument}` where it applies to both.
`hydro_location_distance_number_invalid` was drafted in M6h run 2 unit 1 (agent-drafted,
RULES P-4) and names the table, the column, and the identifier its rows are named by.
`hydro_location_measure_number_invalid` was drafted in M6h run 3 unit 5 (agent-drafted,
RULES P-4), raised by both distance functions on the one `hydro_locations` table they read.
`needs_one_toid`, `needs_topo`, and the five `aggregate_flowpath_` keys gain
`add_hydro_location_distance` in `raised_by`, `aggregate_flowpath_length_invalid`, drafted
for `get_subpath`, with its text reused.

## References

- R source: `R/hydro_location_distance.R` (`add_hydro_location_distance` and its methods,
  `add_hydro_location_dist_impl`, `hydro_location_distance_table`,
  `hydro_location_distance_check`, `string_le_bytes`, `position_to_km`, and the axis
  functions `get_confluences.md` lists), `R/hy_classes.R` (the A-4 code table, `hy_requires`).
- Tests: `tests/testthat/test_hydro_location_distance.R` (the equidistant and coincident ties,
  the round trip on NHDPlusV2 through `index_hydro_location_distance`).
- The mainstem referencing article,
  https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html: distances from
  confluences as positions that transfer between networks.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on
  HY_Features concepts, https://docs.ogc.org/per/25-045.html: the `hydrolocation` feature type
  and §9.1 Three Classes of HY_Flowpath (flowline, flowpath, mainstem).
- HY_Features (OGC 14-111r6, Blodgett and Dornblut, eds., 2018),
  HY_DistanceDescription: upstream and downstream as the two directions of a distance along a
  flowpath from a referent.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `LENGTHKM`, the length of a flowline
  in km, the length the axis sums; `FromMeas` and `ToMeas`, the measures of a flowline's
  downstream and upstream ends on its reach, 0 at the reach's downstream end and 100 at its
  upstream end, the convention G-9 adopts and `id_measure` follows on one flowline.
- Blodgett et al. 2021, Environmental Modelling & Software 135,
  doi:10.1016/j.envsoft.2020.104927: the mainstem as the predominant flowpath of a drainage
  basin, the axis positions are referenced along.
- Descriptions: `algorithms/get_confluences.md` (the aggregate flowpath axis, the confluence
  rows), `algorithms/index_points_to_lines.md` (the `indexes` table, `id_measure` 0 at the
  downstream end, the G-9 boundary rule), `algorithms/get_hydro_location.md` (an `indexes`
  table read through `align_names`, the unknown-`id` stop), `algorithms/get_partial_length.md`
  (`length_km` read in km, no geometry).
- SPEC G-2, G-9, D-1, D-7, D-14, D-17, I-1, I-11, K-1, K-4, K-6, A-2, A-3, A-4, A-8, A-9,
  A-10, A-12, A-13, S-2, S-7; RULES B-1, B-3, B-4, B-5, P-3, P-4; ROADMAP §4 (the missing
  `length_km` row; the `add_hydro_location_distance` row).

## Worked example

Network `fixtures/get_confluences_worked_example.gpkg` (`get_confluences.md` Worked example):
A is a3 → a2 → a1, with `from_km` 0, 1, 3 and `to_km` 1, 3, 6; B is b2 → b1 at 0 and 2; G
joins A at the top of a1, F and B at the top of a2, and C at the top of b2. The hydro
locations, `fixtures/add_hydro_location_distance_worked_example_confluences.gpkg`, are
`get_confluences` of that network: (A, G, a1, 100) at 1 km on A, (A, F, a2, 100) and
(A, B, a2, 100) at 3 km on A, and (B, C, b2, 100) at 3 km on B. The positions,
`fixtures/add_hydro_location_distance_worked_example_indexes.gpkg`, are typed as
`index_points_to_lines` returns them for an `hy` network (`point_id`, `id`, `aggregate_id`,
`id_measure`, `offset`):

| point_id | id | id_measure | k | aggregate_id | hydro_location_id | distance_km |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | a1 | 0 | 0 | A | G | −1 |
| 2 | a1 | 50 | 0.5 | A | G | −0.5 |
| 3 | a2 | 50 | 2 | A | B | −1 |
| 4 | a2 | 100 | 3 | A | B | 0 |
| 5 | a3 | 50 | 4.5 | A | B | 1.5 |
| 6 | a3 | 100 | 6 | A | B | 3 |
| 7 | b1 | 0 | 0 | B | C | −3 |
| 8 | b2 | 100 | 3 | B | C | 0 |
| 9 | u1 | 50 | | missing | missing | missing |
| 10 | h1 | 50 | 0.5 | H | missing | missing |

Point 3 is 1 km above G and 1 km below F and B: a tie of three, which B, the smallest string,
takes. Points 4 to 6 are at or above F and B, which are at one km, and take B; R 1.3.0 gave
points 5 and 6 F. Point 9 is on u1, which has no `aggregate_id`; point 10 is on H, which has no hydro
location, and R prints its message. The `aggregate_id` the positions carry is replaced by the
axis's, equal here.

Two more position tables on this network: c1 and g1, the flowlines of headwater
mainstems that no other mainstem joins, give (C, missing, missing) and (G, missing, missing)
(`add_hydro_location_distance_headwater`); a2 at 100 and a3 at 0 both give (A, B, 0), and a1
at 100 and a2 at 0 both give (A, G, 0) (`add_hydro_location_distance_boundary`).
