---
requires:
  pattern: [any]
  columns: [aggregate_id, aggregate_id_from_measure, aggregate_id_to_measure, length_km]
  via: {}
---

# get_partial_length

## Signature

R: `get_partial_length(hydro_location, network = NULL, flowpath = NULL)`. Python (ROADMAP §2,
phase 3; SPEC A-9): `get_partial_length(hydro_location, network=None, flowpath=None)`. The
first argument is a location, not R's network `x`, so the A-9 exemption for the first
positional argument does not apply and every argument keeps R's name. All three are data
arguments and positional in both languages; Python adds no keyword-only argument, and R has no
argument Python drops (RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `hydro_location` | hydro locations, one row each, carrying `aggregate_id` and `aggregate_id_measure`, as `index_points_to_lines` returns on a network with aggregate measures (R a `list` of one value per name, or a `data.frame`; Python a mapping of one scalar per name, or a `pd.DataFrame` or GeoDataFrame) | required |
| `network` | table of flowlines with `aggregate_id`, `aggregate_id_from_measure`, `aggregate_id_to_measure`, and `length_km` (R `data.frame` or sf; Python `pd.DataFrame` or GeoDataFrame) | `NULL` / `None` |
| `flowpath` | a table of the same columns, read in place of `network` when given | `NULL` / `None` |

`flowpath` keeps R's name (A-9). Roxygen calls it the one flowpath that corresponds to the
location; the function reads any number of rows from it, as it reads `network`.

Return: for each row of `hydro_location`, in row order, `dn`, the length in km of the
flowline that holds the position from the position down to the flowline's downstream end, and
`up`, the length from the position up to its upstream end. Both are of vocabulary type
`length` in km (S-2 unit of `length_km`), float64, missing (`NA_real_`, `NaN`; I-7) for a row
with no answer (Postconditions).

- R: a `list` with elements `dn` and `up`, in that order, each a `double` vector of length
  `nrow(hydro_location)`, as 1.3.0 returned for one location.
- Python: a `pd.DataFrame` with float64 columns `dn` and `up`, in that order, one row per
  location, with the index of `hydro_location` (a `RangeIndex` of length 1 for a mapping).
  A named list has no closer counterpart, and a frame keeps each location's two lengths on one
  row (B-5).

The expectation layer is a two-column `dn`, `up` frame in row order (B-4, `returns: frame`).
The cases compare at `atol` 1e-9 km, so the floating-point order of Algorithm step 5 does not
bind.

Roxygen gives the argument and return prose (A-13): `hydro_location` "list containing a
hydrologic locations with names aggregate_id (reachcode) and aggregate_id_measure (reachcode
measure)", `flowpath` "data.frame containing one flowpath that corresponds to the
`hydro_location`", returns "list containing `up` and `dn` elements with numeric length in km".

No named kernel (K-6) and no CSR index: the work is a match of each location to a flowline and
one rescaling, language-local (K-1).

## Preconditions

The flowlines are `flowpath` when it is given and `network` otherwise; with both given,
`network` is not read, as 1.3.0 read them. Every check below runs on that table, and its
condition names the argument it came from. The flowlines and `hydro_location` are read through
`align_names` in both languages, so NHDPlus `REACHCODE`, `FromMeas`, `ToMeas`, `LENGTHKM`, and
`REACHCODE_measure` are read under their hydroloom names. Neither goes through `hy()` or
`as_hy`: the function reads no `id`, topology, or geometry, so a table without them runs, and
a column it does not read raises nothing (RULES B-2). Any representation runs (`requires`).
Geometry, where present, is not read, and no CRS is checked (RULES B-3: a function that reads a
length column checks no CRS; G-4 and G-5 do not bind).

`hydro_location` in R is read with `as.data.frame()` first, so a list of one value per name is
one row. In Python a mapping whose values are all scalars is one row; any other mapping is read
with `pd.DataFrame(mapping)`. Its other columns, such as `id`, `point_id`, `id_measure`, and
`offset`, are not read: the flowline is found from the position, not from an `id` the location
carries.

What is raised, in both languages; which comes first on an input with two of these problems
does not bind:

- Neither `network` nor `flowpath` given: stop with `partial_length_network_required`.
- `hydro_location` lacks `aggregate_id` or `aggregate_id_measure`: stop with
  `partial_length_location_columns_missing`, naming the missing columns.
- The flowlines lack `aggregate_id`, `aggregate_id_from_measure`, `aggregate_id_to_measure`,
  or `length_km`: stop with `partial_length_flowlines_columns_missing`, naming the argument and
  the missing columns. 1.3.0 did not check `length_km` and returned two empty vectors without
  it.
- A flowline whose `aggregate_id` is that of a row with a present `aggregate_id` and
  `aggregate_id_measure`, with a missing `aggregate_id_from_measure` or
  `aggregate_id_to_measure`, or a from-measure greater than its to-measure: stop with
  `partial_length_measures_invalid`, naming those `aggregate_id` values, each once, in location
  row order. The flowline is chosen by these measures, so such a flowline could be the one
  that holds the position (RULES B-1, a candidate whose picking attribute is missing).
- A row with a present `aggregate_id` and `aggregate_id_measure` that no flowline holds
  (Definition): stop with `partial_length_location_not_found`, naming the rows by position,
  counting from 1. 1.3.0 typed "hydrolocation not found in network provided".
- A row held by flowlines the boundary rule cannot choose between (Algorithm step 3): stop
  with `partial_length_location_ambiguous`, naming the rows by position, counting from 1.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: finds the upstream and downstream lengths along a given flowline. Internally, the
function rescales the aggregate_id_measure to a id_measure and applies that rescaled measure to
the length of the flowline.

Each row of `hydro_location` gives a position on an aggregate feature (an NHD reach,
identified by its reachcode, or a mainstem) by `aggregate_id` and `aggregate_id_measure`, in
percent from 0 at the feature's downstream end to 100 at its upstream end (G-9). Each flowline
of that `aggregate_id` covers the stretch from its `aggregate_id_from_measure` at its
downstream end to its `aggregate_id_to_measure` at its upstream end. A flowline holds the
position where its from-measure is less than its to-measure and the position lies in the
closed range from one to the other. A flowline of no extent on the feature, from-measure
equal to to-measure, as `add_measures` gives a flowline of zero length, holds no position.

The flowlines of one aggregate feature cover separate stretches that meet end to end, so one
flowline holds a position, or two do where the position is their shared end: the to-measure of
the lower flowline and the from-measure of the upper. There the position belongs to the lower
flowline at its own measure 100, its upstream end (G-9: a position exactly on a flowline
boundary belongs to the lower flowline at `id_measure` 100). `index_points_to_lines` places a
point at that boundary on the same flowline (its Algorithm step 6), so a location it returns
gives the lengths of the flowline its `id` names. At the feature's downstream end, 0, only the
lowest flowline holds the position, at its measure 0; at its upstream end, 100, only the
highest, at its measure 100.

On the flowline that holds it, the position is m = `rescale_measures(aggregate_id_measure,
aggregate_id_from_measure, aggregate_id_to_measure)`, its share of the flowline's stretch
below it in percent (`algorithms/rescale_measures.md` Definition). `dn` is `length_km` times
m / 100, the length below the position, and `up` is `length_km` times (1 − m / 100), the length
above it, so `dn + up` is the flowline's `length_km`. The split is in proportion to the
measures: it reads the position's share of the measure range as its share of the flowline's
length, as NHDPlus measures are proportional to length along the reach. The lengths are the
flowline's `length_km`, not the length of its geometry, and are in km.

SPEC G-2 lists `get_partial_length` among outputs in meters and G-5 among functions that
measure the network; the function reads `length_km` and measures no geometry, as 1.3.0 did, so
its output is in km and RULES B-3 exempts it from G-4 and G-5.

## Algorithm

1. Choose the flowlines (`flowpath`, else `network`, else stop), align the names of both
   tables, and check their columns (Preconditions). Zero rows of `hydro_location`: return an
   empty result (I-11), R `list(dn = numeric(0), up = numeric(0))` and Python an empty frame
   with the two float64 columns.
2. Mark a row present where its `aggregate_id` and `aggregate_id_measure` are both
   non-missing. Check the measures of the flowlines of every present row's `aggregate_id`
   (Preconditions). `aggregate_id` is compared as text in both tables (I-1).
3. For each present row with aggregate feature a and position M, the holding set H: the
   flowlines with `aggregate_id` a, from-measure less than to-measure, and from ≤ M ≤ to,
   counted once for each distinct triple of from-measure, to-measure, and `length_km` (a
   missing `length_km` equal to another missing one). Rows that agree on all three, as a
   flownetwork carries one flowline on several rows or a table repeats a row, are one
   flowline. Then:
   - H empty: the row is not found, and the call stops.
   - H of one: that flowline.
   - H of two, one with to-measure equal to M and the other with from-measure equal to M:
     the one whose to-measure equals M, the lower (the boundary rule, G-9).
   - Otherwise: the row is ambiguous, and the call stops. Flowlines whose ranges overlap
     beyond a shared end, or that agree on their measures and differ in `length_km`, give
     this.
4. m = `rescale_measures(M, from, to)` over every row at once, with the measures of each
   row's flowline; it raises nothing, since M lies in the range and from is less than to. A
   row that is not present gives a missing m (`rescale_measures` Postconditions).
5. With f = m / 100 and L the flowline's `length_km`: `dn` = L · f and `up` = L · (1 − f).
   A missing m or L gives a missing `dn` and `up`. Return them in row order.

Binding: the choice of table; the reading of both tables through `align_names` with no `id`
or geometry read; the holding rule of step 3 with its closed range, its exclusion of a
flowline of no extent, its counting of agreeing rows as one, and its boundary rule; the
stops and the missing results; `dn` and `up` from `length_km` and m, in km; the row order,
length, and the return shape of each language. The tie rule is step 3's boundary rule. There
is no sentinel; a row with no answer is missing.

## Postconditions

- The result has one `dn` and one `up` per row of `hydro_location`, element i computed from
  row i; R a list of two `double` vectors, Python a frame with the index of `hydro_location`.
- `dn` and `up` are missing exactly where the row's `aggregate_id` or `aggregate_id_measure`
  is missing, or the `length_km` of its flowline is.
- Every other row has 0 ≤ `dn` ≤ L and 0 ≤ `up` ≤ L for its flowline's `length_km` L ≥ 0,
  and `dn + up` equals L within floating-point rounding.
- `dn` is L · m / 100 with m from `rescale_measures` on the flowline Algorithm step 3 gives,
  within floating-point rounding; where M is its from-measure, `dn` is 0 and `up` is L,
  exactly, and where M is its to-measure, `dn` is L and `up` is 0, within the one rounding of
  `rescale_measures` at that end.
- At a position that is the to-measure of one flowline and the from-measure of the next on
  the same `aggregate_id`, the result is that of the lower flowline: `dn` its `length_km` and
  `up` 0, within that rounding.
- Permuting the rows of `hydro_location` permutes the result the same way, and permuting the
  rows of the flowlines leaves it unchanged (D-7).
- With `flowpath` given, the result does not depend on `network`.
- The inputs are not modified (A-8).
- Zero rows of `hydro_location` give a result of length 0 (I-11).

## Complexity

O(n · N) time for n locations and N flowlines as R runs it, a scan of the flowlines for each
location; a join on `aggregate_id` brings it to O(n + N) plus the size of the matches. O(n + N)
space.

## Edge cases

- The worked example, NHDPlus names (`get_partial_length_worked_example`), and the same in
  hydroloom names with the other columns `index_points_to_lines` returns
  (`get_partial_length_hy_names`).
- The boundary of two flowlines, the feature's downstream end, and its upstream end: the
  lower flowline at 100, the lowest at 0, and the highest at 100
  (`get_partial_length_boundary`). R 1.3.0 put a position at an interior boundary on the upper
  flowline at 0, returning `dn` 0 and the upper flowline's length as `up`, where
  `index_points_to_lines` puts that point on the lower flowline. ROADMAP §4 row.
- A flowline of no extent on the feature at the boundary, as `add_measures` gives a flowline
  of zero length: it holds nothing, and the position goes to the lower flowline
  (`get_partial_length_zero_extent`).
- Rows that agree, as a flownetwork repeats one flowline: one flowline
  (`get_partial_length_repeated_rows`).
- `flowpath` given: it is the table searched, and `network`, when also given, is not read
  (`get_partial_length_flowpath`). A one-row `flowpath` that holds the position gives 1.3.0's
  answer. R 1.3.0 did not match it to the location: a `flowpath` of another `aggregate_id`
  gave lengths from its own measures (accident, B-1, B-3), and a position less than 0.1
  outside its range read as its nearer end, through `rescale_measures`' tolerance. Both now
  stop with `partial_length_location_not_found` (`get_partial_length_flowpath_outside`):
  `rescale_measures` and `get_hydro_location` take the flowline from the caller and read a
  rounding step outside its range as its end, while this function finds the flowline from the
  position, which must lie on it. ROADMAP §4 row, for the tolerance. A `flowpath` of several
  rows stopped in 1.3.0 with "the condition has length > 1" (accident, B-3).
- More than one location: one answer each, in row order (`get_partial_length_worked_example`).
  R 1.3.0 stopped with "the condition has length > 1" (accident, B-3).
- A missing `aggregate_id`, `aggregate_id_measure`, or `length_km`: missing `dn` and `up` for
  that row, the others unaffected (`get_partial_length_missing`). R 1.3.0 stopped with
  "missing value where TRUE/FALSE needed" on a missing measure (accident, B-3).
- Zero rows: an empty result (`get_partial_length_zero_rows`, I-11). R 1.3.0 stopped with
  "argument is of length zero" (accident, B-3).
- No flowline holds the position, an `aggregate_id` the flowlines lack or a measure outside
  every range: stop, `partial_length_location_not_found` (`get_partial_length_not_found`).
- Flowlines of one `aggregate_id` whose ranges overlap: stop,
  `partial_length_location_ambiguous` (`get_partial_length_ambiguous`).
- A flowline of the location's `aggregate_id` with a missing or reversed measure: stop,
  `partial_length_measures_invalid` (`get_partial_length_measures_invalid`). R 1.3.0 left it
  out and stopped as not found, or returned the lengths of another flowline that held the
  position.
- Neither table, or a table without the columns read: stop
  (`get_partial_length_network_required`, `_location_columns_missing`,
  `_flowlines_columns_missing`). R 1.3.0 typed the first two and returned empty vectors with
  a tibble warning for a missing `length_km`.
- A table with no `id`: runs, since no `id` is read. R 1.3.0 passed `network` through `hy()`,
  which warned on a missing `id` (accident, B-2, B-3).
- A real network: the roxygen example on `walker.gpkg`, reachcode `18050005000078` at 30, on
  its one flowline 5329339 (`LENGTHKM` 4.786): `dn` 1.4358 and `up` 3.3502, and the boundary of
  the two flowlines of reachcode `18050005000094` on the lower, 5329327
  (`get_partial_length_walker`).
- The proportional split assumes the measures are proportional to length along the
  flowline. On NHDPlus they are, by construction of `FromMeas` and `ToMeas`; on measures from
  another source the split is as good as that proportionality.
- One location, one flowline: one `dn` and one `up`. A duplicated location row: two equal
  answers. Missing weight, empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| neither `network` nor `flowpath` given | `partial_length_network_required` |
| `hydro_location` without `aggregate_id` or `aggregate_id_measure` | `partial_length_location_columns_missing` |
| the flowlines without `aggregate_id`, both measures, or `length_km` | `partial_length_flowlines_columns_missing` |
| a flowline of a location's `aggregate_id` with a missing or reversed measure | `partial_length_measures_invalid` |
| a location no flowline holds | `partial_length_location_not_found` |
| a location held by flowlines the boundary rule cannot choose between | `partial_length_location_ambiguous` |

The six keys were drafted for these conditions (agent-drafted, for the M6 read; RULES P-4).
The function raises no `rescale_measures` key: step 3 gives it only positions inside a range
of positive extent.

## References

- R source: `R/navigate_connected_paths.R` (`get_partial_length`, the holding rule), `R/utils.R`
  (`rescale_measures`; `get_fl`, 1.3.0's choice of flowline).
- Tests: `tests/testthat/test_get_partial_length.R` (walker reachcode `18050005000078` at 0,
  30, 60, and 100).
- Article `vignettes/articles/indexing.Rmd`, "Network distance between indexes": the `dn` of
  two indexes combined with `navigate_connected_paths`' distance between their flowlines'
  outlets.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromMeas` and `ToMeas` on
  NHDFlowline, reachcode measures in percent from 0 at the downstream end; `LengthKM`.
- Descriptions: `algorithms/rescale_measures.md` (the rescaling), `algorithms/get_hydro_location.md`
  (the aggregate measures, a location read through `align_names`),
  `algorithms/index_points_to_lines.md` (the boundary rule of its Algorithm step 6, the
  location columns), `algorithms/add_measures.md` (aggregate measures from lengths, and a
  zero-length flowline's equal measures).
- SPEC G-2, G-5, G-9, S-2, D-7, D-13, I-1, I-7, I-11, K-1, K-6, A-8, A-9, A-10, A-13; RULES
  B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixtures `fixtures/get_partial_length_worked_example.gpkg` (the flowlines) and
`fixtures/get_partial_length_worked_example_locations.gpkg` (the locations), attribute tables
in NHDPlus names. Reachcode A is two flowlines, 1 above 2, and B one, 3:

| COMID | REACHCODE | FromMeas | ToMeas | LENGTHKM |
| --- | --- | --- | --- | --- |
| 1 | A | 50 | 100 | 2 |
| 2 | A | 0 | 50 | 1 |
| 3 | B | 0 | 100 | 0.5 |

`get_partial_length(locations, network)` returns:

| REACHCODE | REACHCODE_measure | flowline | m | dn | up |
| --- | --- | --- | --- | --- | --- |
| A | 75 | 1 | 50 | 1 | 1 |
| A | 87.5 | 1 | 75 | 1.5 | 0.5 |
| A | 25 | 2 | 50 | 0.5 | 0.5 |
| B | 30 | 3 | 30 | 0.15 | 0.35 |

Row 2: flowline 1 covers 50 to 100 of reach A, so m = 100 · (87.5 − 50) / (100 − 50) = 75,
`dn` = 2 · 0.75 = 1.5 km and `up` = 2 · 0.25 = 0.5 km. At 50, the end the two flowlines
share, the position is on flowline 2 at 100: `dn` 1, `up` 0 (`get_partial_length_boundary`).
