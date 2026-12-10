---
requires:
  pattern: [hy, hy_topo, hy_node, hy_flownetwork]
  columns: [aggregate_id, geom]
  via: {}
---

# add_measures

## Signature

R: `add_measures(x)`, with methods for `data.frame`, `hy`, and `hy_flownetwork`.
Python (ROADMAP §2, phase 3; SPEC A-9): `add_measures(lines)`. The one argument is R's `x`,
named for its operand, `lines`, as phase-3 functions are (A-9), and positional. R has no
other argument, so nothing is dropped (RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `x` / `lines` | table of flowlines with `id`, `aggregate_id`, and a line geometry (sf; Python GeoDataFrame), optionally `toid` | required |

Return: the input, one row per input row in input row order (D-14), its geometry and every
column as given, with these two columns written:

| column | type | meaning |
| --- | --- | --- |
| `aggregate_id_from_measure` | `measure`, percent along the aggregate feature (S-2 unit `percent`): R `double`, Python `float64` | the measure at the flowline's downstream end |
| `aggregate_id_to_measure` | `measure`, as above | the measure at the flowline's upstream end |

Both are missing (R `NA`, Python `NaN`, I-7) on a flowline whose `aggregate_id` is missing.
An input column the vocabulary reads as either term (NHDPlus `FromMeas`, `ToMeas`) is
replaced, not kept beside the computed one (RULES B-4). A `toid` the function finds from the
geometry is not returned.

Column names. On an `hy` input both languages return the hydroloom names. On a table input
the other columns come back under the caller's names, and:

- R names the two columns for the caller's `aggregate_id` column: `REACHCODE_from_measure`
  and `REACHCODE_to_measure` for NHDPlus `REACHCODE`, `mainstemid_from_measure` and
  `mainstemid_to_measure` for `mainstemid`, as 1.3.0 did. A replaced `FromMeas` or `ToMeas`
  leaves the table.
- Python returns each computed column under the name of the input column it replaces, as
  `add_pathlength` does for `Pathlength`, and otherwise under the hydroloom name. R's
  `<aggregate>_from_measure` naming is compatibility Python does not carry (B-5).

R returns an `sf` object, of class `hy` (or `hy_flownetwork`) when the input was one; Python
a GeoDataFrame with the input's rows and index. Column position is not contract (D-14).

No named kernel (K-6). The work is a walk along each aggregate and a running sum of
lengths, language-local below the boundary (K-1); no CSR index is built.

In R, a table with no `toid` prints the message "no toid found, attempting to add one from
geometry." before it finds one (no key; A-12). Python prints nothing.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions
(`id_missing`, the identifier and flag checks). The function reads `id`, `aggregate_id`, the
geometry column whatever its name (G-14), and `toid` where the table has it. Any
representation runs (`requires`): `hy` and `hy_node` find the links from the geometry (a
`fromnode` and `tonode` are not read), and `hy_topo` and `hy_flownetwork` read `toid`. What
is raised, in both languages unless marked; which comes first on an input with two of these
problems does not bind:

- No column read as `id`: stop with `no_id_column`, a representation error.
- No column read as `aggregate_id`: stop with `measures_aggregate_id_required`.
- No geometry column (R: not an `sf` object; Python: not a GeoDataFrame with an active
  geometry column): stop with `measures_geometry_required`, a representation error.
- A flowline whose geometry is empty, missing, or not `LINESTRING` or `MULTILINESTRING`:
  stop with `measures_geometry_invalid`, naming the flowlines by `id`, each once, in input
  row order (G-10, G-13).
- The coordinate reference system (G-4, G-5: the function measures the network and never
  reprojects), read on entry:
  - projected, or an engineering CRS with an axis unit of length: lengths are read in that
    unit, which cancels in the measures; the unit's exact factor converts the 0.0001 m link
    radius of Algorithm step 3 (G-2).
  - geographic: Python raises `measures_crs_geographic` (`CRSError`), naming the CRS. R
    warns `measures_crs_geographic_degrees` and, for this minor release, measures in
    degrees with a link radius of 0.0001 degree, as 1.3.0 did; a later release raises
    (ROADMAP §4, G-4 row; RULES B-5). A degree of longitude is a different distance at each
    latitude, so lengths in degrees give wrong measures.
  - none, or one with no axis unit of length: Python raises `measures_crs_missing`
    (`CRSError`). R warns `measures_crs_missing_meters` and, for this minor release, reads
    the coordinates as meters, as 1.3.0 did and as `make_attribute_topology` does; a later
    release raises `measures_crs_missing` (ROADMAP §4, the no-CRS row; RULES B-5;
    `add_measures_no_crs`, `_no_crs_warning`).
- An aggregate feature whose flowlines are not one unbroken line (Definition): stop with
  `aggregate_id_not_linear`, naming the `aggregate_id` values, each once, in the order of
  each one's first row in the input. No measure runs along a split, a confluence, a gap, or
  a cycle, and any measure the function wrote there would be a plausible wrong answer
  (RULES B-1; SPEC G-9 refuses the aggregate flowpath axis on the same input).
- A flowline of zero length: warn `measures_line_zero_length`, naming the flowlines by `id`,
  each once, in input row order, and return (S-6, ROADMAP §4 zero-length row).

In both languages the text of every stop and warning comes from `remedies.json` by key
(A-10).

## Definition

Roxygen: given a set of connected flowlines that have ids and aggregate ids, adds
aggregate_id_from_measure and aggregate_id_to_measure for use with `index_points_to_lines`.

An aggregate feature is the set of flowlines that share one `aggregate_id`: an NHDPlus
reachcode or a mainstem. Its flowlines must be one unbroken line, top to bottom: each
flowline drains to at most one other flowline of the feature and receives at most one, and
following those links from the one flowline that drains to none, the feature's bottom,
reaches every flowline of the feature. This is the 1.3.0 aggregate flowpath ("the flowlines
that share an `aggregate_id` and link end to end", NEWS 1.3.0), and NHDPlus reaches and
mainstems have this shape: on `new_hope` all 586 reachcodes and all 173 mainstems do. A
link to or from a flowline of another feature, or of none, does not count, so a feature may
end at a split or begin at a confluence.

The length of a flowline is the planar length of its line in the CRS, x and y only (a Z or
M value is not read): the sum of the distances between consecutive vertices of each part,
with nothing between two parts of a `MULTILINESTRING` and nothing between two flowlines,
whether or not the end of one meets the start of the next. The length of the feature, T,
is the sum over its flowlines.

The measure of a point on the feature is 100 times the length of the feature below it,
divided by T: 0 at the feature's downstream end and 100 at its upstream end (G-9; RULES B-4,
the NHDPlus convention). A flowline's `aggregate_id_from_measure` is the measure of its
downstream end and its `aggregate_id_to_measure` that of its upstream end, so the difference
is 100 times its share of T, the bottom flowline starts at 0, the top one ends at 100, and a
flowline's from-measure is the to-measure of the flowline below it. These are the NHDPlus
`FromMeas` and `ToMeas` of a reach (NHDPlus Version 2 User Guide): on `new_hope` the computed
measures are within 0.45 of NHDPlus's on all 746 flowlines and within 0.1 on 667. NHDPlus
computes its measures on the NHD reach geometry; that the remaining differences come from
the geometry and not the method is unconfirmed (RULES B-3).

The measures describe the flowlines in the table. A feature cut by the edge of an extract
is measured from 0 to 100 over the part that is present, which the table cannot reveal; the
measures are then not those of the whole reach or mainstem (roxygen: "Returned measures will
be incomplete and incorrect if aggregate features (mainstems or reaches) are truncated").

## Algorithm

1. Route. R: the `data.frame` method calls `hy(x)`, dispatches, renames the two columns for
   the caller's `aggregate_id` column, and restores the caller's names with `hy_reverse()`;
   the `hy` method (also reached by `hy_topo` and `hy_node`) and the `hy_flownetwork`
   method run the body. Python: `as_hy`, the body, the caller's names.
2. Checks, as Preconditions state, and the CRS factor m, the meters in one CRS unit (R on a
   geographic CRS: none). Drop any input `aggregate_id_from_measure` and
   `aggregate_id_to_measure`. Zero rows: return them with the two columns, typed, empty
   (I-11).
3. Flowlines: one per distinct `id`, taken from its first row, so a flowline on two rows of
   a flownetwork is measured once and both rows carry its measures. Links: where the table
   has `toid`, every (`id`, `toid`) pair of its rows. Otherwise from the geometry, with the
   candidate rule of `make_attribute_topology` (its Definition): the end of flowline i is
   matched to the starts of the flowlines other than i, never to its own start, within a
   radius of 0.0001 m (0.0001 / m in CRS units; R on a geographic CRS 0.0001 degree), and i
   links to every candidate at the smallest unrounded distance. This ranking is not that
   function's D-10 rule, which rounds to 1 m: two starts 0 and 0.00005 m from an end link to
   the nearer only, and two starts both at 0 (a split) link to both. With distances of 0.1
   mm at most, the two rules differ only on that kind of near tie.
4. Keep the links whose two flowlines carry the same non-missing `aggregate_id`, each
   (`id`, `toid`) pair once. A feature is not linear where any of its flowlines has two kept
   links down or two up, where two of its flowlines have none down (a gap), or where the
   walk of step 5 does not reach every flowline (a cycle); stop with
   `aggregate_id_not_linear` naming every such feature.
5. For each feature, walk up from its bottom through the kept links, f(1) the bottom to f(k)
   the top, with lengths L(1) to L(k). Accumulate from the bottom: B(1) = 0 and B(j + 1) =
   B(j) + L(j); T = B(k + 1). The flowline f(j) gets from-measure 100 · B(j) / T and
   to-measure 100 · B(j + 1) / T, each the product with 100 divided by T, in float64.
   Where T is 0, every flowline of the feature gets 0 and 0. The bottom's from-measure is
   exactly 0, the top's to-measure exactly 100, and a shared boundary is one value on both
   flowlines.
6. Warn `measures_line_zero_length` where any flowline has length 0.
7. Write the two columns on every row from its flowline's values, missing where
   `aggregate_id` is missing, and return the rows in input order.

Binding: the linear rule of step 4 and its stop, the link rule of step 3 with its own-start
exclusion, radius, and exact-tie ranking, the lengths of Definition (no segment between parts
or flowlines), the measures of step 5 with 0 and 100 at the ends and the shared boundary, the
zero-length values and warning, the missing values, and the row order of step 7. The order
in which lengths are summed does not bind: the cases compare at `atol` 1e-6 percent, well
inside D-13's meter along the flowline (100 / length in meters). No tie rule beyond step 3's
applies: a linear feature has one order. There is no sentinel; a flowline with no
`aggregate_id` gets missing values.

## Postconditions

- The result has the input's rows, in input row order, and every input column except a
  replaced measure column, unchanged.
- Both measures are missing exactly where `aggregate_id` is missing; elsewhere
  0 ≤ `aggregate_id_from_measure` ≤ `aggregate_id_to_measure` ≤ 100.
- Within each feature of positive length, the smallest from-measure is 0, the largest
  to-measure is 100, and the differences `to - from` sum to 100; for each flowline,
  `to - from` is 100 times its length over the feature's, within 1e-6.
- Where flowline i links to flowline j of the same feature, the to-measure of j equals the
  from-measure of i.
- A feature of length 0 has 0 and 0 on every flowline.
- Rows of one `id` carry equal measures.
- D-7: for a row-permuted input, each flowline's measures are equal.
- Zero-row input returns zero rows with both columns, typed (I-11).
- The call stops with `aggregate_id_not_linear` exactly where some feature is not linear,
  naming every such feature.

## Complexity

O(V + n) time for V vertices and n flowlines with `toid` given. Finding the links from the
geometry is the search of `make_attribute_topology`: R compares each end with every start,
O(n²); a kd-tree gives O(n log n).

## Edge cases

- One flowline in a feature: 0 to 100 (`add_measures_worked_example`, aggregates b and c).
- Rows out of flow order, a tributary feature joining another (`add_measures_worked_example`);
  the same with `toid` given (`_worked_example_toid`) and with the rows reversed
  (`_worked_example_shuffled`, D-7); character ids (`add_measures_character`).
- `toid` linking two flowlines whose geometry leaves a gap: the gap is not length
  (`add_measures_toid_gap`). R 1.3.0 counted the straight line across it.
- A feature whose bottom flowline ends at a split into two other features: measured along
  its own flowlines (`add_measures_split_below`). R 1.3.0 read the split flowline's
  vertices once for each of its two links and gave the flowlines above it too small a share:
  on `new_hope`, 4 flowlines differed from NHDPlus `FromMeas` by more than 1, the largest
  by 23 (accident, B-3).
- A split, a confluence, a gap, or a cycle inside one feature: stop, `aggregate_id_not_linear`
  (`add_measures_not_linear_split`, `_confluence`, `_gap`, `_cycle`; the gap case names two
  features, `a, d`). R 1.3.0 returned measures that ran across the gap or counted one branch
  as lying below the other, and stopped with `network_cycle` on a cycle.
- A zero-length flowline inside a feature, linked by `toid`: from equal to to, at its place;
  a feature of one zero-length flowline: 0 and 0; both warn (`add_measures_zero_length`,
  `_zero_length_warning`; S-6). R 1.3.0 returned `NaN` for the second, with no warning.
  Without `toid`, the end of the flowline above meets the starts of the zero-length
  flowline and of the one below it at distance 0, a split inside the feature, which stops
  (`add_measures_zero_length_no_toid`); give `toid`, or merge the zero-length flowline first.
- A two-part `MULTILINESTRING`: the length of its parts, with nothing for the gap between
  them; a one-part `MULTILINESTRING` is read as its line (`add_measures_multilinestring`;
  G-10). R 1.3.0 cast each part to its own row and returned wrong measures with the warning
  "converting to LINESTRING, this may be slow, check results".
- A flowline with no `aggregate_id`: missing measures; the others are unaffected
  (`add_measures_aggregate_missing`).
- A closed loop whose own start is nearer its end than the start of the flowline below it:
  it links to that flowline, since its own start is never a candidate
  (`add_measures_own_start`; `make_attribute_topology.md` Definition). R 1.3.0 matched the
  loop to its own start, left it unlinked, and gave the feature two bottoms (accident, B-3;
  `8825b2e` closed the BACKLOG M6 own-start row).
- A flowline on two rows of a flownetwork: both rows carry its measures. R 1.3.0 recursed
  until it raised an evaluation-depth error (accident, B-3).
- Zero rows: zero rows with both columns (`add_measures_zero_rows`, I-11). R 1.3.0 raised
  "subscript out of bounds".
- A feature cut by the extract: measured over its flowlines in the table (Definition); no
  warning, since the table cannot show the cut.
- Duplicated row: one flowline, both rows carrying its measures.
- Source names on a table input: R returns `REACHCODE_from_measure` and
  `REACHCODE_to_measure` and drops the replaced `FromMeas` and `ToMeas`
  (`add_measures_source_names`, R); Python returns the computed values as `FromMeas` and
  `ToMeas` (`add_measures_source_names_python`). R 1.3.0 kept the input columns beside the
  computed ones as `aggregate_id_from_measure.x` and `.y` (accident, B-3).
- Real networks: `new_hope` reachcodes from the `hy` route (`add_measures_new_hope`) and
  `new_hope` mainstems, with 67 flowlines on no mainstem (`add_measures_new_hope_mainstems`).
- No `id` (`add_measures_no_id`, `no_id_column`); no `aggregate_id`
  (`add_measures_no_aggregate_id`, `measures_aggregate_id_required`); no geometry
  (`add_measures_no_geometry`, `measures_geometry_required`); empty geometry and points
  (`add_measures_empty_geometry`, `add_measures_points`, `measures_geometry_invalid`): stop.
- A geographic CRS: R warns and measures in degrees (`add_measures_geographic`,
  `measures_crs_geographic_degrees`); Python raises (`_geographic_python`,
  `measures_crs_geographic`). No CRS: R warns and reads meters (`add_measures_no_crs`,
  `_no_crs_warning`, `measures_crs_missing_meters`); Python raises (`_no_crs_python`,
  `measures_crs_missing`).
- Missing weight, empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no column read as `id` | `no_id_column` |
| no column read as `aggregate_id` | `measures_aggregate_id_required` |
| no geometry column | `measures_geometry_required` |
| empty, missing, or non-line geometry | `measures_geometry_invalid` |
| geographic CRS, Python | `measures_crs_geographic` |
| geographic CRS, R warning for this release | `measures_crs_geographic_degrees` |
| no CRS, or no axis unit of length, Python | `measures_crs_missing` |
| no CRS, or no axis unit of length, R warning for this release | `measures_crs_missing_meters` |
| a feature's flowlines are not one unbroken line | `aggregate_id_not_linear` |
| a flowline of zero length (warning) | `measures_line_zero_length` |

`measures_aggregate_id_required`, `measures_geometry_required`, `measures_geometry_invalid`,
`measures_crs_geographic`, `measures_crs_geographic_degrees`, `measures_crs_missing`,
`aggregate_id_not_linear`, and `measures_line_zero_length` were drafted for these conditions
(agent-drafted, for the M6 read; RULES P-4), and `measures_crs_missing_meters` in M6h run 2
unit 8. `no_id_column` gains `add_measures` in
`raised_by`, its text reused.

## References

- R source: `R/add_measures.R` (`add_measures` and methods, `add_measures_impl`,
  `measures_line_length`, the checks), `R/make_attribute_topology.R`
  (`attribute_topology`, called with the 0.0001 m radius and `meters = NA`).
- Tests: `tests/testthat/test_add_measures.R` (`new_hope` against NHDPlus `FromMeas` and
  `ToMeas`; 3DHP mainstems where hydrogeofetch is installed).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `REACHCODE`, `FromMeas`, and
  `ToMeas` on NHDFlowline, the measures in percent along the reach from its downstream end,
  0 to 100.
- NEWS 1.3.0: the aggregate flowpath, flowlines that share an `aggregate_id` and link end to
  end.
- Descriptions: `algorithms/make_attribute_topology.md` (the candidate rule and the own
  start), `algorithms/rescale_measures.md` (reads these measures as `from` and `to`, and
  stops where `from` is not less than `to`, as on a zero-length flowline).
- SPEC G-2, G-4, G-5, G-9, G-10, G-13, G-14, S-2, S-6, D-7, D-13, D-14, I-7, I-11, K-1, K-6,
  A-9, A-10, A-12; RULES B-1, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/add_measures_worked_example.gpkg`, EPSG:5070, coordinates in meters, no
`toid`, rows in this order, with the measures `add_measures(x)` returns:

| id | aggregate_id | vertices | length | from | to |
| --- | --- | --- | --- | --- | --- |
| 2 | a | (0, 300), (0, 200), (30, 160) | 150 | 37.5 | 75 |
| 4 | b | (100, 160), (30, 160) | 70 | 0 | 100 |
| 1 | a | (0, 400), (0, 300) | 100 | 75 | 100 |
| 3 | a | (30, 160), (30, 10) | 150 | 0 | 37.5 |
| 5 | c | (30, 10), (30, 0) | 10 | 0 | 100 |

Feature a runs 1, 2, 3 from top to bottom, 400 m. From its bottom, 3 covers 0 to 150 m, 0
to 37.5; 2 covers 150 to 300 m, 37.5 to 75; 1 covers 300 to 400 m, 75 to 100. The link from
2 to 3 is found at the start of 3, where 4, of feature b, also ends: that link joins two
features and does not count, so 4 is a feature of one flowline, as is 5 below 3.
