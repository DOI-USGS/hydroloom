---
requires:
  pattern: [hy, hy_topo, hy_node, hy_flownetwork]
  columns: [geom]
  via: {}
---

# get_hydro_location

## Signature

R: `get_hydro_location(indexes, flowpath)`. Python (ROADMAP §2, phase 3; SPEC A-9):
`get_hydro_location(indexes, flowpath)`. Neither argument is R's network `x`, so the A-9
exemption for the first positional argument does not apply and both keep R's names. Both are
data arguments and positional in both languages; Python adds no keyword-only argument, and R
has no argument Python drops (RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `indexes` | table of positions on flowlines, one row each, carrying `id` and a measure: `aggregate_id_measure`, as `index_points_to_lines` returns on a network with aggregate measures, or, where that column is absent, `id_measure`, as it returns on every network (R `data.frame`; Python `pd.DataFrame` or GeoDataFrame) | required |
| `flowpath` | table of flowlines with `id` and a line geometry, and `aggregate_id_from_measure` and `aggregate_id_to_measure` where `indexes` carries `aggregate_id_measure` (sf; Python GeoDataFrame) | required |

`flowpath` keeps R's name (A-9) and takes any table of flowlines, with the two aggregate
measures where `aggregate_id_measure` is read: the flowlines of OGC 25-045, the most resolved
class, which may have no catchment, or
aggregated flowpaths where they carry measures along their aggregate feature. It is not limited
to the flowpaths of 25-045, one to one with a catchment.

Return: one point per row of `indexes`, in row order, in the coordinate reference system of
`flowpath`, x and y only.

- R: an `sfc_POINT` of length `nrow(indexes)`, as 1.3.0 returned. A row with no position
  (Edge cases) is `POINT EMPTY`.
- Python: a `geopandas.GeoSeries` of shapely `Point`, with the index of `indexes` and the CRS
  of `flowpath`, so it can be set as the geometry of `indexes`. A row with no position is
  `None`, the missing value of a GeoSeries.

The expectation layer is a two-column `x`, `y` frame in row order, both float64, missing
(`NA`, `NaN`) for a row with no position (B-4, `returns: frame`); the harness converts each
language's points to it. The cases compare at `atol` 1e-6 in the CRS unit, meters in every
fixture: the languages interpolate with different floating-point operations (Algorithm), and
1e-6 m is far inside D-13's meter along the flowline.

Roxygen gives the argument and return prose (A-13): `indexes` "data.frame as output from
index_points_to_lines, with id and aggregate_id_measure, the position along the flowline's
aggregate feature, or, where it has no aggregate_id_measure, id and id_measure, the position
along the flowline itself", `flowpath` "data.frame with three columns: id, frommeas, and tomeas as
well as geometry", returns "sfc_POINT simple feature geometry list of length
`nrow(indexes)`". `frommeas` and `tomeas` are vocabulary aliases of
`aggregate_id_from_measure` and `aggregate_id_to_measure`.

No named kernel (K-6): the list of named kernels does not include interpolation along a line.
The work is a cumulative sum of segment lengths and one linear interpolation per row,
language-local below the boundary (K-1): R computes it in its own arithmetic, Python with
`shapely.line_interpolate_point` on the fraction (ROADMAP §2), which is GEOS's length-indexed
point (G-11). No CSR index is built.

## Preconditions

`flowpath` goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions
(`id_missing`, the identifier and flag checks); its geometry column is read whatever its name
(G-14). Any representation runs (`requires`): only `id`, the geometry, and, where
`aggregate_id_measure` is read, the two aggregate measures are read, so no topology is needed.
`indexes` is a plain table, read through `align_names`, so NHDPlus
`COMID` is `id` and `REACHCODE_measure` is `aggregate_id_measure`. Its measure is
`aggregate_id_measure` where it has that column, whether or not it has `id_measure`, and
`id_measure` where it has only that one: the choice is made once for the table, so a missing
value in the column read is a row with no position (Postconditions) and is not filled from the
other column. Where both are present, as `index_points_to_lines` returns on a network with
aggregate measures, they describe one position, within the rounding of `aggregate_id_measure`
to four decimals, and the aggregate measure is the one an index built from a gage's
`REACHCODE_measure` alone carries (References, hydrogeofetch). Its other columns, such as
`point_id`, `offset`, and the measure not read, are not read.

R only: where `indexes` has a column named `id`, no `point_id`, and a column whose name is an
alias of `id` (NHDPlus `COMID`), the `id` column is read as the point and renamed `point_id`
before the names are aligned. This is the layout nhdplusTools' flowline index returned (`id`,
`COMID`, `REACHCODE`, `REACHCODE_measure`, `offset`), and 1.3.0 read it this way. Python has no
such reading (B-5); there the two columns both align to `id` and `align_names` raises its own
condition (`name_alias_conflict`).

What is raised, in both languages unless marked; which comes first on an input with two of
these problems does not bind:

- No column of `flowpath` read as `id`: stop with `no_id_column`, a representation error.
- No geometry column on `flowpath` (R: not an `sf` object; Python: not a GeoDataFrame with an
  active geometry column): stop with `hydro_location_geometry_required`, a representation
  error.
- `indexes` carries `aggregate_id_measure` and `flowpath` lacks `aggregate_id_from_measure` or
  `aggregate_id_to_measure`: stop with `hydro_location_flowpath_columns_missing`, naming the
  missing columns. Where `indexes` has no `aggregate_id_measure` the two are not read, and a
  `flowpath` without them runs (G-9: aggregate-id measures require them).
- `indexes` lacks `id`, or lacks both `aggregate_id_measure` and `id_measure`: stop with
  `hydro_location_indexes_columns_missing`, naming `id` where it is absent and then
  `aggregate_id_measure` and `id_measure` where both are. An index with `id_measure` and no
  `aggregate_id_measure`, as `index_points_to_lines` returns on a network without aggregate
  measures, runs (REVIEW_12062026-M6f-run1, `get_hydro_location` without
  `aggregate_id_measure`).
- A row of `indexes` whose `id` is not missing and is not an `id` of `flowpath`, compared as
  text (I-1): stop with `hydro_location_id_unknown`, naming those values, each once, in
  index row order. A missing value is a gap in an index the caller holds, and its row is
  returned empty (Postconditions); an `id` that no flowline of `flowpath` carries says
  `flowpath` is not the network the index was made on, a subset that lacks the flowline or
  another version of it, so the measures of the other rows may not belong to the flowlines
  of the same `id` either, and no row's point can be trusted (RULES B-1).
- An `id` of `flowpath` named by a row of `indexes` on more than one row of `flowpath`, where
  those rows differ in their geometry (vertex for vertex, as stored) or, where
  `aggregate_id_measure` is read, in either aggregate measure: stop with
  `hydro_location_id_repeated`, naming those `id` values, each once, in
  index row order (RULES B-1). A flowline cast or exploded into its parts is this case: every
  part carries the flowline's `id` and its whole from-measure to to-measure range, so reading
  one part would place the position on the wrong stretch. Rows of one `id` that agree, as a
  flownetwork carries one flowline on several rows, run, and their first row is read.
- A flowline named by a row of `indexes` whose geometry is empty, missing, or not `LINESTRING`
  or `MULTILINESTRING`: stop with `hydro_location_geometry_invalid`, naming the flowlines by
  `id`, each once, in index row order (G-10, G-13). A flowline no row names is not read.
- The measures, each check with the rows of `indexes` by position counting from 1, made by the
  function before it calls `rescale_measures` so the text names `flowpath` and `indexes`
  (`algorithms/rescale_measures.md` Preconditions gives the same two conditions): a row whose
  `aggregate_id_measure` is present, on a flowline whose `aggregate_id_from_measure` is not
  less than its `aggregate_id_to_measure`, stops with `hydro_location_measure_range_invalid`;
  then a row whose `aggregate_id_measure` lies 0.1 or more outside its flowline's range stops
  with `hydro_location_measure_outside_range`. A row with any of the three values missing is
  checked by neither. A flowline of zero length on its aggregate feature, as `add_measures`
  gives one, has equal measures and stops here. Where `id_measure` is read, the bounds are 0
  and 100 on every flowline (G-9), so no range is invalid, and a row whose `id_measure` lies
  0.1 or more below 0 or above 100 stops with `hydro_location_measure_outside_range`; a row
  with a missing `id` or `id_measure` is not checked.
- The coordinate reference system of `flowpath` (G-4: the fraction is a ratio of lengths, so
  any planar CRS gives the same point and no unit factor is needed; G-5: the function never
  reprojects):
  - projected, or an engineering CRS with an axis unit of length: as given.
  - geographic: Python raises `hydro_location_crs_geographic` (`CRSError`), naming the CRS.
    R warns `hydro_location_crs_geographic_degrees` and, for this minor release, measures
    the line in degrees, as 1.3.0 did; a later release raises (ROADMAP §4, G-4 row; RULES
    B-5). At one place a degree of longitude is shorter on the ground than a degree of
    latitude, by the cosine of the latitude, so an east-west segment carries more of a
    line's length in degrees than in meters, and a share of the length in degrees is not
    its share in meters.
  - none, or one with no axis unit of length: Python raises `hydro_location_crs_missing`
    (`CRSError`). R warns `hydro_location_crs_missing_planar` and, for this minor release,
    reads the coordinates as planar, as 1.3.0 did and as `add_measures` does; a later
    release raises `hydro_location_crs_missing` (ROADMAP §4, the no-CRS row; RULES B-5;
    `get_hydro_location_no_crs`, `_no_crs_warning`).
- A named flowline of more than one part: warn `lines_multipart_combined`, naming the
  flowlines by `id`, each once, in `flowpath` row order, and return (G-10). The warning's fix
  merges the parts into one line; casting them to single-part rows would stop with
  `hydro_location_id_repeated`.

In both languages the text of every stop and warning comes from `remedies.json` by key
(A-10).

## Definition

Roxygen: given a flowline index, returns the hydrologic location (point) along the specific
linear element referenced by the index.

Each row of `indexes` names a flowline by `id` and a position on its aggregate feature (an
NHD reach, identified by its reachcode, or a mainstem) by `aggregate_id_measure`, from 0 at the feature's downstream
end to 100 at its upstream end (G-9). The flowline covers the stretch of the feature from its
`aggregate_id_from_measure` at its downstream end to its `aggregate_id_to_measure` at its
upstream end, so the position on the flowline's own scale, m, is
`rescale_measures(aggregate_id_measure, from, to)`: 0 at its downstream end, 100 at its
upstream end, and a measure within 0.1 outside the flowline's range read as the nearer end
(`algorithms/rescale_measures.md` Definition).

A row of an index with no `aggregate_id_measure` names its position by `id_measure`, already on
the flowline's own scale, 0 at its downstream end and 100 at its upstream end (G-9), so m is
`rescale_measures(id_measure, 0, 100)`: `id_measure` itself, with the same clamp of a value
within 0.1 outside 0 to 100 to the nearer end. `flowpath`'s aggregate measures are not read.

The flowline is a line digitized in the direction of flow, so its first vertex is upstream and
its last downstream, as `index_points_to_lines` reads it (its Definition). The result is the
point on the line whose distance along it from the first vertex is (100 − m) / 100 of the
line's length: the first vertex at m = 100, the last at m = 0. The fraction (100 − m) / 100 is
the fraction along the line of G-9, 0 to 1 from the first vertex, converted from the measure
at the boundary. Length is planar, x and y only, in the CRS; a Z or M value is not read and
the point has none.

This is the inverse of `index_points_to_lines` on flowlines whose `aggregate_id_from_measure`
is less than their `aggregate_id_to_measure`: an index it returns gives back the point's
projection onto the flowline, within the rounding of `aggregate_id_measure` to four decimals
(at most 0.00005 percent of the aggregate feature's length along it, 5 mm on a 10 km reach).
An index read by its `id_measure`, which is not rounded, gives back the projection on every
flowline, within floating-point rounding.
A position at the boundary between two flowlines, as G-9 places one on the lower flowline at
`id_measure` 100, is the same point whichever flowline the row names: the lower flowline's
first vertex, the upper flowline's last.

## Algorithm

1. Read `flowpath` through `hy()` or `as_hy` and check it (Preconditions). R: apply the
   R-only `point_id` reading to `indexes`; then align the names of `indexes` and check them.
2. Warn or stop on the CRS (Preconditions). Zero rows of `indexes`: return an empty result,
   R an `sfc_POINT` of length 0 and Python an empty GeoSeries, each with the CRS of
   `flowpath` (I-11).
3. Match each row's `id` to the first row of `flowpath` with that `id`, compared as text (I-1);
   a flownetwork carries one flowline on several rows, and its first row is read. Stop on an
   unknown `id`, then on a named `id` whose rows differ, then on invalid geometry of a matched
   flowline; warn on a multipart one.
4. Check the measures of the rows (Preconditions), then m = `rescale_measures(aggregate_id_measure, aggregate_id_from_measure, aggregate_id_to_measure)`
   over every row at once, the bounds those of each row's flowline, or, where `indexes` has no
   `aggregate_id_measure`, m = `rescale_measures(id_measure, 0, 100)`; it raises nothing after
   the checks. A missing `id`, measure, or bound gives a missing m (`rescale_measures`
   Postconditions).
5. For each row with m present, its flowline's vertices v(0) to v(k) in digitized order, x and
   y; a `MULTILINESTRING` is read as one line through its parts in stored order, the last
   vertex of one part joined to the first of the next by a segment, as `index_points_to_lines`
   reads it (its Algorithm step 3). Segment lengths s(j) = |v(j) − v(j − 1)|, cumulative
   lengths c(0) = 0 and c(j) = c(j − 1) + s(j), length L = c(k); the distance along the line
   is d = L · (100 − m) / 100.
6. The point: v(0) where d = 0, which includes every line of zero length; v(k) where d = L;
   otherwise, for the first j with c(j) ≥ d, the point v(j − 1) + t · (v(j) − v(j − 1)) with
   t = (d − c(j − 1)) / s(j). Since c(j − 1) < d, s(j) > 0: a repeated vertex is a segment of
   length 0 and is never the one interpolated on, and where d falls on a vertex the result is
   that vertex. Python's `shapely.line_interpolate_point(line, (100 − m) / 100, normalized=True)`
   gives this point up to floating-point rounding on a line of positive length.
7. A row with m missing gives no point: R `POINT EMPTY`, Python `None`. Return the points in
   row order.

Binding: the reading of `indexes` and its R-only `point_id` rule; the rescaling through
`rescale_measures` with its clamp and stops; G-9's orientation, m = 100 at the first vertex and
0 at the last, with both ends exact; the distance d along the line with the multipart parts
joined by a segment; the zero-length rule of step 6 and its skipping of zero-length segments;
the stop on a named `id` whose rows differ and the first row of one whose rows agree; the missing result of step 7; the row order, length, and
CRS of the result. The floating-point form of step 6 does not bind: cases compare at `atol`
1e-6. No tie rule applies: each row is computed from its own flowline. There is no sentinel;
a row with no position is the language's empty or missing point.

## Postconditions

- The result has one element per row of `indexes`, element i computed from row i; R
  `sfc_POINT`, Python a GeoSeries with the index of `indexes`. Its CRS is that of `flowpath`.
- An element is empty (R) or missing (Python) exactly where the row's `id` or its measure, the
  column Preconditions names as read, is missing, or, where `aggregate_id_measure` is read, its
  flowline's `aggregate_id_from_measure` or `aggregate_id_to_measure` is.
- Every other element is a point with x and y only, on its flowline's line (the parts of a
  multipart flowline joined in stored order), within floating-point rounding.
- Its distance along the line from the first vertex is L · (100 − m) / 100, with m from
  `rescale_measures` as Algorithm step 4 gives, within floating-point rounding; where m is 100
  the point is the first vertex and where m is 0 the last, exactly.
- For an index row returned by `index_points_to_lines` on a projected network, on a flowline
  whose `aggregate_id_from_measure` is less than its `aggregate_id_to_measure`, the point is
  the projection of the indexed point onto its flowline, within 0.00005 percent of the
  aggregate feature's length along the flowline (Definition); for one read by its
  `id_measure`, on any flowline, within floating-point rounding.
- Permuting the rows of `indexes` permutes the result the same way, and permuting the rows of
  `flowpath` leaves it unchanged (D-7): rows that share an `id` agree or the call stops.
- The inputs are not modified (A-8).
- Zero rows of `indexes` give a result of length 0 with the CRS of `flowpath` (I-11).

## Complexity

O(n + V) time for n rows of `indexes` and V vertices of the flowlines they name, after the
O(N) match of identifiers against N flowlines; O(n + V) space.

## Edge cases

- The worked example, from `index_points_to_lines` on a network in NHDPlus names
  (`get_hydro_location_worked_example`), and the same in hydroloom names
  (`get_hydro_location_hy_names`). R 1.3.0 renamed an `id` column of `indexes` to `point_id`,
  so an index with hydroloom names, as `index_points_to_lines` returns for an `hy` network,
  stopped with "Names must be unique" (accident, B-3).
- m = 100, a vertex inside the line, and m = 0: the first vertex, that vertex, and the last
  vertex; one aggregate position at the boundary of two flowlines named on either gives the
  same point (`get_hydro_location_vertices`).
- A measure within 0.1 outside the flowline's range: the nearer end
  (`get_hydro_location_tolerance`, `rescale_measures` clamp).
- A repeated vertex, first, inside, or last: a segment of length 0, never interpolated on
  (`get_hydro_location_repeated_vertex`). At m = 100 on a line whose first two vertices repeat,
  R 1.3.0 returned `POINT EMPTY`, from 0/0, and the R of `0bec37d` stopped with
  `measure_range_invalid` from its second `rescale_measures` call (accident, B-3; the third
  finding of the unit 3 diff review, `dev/milestones/M6f/log/run1-unit3.findings.md`).
- A flowline of zero length, all its vertices at one place: that place
  (`get_hydro_location_zero_length`). R 1.3.0 stopped with "missing value where TRUE/FALSE
  needed". No warning: the flowline is a point and the result is exact.
- A multipart flowline: the point along its parts joined in stored order, the segment between
  two parts counted, with the warning `lines_multipart_combined`
  (`get_hydro_location_multipart`, `_multipart_warning`; G-10). The point is wrong where the
  parts do not follow one another downstream, as the measures `index_points_to_lines` returns
  on it are. R 1.3.0 gave the same point with no warning. The warning's fix is to merge the
  parts into one line in flow order, as `sf::st_line_merge()` and `shapely.line_merge` do
  where the parts touch; parts with a gap between them are joined by hand.
- A flowline digitized against flow: its first vertex is downstream, so the point is mirrored
  along it, at (100 − m) of the way up. The function cannot detect it, as
  `index_points_to_lines` cannot.
- A missing `id`, measure read, or flowline measure read: no position for that row, and
  the other rows are unaffected (`get_hydro_location_missing`). R 1.3.0 stopped with "missing
  value where TRUE/FALSE needed" (accident, B-3).
- An `id` not in `flowpath`: stop, `hydro_location_id_unknown` (`get_hydro_location_id_unknown`).
  R 1.3.0 stopped with "missing value where TRUE/FALSE needed".
- A repeated `id` in `flowpath` whose rows agree, as a flownetwork carries: its first row is
  read (`get_hydro_location_id_repeated_equal`). Rows of one named `id` that differ in
  geometry or measures, as casting a multipart flowline to `LINESTRING` gives: stop,
  `hydro_location_id_repeated` (`get_hydro_location_id_repeated`). R 1.3.0 read the first row
  with no warning, a plausible wrong point (accident, B-1, B-3). A repeated `id` no row of
  `indexes` names is not read.
- An index without `aggregate_id_measure`, as `index_points_to_lines` returns on a network
  with no aggregate measures: each position is its `id_measure` on its flowline, 0 at the
  downstream end and 100 at the upstream end (G-9), and `flowpath` needs no aggregate
  measures; on the worked example network without them the points are the worked example's
  (`get_hydro_location_id_measure`). R 1.3.0 failed with "undefined columns selected", and the
  R of M6f run 1 unit 7 stopped with `hydro_location_indexes_columns_missing`; that stop is
  reversed (ROADMAP §4, `get_hydro_location` `id_measure` row; REVIEW_12062026-M6f-run1). An
  index with neither measure: stop, `hydro_location_indexes_columns_missing`
  (`get_hydro_location_indexes_columns_missing`).
- A measure 0.1 or more outside the flowline's range, or a flowline whose range is empty or
  reversed: stop, `hydro_location_measure_outside_range` or
  `hydro_location_measure_range_invalid`, naming the rows of `indexes`
  (`get_hydro_location_outside_range`, `_range_invalid`). R 1.3.0 typed "measure must be
  between from and to" and returned `NaN` coordinates for an empty range.
- An index on a flowline of zero length whose aggregate measures are equal, as
  `add_measures` gives an aggregate feature of zero length and `index_points_to_lines`
  returns `id_measure` 0 on it: stop, `hydro_location_measure_range_invalid`. The inverse of
  the Definition holds only where the from-measure is less than the to-measure. Whether
  NHDPlusV2's zero-length flowlines carry equal `FromMeas` and `ToMeas` is not confirmed.
- No `id` column, no measures, no geometry, or a named flowline that is not a line: stop
  (`get_hydro_location_no_id_column`, `_flowpath_columns_missing`, `_no_geometry`,
  `_geometry_invalid`). R 1.3.0 stopped with typed text, "no applicable method for
  'st_coordinates'", and an internal error.
- The legacy nhdplusTools layout, `id` as the point and `COMID` as the flowline: R reads it
  (`get_hydro_location_legacy_point_id`, R only); Python stops (Preconditions; B-5).
- A geographic CRS: R warns and measures in degrees (`get_hydro_location_geographic`,
  `hydro_location_crs_geographic_degrees`); Python raises (`_geographic_python`,
  `hydro_location_crs_geographic`). No CRS: R warns and reads the coordinates as planar
  (`get_hydro_location_no_crs`, `_no_crs_warning`, `hydro_location_crs_missing_planar`);
  Python raises (`_no_crs_python`, `hydro_location_crs_missing`).
- Zero rows: an empty result (`get_hydro_location_zero_rows`, I-11). R 1.3.0 returned `NULL`;
  a caller could test that with `is.null`, so the change is a named step (ROADMAP §4,
  `get_hydro_location` row; RULES B-3).
- A real network: thirteen points beside New Hope flowlines in EPSG:5070, indexed with
  `index_points_to_lines` on REACHCODE and its NHDPlus `FromMeas` and `ToMeas`, give back
  their projections onto the flowlines (`get_hydro_location_new_hope`).
- One row, one flowline: one point. A duplicated row of `indexes`: two equal points. Missing
  weight, empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no column of `flowpath` read as `id` | `no_id_column` |
| no geometry column on `flowpath` | `hydro_location_geometry_required` |
| `flowpath` without both aggregate measures, where `aggregate_id_measure` is read | `hydro_location_flowpath_columns_missing` |
| `indexes` without `id`, or without both `aggregate_id_measure` and `id_measure` | `hydro_location_indexes_columns_missing` |
| an `id` of `indexes` not in `flowpath` | `hydro_location_id_unknown` |
| a named `id` on rows of `flowpath` that differ | `hydro_location_id_repeated` |
| a named flowline with empty, missing, or non-line geometry | `hydro_location_geometry_invalid` |
| a named flowline's from-measure not less than its to-measure | `hydro_location_measure_range_invalid` |
| a measure 0.1 or more outside its flowline's range | `hydro_location_measure_outside_range` |
| geographic CRS, Python | `hydro_location_crs_geographic` |
| geographic CRS, R warning for this release | `hydro_location_crs_geographic_degrees` |
| no CRS, or no axis unit of length, Python | `hydro_location_crs_missing` |
| no CRS, or no axis unit of length, R warning for this release | `hydro_location_crs_missing_planar` |
| a named flowline of more than one part (warning) | `lines_multipart_combined` |

Eleven of the twelve `hydro_location_` keys were drafted for these conditions (agent-drafted,
for the M6 read; RULES P-4). `hydro_location_crs_missing_planar` was drafted for the R warning
(agent-drafted, M6h run 2 unit 8; RULES P-4). The two measure keys are this function's own, in
place of `rescale_measures`'
`measure_range_invalid` and `measure_outside_range`, whose text tells the caller to pass
`from` and `to`, arguments a caller of this function never passes; their fix names
`flowpath`'s measures and the rows of `indexes`. `no_id_column` and `lines_multipart_combined`
gain `get_hydro_location` in `raised_by`. The fix of `lines_multipart_combined` merges the
parts into one line and says not to cast them to single-part rows, which share one `id` and
one range of measures; the text reads the same for `index_points_to_lines`, where cast parts
are candidates that carry the whole flowline's measures.

## References

- R source: `R/get_hydro_location.R` (`get_hydro_location`, `hydro_location_point`, the
  checks), `R/utils.R` (`rescale_measures`).
- Tests: `tests/testthat/test_get_hydro_location.R` (the hydrogeofetch sample flowlines,
  indexed and located); `tests/testthat/test_get_subpath.R` (a located point equal to the end
  of a `get_subpath` piece).
- hydrogeofetch `R/get_drainage_area_estimates.R`: indexes built from a gage's `COMID`,
  `REACHCODE`, and `REACHCODE_measure` alone, with no `id_measure`, located on NHDPlus
  flowlines read with `frommeas` and `tomeas`; the reason the function reads
  `aggregate_id_measure`.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromMeas` and `ToMeas` on
  NHDFlowline, reachcode measures in percent from 0 at the downstream end; flowlines digitized
  in the direction of flow.
- GEOS `LengthIndexedLine` (`extractPoint`), behind `shapely.line_interpolate_point`.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on
  HY_Features concepts, https://docs.ogc.org/per/25-045.html: §9.1 Three Classes of
  HY_Flowpath (flowline, flowpath, mainstem), the classes `flowpath` may hold.
- Descriptions: `algorithms/index_points_to_lines.md` (its output columns, the digitized
  direction and `id_measure`, the multipart reading, the G-9 boundary rule),
  `algorithms/rescale_measures.md` (the rescaling, its clamp and stops),
  `algorithms/add_measures.md` (where the aggregate measures come from, and a zero-length
  flowline's equal measures).
- SPEC G-4, G-5, G-9, G-10, G-11, G-13, G-14, D-7, D-13, I-1, I-7, I-11, K-1, K-6, A-8, A-9,
  A-10, A-13; RULES B-1, B-3, B-4, B-5.

## Worked example

Fixtures `fixtures/get_hydro_location_worked_example.gpkg` (the network, the flowpath) and
`fixtures/get_hydro_location_worked_example_indexes.gpkg` (the indexes), EPSG:5070,
coordinates in meters, NHDPlus names. Reachcode A is two flowlines, 1 above 2, and B one, 3,
a tributary joining A where 1 ends and 2 begins:

| COMID | REACHCODE | FromMeas | ToMeas | vertices | length |
| --- | --- | --- | --- | --- | --- |
| 1 | A | 50 | 100 | (0, 300), (0, 200), (60, 120) | 200 |
| 2 | A | 0 | 50 | (60, 120), (60, −80) | 200 |
| 3 | B | 0 | 100 | (160, 120), (60, 120) | 100 |

The indexes are `index_points_to_lines(x, points)` for four points, each 10 m from its
flowline, and `get_hydro_location(indexes, x)` returns their projections:

| point_id | point | COMID | REACHCODE_measure | m | d | result |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | (10, 250) | 1 | 87.5 | 75 | 50 | (0, 250) |
| 2 | (38, 166) | 1 | 62.5 | 25 | 150 | (30, 160) |
| 3 | (70, 20) | 2 | 25 | 50 | 100 | (60, 20) |
| 4 | (90, 130) | 3 | 30 | 30 | 70 | (90, 120) |

Point 2: m = 100 · (62.5 − 50) / (100 − 50) = 25 on flowline 1, so d = 200 · 0.75 = 150 m
from (0, 300): past the first segment's 100 m, and 50 m along the second, 100 m long, from
(0, 200) toward (60, 120), which is (30, 160).
