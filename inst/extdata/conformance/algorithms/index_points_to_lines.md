---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# index_points_to_lines

## Signature

R: `index_points_to_lines(x, points, search_radius = NULL, precision = NA, max_matches = 1, ids = NULL, aggregate_ids = NULL)`, with methods for `data.frame` and `hy`.

| argument | type | default |
| --- | --- | --- |
| `x` / `lines` | table of flowlines with a line geometry (sf; Python GeoDataFrame), carrying `id` and, where present, `aggregate_id`, `aggregate_id_from_measure`, `aggregate_id_to_measure` | required |
| `points` | the points to index: POINT geometry (R sf or sfc; Python GeoDataFrame or GeoSeries) | required |
| `search_radius` | number: the distance in meters within which a flowline's vertex must lie for the flowline to be a candidate; R `numeric` or a units value, Python `int` or `float` | R `NULL`, Python `None`: 200 m |
| `precision` | number: the largest spacing in meters of the vertices added to the flowlines for the candidate search; R `numeric`, Python `int` or `float` | R `NA`, Python `None`: no vertices added |
| `max_matches` | whole number of 1 or more: the most flowlines returned for one point | `1` |
| `ids` | one flowline identifier per point, in point order; R vector, Python sequence | R `NULL`, Python `None` |
| `aggregate_ids` | one `aggregate_id` value per point, in point order; R vector, Python sequence | R `NULL`, Python `None` |

Python (ROADMAP §2, phase 3; SPEC A-9): `index_points_to_lines(lines, points, *, search_radius=None, precision=None, max_matches=1, ids=None, aggregate_ids=None)`. The first argument is R's `x`, named for its operand, `lines`, and `points` is the second positional argument, as phase-3 functions are (A-9); the rest are keyword-only. The defaults are R's (A-9): `None` for `search_radius` is 200 m, the only default (G-4), and `None` for `precision` is R's `NA`. Every R argument has work to do in Python, so none is dropped (RULES B-5). R takes `search_radius` as a bare number in meters or as a units value it converts to meters (`index_points_to_lines_worked_example_search_radius_units`, R only); Python takes a bare `int` or `float` in meters (G-2, B-5).

Return: one row per match, these columns in this order.

| column | type | meaning |
| --- | --- | --- |
| `point_id` | identifier: R `integer`, Python `str` | the position of the point in `points`, counted from 1; the caller's point identifiers, such as gage numbers, are joined back by that position: R `points[point_id, ]`, Python `points.iloc[int(point_id) - 1]` (one row per match, so a point with two matches joins twice) |
| `id` | identifier, the type of `id` (I-1, I-2): R `integer` or `character`, Python `str` | the matched flowline |
| `id_measure` | measure, percent, float64 (G-9) | the position along the flowline of the point's projection onto it, 0 at the downstream end and 100 at the upstream end |
| `aggregate_id` | the type of the input `aggregate_id`; Python `str` | the matched flowline's `aggregate_id`; present only when the network carries `aggregate_id` |
| `aggregate_id_measure` | measure, percent, float64, rounded to 4 decimals | the same position along the aggregate flowpath; present only when the network carries `aggregate_id`, `aggregate_id_from_measure`, and `aggregate_id_to_measure` |
| `offset` | length, meters, float64 (G-2) | the distance from the point to its projection onto the flowline |

Rows follow the points in point order, by position and not by `point_id` compared as text, and, for one point, the matches in rank order (Algorithm step 6): both bind, and cases compare under `order: exact`. A point with no candidate has no row; `id_measure` is returned on every call (ROADMAP §2). A table input returns `id` and `aggregate_id` under the caller's column names, and `aggregate_id_measure` as that `aggregate_id` name with `_measure` appended (NHDPlus `COMID`, `REACHCODE`, `REACHCODE_measure`; `index_points_to_lines_aggregate`), in both languages. The result is a plain table: R a `data.frame`; Python a `pd.DataFrame` with a fresh `RangeIndex`. No other column of the network or the points is returned.

Named kernel (K-6, G-6): `project_point_to_line(point_xy, line_xy, line_start)`, in `R/kernel-geom.R` and `hydroloom/_kernels/geom.py`, the same signature in both:

| argument | dtype and shape | meaning |
| --- | --- | --- |
| `point_xy` | float64, (n, 2) | x and y of the point of each of n point-line pairs |
| `line_xy` | float64, (m, 2) | x and y of the vertices of each pair's line, in digitized order, the n lines one after another |
| `line_start` | int64, (n + 1) | offsets into `line_xy`, 0-based: pair i's line is rows `line_start[i]` to `line_start[i + 1] - 1`, and `line_start[n]` is m; R passes `double` and the kernel casts, and the offsets are 0-based in R too |

It returns two float64 arrays of length n, `distance` and `fraction`, in pair order (R a list with those names, Python a tuple in that order). For pair i, with p its point and each segment a to b of its line in digitized order: t = ((p − a) · (b − a)) / |b − a|², 0 where |b − a| = 0, clamped to [0, 1]; the projected point q = a + t (b − a); the squared distance |p − q|². The winning segment is the one with the smallest squared distance, the first in digitized order on an exact tie. `distance` is the square root of that squared distance, and `fraction` is (the summed lengths |b − a| of the segments before the winner + t · |b − a| of the winner) / the summed lengths of all segments: the share of the line's length from its first vertex to q. `fraction` is exactly 0 where q is the line's first vertex and exactly 1 where q is its last vertex, since the boundary rule of Algorithm step 6 reads those two values. A line of zero length, or of one vertex, has `fraction` NaN, from 0/0. The kernel works in CRS units on the original vertices, never the densified ones, and knows nothing of identifiers (K-6). It binds by signature and by these results, not by its order of operations: cases compare `offset` and `id_measure` at the D-13 tolerances.

### Docstring (A-13)

The composed docstring is unit 2's (BACKLOG M6, A-13 row); this description settles what it says. The network argument is `lines` in Python, not R's bare `x` (A-9). `precision` is stated as its rule, each segment split into equal parts no longer than `precision` (Algorithm step 3), with no pointer to `sf::st_segmentize()`; `search_radius` is stated as a distance in meters with a 200 m default and no pointer to RANN `nn2`, since both are R implementation details. The unit of `search_radius` is meters in both languages, so no sentence about converting to the CRS's unit is needed; a units value is an R-only reading, marked "In R,". `point_id` is the position of the point in `points`, counted from 1, in both languages, in place of R's "the row or list element" (an sf row or sfc element). R 1.3.0's roxygen sentences that this change made false are corrected in the R change of this unit (Note 2, nearest node; Note 3, offset units; Note 4, `st_segmentize`; `search_radius`), so the roxygen answers the `st_segmentize`, RANN `nn2`, and unit points now. The roxygen `@returns` keeps 1.3.0's `point_id` sentence, which the change did not make false; a language-neutral draft of it, and of sentences on `offset` and row order, waits for the maintainer in BACKLOG (Any time), and unit 2 composes from this description.

## Preconditions

The network goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions. The function reads `id`, the geometry column whatever its name (G-14), and, where present, `aggregate_id`, `aggregate_id_from_measure`, and `aggregate_id_to_measure` (NHDPlus `REACHCODE`, `FromMeas`, `ToMeas`). The two measures must be measured along the `aggregate_id` the function reads: NHDPlus `FromMeas` and `ToMeas` are reachcode measures (NHDPlus V2 User Guide), and `mainstemid_from_measure` and `mainstemid_to_measure` are mainstem measures. The function cannot check this; a table carrying `mainstemid` with `FromMeas` and `ToMeas` returns reach percents under `mainstemid_measure`. Where a table carries both `reachcode` and `mainstemid`, `hy()` (R) and `as_hy` (Python) give `aggregate_id` to `mainstemid`, whichever column comes first, with the warning `name_alias_duplicate`, and `REACHCODE` keeps its name and is not read (`algorithms/align_names.md`, Algorithm step 5); drop or rename the column that should not be read. It needs no topology: the pattern is `any`, with `geom` for the geometry, and the `hy_capabilities` code table already holds that row (`index_points_to_lines = none("any", "geom")`, `algorithms/hy_capabilities.md`). It reads none of the 3DHP fields `uplevelpath`, `arbolatesum`, `terminalpath`, or `terminalflag` (BACKLOG M6, 3DHP aliases row). What is raised, each in both languages unless marked; which comes first on an input with two of these problems does not bind:

- No column read as `id`: stop with `no_id_column` (R's `hy()` warns first), a representation error.
- No geometry column on the network (R: not an `sf` object; Python: not a GeoDataFrame with an active geometry column): stop with `index_lines_geometry_required`, a representation error.
- A flowline whose geometry is empty or missing, or not `LINESTRING` or `MULTILINESTRING`: stop with `index_lines_geometry_invalid`, naming the flowlines by `id` in input row order (G-10, G-13).
- `points` that is not point geometry, or holds a feature that is empty or not `POINT`: stop with `points_geometry_invalid`, naming the features by position counted from 1 (G-10, G-13).
- `search_radius` given and not one number greater than 0: stop with `search_radius_invalid`. Python refuses a `bool` and anything other than an `int` or `float`; R a value that is not numeric (a units value is numeric), is missing, or has length other than one.
- `precision` given and not one number greater than 0: stop with `precision_invalid`. R's `NA` and Python's `None` mean no added vertices; NaN stops (`index_points_to_lines_precision_nan`).
- `max_matches` not one whole number of 1 or more: stop with `max_matches_invalid`. Python accepts an `int`, or a `float` with no fractional part, and refuses a `bool`.
- `ids` and `aggregate_ids` both given: stop with `aggregate_ids_with_ids`.
- `aggregate_ids` given and the network has no `aggregate_id`: stop with `aggregate_id_required`; not one value per point: `aggregate_ids_length`; a missing value: `aggregate_ids_missing`, naming the points by position counted from 1.
- `ids` given and not one value per point: stop with `index_ids_length`; a value missing or not an `id` of the network, compared as text (I-1): `index_ids_unknown`, naming those values.
- The coordinate reference system (G-4, G-5), read from the points on entry:
  - the points and the network in different CRSs: the network is transformed to the points' CRS, with the warning `lines_crs_transformed` (`index_points_to_lines_new_hope_crs_differs_warning`).
  - projected, or neither projected nor geographic with an axis unit of length: `search_radius` and `precision` are converted from meters to that unit, and `offset` back to meters, by the CRS's exact factor m, the meters in one CRS unit (G-2, G-4): EPSG:5070 as given; EPSG:2264 (US survey feet) m = 1200/3937.
  - geographic: Python raises `points_crs_geographic` (`CRSError`), naming the CRS. R warns `points_crs_geographic_degrees` and, for this minor release, reads `search_radius` in degrees with the 0.01 degree default (a units value converted to degrees where it is an angle, otherwise read as its number, as 1.3.0 did), densifies for `precision` with `sf::st_segmentize()` in meters, ranks candidates on their unrounded distance, and returns `offset` in degrees; a later release raises (ROADMAP §4, G-4 row). Two keys, since the two languages raise different conditions (RULES P-3). With `precision` given, R gives no `precision_exceeds_search_radius` warning here, since the two are in different units, and no other warning: 1.3.0's typed warning that a `search_radius` over 1 is large for lat/lon input is dropped, since `points_crs_geographic_degrees` warns on every geographic call and its text had no catalog key (A-10).
  - none, or one with no axis unit of length (such as the undefined Cartesian CRS GDAL gives a GeoPackage layer written without one): Python raises `index_crs_missing` (`CRSError`) when either the points or the network has none. R raises `index_crs_missing` when one has no CRS, or one with no axis unit of length, and the other has one with a unit of length, and when one has no CRS at all and the other has one. When neither has one, R warns `index_crs_missing_meters` and, for this minor release, reads the coordinates of both as meters and ranks candidates on their unrounded distance, as 1.3.0 did; a later release raises `index_crs_missing` (ROADMAP §4, the no-CRS row; REVIEW_12052026-M6d-run1 item 1; RULES B-5; `index_points_to_lines_no_crs`, `_no_crs_warning`, `_no_crs_lonlat`). Edge cases say what R does with a CRS that has no axis unit of length.
- `precision` greater than `search_radius`, both in meters: the warning `precision_exceeds_search_radius` (G-8), and the call goes on.

In both languages the text of every stop and warning comes from `remedies.json` by key (A-10).

## Definition

Roxygen: given an sf point geometry column, return id, aggregate_id (e.g. reachcode), and aggregate id measure for each point.

Each flowline is a line digitized in the direction of flow, so its first vertex is upstream and its last downstream; a measure is 100 at the first vertex and 0 at the last (G-9). Write p for a point and d(p, j) for the distance in meters from p to the nearest point of flowline j, the point's projection onto j, on the plane of the CRS, x and y only. A flowline j is a candidate for p when some vertex of j, after vertices are added for `precision` where it is given, lies within `search_radius` of p. Each candidate is ranked by d(p, j) rounded to `tie_tol` (1 m, D-10), and candidates of equal rank by identifier byte order (D-1), except at a vertex where one candidate ends and another starts: when p's projections onto both are that vertex, the lower flowline, at measure 100, comes first (G-9). p is indexed to the first `max_matches` of them, or, with `ids`, to its named flowline alone where that flowline is a candidate, or, with `aggregate_ids`, to the first `max_matches` of the candidates that carry its `aggregate_id`. For each match, `offset` is d(p, j), `id_measure` is 100 minus 100 times the share of the line's length from its first vertex to the projection, and `aggregate_id_measure` interpolates that measure between the flowline's `aggregate_id_from_measure` and `aggregate_id_to_measure`.

The vertices bound recall, not the answer: the flowline chosen, `offset`, and `id_measure` come from the projection onto the original line, so a nearer vertex on one flowline does not beat a nearer line on another (`index_points_to_lines_projection`, G-7), and `precision` changes which flowlines are candidates but never `offset` or `id_measure` (G-8). A point on a flowline whose vertices are all farther than `search_radius` from it has no candidate unless `precision` adds one; `search_radius` at least `precision` finds every flowline within about `search_radius`. The indexes depend on the geometry, the points, and the arguments, not on row order, and not on the projected CRS beyond the distances and positions it gives: on New Hope the EPSG:2264 case picks the flowlines of the EPSG:5070 case, with offsets within 1 m and measures within 2 m along the flowline, since EPSG:5070, an Albers equal-area projection, scales distances differently by direction (`tests/testthat/test_index.R`).

An index is a position, not a judgment that the flowline is the right one hydrologically: a point near a confluence is near two rivers, and the nearest is not always the one the point measures. `ids` and `aggregate_ids` constrain the search where the flowline or the aggregate flowpath is known, and `disambiguate_indexes` chooses among `max_matches` candidates by an attribute.

## Algorithm

1. Route. R: the `data.frame` method calls `hy(x)`, dispatches, and restores the caller's names; the `hy` method runs the checks and the body. Python: `as_hy`, then the checks and the body for any pattern.
2. Checks, as Preconditions state; the network transformed to the points' CRS where they differ; the factor m. The search radius in CRS units is `search_radius` / m (default 200 m), and the densifying step is `precision` / m.
3. Vertices for the search. Each flowline's vertices in digitized order, x and y; a `MULTILINESTRING` read as one line through its parts in stored order, the parts' coordinates one after another, with the warning `lines_multipart_combined` naming the flowlines of more than one part (G-10); a single-part `MULTILINESTRING` is its `LINESTRING` and does not warn. Where `precision` is given, each segment a to b of length L (CRS units) is split into k = max(1, ceil(L / step)) equal parts, adding the vertices a + (b − a) j / k for j = 1 to k − 1; the original vertices stay (G-8).
4. Candidates: for each point, every flowline with a search vertex at a distance from the point no greater than the search radius, the boundary included, each flowline once. A kd-tree (R RANN `nn2`, Python `scipy.spatial.KDTree`) or any other search may find them, provided it returns every vertex within the radius. With `ids`, keep the pair only where the flowline's `id` equals the point's `ids` value as text; with `aggregate_ids`, only where the flowline's `aggregate_id` equals the point's value as text.
5. Projection: `project_point_to_line` over the pairs, each with its flowline's original vertices from step 3 (the parts of a multipart flowline joined), giving distance and fraction. `offset` = distance · m, in float64.
6. Selection: for each point, rank each pair by r = round(`offset` / `tie_tol`), halves to even (R `round()`, numpy `np.round`), and order the point's pairs by r, then by identifier byte order: identifiers compared as text in code-point order, an integer `id` as its decimal string, so `10` comes before `9` (D-1, D-10). Boundary rule (G-9, binding): where two pairs of one point have the same r, the projection onto one is its flowline's last vertex (`fraction` 1, `id_measure` 0), the projection onto the other is its flowline's first vertex (`fraction` 0, `id_measure` 100), and the two vertices have equal coordinates, the outlet pair is ordered immediately after that inlet pair, after the first of them in byte order where several flowlines start there; every other pair keeps its place. At a confluence the point goes on the lower flowline at `id_measure` 100, as G-9 places a position exactly on a flowline boundary. Keep the first `max_matches`; with `ids`, the one pair left. R on a geographic CRS ranks on the unrounded distance in degrees, and with no CRS on the unrounded distance in coordinate units (Preconditions).
7. Measures: `id_measure` = 100 − 100 · fraction; where fraction is NaN (a zero-length flowline), `id_measure` is 0 and the warning `line_zero_length` names those flowlines, each once, in result row order (S-6, ROADMAP §4). Where the network carries `aggregate_id` and both aggregate measures, `aggregate_id_measure` = round(from + (to − from) · (`id_measure` / 100), 4), rounded as R `round(x, 4)` and numpy `np.round(x, 4)` do; the two can differ in the last kept digit where x · 10⁴ lies within rounding error of a half, and no case has such a value.
8. Return the rows, points in point order and each point's matches in the order of step 6, with `id` and `aggregate_id` under the caller's names for a table input.

Binding: the candidate rule of step 4 with its `<=` and the vertices of step 3, the densifying rule, the kernel's results and its first-segment tie rule, the rank with halves to even, the byte-order tie rule and the boundary rule of step 6, `max_matches` and the `ids` and `aggregate_ids` filters, the measure formulas with the zero-length value, the units of step 2, and the row order of step 8. Step order otherwise does not bind beyond Preconditions. `tie_tol` is the D-10 constant, 1 m, not an argument. The kd-tree yields candidates only and decides nothing (D-10). Below the kernel boundary (K-1, K-5) is the projection; the candidate search, densifying, and ranking are language-local. No CSR index is built (K-2, K-3); `line_start` is an offset array over pairs.

## Postconditions

- Every `point_id` is a position of `points`, counted from 1; the rows are in point order, by position (non-decreasing `point_id` read as an integer, not as text, in which `10` sorts before `9`). For a network whose `id` values are unique, no (`point_id`, `id`) pair repeats.
- A point has at most `max_matches` rows, and at most one with `ids`.
- With `ids`, every row's `id` is the point's `ids` value; with `aggregate_ids`, every row's flowline carries the point's `aggregate_id`.
- For every row, in a projected CRS with an axis unit of length: `offset` is at least 0 and equals, within floating-point rounding, the planar distance in meters from the point to the nearest point of the flowline's line, and is at most `search_radius` in meters, since a candidate has a search vertex within the radius and every search vertex lies on the line. R reads degrees on a geographic CRS and meters with no CRS (Preconditions).
- `id_measure` is in [0, 100]; it is 0 for a zero-length flowline.
- For a network whose `id` values are unique, within one point, the rows are in the order of Algorithm step 6: increasing round(`offset` / `tie_tol`), and rows of equal rank in identifier byte order of `id`, except that a row at its flowline's outlet follows the row whose flowline starts at that vertex (the boundary rule, G-9). R on a geographic CRS, or with no CRS, ranks on the unrounded distance, so there the rows are in non-decreasing `offset` (Preconditions, `index_points_to_lines_geographic`, `_no_crs_lonlat`).
- For a point with a row, no candidate flowline left out by `max_matches` comes before the last kept row in that order.
- `aggregate_id_measure`, where present, lies between the flowline's `aggregate_id_from_measure` and `aggregate_id_to_measure`, to 4 decimals.
- `precision` never changes `offset` or `id_measure` of a (`point_id`, `id`) pair present both with and without it.
- Zero points return zero rows with every column, typed (I-11).

## Complexity

For V search vertices (after densifying), P points, and K point-vertex hits within the radius: building the tree is O(V log V), the queries O(P log V + K), and the kernel O(Σ vertices of each pair's flowline). R grows the neighbor count of each `nn2` query until no point's last neighbor is within the radius, so a dense cluster of vertices costs O(P k) memory for the largest k reached. Densifying adds O(total length / step) vertices; with a small `precision` on a large network that term dominates.

## Edge cases

- A point between two flowlines, and a point beyond `search_radius` of every flowline, which has no row (`index_points_to_lines_worked_example`); the same with `max_matches = 2`, both flowlines in rank order (`_worked_example_max_matches`); with `ids`, each point on its named flowline, the farther one, and no row where the named flowline is not a candidate (`_worked_example_ids`).
- An exact tie at 50 m, from integer coordinates, where row order and byte order disagree: byte order wins; a near tie at 5 m and 5.4 m, the same rank, where the farther flowline wins on byte order; 5 m and 6 m, different ranks (`index_points_to_lines_ties`, `_ties_max_matches` with both orders asserted; D-10, G-7). The near tie is the cost of D-10: within a meter, identifier order decides, not distance.
- A point whose nearest densified vertex is on one flowline and whose projection is nearer another: the projection wins (`index_points_to_lines_projection`, G-7); without `precision` the long segment has no vertex within the radius and the other flowline is the only candidate (`_projection_no_precision`, G-8). `precision` greater than `search_radius` warns (`_precision_warning`).
- A point near a confluence is near the receiving river above and below the junction and the tributary. A point whose projections onto the flowline ending at the junction and the one starting there are both the junction vertex ranks them equally, and the boundary rule puts the lower flowline first, at measure 100, as G-9 places a position exactly on a flowline boundary and a confluence hydro location; the flowlines ending there follow at measure 0, in byte order. `index_points_to_lines_aggregate` has a point 10 m from the confluence vertex on all three flowlines, placed on the lower one at 100, and `_aggregate_max_matches` gives the order of all three, where byte order alone would put the upper flowline first; its first point is nearer the tributary than the lower flowline's interior, and `aggregate_ids` puts it on its reachcode (`_aggregate_ids`).
- A point just below a divergence, where the main and minor channels start at one vertex, is a near or exact tie between the two, and byte order, not `divergence`, decides which channel it is indexed to (`index_points_to_lines_divergence`, an exact tie at 7.07 m that goes to the minor channel 2). The function does not read `divergence`; `disambiguate_indexes` chooses the main path among `max_matches` candidates by an attribute, and `ids` or `aggregate_ids` constrain the search where the channel is known.
- A zero-length flowline: `id_measure` 0 with the warning `line_zero_length` (`index_points_to_lines_zero_length`, `_zero_length_warning`; S-6). Zero-length and sub-meter flowlines occur in NHDPlus-lineage data. A line of one vertex is read the same way.
- A multipart flowline is read as one line through its parts in stored order, with a warning; its measures are wrong where the parts do not follow one another downstream (`index_points_to_lines_multipart`, `_multipart_warning`; G-10).
- A flowline digitized against flow gives measures reversed: 100 at its downstream end. The function cannot detect it.
- One flowline: each point within the radius is indexed to it. No flowline within the radius: no rows for that point. Zero points: zero rows (`index_points_to_lines_zero_points`, I-11).
- A repeated `id` (two rows, one `id`, as in merged NHDPlusHR and 3DHP extracts) is outside the Postconditions on (`point_id`, `id`) pairs and on rank order: each row is a candidate, both can be returned for one point, and their order between themselves is not bound. The function does not check for repeated `id`.
- A point exactly on a vertex: `offset` 0 and the vertex's measure.
- Z and M values are not read.
- The network in another CRS than the points: transformed, with a warning (`_new_hope_crs_differs_warning`); the rows are those of the state-plane case up to the transform's rounding, which differs between PROJ builds, so no layer compares them. A real network in EPSG:5070 and in EPSG:2264, the same flowlines (`index_points_to_lines_new_hope`, `_new_hope_state_plane`; G-4, ROADMAP M6).
- A geographic CRS: R warns and reads degrees (`index_points_to_lines_geographic`); Python raises (`_geographic_python`). No CRS on either: R warns and reads meters (`_no_crs`, `_no_crs_warning`); Python raises (`_no_crs_python`). On longitude and latitude with no CRS a unit is a degree, so a rank rounded to `tie_tol` would tie every candidate within half a degree, about 50 km, and leave the choice to identifier order; R ranks on the unrounded distance there, as on a geographic CRS, as 1.3.0 chose the nearest vertex, so a point goes on the nearest flowline (`_no_crs_lonlat`).
- A CRS that exists but has no axis unit of length, such as GDAL's "Undefined Cartesian SRS with unknown unit": in R, on both the points and the network, R warns `index_crs_missing_meters` and reads the coordinates as meters, as with no CRS (the `_no_crs` fixtures read back with that CRS); on one of them, with a CRS that has a unit of length on the other, R stops with `index_crs_missing` before any transformation, as Python does in both.
- `search_radius = Inf` passes the check, which asks for one number greater than 0; R then stops inside RANN `nn2` with an internal error ("NA/NaN/Inf in foreign function call"). No case binds it.
- A `precision` far smaller than the segments adds about total length / `precision` vertices with no limit or stop: 0.001 m on the worked example's 200 m of flowline adds 200 000 vertices and takes about 3 seconds in R. The Complexity section gives the cost.
- Points stored as `MULTIPOINT`, even of one point each, stop with `points_geometry_invalid`, naming every position (`index_points_to_lines_points_multipoint`); a GeoPackage layer written from a mix of `POINT` and `MULTIPOINT` reads back as `MULTIPOINT`. Cast them to `POINT` first.
- `search_radius` negative or text, `precision` negative or NaN, `max_matches` 0 or 1.5: stop (`_search_radius_negative`, `_search_radius_text`, `_precision_negative`, `_precision_nan`, `_max_matches_zero`, `_max_matches_fraction`). R 1.3.0 returned zero rows for a negative `search_radius` and for `max_matches = 0`.
- `ids` of the wrong length or naming a flowline not in the network; `aggregate_ids` with `ids`, of the wrong length, with a missing value, or on a network with no `aggregate_id`: stop (`_ids_length`, `_ids_unknown`, `_aggregate_ids_with_ids`, `_aggregate_ids_length`, `_aggregate_ids_missing`, `_aggregate_id_required`).
- Flowlines that are points, a flowline with empty geometry, no geometry column, no `id`, and points that are lines: stop (`_lines_not_lines`, `_lines_empty_geometry`, `_lines_no_geometry`, `_no_id`, `_points_not_points`).

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no column read as `id` | `no_id_column` |
| no geometry column on the network | `index_lines_geometry_required` |
| a flowline with empty, missing, or non-line geometry | `index_lines_geometry_invalid` |
| points not POINT geometry, or empty | `points_geometry_invalid` |
| `search_radius` not one number greater than 0 | `search_radius_invalid` |
| `precision` not one number greater than 0 | `precision_invalid` |
| `max_matches` not one whole number of 1 or more | `max_matches_invalid` |
| `ids` and `aggregate_ids` both given | `aggregate_ids_with_ids` |
| `aggregate_ids` on a network with no `aggregate_id` | `aggregate_id_required` |
| `aggregate_ids` not one per point | `aggregate_ids_length` |
| `aggregate_ids` with a missing value | `aggregate_ids_missing` |
| `ids` not one per point | `index_ids_length` |
| `ids` naming a flowline not in the network | `index_ids_unknown` |
| geographic CRS on the points, Python | `points_crs_geographic` |
| geographic CRS on the points, R warning for this release | `points_crs_geographic_degrees` |
| no CRS with a unit of length (Python on either; R on one of the two) | `index_crs_missing` |
| no CRS with a unit of length on both, R warning for this release | `index_crs_missing_meters` |
| network and points in different CRSs (warning) | `lines_crs_transformed` |
| `precision` greater than `search_radius` (warning) | `precision_exceeds_search_radius` |
| a point indexed to a zero-length flowline (warning) | `line_zero_length` |
| a flowline of more than one part (warning) | `lines_multipart_combined` |

Every key but `no_id_column` was drafted for these conditions (agent-drafted, for the M6 read, and `index_crs_missing_meters` in M6h run 2 unit 8; RULES P-4). `no_id_column` gains `index_points_to_lines` in `raised_by`, its text reused. The geographic and no-CRS keys are new, not `make_attribute_topology`'s, because the point-side texts name `search_radius` and the points.

## References

- R source: `R/index_points_to_lines.R` (`index_points_to_lines` and methods, `point_to_line_index`, `candidate_pairs`, `densify_vertices`, the checks, `rename_indexed`), `R/kernel-geom.R` (`project_point_to_line`).
- Tests: `tests/testthat/test_index.R` (the NHDPlusV2 sample, the multipart reprex, the kernel, and the state-plane equivalence on New Hope), `tests/testthat/test_get_hydro_location.R`.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromMeas` and `ToMeas`, the reachcode measures at the downstream and upstream ends of each flowline, from 0 at the downstream end of the reachcode to 100 at its upstream end; flowlines are digitized in the direction of flow.
- USGS, USGS hydrofabric data theme, Linked Hydrologic Locations (https://water.usgs.gov/themes/hydrofabric/): monitoring stations and prediction points attached to the fabric, a gage linked to a flowline so its observations are associated with the upstream contributing area; the role `point_id` carries (`hy_vocab.json`, `HY_HydroLocation`).
- Blodgett (ed.), 2026, OGC 25-045, Logical data model for hydrographic data based on HY_Features concepts (https://docs.ogc.org/per/25-045.html): the hydrolocation model behind `point_id`'s `HY_HydroLocation` role and the flowline, flowpath, and mainstem classes the measures refer to.
- Article: `vignettes/articles/indexing.Rmd` (the gage comparisons, counts rewritten under G-6 in this change).
- Descriptions: `algorithms/hy_capabilities.md` (the code-table row, `any` with `geom`), `algorithms/make_attribute_topology.md` (the D-10 rank on endpoint distances).
- SPEC D-1, D-10, G-2, G-4, G-5, G-6, G-7, G-8, G-9, G-10, G-13, G-14, I-1, I-2, I-11, K-1, K-2, K-5, K-6, A-9, A-10, A-13, S-6; RULES B-1, B-2, B-3, B-5, P-3.

## Worked example

Fixtures `fixtures/index_points_to_lines_worked_example.gpkg` (the network) and `fixtures/index_points_to_lines_worked_example_points.gpkg` (the points), EPSG:5070, coordinates in meters, with the rows `index_points_to_lines(x, points)` returns at the default 200 m:

| id | first vertex | last vertex |
| --- | --- | --- |
| 9 | (100, 100) | (100, 0) |
| 10 | (0, 100) | (0, 0) |

| point | location |
| --- | --- |
| 1 | (10, 25) |
| 2 | (60, 50) |
| 3 | (1000, 1000) |

| point_id | id | id_measure | offset |
| --- | --- | --- | --- |
| 1 | 10 | 25 | 10 |
| 2 | 9 | 50 | 40 |

Point 1 projects onto 10 at (0, 25), 10 m away and 75 m along its 100 m from (0, 100), so `id_measure` is 100 − 75 = 25. Point 2 is 40 m from 9 and 60 m from 10, ranks 40 and 60, so 9. Point 3 is more than 200 m from every vertex and has no row. With `max_matches = 2` the rows are 1-10 (10 m), 1-9 (90 m), 2-9 (40 m), 2-10 (60 m). R 1.3.0 snapped to the nearest vertex: 10 at measure 0 and offset 26.9 for point 1, and 9 at measure 100 and offset 64.0 for point 2.
