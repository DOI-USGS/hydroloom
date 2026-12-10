---
requires:
  pattern: [none]
  columns: []
  via: {}
---

# index_points_to_waterbodies

## Signature

R: `index_points_to_waterbodies(waterbodies, points, flines = NULL, search_radius = NULL)`.

| argument | type | default |
| --- | --- | --- |
| `waterbodies` | table of waterbody polygons (sf; Python GeoDataFrame), carrying the waterbody identifier as `wbid` or under one of its waterbody aliases: NHDPlus NHDWaterbody `COMID`, NHDPlusHR NHDWaterbody `Permanent_Identifier`, 3DHP waterbody `id3dhp` (`hy_vocab.json` `waterbody_aliases`) | required |
| `points` | the points to index: POINT geometry (R sf or sfc; Python GeoDataFrame or GeoSeries) | required |
| `flines` | table of flowlines carrying `id`, `wbid`, and `topo_sort` under hydroloom names or their aliases (NHDPlus `COMID`, `WBAreaComI`, `Hydroseq`); its geometry, if any, is not read; R data.frame or sf, Python DataFrame or GeoDataFrame | R `NULL`, Python `None`: no outlet column |
| `search_radius` | number: the distance in meters within which a waterbody's boundary must lie for the waterbody to be the point's nearest; R `numeric` or a units value, Python `int` or `float` | R `NULL`, Python `None`: 200 m |

Python (ROADMAP §2, phase 3; SPEC A-9): `index_points_to_waterbodies(waterbodies, points, flines=None, *, search_radius=None)`. `waterbodies` is R's first argument and already the operand noun (A-9); `points` and `flines` are data and stay positional, as R has them; `search_radius` is keyword-only. The defaults are R's (A-9): `None` for `search_radius` is 200 m, the only default (G-4). R takes `search_radius` as a bare number in meters or as a units value it converts to meters (`index_points_to_waterbodies_search_radius_units`, R only); Python takes a bare `int` or `float` in meters (G-2, B-5), as `index_points_to_lines` does (`algorithms/index_points_to_lines.md`, Signature).

Return: one row per point, in point order, these columns in this order.

| column | type | meaning |
| --- | --- | --- |
| `near_wbid` | identifier: R the type of the waterbody identifier after I-2 ingest (`integer` where every value is a whole number within 32 bits, otherwise `character`), Python `str` (I-2, B-5) | the waterbody whose boundary is nearest the point, within `search_radius`; missing where no boundary is within it |
| `near_wb_dist` | length, meters, float64 (G-2) | the distance from the point to the nearest point of that waterbody's boundary; missing (R `NA`, Python NaN) where `near_wbid` is missing |
| `in_wbid` | identifier, as `near_wbid` | the waterbody the point lies in, its boundary included; missing where it lies in none |
| `wb_outlet_id` | identifier: R the type of `flines`' `id` after `hy()` (I-2), Python `str` | only when `flines` is given: the outlet flowline of the point's waterbody, `in_wbid` where present and otherwise `near_wbid`; missing where the point has neither or no flowline carries that `wbid` |

The columns carry these names in both languages whatever the waterbodies' identifier column is called (`index_points_to_waterbodies_comid`, `_3dhp`); R 1.3.0 named them `near_wb_COMID`, `in_wb_COMID`, and `outlet_fline_COMID` for waterbodies with `COMID` (ROADMAP §4). A missing identifier is R `NA` of the column's type and Python `None`. The rows carry no point identifier: row i is the point at position i of `points`, counted from 1, so the caller joins the result back by position (R `cbind(points, result)`, Python `points.reset_index(drop=True).join(result)`). The row order binds and cases compare under `order: exact`. The result is a plain table: R a `data.frame`, with or without `flines`; Python a `pd.DataFrame` with a fresh `RangeIndex`. No other column of the waterbodies, the points, or the flowlines is returned.

Named kernel (K-6, G-6): `near_wb_dist` is the `distance` result of `project_point_to_line(point_xy, line_xy, line_start)`, with the signature and results `algorithms/index_points_to_lines.md` gives (Signature), applied to each ring of the waterbody's boundary as a line; `fraction` is not read.

### Docstring (A-13)

The composed docstring is unit 4's; this description settles what it says. `search_radius` is stated as a distance in meters with a 200 m default, as for `index_points_to_lines`, and `near_wb_dist` as a distance in meters; a units value is an R-only reading, marked "In R,". The column names are the hydroloom names in both languages. R 1.3.0's roxygen sentences that this change made false are corrected in the R change of this unit (`search_radius` "units class ... in units of provided projection", "Distance is in units of provided projection", and "Column names use COMID when input contains a COMID attribute", false once the waterbodies are aligned, removed in M6f run 1 unit 2); the other sentences, the `flines` "sf data.frame ... of type LINESTRING" among them, which the change did not make false, wait for the maintainer in BACKLOG (Any time).

## Preconditions

The waterbodies are not a network and do not go through `hy()` (R) or `as_hy` (Python). They are aligned by the vocabulary's waterbody alias map (`hy_vocab.json` `waterbody_aliases`; RULES B-4), not the flowline one: the identifier is the column whose name, lowercased, is `wbid` or one of its waterbody aliases (`comid`, `permanent_identifier`, `id3dhp`), so `COMID` on the waterbodies is `wbid`, where on `flines` it is `id`. The identifier is ingested under I-2 as `hy()` and `as_hy` ingest one, R `integer` where every value is a whole number within 32 bits and otherwise `character`, Python `str`, with their stops on a number with a fractional part or an infinite one (`identifier_not_whole`, `identifier_not_finite`). The function reads that column and the geometry column whatever its name (G-14), and no other column of the waterbodies. It reads no network, so the pattern is `none` and the `hy_capabilities` code table has no row for it (`algorithms/hy_capabilities.md`). `flines`, when given, goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions, and the function reads `id`, `wbid`, and `topo_sort` from it and nothing else. It reads none of the 3DHP fields `uplevelpath`, `arbolatesum`, `terminalpath`, or `terminalflag` (BACKLOG M6, 3DHP aliases row). What is raised, each in both languages unless marked; which comes first on an input with two of these problems does not bind:

- No geometry column on the waterbodies (R: not an `sf` object; Python: not a GeoDataFrame with an active geometry column): stop with `waterbodies_geometry_required`, a representation error.
- No column of the waterbodies named `wbid` or a waterbody alias of it: stop with `waterbodies_wbid_required`. More than one, as `wbid` beside `COMID`: stop with `waterbodies_wbid_conflict`, naming the columns as the input names them, in column order, since name alignment stops on two columns for one name rather than choose one (B-1, B-4). A missing value in the identifier: `waterbodies_wbid_missing`, naming the waterbodies by position counted from 1, since the identifier is the problem (RULES B-2).
- A waterbody whose geometry is empty or missing, or not `POLYGON` or `MULTIPOLYGON`: stop with `waterbodies_geometry_invalid`, naming the waterbodies by identifier in input row order (G-10, G-13).
- A `MULTIPOLYGON` of more than one part: stop with `waterbodies_multipart`, naming the waterbodies by identifier in input row order (ROADMAP §2). A `MULTIPOLYGON` of one part is read as its `POLYGON`, as NHDPlus NHDWaterbody stores every waterbody.
- `points` that is not point geometry, or holds a feature that is empty or not `POINT`: stop with `waterbodies_points_invalid`, naming the features by position counted from 1 (G-10, G-13).
- `search_radius` given and not one number greater than 0: stop with `waterbodies_search_radius_invalid`. Python refuses a `bool` and anything other than an `int` or `float`; R a value that is not numeric (a units value is numeric), is missing, or has length other than one.
- `flines` given and lacking any of `id`, `wbid`, and `topo_sort` after `hy()` or `as_hy`: stop with `waterbodies_flines_columns_missing`, naming the missing columns. R's `hy()` warns first where there is no `id`.
- A flowline of `flines` that carries the `wbid` of a waterbody some point reaches (its `in_wbid`, or its `near_wbid` where it has no `in_wbid`) and has no `topo_sort`: stop with `waterbodies_outlet_topo_sort_missing`, naming those flowlines by `id` in input row order, since the outlet is the lowest `topo_sort` and a missing one cannot be ranked (RULES B-1). R 1.3.0 returned the flowline with the missing value.
- The coordinate reference system (G-4, G-5), read from the points on entry, as `algorithms/index_points_to_lines.md` reads it (Preconditions), with the waterbodies in place of the flowlines:
  - the points and the waterbodies in different CRSs: the waterbodies are transformed to the points' CRS, with the warning `waterbodies_crs_transformed` (`index_points_to_waterbodies_crs_differs_warning`). R 1.3.0 transformed the points to the waterbodies' CRS (G-5).
  - projected, or neither projected nor geographic with an axis unit of length: `search_radius` is converted from meters to that unit, and `near_wb_dist` back to meters, by the CRS's exact factor m, the meters in one CRS unit (G-2, G-4): EPSG:5070 as given; EPSG:2264 (US survey feet) m = 1200/3937 (`index_points_to_waterbodies_state_plane`).
  - geographic: Python raises `waterbodies_crs_geographic` (`CRSError`), naming the CRS. R warns `waterbodies_crs_geographic_degrees` and, for this minor release, reads `search_radius` in degrees with the 0.01 degree default (a units value converted to degrees where it is an angle, otherwise read as its number), ranks the nearest waterbody on its unrounded distance, and returns `near_wb_dist` in degrees, as `index_points_to_lines` does in R; a later release raises (ROADMAP §4, G-4 row). Two keys, since the two languages raise different conditions (RULES P-3).
  - none, or one with no axis unit of length: Python raises `waterbodies_crs_missing` (`CRSError`) when either the points or the waterbodies has none. R raises `waterbodies_crs_missing` when one has no CRS, or one with no axis unit of length, and the other has one with a unit of length, and when one has no CRS at all and the other has one. When neither has one, R warns `waterbodies_crs_missing_meters` and, for this minor release, reads the coordinates of both as meters and ranks the nearest waterbody on its unrounded distance; a later release raises `waterbodies_crs_missing` (ROADMAP §4, the no-CRS row; REVIEW_12052026-M6d-run1 item 1; RULES B-5; `index_points_to_waterbodies_no_crs`, `_no_crs_warning`, `_no_crs_lonlat`). R 1.3.0 raised an internal error on both.
- `flines` has no CRS requirement: its geometry is not read.

In both languages the text of every stop and warning comes from `remedies.json` by key (A-10).

## Definition

Roxygen: given an sf point geometry column, return waterbody id, and id of dominant artificial path.

Write p for a point, B(w) for the boundary of waterbody w, its outer ring and the rings of its islands, and d(p, w) for the distance from p to the nearest point of B(w), on the plane of the CRS, x and y only, in meters. p is in w when p lies in the interior of w's polygon or on B(w); a point in an island's hole is not in w. `in_wbid` is the waterbody p is in, the first in identifier byte order where p is in more than one (on a boundary two waterbodies share, or where polygons overlap; D-1). `near_wbid` is the waterbody with the smallest d(p, w) among those with d(p, w) no greater than `search_radius`, ranked by d(p, w) rounded to `tie_tol` (1 m, D-10) and then by identifier byte order (D-1), and `near_wb_dist` is its d(p, w). A point in a waterbody is near it too, at the distance to its shoreline, and its `near_wbid` can be another waterbody whose boundary is as near or nearer. With `flines`, the point's waterbody is `in_wbid` where it has one and `near_wbid` otherwise, and `wb_outlet_id` is the flowline with the lowest `topo_sort` among the flowlines whose `wbid` is that waterbody's identifier, compared as text (I-1), the first in identifier byte order where two share the lowest (D-1).

`near_wb_dist` is the distance to the shoreline, as the indexing article reads it ("the nearest shoreline within `search_radius`") and as the roxygen's "how far to search for a waterbody boundary" does: the point's projection onto the boundary, G-6's kernel on the boundary's rings, not the distance to the nearest boundary vertex that R 1.3.0 returned. The nearest vertex is farther than the shoreline everywhere but at a vertex, and a lake edge of long straight segments has its vertices far from most of its shore, so 1.3.0 returned plausible wrong distances and missed waterbodies whose shore was within `search_radius` and whose vertices were not (RULES B-1; ROADMAP §2 leaves the call to this description; ROADMAP §4, G-6 row). The candidate set is every waterbody whose boundary lies within `search_radius`, not G-6's vertex stage: the function has no `precision` to add vertices, so a vertex stage would miss a shore within the radius that `index_points_to_lines` can recover with `precision` (G-8).

The outlet is a flowline of the network that the waterbody drains through, the one furthest downstream among the artificial paths and other flowlines NHDPlus codes with the waterbody's identifier (`WBAreaComI`, the NHDPlus V2 User Guide), since `topo_sort` decreases downstream (NHDPlus `Hydroseq`). It is the flowline the indexing article uses to place a gage on a lake on the network. The function does not check that the flowlines are connected or that the outlet is on the waterbody's boundary.

## Algorithm

1. Checks, as Preconditions state; the identifier column found through the waterbody alias map and ingested (I-2); the waterbodies transformed to the points' CRS where they differ; the factor m. The search radius in CRS units is r = `search_radius` / m (default 200 m).
2. In: for each point, the waterbodies whose polygon intersects the point (interior or boundary): R `sf::st_intersects(points, waterbodies)`, Python `shapely.STRtree(polygons).query(points, predicate="intersects")`, or any other test with that result. `in_wbid` is the first of them in identifier byte order (D-1); missing where there is none. On a geographic CRS R's `sf` tests on the sphere (s2), as 1.3.0 did; no case binds it.
3. Boundary rings: each waterbody's rings, outer and inner, as lines of their vertices in stored order, closed (first vertex repeated last), x and y. A single-part `MULTIPOLYGON` is its `POLYGON`.
4. Candidates: for each point, every waterbody with d(p, w) ≤ r, the boundary included, each once. Any search may find them provided it returns every such waterbody: R densifies each ring so no segment is longer than r, finds every densified vertex within 1.5 r with RANN `nn2` (a boundary point within r of p has a densified vertex within r / 2 of it), and keeps the waterbodies whose distance from step 5 is at most r; Python may query an `STRtree` of the boundaries with the `dwithin` predicate at r.
5. Distance: `project_point_to_line` over the (point, ring) pairs of each candidate, each ring's original vertices from step 3 (never densified ones); d(p, w) is the smallest `distance` over w's rings, and `near_wb_dist` = d(p, w) · m, in float64.
6. Nearest: for each point, rank each candidate by round(`near_wb_dist` / `tie_tol`), halves to even (R `round()`, numpy `np.round`), then identifier byte order: identifiers compared as text in code-point order, an integer identifier as its decimal string (D-1, D-10). `near_wbid` and `near_wb_dist` are the first candidate's; missing where the point has none. R on a geographic CRS ranks on the unrounded distance in degrees, and with no CRS on the unrounded distance in coordinate units (Preconditions).
7. Outlet, with `flines`: `hy()` or `as_hy`; the checks on its columns and `topo_sort`. For each point, the target is `in_wbid` where present, else `near_wbid`. Among the flowlines whose `wbid` equals the target as text (I-1; a missing `wbid` equals nothing, and a missing target matches no flowline), order by `topo_sort` and then by `id` in byte order (D-1), and take the first; missing where none matches.
8. Return the rows in point order, columns as Signature names them.

Binding: the in test with its boundary included and the byte-order choice of step 2, the candidate rule of step 4 with its `≤`, the ring distance of step 5 on the original vertices, the rank with halves to even and the byte-order tie of step 6, the outlet rule of step 7 with its byte-order tie and its missing-value rules, the units of step 1, the column names and order, and the row order of step 8. Step order otherwise does not bind beyond Preconditions. `tie_tol` is the D-10 constant, 1 m, not an argument. The search in step 4 yields candidates only and decides nothing (D-10). Below the kernel boundary (K-1, K-5) is the distance; the in test, the candidate search, the ranking, and the outlet join are language-local. No CSR index is built (K-2, K-3).

## Postconditions

- The result has one row per point, in point order.
- Where `near_wbid` is present, `near_wb_dist` is at least 0 and, in a projected CRS with an axis unit of length, equals within floating-point rounding the planar distance in meters from the point to the nearest point of that waterbody's boundary, and is at most `search_radius`. Where `near_wbid` is missing, `near_wb_dist` is missing, and no waterbody's boundary is within `search_radius` of the point. R reads degrees on a geographic CRS and meters with no CRS (Preconditions).
- No waterbody has a boundary nearer the point than `near_wb_dist` by `tie_tol` or more; one whose distance rounds to the same `tie_tol` comes after `near_wbid` in identifier byte order. R on a geographic CRS, or with no CRS: no boundary is nearer than `near_wb_dist`.
- Where `in_wbid` is present, the point lies in that waterbody's polygon or on its boundary, and no waterbody that comes before it in identifier byte order contains the point; where it is missing, the point lies in no waterbody.
- A point with an `in_wbid` whose shoreline lies within `search_radius` has a `near_wbid`, and `near_wb_dist` at most its distance to that shoreline: 0 where it lies on the boundary.
- With `flines`: where `wb_outlet_id` is present, its flowline carries the `wbid` of the point's `in_wbid`, or of its `near_wbid` where `in_wbid` is missing, and no flowline carrying that `wbid` has a lower `topo_sort`; it is missing exactly where the point has neither identifier or no flowline carries it.
- Row i depends on the point at position i and on the waterbodies and flowlines, not on their row order (identifier byte order breaks every tie).
- Zero points return zero rows with every column, typed (I-11).

## Complexity

For V boundary vertices, P points, W waterbodies, and K point-vertex hits: the in test is O((P + W) log W) with a tree of polygons plus the cost of the predicate on each hit. R's densified search adds O(perimeter / r) vertices, builds a kd-tree in O(V log V), and queries in O(P log V + K); the kernel costs O(Σ vertices of each candidate's rings) per point. A large lake with many vertices near many points dominates. The outlet join is O(F log F + P) for F flowlines.

## Edge cases

- A point in a waterbody, a point beside one, a point whose nearest boundary is a long edge with both vertices beyond `search_radius`, and a point beyond `search_radius` of every waterbody (`index_points_to_waterbodies_worked_example`); the same with `flines`, where a point in no waterbody has no outlet though a flowline with a missing `wbid` exists (`_worked_example_flines`; R 1.3.0 matched the missing point identifier to the missing `wbid` and returned that flowline); with `search_radius = 40` the point in a waterbody 50 m from its shore has no `near_wbid` and keeps its `in_wbid` and its outlet (`_search_radius`).
- A point on the boundary two waterbodies share is in both and 0 m from both: the first in identifier byte order for both columns, though row order puts the other first; a point in one waterbody as near the other's boundary as its own gets the other as `near_wbid`; a point at the shared corner; a near tie at 30 m and 30.003 m, where the farther waterbody wins on byte order (`index_points_to_waterbodies_shared_boundary`; D-1, D-10). R 1.3.0 returned two rows for the point on the shared boundary, so every later row was for another point.
- A waterbody with an island: a point in the island's hole is not in the waterbody and is near it at the distance to the island's shore; a point in the water is nearer the outer shore than the island's (`index_points_to_waterbodies_island`).
- A multipart waterbody stops, naming it, and a single-part `MULTIPOLYGON` beside it is read (`index_points_to_waterbodies_multipart`). Cast a multipart waterbody to `POLYGON` first, one row per part with the waterbody's identifier, and both parts are read as that waterbody.
- Two flowlines carrying the waterbody's `wbid` share the lowest `topo_sort`: the first in identifier byte order (`index_points_to_waterbodies_outlet_tie`; D-1). R 1.3.0 returned a row for each, so the result had more rows than points.
- A waterbody with two outflows carrying its `wbid`, a main path and a minor divergence leaving it: the outlet rule of Algorithm step 7 reads `topo_sort` alone and not `divergence`, so `wb_outlet_id` is whichever outflow has the lower `topo_sort`, the minor one where it ranks lower; byte order decides only an equal `topo_sort` (D-1).
- A waterbody no flowline carries: `wb_outlet_id` missing. NHDPlus codes a flowline outside every waterbody with `WBAreaComI` 0, which matches no waterbody unless one has identifier 0.
- Waterbodies in NHDPlus names (`COMID`): `COMID` is read as `wbid` and the result columns keep the hydroloom names (`_comid`), where R 1.3.0 named them `near_wb_COMID`, `in_wb_COMID`, and `outlet_fline_COMID`. A table with both `wbid` and `COMID` stops with `waterbodies_wbid_conflict` (`_wbid_conflict`); R 1.3.0 raised an internal error on it.
- Waterbodies from 3DHP, identified by `id3dhp`, a 7-character base-36 text identifier: read as `wbid`, text in both languages (`_3dhp`). Waterbodies from NHDPlusHR are identified by `Permanent_Identifier`, the 40-character identifier NHDPlusHR flowlines carry as `WBArea_Permanent_Identifier`; their `NHDPlusID` is not a waterbody alias, so a table with both reads `Permanent_Identifier`. The flowlines' waterbody field is read through `hy()` or `as_hy` as `wbid` or one of its flowline aliases (NHDPlus `WBAreaComI`); the NHDPlusHR `WBArea_Permanent_Identifier` and 3DHP `waterbodyid3dhp` fields are not flowline aliases of `wbid`, so `flines` from those sources needs that field renamed to `wbid`, or registered as an alias of it, for an outlet. Adding the two as flowline aliases is the BACKLOG M6 row on the flowlines' waterbody field.
- A repeated waterbody identifier (two rows, one identifier) is read as two waterbodies with the same identifier, which ties with itself; the result is that identifier either way.
- Zero points: zero rows (`index_points_to_waterbodies_zero_points`, I-11). Zero waterbodies: every identifier and distance missing.
- Z and M values are not read.
- The waterbodies in another CRS than the points: transformed, with a warning (`_crs_differs_warning`). The worked example moved beside New Hope and transformed to EPSG:2264, waterbodies and points: the rows of the EPSG:5070 worked example, distances 49.6 m to 50.4 m where EPSG:5070 gives 50 m, since EPSG:5070, an Albers equal-area projection, scales distances differently by direction (`_state_plane`; G-2, G-4). R 1.3.0 returned feet there, and with the points alone in feet read `search_radius` in feet against coordinates in meters.
- A geographic CRS: R warns and reads degrees (`index_points_to_waterbodies_geographic`); Python raises (`_geographic_python`). No CRS on either: R warns and reads meters (`_no_crs`, `_no_crs_warning`); Python raises (`_no_crs_python`). On longitude and latitude with no CRS a unit is a degree, so a rank rounded to `tie_tol` would tie every candidate within half a degree, about 50 km, and leave the choice to identifier order; R ranks on the unrounded distance there, as on a geographic CRS, so `near_wbid` is the nearest waterbody (`_no_crs_lonlat`). R stops with `waterbodies_crs_missing` where one of the two has no CRS and the other has one (`tests/testthat/test_index.R`). A CRS that exists but has no axis unit of length, such as GDAL's "Undefined Cartesian SRS with unknown unit" a GeoPackage written without a CRS reads back with, is read in R as no CRS on both inputs; on one of them, with a CRS that has a unit of length on the other, R stops with `waterbodies_crs_missing` before any transformation, as `index_points_to_lines` does and as Python does in both.
- Points stored as `MULTIPOINT`, and points that are lines: stop (`_points_not_points`).
- `search_radius` negative or text: stop (`_search_radius_negative`, `_search_radius_text`). R 1.3.0 returned no `near_wbid` for a negative value, with a warning from `min()`.
- No geometry on the waterbodies, no identifier column, a missing `wbid`, lines as waterbodies: stop (`_no_geometry`, `_no_wbid`, `_wbid_missing`, `_not_polygons`). R 1.3.0 returned rows for lines given as waterbodies.
- `flines` without `topo_sort`, and a flowline of a reached waterbody with a missing `topo_sort`: stop (`_flines_columns_missing`, `_outlet_topo_sort_missing`).

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no geometry column on the waterbodies | `waterbodies_geometry_required` |
| no column on the waterbodies named `wbid` or a waterbody alias of it | `waterbodies_wbid_required` |
| more than one such column | `waterbodies_wbid_conflict` |
| a waterbody with a missing identifier | `waterbodies_wbid_missing` |
| a waterbody identifier with a fractional part, at I-2 ingest | `identifier_not_whole` |
| an infinite waterbody identifier, at I-2 ingest | `identifier_not_finite` |
| a waterbody identifier column holding both text and numbers, Python, at I-2 ingest (I-3) | `identifier_mixed_type` |
| a waterbody with empty, missing, or non-polygon geometry | `waterbodies_geometry_invalid` |
| a waterbody of more than one polygon part | `waterbodies_multipart` |
| points not POINT geometry, or empty | `waterbodies_points_invalid` |
| `search_radius` not one number greater than 0 | `waterbodies_search_radius_invalid` |
| geographic CRS on the points, Python | `waterbodies_crs_geographic` |
| geographic CRS on the points, R warning for this release | `waterbodies_crs_geographic_degrees` |
| no CRS with a unit of length (Python on either; R on one of the two) | `waterbodies_crs_missing` |
| no CRS with a unit of length on both, R warning for this release | `waterbodies_crs_missing_meters` |
| waterbodies and points in different CRSs (warning) | `waterbodies_crs_transformed` |
| `flines` lacking `id`, `wbid`, or `topo_sort` | `waterbodies_flines_columns_missing` |
| a flowline of a reached waterbody with no `topo_sort` | `waterbodies_outlet_topo_sort_missing` |

Every key was drafted for these conditions (agent-drafted, for the M6 read; RULES P-4); `waterbodies_wbid_conflict` in M6f run 1 unit 2, with `waterbodies_wbid_required` redrafted then, and `waterbodies_crs_missing_meters` in M6h run 2 unit 8. They are new rather than `index_points_to_lines`'s because those texts name that function, the flowlines, or `offset`, and Python formats them with the placeholders it has.

## References

- R source: `R/index_points_to_lines.R` (`index_points_to_waterbodies` and its helpers, and the helpers it shares with `index_points_to_lines`: `check_index_points`, `index_crs_meters`, `index_search_radius`, `densify_vertices`, `id_text`, `crs_name`), `R/kernel-geom.R` (`project_point_to_line`).
- Tests: `tests/testthat/test_index.R` ("index to waterbodies", on hydrogeofetch's Yahara sample: NHDWaterbody, gages, NHDFlowline_Network).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `WBAreaComI`, the waterbody or area `COMID` an artificial path runs through, 0 where none; `Hydroseq`, decreasing downstream; NHDWaterbody polygons and their `COMID`.
- U.S. Geological Survey, "National Hydrography Dataset (NHD) Data Dictionary Feature Classes" (National Geospatial Program standards and specifications), https://www.usgs.gov/ngp-standards-and-specifications/national-hydrography-dataset-nhd-data-dictionary-feature-classes: NHDWaterbody `Permanent_Identifier`, "a 40-character globally unique ID (GUID)"; NHDFlowline `WBArea_Permanent_Identifier`, "Permanent_Identifier of the waterbody through which the flowline flows"; `NHDPlusID`, "Found in NHDPlus HR Only".
- U.S. Geological Survey, "3D Hydrography Program 3DHP_all: Waterbody" and "3D Hydrography Program 3DHP_all: Flowline", 3DHP_all 2023 Service Specification, https://www.usgs.gov/ngp-standards-and-specifications/3d-hydrography-program-3dhpall-waterbody and https://www.usgs.gov/ngp-standards-and-specifications/3d-hydrography-program-3dhpall-flowline: waterbody `id3dhp`, a "base-36 7-digit alphanumeric unique identifier", Text; flowline `waterbodyid3dhp`, "The id3dhp of the waterbody that a waterbody connector flows through".
- Article: `vignettes/articles/indexing.Rmd`, "Waterbodies" (lake gages placed at the waterbody's outlet flowline; the nearest shoreline within `search_radius`).
- Descriptions: `algorithms/index_points_to_lines.md` (CRS handling, `search_radius`, the kernel, the D-10 rank), `algorithms/hy_capabilities.md` (no code-table row).
- SPEC D-1, D-10, D-13, G-2, G-4, G-5, G-6, G-8, G-10, G-13, G-14, I-1, I-2, I-11, K-1, K-2, K-5, K-6, A-9, A-10, A-13, S-2; RULES B-1, B-2, B-3, B-4, B-5, P-3.

## Worked example

Fixtures `fixtures/index_points_to_waterbodies_worked_example.gpkg` (the waterbodies), `fixtures/index_points_to_waterbodies_worked_example_points.gpkg` (the points), and `fixtures/index_points_to_waterbodies_worked_example_flowlines.gpkg` (`flines`), EPSG:5070, coordinates in meters, with the rows `index_points_to_waterbodies(waterbodies, points, flines)` returns at the default 200 m:

| wbid | polygon |
| --- | --- |
| 10 | (0, 0) to (100, 100), a square |
| 9 | (300, 0) to (700, 100), a rectangle |

| id | wbid | topo_sort | from | to |
| --- | --- | --- | --- | --- |
| 1 | 10 | 5 | (0, 50) | (50, 50) |
| 2 | 10 | 3 | (50, 50) | (100, 50) |
| 3 | missing | 2 | (100, 50) | (300, 50) |
| 4 | 9 | 1 | (300, 50) | (700, 50) |

| point | location |
| --- | --- |
| 1 | (50, 50) |
| 2 | (150, 50) |
| 3 | (500, 150) |
| 4 | (1000, 1000) |

| near_wbid | near_wb_dist | in_wbid | wb_outlet_id |
| --- | --- | --- | --- |
| 10 | 50 | 10 | 2 |
| 10 | 50 | missing | 2 |
| 9 | 50 | missing | 4 |
| missing | missing | missing | missing |

Point 1 is in 10, 50 m from each of its sides. Point 2 is 50 m from 10's side at x = 100 and 150 m from 9's at x = 300, ranks 50 and 150, so 10. Point 3 is 50 m above 9's top edge, whose vertices (300, 100) and (700, 100) are 206 m away. Point 4 is 949 m from the nearest boundary. The outlet of 10 is 2, the lower `topo_sort` of 1 and 2, and of 9 is 4. Without `flines` the rows are the same without `wb_outlet_id`. R 1.3.0 measured to the nearest vertex: 70.7 m for points 1 and 2, no `near_wbid` for point 3, and, with `flines`, flowline 3 as point 3's and point 4's outlet, matching their missing identifier to flowline 3's missing `wbid`.
