---
requires:
  pattern: [hy, hy_topo, hy_node]
  columns: [geom]
  via: {}
---

# clean_coverage

## Signature

R: `clean_coverage(x, max_gap = 1e6, priority = NULL, protect = NULL, fixed = NULL, overlap_rule = c("smallest_area", "longest_boundary"), gap_rule = overlap_rule, merge_rule = "longest_boundary", erode_frac = 0.5, part_max = 2e5, main_part = NULL, overrides = NULL, precision = 1e-6, min_area = 1)`.

Python (SPEC A-9): `clean_coverage(polygons, *, max_gap=1e6, priority=None, protect=None, fixed=None, overlap_rule=("smallest_area", "longest_boundary"), gap_rule=None, merge_rule="longest_boundary", erode_frac=0.5, part_max=2e5, main_part=None, overrides=None, precision=1e-6, min_area=1.0)`. The first argument is R's `x`, named for its operand as phase-3 functions are. R's `gap_rule` defaults to the value `overlap_rule` has in the call; Python's `gap_rule=None` means the same. The input is not changed (A-8).

| argument | type | default |
| --- | --- | --- |
| `x` / `polygons` | table of `POLYGON` or `MULTIPOLYGON` features with an `id`, in a projected CRS (R sf, Python GeoDataFrame) | required |
| `max_gap` | area in square meters | `1e6` |
| `priority` | the name of an integer column, or none | none: all features rank equal |
| `protect` | an integer rank, or none | none |
| `fixed` | an integer rank, one boolean for each row, or none | none |
| `overlap_rule` | one or more of `smallest_area`, `largest_area`, `longest_boundary`, `lowest_id` | `smallest_area`, `longest_boundary` |
| `gap_rule` | the same | the value of `overlap_rule` |
| `merge_rule` | the same | `longest_boundary` |
| `erode_frac` | a share of an input area, 0 to 1 | `0.5` |
| `part_max` | area in square meters | `2e5` |
| `main_part` | one geometry for each row, in row order, empty where a row has none (R an `sfc`; Python a GeoSeries or array of shapely geometries), or none | none |
| `overrides` | a table with the columns `id`, `other` and `owner`, or none | none |
| `precision` | length in meters | `1e-6` |
| `min_area` | area in square meters | `1` |

Units (G-2, G-4): `max_gap`, `part_max` and `min_area` are in square meters and `precision` in meters, converted to the units of the CRS by its exact factor, and every `area` the function writes is in square meters. The function works in the CRS of its input and never reprojects. A lone `TRUE`, `FALSE`, `True` or `False` given as `fixed` is a sequence of one flag, not a rank.

Return, one value of the input's class (R sf, `hy` when the input was; Python GeoDataFrame): the rows of the input that are kept, in input row order (D-14), each with every input column as given and the geometry replaced, under the input's geometry column name (G-14), in the CRS of the input. A row leaves the result when its feature is deleted, dropped or merged away (Algorithm, steps 4, 10 and 12). Attribute columns are not recalculated, so an area column keeps its input value. Each geometry is a valid `POLYGON`, or a `MULTIPOLYGON` of more than one part. The id column keeps the name the caller gave it; the function reads it through `hy()` (R) or `as_hy` (Python). Python's result keeps the input's index labels for the rows that remain, as R's keeps their row names.

The log and the kept gaps ride on the result: R as the attributes `coverage_log` and `coverage_gaps`, Python as `result.attrs["coverage_log"]` and `result.attrs["coverage_gaps"]`, read by `coverage_log()` and `coverage_gaps()`. Writing the result to a file, or any call that rebuilds the table, drops them: in R a column subset, `rbind()` and `data.frame()` do. A subset by row may carry them (in R `[` by row, `dplyr::filter()`, `dplyr::mutate()` and `sf::st_transform()` do; in pandas `attrs` may), so the log of a subset can describe rows it no longer holds. Python holds the two tables so that `pd.concat` of two results drops them and does not raise: a table as a value in `attrs` makes `concat` raise `ValueError: The truth value of a DataFrame is ambiguous` (pandas 3.1.0, geopandas 1.2.0), and Python's own tests cover the call. How Python holds them does not bind, provided the accessors return the two tables. They are read before the result is changed. The function's own two tables:

`coverage_log`, a table with one row for each choice the function made, with the columns:

| column | type | meaning |
| --- | --- | --- |
| `action` | text | one of the values below |
| `from` | `id` type | the feature that lost area or was removed; missing for `gap` and `restored` |
| `to` | `id` type | the feature that received it; missing for `dropped`, `deleted`, `repaired` and `remnant_kept` |
| `area` | float64, square meters | the area moved or removed |
| `share` | float64 | below; missing where the table says so |
| `rule` | text | the step that decided |

| `action` | meaning | `share` | `rule` |
| --- | --- | --- | --- |
| `overlap` | `from` lost the faces it shared with `to` and `to` kept them | `area` over the smaller of the two features' input areas | `fixed`, `override`, `priority`, a criterion of `overlap_rule`, `lowest_id`, or `restore` |
| `gap` | `to` took a gap | missing | `only_candidate`, a criterion of `gap_rule`, or `lowest_id` |
| `remnant` | `from` was left with less than `erode_frac` of its input area and was merged into `to` | `area` over the input area of `from` | `only_candidate`, a criterion of `merge_rule`, or `lowest_id` |
| `remnant_kept` | the same, and no neighbour could take it, so it stays | `area` over the input area of `from` | `no_neighbour` |
| `part` | a stray part of `from` went to `to` | `area` over the input area of `from` | `only_candidate`, a criterion of `merge_rule`, or `lowest_id` |
| `dropped` | `from` lost all its area to overlaps and is gone | missing | `covered` |
| `repaired` | `from` was not valid once its coordinates were rounded to the grid, and was repaired; `area` is its input area | missing | `invalid` |
| `deleted` | `from` was deleted by a row of `overrides` | missing | `override` |
| `restored` | the protected feature `to` took back every piece it covers | missing | `protect` |

A feature's input area is its area after its coordinates are rounded to the grid and it is repaired (Algorithm, step 3). The row order, and the rows that are added up, are in Algorithm, step 14. Zero rows hold the same columns with the types shown (I-11). In R the log also carries the arguments of the run as `attr(, "settings")`; that does not bind, and Python may keep the same in `attrs["settings"]` of the log.

`coverage_gaps`, a table with one row for each gap left unfilled, with the columns `area` (float64, square meters) and the geometry under the name `geometry`, a `MULTIPOLYGON` of the one polygon of the gap, in the CRS of the input. The expectation layers of the accessors' cases hold these two tables.

The geometry of a `clean_coverage` case compares under `geometry_compare: area` (S-4): the type, number of parts and number of holes of each feature exactly, and the planar area of the symmetric difference with the stored feature within the case's `atol`, since the vertices a feature gains along a shared edge, and the order of its vertices, do not bind.

`main_part` and `overrides` are not literals a manifest case can carry (S-4 `args`), so they have no case; each language's own tests cover them (Edge cases).

No named kernel (K-6). The work is on geometries above the kernel boundary (K-1), and no CSR index is built.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions, among them `id_missing`. The function reads `id` and the geometry column, whatever its name (G-14). Any representation that is `hy`, `hy_topo` or `hy_node` runs (`requires`); a table with a `toid` is read as polygons and its `toid` is not read. What is raised, in both languages unless marked; which comes first on an input with two of these problems does not bind:

- No geometry (R: not an sf table; Python: not a GeoDataFrame with an active geometry column): stop with `coverage_geometry_required`, a representation error.
- No column read as `id`: stop with `no_id_column`.
- An `id` on more than one row: stop with `coverage_id_repeated`, naming the repeated ids. An id is compared as its decimal text (I-1).
- A feature that is empty, missing, or not a `POLYGON` or `MULTIPOLYGON` (a line, a point, a collection): stop with `coverage_geometry_invalid`, naming the ids (G-10, G-13).
- A geographic CRS (G-4): stop with `coverage_crs_geographic`, a `CRSError` in Python. R raises from its first release, since the function is new.
- No CRS, or one with no axis unit of length (read as `algorithms/st_compatibalize.md`, Definition, reads it): stop with `coverage_crs_missing`, a `CRSError` in Python.
- `overlap_rule`, `gap_rule` or `merge_rule` empty, or holding a name that is not one of the four criteria: stop with `coverage_rule_invalid`, naming the first such argument in the order `overlap_rule`, `gap_rule`, `merge_rule`. A single string is a rule list of one.
- `fixed` given as booleans, not as long as the table or with a missing value: stop with `coverage_fixed_rows`.
- `protect` given, or `fixed` given as a rank, with no `priority`: stop with `coverage_priority_required`.
- `priority` naming no column: R stops with "priority column not found: <name>", a text with no key; Python raises `KeyError` carrying the name (A-10, RULES B-2).
- A missing value in the `priority` column: stop with `coverage_priority_missing`, naming the ids. The column is read as integers; a value with a fraction is not defined and is not checked.
- `main_part` given and not one geometry for each row: stop with `coverage_main_part_invalid`.
- `overrides` given without all of `id`, `other` and `owner`: stop with `coverage_overrides_columns`.
- `max_gap`, `part_max`, `min_area`, `erode_frac` or `precision` missing (R `NULL`, `NA` of any type or `NaN`; Python `None`, `NaN` or `pd.NA`): stop with `coverage_number_missing`, naming the argument.
- One of the five present and not one number (R: not numeric, such as a character string or a logical, or numeric of a length other than one; Python: not an `int` or a `float`, numpy's included, such as a `str`, a `bool` or a list): stop with `coverage_number_invalid`, naming the argument. Nothing is converted: `"1"` stops and `TRUE` is not read as 1.
- One of the five below 0, or `erode_frac` above 1: stop with `coverage_number_range`, naming the argument, its value and the bound. `Inf` is a number and is not below 0, so `max_gap = Inf` fills every gap that has a candidate; it is not defined for `precision`.
- A row of `overrides` naming an `id` that is not in the input, an `owner` that is neither `id` nor `other`, one of `other` and `owner` missing but not both, or a pair a second time with a different owner: stop with `coverage_overrides_invalid`, naming the rows by position, in row order. A pair given two owners names every row of that pair, the first among them. The three columns are compared with the ids as decimal text (I-1).
- A row of `overrides` naming a pair of features with no overlap, once the features are rounded and those the rows delete are removed: stop with `coverage_overrides_no_overlap`, naming the rows (Algorithm, step 6).
- A feature with no polygon left after its coordinates are rounded to the grid and it is repaired: stop with `coverage_geometry_collapsed`, naming the ids (Algorithm, step 3).
- Two fixed features that overlap by `min_area` or more over one face: stop with `coverage_fixed_overlap`, naming the pairs (Algorithm, step 6). Each pair is named once, as its two ids joined by `-`, the earlier in input row order first, and the pairs are in input row order of their first feature, then of their second; a face under three fixed features gives three pairs.
- A protected feature with no area left after four passes of taking back (Algorithm, step 7): stop with `coverage_protected_empty`, naming the ids.
- R only, `precision` above 0 with the geos package not installed: stop with `coverage_geos_required`. Python has no such condition.

Checked in this order of arguments, `max_gap`, `part_max`, `min_area`, `erode_frac`, `precision`, and for each argument in the order of the three bullets, the first failure stopping the call and naming the argument. The three bullets follow `dissolve_polygons` (`dissolve_number_missing`, `dissolve_number_invalid`); which comes first on an input with two of these problems does not bind:

In both languages the text of every keyed stop comes from `remedies.json` by key (A-10). The internal check that every id is kept or logged (Postconditions) is a guard, not a condition of the input, and has no key.

## Definition

Roxygen: turns a set of polygons that overlap and/or leave small gaps into a feature coverage such that a point that lands within the overall coverage falls into one and only one feature.

Roxygen details: the boundaries of all features are noded together: each boundary is cut at every point where it crosses or touches another, so that afterwards boundaries meet only at their end points, and a stretch two features share is one line. With `precision` above 0, every vertex and crossing point is rounded to a grid of that spacing while this is done, so two boundaries closer together than the grid spacing become one line. The noded boundaries cut the plane into faces, each one under a fixed set of features.

A face under more than one feature is given to one of them; a face under none, up to `max_gap`, is given to a feature beside it; and each feature is rebuilt as the union of its faces, so neighbours hold the same coordinates along a shared edge. Features left as remnants and small stray parts of multipart features are then merged into a neighbour. Every choice of owner follows a rule passed as an argument and is recorded in a log.

A face is a region of the plane that no boundary of any feature crosses, so one set of features covers every point of it. That set is the face's cover set. A gap is a bounded face with an empty cover set, a hole between features; the unbounded exterior is not a gap. An overlap face has a cover set of two or more features. A feature is fixed when it is marked by `fixed`, and protected when it is fixed or its rank is `protect` or more.

The result is a coverage: every location under at least one feature of the input is under exactly one feature of the result, a gap that `max_gap` allows and a feature can take is filled, and each feature that remains has the shape its faces give it, except that a fixed feature keeps its shape. A fixed feature gives up no area, and a feature leaves the result only when it is wholly covered, deleted, or merged as a remnant, each of which the log records.

## Algorithm

The steps give the order in which owners are chosen. Step order binds where it changes who owns a location: overrides before faces, fixed before overrides before priority before the criteria, the overlap faces before the gaps, the gaps before the remnants, the remnants before the stray parts. Within a step, what a step reads is the state before the step began, as each step says.

1. **Checks.** As Preconditions state. Find `f`, the meters in one unit of the CRS, by the exact factor of its axis unit (G-2, G-4): 1 for meters, 1200/3937 for the US survey foot. Every area below is in square meters and every length in meters; a geometry's area in CRS units is multiplied by `f²` and its length by `f`. Read `priority` as an integer rank for each feature, 0 for all where it is none. Mark each feature fixed: where `fixed` is a rank, those with a rank of `fixed` or more; where it is booleans, those marked true. Mark protected those that are fixed or have a rank of `protect` or more.

2. **Choosing an owner.** Four steps, from a set `C` of candidate features and a piece `P` of the plane, name one candidate and the step that decided. Overlap faces use them with rank, gaps, remnants and stray parts without. Binding, with its tolerances, because the scores come out of GEOS and differ in their last digits between builds:
   - The label starts as `only_candidate`.
   - With rank in use and `C` of more than one: keep the candidates of the greatest rank. If any was removed, the label is `priority`.
   - For each criterion of the rule, in the order given, while `C` has more than one candidate: score each candidate, keep those whose score is within the criterion's tolerance of the best, and if any was removed, the label is the criterion's name. `smallest_area` scores a candidate by its input area, smaller better, and `largest_area` larger better, both with a tolerance of 1 m², the `area` type's `atol` (D-13). `longest_boundary` scores by the length of the candidate's boundary, holes included, that runs along `P`, longer better, with a tolerance of 1e-3 m. `lowest_id` keeps the one candidate whose id, as decimal text, is first in byte order (D-1, I-1), with no tolerance.
   - If more than one candidate is left, keep the one whose id is first in byte order, and the label is `lowest_id`.
   
   Two candidates tie on a criterion when their scores differ by no more than its tolerance from the best score, and a tie passes both to the next criterion, so a tie is judged against the best candidate and not between each pair. Ids compare as decimal text in byte order in both languages, so `"10"` is before `"9"` for integer ids too, and R's numeric order is not used. The areas are those of the features as they came in (step 3), at every use, not those they hold when a step runs. The length along `P` is that of the candidate's boundary within `tol` of `P`, where `tol` is `precision`, or 1e-6 m where `precision` is 0, computed with the buffer of `P` by `tol` at 30 segments per quarter circle (R `sf::st_buffer(P, tol, nQuadSegs = 30)`, Python `shapely.buffer(P, tol, quad_segs=30)`, where shapely's default is 8), and the candidate's boundary is that of the geometry named here, which is the state before the step began: at step 6 and step 8, the candidate's input geometry of step 3, since no feature has been rebuilt yet; at step 11, its geometry after step 9, before any remnant is merged, with `P` the remnant's geometry; at step 12, its geometry after step 11 with every stray part taken out, with `P` the stray part. The tolerances are far above the difference two GEOS builds give for one face, about 1e-9 on an area of 1e6 m², and above the change that rounding to the grid makes, which is up to half a feature's perimeter times `precision` (0.05 m² for a perimeter of 100 km); and they are small beside any difference a caller would read as real.

3. **Round and repair.** Where `precision` is above 0, round every coordinate of every feature to the nearest multiple of `precision`. Where a feature is not valid (GEOS's test on the plane), make it valid by GEOS's structure method (R `sf::st_make_valid(geos_method = "valid_structure")`, Python `shapely.make_valid(method="structure")`), and reduce it to the union of the polygons the repair returns, dropping lines and points. A feature with no polygon left stops (`coverage_geometry_collapsed`). From here a feature's geometry is this one, its input geometry, and its area is its input area. A feature that is not valid at this point has a `repaired` row, its input area as `area`, the rule `invalid`, and no `to` or `share` (G-13); the repair is made in every case, and the row is the record of it.

4. **Overrides, deletion.** A row of `overrides` with `other` and `owner` both missing deletes the feature `id`: it is left out of every later step, so the area it covered goes to the features that overlap it, or is a gap where none does. Each deleted feature has a `deleted` row, its input area as `area`, and the rule `override`. A deleted feature is not in the result, whether or not it is fixed or protected.

5. **Faces.** Node the boundaries of the features that remain, rings and holes, together in one overlay, on the grid of `precision` where that is above 0, and polygonize the noded lines: the faces are the bounded regions, a hole between features among them. Faces do not overlap, and two that meet along an edge hold the same vertices there. In R the grid noding runs on the GEOS bundled with the geos package (3.11.1, libgeos 3.11.1.3), not on the GEOS pinned by G-1 that sf links; the tolerances of step 2 and D-13 absorb the difference. Find each face's cover set by testing the features against a point inside the face. A face with one feature is that feature's. A face with none is a gap, taken up in step 8.

6. **Overlap faces.** For each face with two or more features, in this order:
   - If the cover set holds more than one fixed feature and the face is `min_area` or more, stop (`coverage_fixed_overlap`). The test runs on every face before any owner is given.
   - If the cover set holds exactly one fixed feature, it is the owner, the rule is `fixed`, and the steps below do not apply. If it holds more than one, and the face is under `min_area`, the candidates are the fixed ones.
   - Each row of `overrides` that names a pair with both features among the candidates, and a face, removes the feature of the pair that is not its `owner` from the candidates, and the rule is `override`. If the rows would remove every candidate, none of them applies to that face. A row naming a pair that has no face with both features among its cover set, taken over every face of two or more features whatever its area, stops (`coverage_overrides_no_overlap`).
   - Choose the owner with step 2, with rank and the rule `overlap_rule`. The face's rule is the label step 2 gives where it removed a candidate, and otherwise `override` where an override removed one.

7. **Protected features.** This step runs in passes, at most four. At the start of each pass, list the protected features that own no face; if there are none, the step is done. Each listed feature, in input row order, takes back every overlap face it covers whose owner is not fixed, the rule of each face becoming `restore`, so a later one takes from an earlier. Only the listed features take back in a pass: a feature that comes to own no face during the pass, because a listed feature took its faces, waits for the next pass, even where it comes later in row order than the feature that emptied it. After the fourth pass, a protected feature that owns no face stops (`coverage_protected_empty`). Each feature that was restored has a `restored` row: its `area` the area of all faces it owns once step 7 is done, after the last pass, its rule `protect`.

8. **Gaps.** Each gap face of `max_gap` or less is filled, in this way: the candidates are the owners, as step 7 left them, of the faces that share an edge of positive length with the gap, not a point, and are not fixed. A face a protected feature took back is that feature's. The owners are those before any gap was filled, so a gap beside another gap takes nothing from it. Choose the owner with step 2, with no rank and the rule `gap_rule`. A gap with no candidate is kept, and so is a gap larger than `max_gap`. The kept gaps are what `coverage_gaps` returns, one row for each gap face; the order of its rows does not bind. With `max_gap` 0 no gap is filled and every gap is kept.

9. **Rebuild.** Each feature's geometry is the union of the faces it owns. A feature that owns exactly the faces it owned alone, with no vertex added along its edges, may keep its input geometry. Neighbours hold the same vertices along a shared edge.

10. **Dropped features.** A feature that owns no face is dropped, and has a `dropped` row: its input area as `area`, the rule `covered`.

11. **Remnants.** Where `erode_frac` is above 0, each feature that is not protected and whose geometry now has an area under `erode_frac` of its input area is a remnant. Its candidates are the features that are not fixed, not remnants and not dropped, whose geometry touches the remnant's within `tol`, a point being enough. Choose the owner with step 2, with no rank and the rule `merge_rule`, with the remnant's geometry as `P`. A remnant with no candidate stays, and has a `remnant_kept` row with the rule `no_neighbour`; one with a candidate is merged into it, and has a `remnant` row. All remnants are matched against the geometries as they stood before any was merged, so a remnant next to only another remnant stays.

12. **Stray parts.** Where `part_max` is above 0, each feature that is not fixed and has more than one part keeps one main part. Where `main_part` has a geometry for the feature, the parts that meet it are the main part's candidates, or all parts when none does; the main part is the candidate of greatest area, among those within 1 m² of it the one whose bounding box has the smallest minimum x, then the smallest minimum y, then the first in stored order. Every other part of `part_max` or less is a stray part. Take all stray parts out of their features. For each, choose with step 2, with no rank and the rule `merge_rule`, among the features that are not fixed, not its own, and not deleted, dropped or merged away, and whose geometry without its stray parts touches the part within `tol`. A stray part with no candidate goes back to its feature and is not logged. One with a candidate joins it by union, and has a `part` row.

13. **Joining.** A piece given to a feature joins it by union. A piece cut from another feature can have a vertex a rounding error off the edge of the feature it joins, and the union then leaves the piece as a part of its own that meets the feature at a point. Where the union has more parts than the feature had before the piece joined, the union is made again with the feature's edge snapped to the piece's vertices within `tol`, so no such part appears. This applies to every union of steps 9, 11 and 12. The result holds the features that are not deleted, dropped or merged away, in input row order.

14. **Log.** Add up the faces of the log into rows: the rows of `overlap` and `gap` that came from faces of `min_area` or more, one for each (`action`, `from`, `to`, `rule`) with `area` summed; faces under `min_area` still get an owner and are left out. `remnant` and `part` rows are likewise added up by (`from`, `to`, `rule`). Then `share` as the table in Signature gives it, from the summed `area`. A `repaired` row is one for each such feature and is not added up with another. Order the rows by `action` in this sequence: `repaired`, `deleted`, `restored`, `overlap`, `dropped`, `gap`, `remnant`, `remnant_kept`, `part`; within an action by the input row position of `from`, then of `to`, a missing one first, then by `rule` in byte order. This order binds (`order: exact`). A feature that is neither in the result nor the `from` of a `deleted`, `dropped` or `remnant` row would be a fault of the function, not of the input.

Binding: the stops of Preconditions; step 2 (the candidates, the criteria, their tolerances, the label, the last resort and the id comparison in byte order of decimal text); the order of steps 4 to 12; the rule labels; the gap and remnant and stray part candidates; `max_gap` filling up to and including its value; the 1 m² in the main part's tie; the log's rows, aggregation and order. Not binding: how the faces are found, the vertices a feature has, the order of the faces, and which GEOS call does each union.

## Postconditions

- Rows: one for each input feature that is not deleted, dropped or merged away, in input row order; the input columns as given, except the geometry; the CRS and the geometry column's name of the input.
- Every geometry is a valid, non-empty `POLYGON`, or a `MULTIPOLYGON` of more than one part, by GEOS's test on the plane.
- No two features of the result overlap by more than 1 m² (D-13).
- Each location under a feature of the input that was not deleted is under exactly one feature of the result; a location under no such feature is under one only where it lay in a gap that was filled.
- No kept gap is under a feature of the result, and the union of the result with its interior holes filled has the area of the union plus the total `area` of `coverage_gaps`. A kept gap is larger than `max_gap`, or has no bordering feature that is not fixed.
- A fixed feature has the geometry of its input, rounded to the grid, apart from an overlap of under `min_area` with another fixed feature: the symmetric difference of the two has an area under `min_area`.
- A protected feature is in the result, unless a row of `overrides` deleted it.
- Every input id is in the result, or is the `from` of a `deleted`, `dropped` or `remnant` row.
- Every feature that is not valid after rounding has one `repaired` row, with the area of its repaired geometry; no other feature has one.
- Where `precision` is above 0, every vertex of every geometry of the result and of `coverage_gaps` is on the grid of `precision`.
- Where two features share an edge, each holds every vertex of the other that lies on it.
- Every `overlap` and `gap` row has an `area` of at least `min_area`; every `share` is missing exactly where Signature says it is, and is at most 1 + 1e-9.
- The log rows are in the order of step 14, and no two rows have the same (`action`, `from`, `to`, `rule`).
- An id that is not in the input is not in the log; `from` and `to` are ids of the input.
- A coverage with no overlap, no gap, no remnant and no stray part comes back with each feature's area, an empty log and no kept gaps.
- A zero-row table that meets the Preconditions returns zero rows, with an empty log and no kept gaps, in the CRS of the input (I-11).
- The input is not changed (A-8).

## Complexity

O(v log v) time for the overlay, the polygonize and the unions over v vertices of the whole coverage, and O(F log F) for the neighbour tests of gaps, remnants and stray parts over F faces with a spatial index; each choice among c candidates costs c boundary measurements, each local to its piece. O(v) space. The call holds every feature at once.

## Edge cases

- The worked example (`clean_coverage_worked_example`): two squares overlapping by 100 by 1,000 m. Feature 1 is the smaller, so it takes the overlap by `smallest_area`; feature 2 is cut to 1,500,000 m², which is 94 percent of its input area, so it is not a remnant. Feature 1 gains a vertex at each end of the edge feature 2 meets it on.
- The tie rule (`clean_coverage_tie`, `_tie_longest`, `_tie_lowest_id`, `_tie_smallest`, `clean_coverage_identical`): two features of 1,000,000 m² tie on area and `longest_boundary` decides, by 1,200 m against 1,000; with `smallest_area` alone the areas tie and the lowest id takes the overlap; two identical squares with ids 9 and 10 tie on everything and 10 takes it, since `"10"` is before `"9"` in byte order, where R's numeric order gave 9.
- A face under three features (`clean_coverage_three`): feature 1, the smallest, takes every face it is under, and the log has one row for each pair, `overlap` 2 to 1, 3 to 1 and 3 to 2, with the faces of a pair added up.
- A priority (`clean_coverage_priority`): rank decides before `overlap_rule`, so the larger feature takes the overlap.
- A fixed feature (`clean_coverage_fixed`, `_fixed_rows`): it keeps its shape and takes no gap or remnant; its neighbours are cut around it.
- A feature wholly covered (`clean_coverage_covered`): it has no face and is dropped. Protected (`clean_coverage_restored`), it takes back what it covers instead, and the feature around it keeps a hole. Two identical protected features (`clean_coverage_protected_empty`) stop. Step 7 (`clean_coverage_restore_order`, `coverage_log_restore_order`): features 2 and 4 own no face; in the first pass 2 takes back its faces, which empties 3, and 4 takes back its own, among them the face under 3, 4 and 6; 3 takes back in the second pass, and that face is 3's. Read at each feature's turn, 3 would take back in the first pass, before 4, and the face would be 4's. A chain of seven (`clean_coverage_restore_chain`) empties one feature a pass, and after four passes feature 6 owns no face and the call stops.
- Gaps (`clean_coverage_gap`, `_gap_rule`, `_gap_kept`, `_gap_at_max`, `_gap_zero`, `_gap_min_area`, `_gap_fixed`, `_island`): a hole of 100 by 100 m between four features goes to the one of the smallest area that ties with another on boundary, by the lowest id; at `max_gap` 10000 it is still filled, at 5000 it is kept and the features gain vertices; at 0 it is kept; under `min_area` it is filled and not logged; beside a fixed feature the next candidate takes it; around an island it is a face with a hole, and the island takes the 9,600 m² around it.
- Units (`clean_coverage_feet_gap`): a hole of 10,000 ft² is 929.03 m², under a `max_gap` of 1000 m², and is filled. The hf_to_gf function read `max_gap` as CRS units, 1,000 ft², and kept it.
- Remnants (`clean_coverage_remnant`, `_remnant_off`, `_remnant_protect`, `_remnant_kept`): feature 2 keeps 14 percent of its area and is merged; with `erode_frac` 0 or both features protected it stays; beside only a fixed feature it has no candidate and stays as a `remnant_kept` row.
- Stray parts (`clean_coverage_parts`, `_parts_small`, `_parts_off`): a part of 10,000 m² goes to the neighbour it touches; over `part_max`, or with `part_max` 0, it stays; a part with no neighbour stays and is not logged.
- A sliver (`clean_coverage_sliver`): feature 2 has a vertex 0.0001 m off the edge it shares with feature 1, which makes an overlap of 0.05 m², under `min_area`. It still gets an owner, feature 1, since the areas differ by under 1 m² and the boundaries by 1e-8 m, and the result holds the same edge in both; with `min_area` 0 the log has the row, by `lowest_id`.
- A clean coverage (`clean_coverage_clean`): nothing to do, and the log and gaps are empty.
- Zero rows (`clean_coverage_zero_rows`): zero rows, an empty log and no gaps. One feature: it comes back as given, rounded to the grid.
- A real coverage: the Walker Lake catchments in `inst/extdata/walker_cats.gpkg` (62 features) have no overlap and no gap, so they make no case.
- A feature that is not valid, such as a bowtie (`clean_coverage_bowtie`, `coverage_log_bowtie`): it is repaired (step 3) and the repair is a `repaired` row, so it is not silent (G-13). The bowtie with corners (0, 0), (1,000, 1,000), (1,000, 0) and (0, 1,000) crosses at (500, 500) and is two triangles of 250,000 m² each, a `MULTIPOLYGON` of two parts that meet at a point; its row has `area` 500,000. The parts are over `part_max`, so they stay.
- Features that touch at a point only share no edge and change nothing.
- `main_part`, no manifest case; each language's tests cover: one geometry for each row in row order; the main part is the largest part that meets the geometry, and the largest part where none does or the geometry is empty; a stray part of `part_max` or less that is the main part is not moved; a `main_part` that is not as long as the input, or not a geometry column, stops (`coverage_main_part_invalid`).
- `overrides`, no manifest case; each language's tests cover: a row gives the overlap of its pair to its `owner` ahead of rank and the criteria, with the rule `override`, and the pair given in either order; a row with `other` and `owner` missing deletes the feature, a `deleted` row, and its area is filled as a gap if `max_gap` allows; ids compared as decimal text, so an integer `id` matches the same number as text; an empty table or none changes nothing; a fixed feature still wins over a row; the stops `coverage_overrides_columns`, `_invalid` and `_no_overlap`; and a row that would remove every candidate of a face is ignored for it.
- Python's `fixed` as a lone integer is a rank and as a sequence of booleans is a flag for each row; a numpy boolean array is a sequence of flags.
- Default-precision cases in R: R rounds and nodes on the grid with the geos package, so those cases run where geos is installed, which the pixi `r` environment will provide by a task; `clean_coverage_precision_zero` runs with sf alone.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no geometry | `coverage_geometry_required` |
| no column read as `id` | `no_id_column` |
| an `id` missing on a row | `id_missing` |
| an `id` on more than one row | `coverage_id_repeated` |
| a feature empty or not a polygon | `coverage_geometry_invalid` |
| a feature with no polygon left after rounding and repair | `coverage_geometry_collapsed` |
| a geographic CRS | `coverage_crs_geographic` |
| no CRS | `coverage_crs_missing` |
| a rule empty or not one of the four criteria | `coverage_rule_invalid` |
| `fixed` booleans not one for each row | `coverage_fixed_rows` |
| `protect` or a rank `fixed` with no `priority` | `coverage_priority_required` |
| `priority` naming no column | none: R stops with its own text; Python raises KeyError (A-10, RULES B-2) |
| a missing value in `priority` | `coverage_priority_missing` |
| `main_part` not one geometry for each row | `coverage_main_part_invalid` |
| `overrides` without its columns | `coverage_overrides_columns` |
| `overrides` rows naming a missing feature, a wrong owner or a pair twice | `coverage_overrides_invalid` |
| `overrides` rows naming a pair with no overlap | `coverage_overrides_no_overlap` |
| two fixed features that overlap by `min_area` or more | `coverage_fixed_overlap` |
| a protected feature left with no area | `coverage_protected_empty` |
| R only: `precision` above 0 and no geos package | `coverage_geos_required` |
| one of `max_gap`, `part_max`, `min_area`, `erode_frac`, `precision` missing | `coverage_number_missing` |
| one of the five not one number | `coverage_number_invalid` |
| one of the five below 0, or `erode_frac` above 1 | `coverage_number_range` |

`id_missing` and `no_id_column` are the keys `hy()` and `as_hy` raise; the other keys were drafted for this function from the text of the hf_to_gf function's stops, for the maintainer to read (RULES P-4).

## References

- R source: `R/clean_coverage.R` and `tests/testthat/test-clean_coverage.R` in the hf_to_gf repository, the function as it ran on a coverage of 6.35 million reference catchments. Its tiled driver for coverages too large for one call is not part of this function.
- `algorithms/dissolve_polygons.md` (the pattern of this description, the buffer's 30 segments per quarter circle, the tie rule of its largest part), `algorithms/check_valid.md` (the repair), `algorithms/st_compatibalize.md` (no CRS), `algorithms/hy_capabilities.md` (the pattern `hy`).
- OGC Simple Feature Access, Part 1 (OGC 06-103r4): polygons, rings and validity.
- GEOS contributors, GEOS computational geometry library, Open Source Geospatial Foundation, https://libgeos.org/: overlay noding on a precision grid, polygonize, buffer.
- sf: `st_make_valid`, `st_buffer`, `st_relate`, `st_intersects`; the geos R package, `geos_unary_union_prec`; shapely 2.1: `set_precision`, `union_all` with `grid_size`, `polygonize`, `make_valid`, `buffer`.
- SPEC A-8, A-9, A-10, A-13, D-1, D-13, D-14, G-2, G-4, G-10, G-13, G-14, I-1, I-11, K-1, K-6, S-4, S-8.

## Worked example

Fixture `fixtures/clean_coverage_overlap.gpkg`, EPSG:5070, two squares, `rank` 1 and 2, the geometry stored as `geometry`:

| id | square (x from, x to; y 0 to 1,000) | area (m²) |
| --- | --- | --- |
| 1 | 0 to 1,000 | 1,000,000 |
| 2 | 900 to 2,500 | 1,600,000 |

`clean_coverage(x)` returns two rows in the order of the input:

| id | geometry | area (m²) |
| --- | --- | --- |
| 1 | POLYGON ((0 0, 0 1000, 900 1000, 1000 1000, 1000 0, 900 0, 0 0)) | 1,000,000 |
| 2 | POLYGON ((1000 0, 1000 1000, 2500 1000, 2500 0, 1000 0)) | 1,500,000 |

The faces are the strip from 900 to 1,000, under both squares, and the two squares' remainders. Feature 1 is the smaller, 1,000,000 m² against 1,600,000, so `smallest_area` gives it the strip of 100,000 m². It gains a vertex at each end of the edge at x 900, where feature 2 met it; the vertex order shown is one of several and does not bind. `coverage_log(x)` is one row: `overlap`, from 2, to 1, `area` 100,000, `share` 0.1 (100,000 over feature 1's 1,000,000, the smaller input area), `rule` `smallest_area`. `coverage_gaps(x)` has zero rows.
