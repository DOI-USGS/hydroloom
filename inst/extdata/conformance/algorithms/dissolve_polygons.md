---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# dissolve_polygons

## Signature

R: `dissolve_polygons(polys, ...)`, an S3 generic with methods `dissolve_polygons.sf(polys, group_id = NULL, .fns = NULL, max_hole_area = Inf, gap_tolerance = 0, single_polygon = FALSE, work_crs = 5070, ...)` and `dissolve_polygons.sfc(polys, max_hole_area = Inf, gap_tolerance = 0, single_polygon = FALSE, work_crs = 5070, ..., groups = NULL)`, and a default method that stops.

| argument | type | default |
| --- | --- | --- |
| `polys` (Python `polygons`) | polygons (R: an sf table or an sfc geometry list; Python: a GeoDataFrame with an active geometry column, or a GeoSeries) | required |
| `group_id` | the name of a column of `polys`, or none | none: every polygon in one group |
| `.fns` (Python `fns`) | R a named list of functions, Python a mapping of column name to callable, or none | none |
| `max_hole_area` | area in square meters | `Inf` |
| `gap_tolerance` | length in meters | `0` |
| `single_polygon` | flag | `FALSE` |
| `work_crs` | a coordinate reference system: R anything `sf::st_crs()` reads, Python anything `GeoSeries.to_crs()` reads; or none (R `NULL`, Python `None`), the CRS of `polys` | R `5070`, which warns when left unset (Preconditions); Python none (required) |

Python (ROADMAP §2, phase 3; SPEC A-9): `dissolve_polygons(polygons, *, group_id=None, fns=None, max_hole_area=math.inf, gap_tolerance=0.0, single_polygon=False, work_crs)`, returning an object of the type of `polygons`. The first argument is the phase-3 operand noun (A-9). `fns` is R's `.fns` without its dot, which no Python name can start with (A-9). `work_crs` is keyword-only and has no default (SPEC G-5; RULES B-5): omitting it raises `dissolve_work_crs_required`, whose text names EPSG:5070 as the usual choice for the conterminous United States, so the implementation holds a private sentinel as the default and raises on it; no caller passes the sentinel. R's `...` passes nothing, and R's `groups`, which the sf method uses to pass its group column to the sfc method, has nothing to do in Python, so neither is in the Python signature (RULES B-5). Python takes a GeoSeries as R takes an sfc. The input is not changed.

Return, from an sf table or a GeoDataFrame: a table of the same class with one row per group (Definition), R an sf data frame with row names 1 to n, Python a GeoDataFrame on a `RangeIndex`. Its columns are the `group_id` column, when given, with each group's value and the input column's type (R a factor stays a factor; Python the input dtype), then one column per `.fns` entry in entry order, named for it and holding that function's value for the group; then the geometry, under the input's active geometry column name (G-14), in the CRS of `polys`. With neither `group_id` nor `.fns`, the table has the geometry alone. From an sfc or a GeoSeries: one geometry per group, R an sfc whose names are the group values, Python a GeoSeries on a `RangeIndex` with the input's name. Each geometry is a `POLYGON` or a `MULTIPOLYGON`, valid (Postconditions).

The expectation layer holds the attribute columns and the geometry, under `geometry: true`, and a case whose fixture stores its geometry as `geometry`, or as `geom`, gives that `geometry_name` (S-4). The geometry compares under `geometry_compare: area` (S-4): each feature's type, number of parts, and number of holes exactly, and the planar area of its symmetric difference with the stored feature within the case `atol`, in square units of the result's CRS, since the union binds as a point set and not as a vertex order (Algorithm, step 4). A function of each group's column values is not a literal a manifest case can carry (S-4 `args`), so `.fns` is tested in each language's own suite, `tests/testthat/test_dissolve_polygons.R` and Python's tests of the GeoDataFrame form, against the Postconditions; so is the sfc and GeoSeries form, since the harness reads every fixture as a table.

No named kernel (K-6). ROADMAP §2 names `coverage_union_all` with a `union_all` fallback, `get_interiors` and a `Polygon` rebuild for holes, `buffer(+d).buffer(-d)` for gaps, `get_parts` and `area` for the largest part, and `groupby` for summaries; Algorithm says which of these bind and how.

## Preconditions

The function reads the geometry, whatever its column is named (G-14), the CRS, the `group_id` column, and the columns `.fns` names. It reads no vocabulary term, needs no `id` and no topology, and the input does not go through `hy()` or `as_hy`; a column named `id` or `COMID` is not read and is not in the result unless a `.fns` entry summarises it. The pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). The A-4 code tables have no row for it, as they have none for `check_valid`. What is raised, each in both languages unless said; which comes first on an input with two of these problems does not bind:

- `polys` with no geometry (R: neither an sf object nor an sfc; Python: neither a GeoDataFrame with an active geometry column nor a GeoSeries): stop with `dissolve_geometry_required`, a representation error in both languages.
- A feature that is not a `POLYGON` or `MULTIPOLYGON`, by each feature's own type (a line, a point, a `GEOMETRYCOLLECTION`, an empty collection): stop with `dissolve_not_polygon`, naming the types found.
- A feature with empty geometry (`POLYGON EMPTY`, `MULTIPOLYGON EMPTY`; Python also a missing geometry, `None`): stop with `dissolve_geometry_empty`, counting them. An empty polygon is what `check_valid` returns for a polygon of no area (`algorithms/check_valid.md`, Edge cases); G-13 makes a geometry-requiring function stop on it, and a union would otherwise drop it unseen and return an empty geometry for a group of only empty polygons.
- `group_id` naming no column: R stops with "group_id column '<name>' not found in polys", a text with no key; Python raises `KeyError` carrying the name, with no catalog key (A-10, RULES B-2). A GeoSeries has no columns, so in Python a `group_id` or `fns` given with a GeoSeries raises `KeyError` the same way; R's sfc method takes `group_id` and `.fns` through `...` and ignores them, as 1.3.0 did.
- `.fns` not a named list (Python: `fns` not a mapping whose values are callable): stop with `dissolve_fns_invalid`. A `.fns` name that is not a column: R stops with ".fns column(s) not found in polys: <names>", a text with no key; Python raises `KeyError` carrying the first such name (A-10, RULES B-2).
- A `.fns` name equal to `group_id` or to the name of the active geometry column of `polys`: stop with `dissolve_fns_name_taken`, naming those names in `.fns` order. The result holds the group column and the geometry under those names (Signature), so a summary of the same name would replace one of them or be replaced by it.
- `max_hole_area` or `gap_tolerance` missing (R `NULL`, `NaN`, or `NA` of any type, `NA_character_` included; Python `None`, `NaN`, or `pd.NA`): stop with `dissolve_number_missing`, naming the argument, `max_hole_area` where both are missing. A missing number has no reading as an area or a distance, and a comparison with it would skip the gap step and remove every hole.
- `max_hole_area` or `gap_tolerance` present and not one number (R: not numeric, such as a character string or a logical, or numeric of a length other than one; Python: not an `int` or a `float`, numpy's included, such as a `str`, a `bool`, or a list): stop with `dissolve_number_invalid`, naming the argument, `max_hole_area` where both are. Neither is converted: a text that spells a number, such as `"400"`, stops, and `TRUE` is not read as 1. Where an argument is both, as R `c(NA, 1)`, it is missing.
- `work_crs` not given (SPEC G-5): R warns with `dissolve_work_crs_default` and works in EPSG:5070, its 1.3.0 default, for one minor release, then stops; Python raises `dissolve_work_crs_required` (ROADMAP §4, the `work_crs` row; RULES B-5).
- The working CRS, `work_crs` or the CRS of `polys` where `work_crs` is none, geographic (G-4, G-5): Python raises `dissolve_crs_geographic`, a `CRSError`. R warns with `dissolve_crs_geographic_degrees` and does as 1.3.0 did for one minor release, then stops: `gap_tolerance` is read in degrees, each step runs on the plane of longitude and latitude, and a hole's area is sf's geodesic area in square meters (Algorithm, step 6).
- `polys` with no CRS, read as `algorithms/st_compatibalize.md` (Definition) reads it: R `is.na(sf::st_crs(x))` or Python `x.crs is None`, or a CRS that is not geographic and whose axes carry no unit of length with a known factor to meters, such as the undefined Cartesian system a GeoPackage written without a CRS reads back with. With a `work_crs`, stop with `dissolve_crs_missing` in both languages, a `CRSError` in Python: there is no transformation from an unknown system. With `work_crs` none, Python raises `dissolve_crs_missing`; R warns with `dissolve_crs_missing_meters` and reads the coordinates as meters, as 1.3.0 did, for one minor release, then stops (ROADMAP §4).

A CRS pair with no transformation between them stops in PROJ, as in `st_compatibalize`, and a GEOS error in the union or the buffer stops with GEOS's text; neither binds or has a case.

`max_hole_area` and `gap_tolerance` are not otherwise checked: a `max_hole_area` of zero or less keeps every hole, and a `gap_tolerance` of zero or less skips the gap step (Algorithm).

In both languages the text of every keyed stop and warning comes from `remedies.json` by key (A-10).

## Definition

Roxygen: dissolves (unions) a set of polygons, optionally by group, fills interior holes below a configurable area threshold, and returns clean, valid polygon geometry, for merging catchments, HUC boundaries, or other polygon coverages where sliver gaps and pinhole holes are artifacts rather than real features.

A group is the set of rows sharing one value of the `group_id` column; with no `group_id`, every row is one group, and zero rows are zero groups. A missing value (R `NA`, Python `None` or `NaN`) is a group value like any other, so the rows missing it form one group. The groups are in the order their values first appear in input row order (D-14).

Each group's geometry is its polygons' union, in the working CRS (`work_crs`, or the CRS of `polys` where `work_crs` is none), taken through, in this order: the repair of `check_valid`; where `gap_tolerance` is above zero, an expansion by `gap_tolerance` meters followed by a contraction by the same distance, which closes gaps between the polygons narrower than twice that distance and rounds their concave corners, then the repair again; the removal of every hole whose area is below `max_hole_area` square meters; where `single_polygon` is true, the keeping of the largest part alone; and the repair a last time, with the transform back to the CRS of `polys`. Each step is per group, on the plane.

Each `.fns` entry's function is applied, once per group, to the values of its column in that group's rows in input row order; its one value is the group's cell.

## Algorithm

1. Checks, as Preconditions state.
2. R: turn s2 off (`sf::sf_use_s2(FALSE)`) and restore it on exit.
3. Find the working CRS and its meters per unit, `f`: from the CRS's axis unit, by its exact factor (G-2, G-4), 1 for meters, 1200/3937 for the US survey foot of EPSG:2264. In R, 1 where the working CRS is geographic or there is none (Preconditions). Where `work_crs` is given, transform `polys` to it.
4. Union each group's polygons. Binding is the result, not the library call: a valid polygonal geometry whose point set is the union of the group's polygons, as GEOS's overlay union gives it (R `sf::st_union()`, or with the geos package installed `geos::geos_unary_union()` of the group's collection, as 1.3.0 does; Python `shapely.union_all`). Python may compute it with `shapely.coverage_union_all`, which is several times faster on a clean coverage (`benchmarks/wbd/RESULTS.md`, "Union results"), on the condition that the fallback tests validity as well as catching the exception: where `coverage_union_all` raises a `GEOSException`, or returns a geometry `shapely.is_valid` rejects, the group is unioned again with `union_all`. On WBD HUC12 polygons `coverage_union_all` raised on 13 of 313 HUC8 groups and returned a result not valid without raising on 18 more, with more parts than the union (region 13 HUC4: 62 against 12); where it returned a valid result, its symmetric difference with `union_all`'s was under 1 m² in every group (`benchmarks/wbd/RESULTS.md`, "The inputs as coverages"). On the Walker Lake catchments the two give the same polygons with a different start vertex and ring order, which `geometry_compare: area` reads as equal; after the gap step, whose buffer rewrites the rings, they agree in every coordinate.
5. Repair the union with `check_valid` (`algorithms/check_valid.md`, Definition, steps 1 to 6), with no `out_prj`. What it returns here is a valid non-empty `POLYGON` or `MULTIPOLYGON`, since every input feature is a non-empty polygon (Preconditions).
6. Where `gap_tolerance > 0`: buffer by `d = gap_tolerance / f`, then by `-d`, each with GEOS's buffer at round joins and 30 segments per quarter circle (R `sf::st_buffer(x, d, nQuadSegs = 30)`, sf's default; Python `shapely.buffer(x, d, quad_segs=30)`, where shapely's default is 8); then `check_valid` again. The segment count binds: at a 1 m gap tolerance the two counts give different part counts on WBD HUC12 polygons in regions 01 and 18 (region 18 HUC4: 32 parts at 30 against 17 at 8), and Python at 30 gives R's part count in every row (`benchmarks/wbd/RESULTS.md`, "After the fill steps").
7. Where `max_hole_area > 0`: in each part, keep the interior rings whose area is at least `max_hole_area` and remove the rest; `Inf` removes every hole. A hole's area is the planar area of the polygon its ring bounds, in square units of the working CRS, times `f²`, so square meters (G-2): R `sf::st_area()` of the ring's polygon converted to `m^2` by units, Python `shapely.area(Polygon(ring)) * f**2` over `get_interiors`. A hole of exactly `max_hole_area` is kept. The parts are rebuilt from their shells and kept holes in stored order, a `MULTIPOLYGON` staying one; a part that sat in a removed hole, an island in a filled lake, now overlaps the filled part, and step 9's repair merges them.
8. Where `single_polygon` is true and the geometry is a `MULTIPOLYGON`: keep the part of largest planar area in the working CRS. Tie rule: among parts of exactly equal area, the one whose bounding box has the smallest minimum x, then the smallest minimum y, then the first in stored order. A `POLYGON` is kept as it is.
9. Repair with `check_valid`, with `out_prj` the CRS of `polys`, which transforms back where `work_crs` was given (`check_valid.md`, Definition, step 5).
10. Summaries (`.fns`): per group in group order, each function on its column's values in the group's rows; R builds the column from the values (a list column where one is not of length one), Python from the values as returned, the group's rows passed as a Series.
11. Build the result (Signature): group values in group order, the `.fns` columns, the geometry under the input's name.

Binding: the stops and warnings of step 1, the order of steps 4 to 9 (the buffer, the hole removal, and the largest part do not commute), the result of step 4, the buffer's segment count, the hole comparison (at least `max_hole_area` kept) and its square meters, the largest-part tie rule, the CRS factor of step 3, and the group order. There is no sentinel and no D rule beyond D-14 (groups in first-appearance order).

## Postconditions

- From a table: one row per distinct group value in `polys`, the missing value one of them, in the order each first appears; with no `group_id`, one row, or zero rows for zero rows of input. The `group_id` column holds those values with the input column's type. Python on a `RangeIndex`.
- Every geometry of the result is a valid, non-empty `POLYGON` or `MULTIPOLYGON` by GEOS's test on the plane (R `sf::st_is_valid()` with s2 off, Python `shapely.is_valid()`), with no multipart geometry of one part.
- The result's CRS is that of `polys`, and its active geometry column has the input's name (G-14).
- With `gap_tolerance` 0, `max_hole_area` 0, and `single_polygon` false: each group's geometry covers the union of its polygons, its symmetric difference with that union of zero area within D-13, after the transform back where `work_crs` is given.
- With `max_hole_area` above zero: no hole of the result has area below `max_hole_area` square meters, its area taken as step 7 takes it, in the working CRS; with `Inf`, no geometry has a hole.
- With `single_polygon` true: every geometry is a `POLYGON`.
- Each `.fns` column holds, per group, its function's value on that group's column values.
- R: `sf::sf_use_s2()` has the same value after the call as before.
- Python: `polygons` is unchanged after the call.
- A zero-row table that meets the Preconditions returns zero rows, with the `group_id` column of its input type and each `.fns` column of the type its function returns on an empty column, in the CRS of `polys` (I-11).

## Complexity

O(v log v) time in the number of vertices v of a group for the overlay union, the repair, and the buffer, each a GEOS operation per group; O(v) for a coverage union where it holds, the hole areas, and the transform. O(v) space for the union and the copies the steps make.

## Edge cases

- The worked example (`dissolve_polygons_worked_example`): groups in first-appearance order, a shared edge dissolved, two disjoint squares kept as two parts. With no `group_id` (`dissolve_polygons_all`), one row holding all three parts and no attribute column. With `single_polygon` (`dissolve_polygons_single`), group a's two squares tie in area and the one at x 300 is kept, the one whose bounding box starts farther west, though the other comes first in the input. R 1.3.0 kept the first part in GEOS's order (an accident, RULES B-3).
- The parts `single_polygon` drops, such as the coastal island catchments of a HUC12, are lost from the geometry, but their rows still count in the `.fns` columns, so an `areasqkm` sum includes catchments whose geometry was dropped.
- A work CRS other than the input's (`dissolve_polygons_work_crs`): the squares unioned in EPSG:3857 and returned in EPSG:5070, the transform there and back moving coordinates by well under a millimeter.
- Holes (`dissolve_polygons_holes_removed`, `_holes_kept`, `_holes_threshold`): a square with holes of 100, 400, and 10,000 m²; four rectangles whose union encloses a hole of 100 m²; a lake of 40,000 m² holding an island of 10,000 m². The default `Inf` removes every hole, the union's own included, and the island merges into its filled lake, leaving one `POLYGON`; `max_hole_area = 0` keeps them all, the island a part of its own; 400 removes the holes of 100 m² and keeps the one of exactly 400 and the larger ones.
- A hole that is real: where one group encloses another, as a basin encloses an internally drained catchment of another terminal group, or an island sits in a waterbody, the default `max_hole_area = Inf` fills the hole, and the two results then overlap, the enclosed area counted in both. `max_hole_area = 0`, or an area below the smallest real hole, keeps the results a coverage.
- Gaps (`dissolve_polygons_gap_none`, `_gap`, `_gap_narrow`): two 100 m squares 2 m apart stay two parts at a `gap_tolerance` of 0 and of 0.9 m, and become one polygon at 5 m, with rounded corners on the bridge that differ by about 0.08 m² between 8 and 30 segments per quarter circle.
- Gaps between neighbors: each group's gap step runs on its own, so with `gap_tolerance > 0` it fills the group's concave notches along a boundary it shares with a neighbor, neighboring results can overlap, and the results are no longer a coverage (no gaps and no overlaps). A result's area is then not the group's drainage area; `.fns = list(areasqkm = sum)` gives that.
- Feet (`dissolve_polygons_feet_holes`, `_feet_gap`): in EPSG:2264, `max_hole_area = 20` square meters removes a hole of 100 square feet (9.29 m²) and keeps one of 400 (37.16 m²), and `gap_tolerance = 1` m (3.28 ft) closes a 4 ft gap. R 1.3.0 read both in feet: it kept both holes and left the gap (ROADMAP §4, the units row; SPEC G-2).
- A missing group value (`dissolve_polygons_missing_group`): its two squares form the second group, as row 2 is the first to miss it. R 1.3.0 selected the group's rows with `==`, which is never true for `NA`, and returned `POLYGON EMPTY` for it, with `NA` in each `.fns` column (an accident, RULES B-1, B-3).
- An integer group column (`dissolve_polygons_integer_group`): 2, then 1, as integers. R 1.3.0 returned every group column as character, from the names of its sfc (RULES B-4; ROADMAP §4, the units row).
- The geometry column name: the Walker Lake fixture stores its geometry as `geom`, and the result keeps the name (`dissolve_polygons_walker`, G-14). R 1.3.0 returned `geometry` whatever the input called it (ROADMAP §4, the units row).
- Zero rows (`dissolve_polygons_zero_rows`, I-11): zero rows with the group column. R 1.3.0 stopped inside R ("attempt to set an attribute on NULL") with a `group_id` (an accident, RULES B-3).
- An empty polygon among squares (`dissolve_polygons_empty`): stop. R 1.3.0 unioned it away, and returned `POLYGON EMPTY` for a group of only empty polygons. On the WBD HUC12 polygons of four HU2 regions, `check_valid` returns no empty HUC12 polygon and none from a collection (`benchmarks/wbd/RESULTS.md`, "`check_valid` on the HUC12 input"), so the stop comes only from an input that was not valid, such as a polygon of no area (`check_valid_worked_example`, row 6), which is why a caller drops the empty rows `check_valid` returns before the call (the key's fix).
- A line among squares (`dissolve_polygons_not_polygon`): stop. R 1.3.0 tested only the column's type, so a line in a column of mixed types (`sfc_GEOMETRY`) passed and was unioned away (an accident, RULES B-1, B-3); a column of points or lines alone stopped then as now.
- No geometry (`dissolve_polygons_no_geometry`): stop. R 1.3.0 stopped with "polys must be sf or sfc".
- `.fns` not a named list: stop with `dissolve_fns_invalid`, with no manifest case. A case's argument names must start with a letter (`manifest.schema.json`), so no case can pass `.fns`, and the Python harness has no mapping of `.fns` to `fns`; `tests/testthat/test_dissolve_polygons.R` and Python's tests check the key.
- A `.fns` name equal to `group_id` or to the geometry column's name: stop with `dissolve_fns_name_taken`, with no manifest case for the same reason, and the same tests check the key. R 1.3.0 returned the group values twice, as `grp` and `grp.1`, with no summary, for the `group_id` name; dropped the summary with no word for `geometry`; and for another geometry name stopped in `rename_geometry()` with text about its argument `g` (an accident, RULES B-1, B-3).
- A missing `max_hole_area` or `gap_tolerance` (`dissolve_polygons_hole_area_nan`, `_gap_nan`, each `NaN`; `dissolve_polygons_hole_area_null`, a YAML `null`, which R reads as `NULL` and Python as `None`): stop. R 1.3.0 stopped inside R ("missing value where TRUE/FALSE needed") on `NA` and `NaN`, and R before M6h run 5 stopped inside R on `NULL` ("argument is of length zero") (an accident, RULES B-3). R `NA` and Python `pd.NA` have no case: `[null]` reads as R `NA` but as a Python list, so `tests/testthat/test_dissolve_polygons.R` and Python's tests check them.
- A number argument that is not a number (`dissolve_polygons_hole_area_text`, `"400"`; `dissolve_polygons_gap_text`, `"5"`; `dissolve_polygons_gap_vector`, `[1, 2]`): stop. R before M6h run 5 compared a text `max_hole_area` with each hole's area as text, so on the holes fixture `"400"` removed the hole of 10,000 m², `"10000"` sorting before `"400"`, and returned the wrong polygon with no word (RULES B-1); it stopped inside R on a text `gap_tolerance` ("non-numeric argument to binary operator") and on a vector ("the condition has length > 1"), and read `TRUE` as 1 (accidents, RULES B-3).
- `work_crs` not given (`dissolve_polygons_work_crs_default`, R; `_work_crs_required`, Python).
- A geographic working CRS (`dissolve_polygons_geographic`, R; `_geographic_python`, Python): two one-degree squares in EPSG:4326 with `work_crs` none. R also warns from sf that it buffers and unions longitude and latitude as planar.
- No CRS (`dissolve_polygons_no_crs`, R; `_no_crs_python`, Python): two squares with GDAL's undefined Cartesian CRS and `work_crs` none. With `work_crs = 5070` (`dissolve_polygons_no_crs_work_crs`), stop in both; R 1.3.0 stopped in sf with "cannot transform sfc object with missing crs".
- A real catchment coverage (`dissolve_polygons_walker`, `_walker_gap`): the 62 Walker Lake catchments, a generalized sample of NHDPlusV2 catchments in EPSG:5070, dissolved into the three basins of the roxygen example, one `POLYGON` each, with and without a 1 m gap step; at 1 m, 8 and 30 segments per quarter circle differ by 0.11 to 0.13 m² per basin, above the cases' 0.01 m².
- One polygon: its group's geometry is the polygon repaired, with its holes filled by the default `max_hole_area`.
- `.fns` with no `group_id`: one row, each function on its whole column. A function that returns more than one value: R a list cell, Python the object returned; neither binds.
- R's sfc method with `groups`: one geometry per distinct value, named by it, a missing value one of them; `tests/testthat/test_dissolve_polygons.R` checks it.
- R: the union runs in the geos package's GEOS when geos is installed and in sf's otherwise (GEOS 3.11.1 and 3.14.1 in the benchmark), with the same counts on WBD; the pixi environment that writes the expectation layers has no geos, so the layers come from `sf::st_union()`.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| `polys` with no geometry | `dissolve_geometry_required` |
| a feature that is not a polygon | `dissolve_not_polygon` |
| a feature with empty or missing geometry | `dissolve_geometry_empty` |
| `.fns` not a named list (Python: a mapping of callables) | `dissolve_fns_invalid` |
| a `.fns` name equal to `group_id` or to the geometry column's name | `dissolve_fns_name_taken` |
| `max_hole_area` or `gap_tolerance` missing (R `NULL`, `NA`, or `NaN`; Python `None`, `NaN`, or `pd.NA`) | `dissolve_number_missing` |
| `max_hole_area` or `gap_tolerance` not one number | `dissolve_number_invalid` |
| `group_id`, or a `.fns` name, naming no column | none: R stops with its own text; Python raises KeyError (A-10, RULES B-2) |
| `work_crs` not given (R warning, for one minor release) | `dissolve_work_crs_default` |
| `work_crs` not given (Python) | `dissolve_work_crs_required` |
| a geographic working CRS (R warning, for one minor release) | `dissolve_crs_geographic_degrees` |
| a geographic working CRS (Python) | `dissolve_crs_geographic` |
| no CRS and `work_crs` none (R warning, for one minor release) | `dissolve_crs_missing_meters` |
| no CRS: with a `work_crs`, and in Python always | `dissolve_crs_missing` |

All thirteen were drafted for these stops and warnings (agent-drafted, for the M6 read; RULES P-4), `dissolve_fns_name_taken` and `dissolve_number_missing` in M6h run 4, `dissolve_number_invalid` in M6h run 5, which also widened `dissolve_number_missing` to `NULL`, `None`, and `pd.NA`.

## References

- R source: `R/dissolve_polygons.R` (`dissolve_polygons`, `dissolve_impl`, `union_geom`, `remove_small_holes`, `remove_holes_from_polygon`, `keep_largest_polygon`, `summarise_attrs`, `check_dissolve_geometry`, `dissolve_crs_meters`), `R/utils.R` (`crs_undefined`, `rename_geometry`), and `R/check_valid.R`.
- Tests: `tests/testthat/test_dissolve_polygons.R`.
- `benchmarks/wbd/RESULTS.md`: the WBD dissolve benchmark on 13,010 HUC12 polygons of four HU2 regions, which R path 1.3.0 takes, `coverage_union_all` against `union_all`, the segment count, and what `check_valid` returns on HUC12 input.
- U.S. Geological Survey, Watershed Boundary Dataset, staged GeoPackages by HU2, The National Map, https://prd-tnm.s3.amazonaws.com/StagedProducts/Hydrography/WBD/HU2/GPKG/ (as read by the benchmark).
- OGC Simple Feature Access, Part 1 (OGC 06-103r4): polygons, their rings and validity.
- GEOS contributors, GEOS computational geometry library, Open Source Geospatial Foundation, https://libgeos.org/: overlay union, coverage union, and buffer.
- sf documentation: `st_union`, `st_buffer` (`nQuadSegs = 30`), `st_area`, `st_transform`, `sf_use_s2` (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)); shapely 2.1 documentation: `union_all`, `coverage_union_all`, `buffer` (`quad_segs`), `get_interiors`, `get_parts`, `area`, `is_valid`.
- PROJ contributors, PROJ coordinate transformation software library, https://proj.org/, doi:10.5281/zenodo.5884394.
- Descriptions: `algorithms/check_valid.md` (the repair of steps 5, 6 and 9, and what it returns for a polygon of no area), `algorithms/st_compatibalize.md` (no CRS), `algorithms/hy_capabilities.md` (`any` with `geom`).
- SPEC A-9, A-10, D-13, D-14, G-2, G-4, G-5, G-13, G-14, I-11, K-6, S-4; RULES B-1, B-2, B-3, B-4, B-5, P-3, P-4.

## Worked example

Fixture `fixtures/dissolve_polygons_squares.gpkg`, EPSG:5070, four 100 m squares with a text `grp`, the geometry stored as `geometry`:

| row | grp | square (x from, x to; y 0 to 100) |
| --- | --- | --- |
| 1 | b | 0 to 100 |
| 2 | a | 500 to 600 |
| 3 | b | 100 to 200 |
| 4 | a | 300 to 400 |

`dissolve_polygons(x, group_id = "grp", work_crs = NULL)` returns:

| grp | geometry | area (m²) |
| --- | --- | --- |
| b | POLYGON ((0 0, 0 100, 200 100, 200 0, 0 0)) | 20,000 |
| a | MULTIPOLYGON (((500 100, 600 100, 600 0, 500 0, 500 100)), ((300 100, 400 100, 400 0, 300 0, 300 100))) | 20,000 |

b comes first, as row 1 is b. Its two squares share the edge at x 100, so their union is one rectangle. a's squares are 100 m apart, so its union keeps two parts; the vertex order shown is R's (`sf::st_union()` and the repair) and does not bind. With `single_polygon = TRUE`, a's parts tie at 10,000 m², and the square from 300 to 400 is kept, its bounding box starting at the smaller x.
