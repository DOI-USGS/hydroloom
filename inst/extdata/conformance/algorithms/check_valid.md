---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# check_valid

## Signature

R: `check_valid(x, ...)`, an S3 generic with methods `check_valid.sf(x, out_prj = sf::st_crs(x), ...)` and `check_valid.sfc(x, out_prj = sf::st_crs(x), ...)`, and a default method that returns `NULL` for `NULL` and stops on anything else.

| argument | type | default |
| --- | --- | --- |
| `x` | geometry of any simple feature type (R: an sf table or an sfc geometry list; Python: a GeoDataFrame with an active geometry column, or a GeoSeries) | required |
| `out_prj` | a coordinate reference system: R anything `sf::st_crs()` reads (a `crs`, an EPSG code, a WKT or PROJ string), Python anything `GeoSeries.to_crs()` reads (a pyproj `CRS`, an EPSG code, a string) | R the CRS of `x`; Python `None`, the CRS of `x` |

Python (ROADMAP §2, phase 3; SPEC A-9): `check_valid(x, *, out_prj=None)`, returning an object of the type of `x`. The first argument keeps R's name: the function takes any geometry, so no one operand noun of A-9 (`points`, `lines`, `polygons`) names it. `out_prj` is keyword-only. R's `...` passes nothing and is not in the Python signature (RULES B-5). Python takes a GeoSeries as R takes an sfc. R returns `NULL` for `NULL`, which `dissolve_polygons` and pipelines that pass an optional geometry rely on; Python raises on `None` as on any other input without geometry (B-5). The input is not changed.

Return: `x` with its geometry repaired (Definition). An sf table or GeoDataFrame keeps its rows, their order, every other column with its values, and its class: R the classes of `x` (an `hy` table stays `hy`, with `sf` first in the class vector), Python a GeoDataFrame on the index of `x`. Its active geometry column keeps its name (G-14). An sfc or GeoSeries comes back as an sfc or a GeoSeries of the same length, Python on the index of `x` and with its name. One feature is returned for each input feature, in input order (D-14).

The expectation layer holds the attribute columns and the geometry, under `geometry: true`, and a case whose fixture stores its geometry as `geometry` gives that `geometry_name` (S-4). The geometry is what the function writes, so every case but the stops compares it. Untransformed coordinates compare exactly: they are what GEOS gives for the repair, the zero buffer, and the zero-tolerance simplification (Definition), and both packages call the same GEOS operations, sf through its GEOS bindings and Python through shapely; the layers were written with GEOS 3.14.1 in both. Transformed coordinates compare within the case `atol`, in the units of the result's CRS (S-4, D-13). Both harnesses read a layer that mixes `POLYGON` and `MULTIPOLYGON` with each feature's own type: R reads with `promote_to_multi = FALSE`, which GeoPandas does by default.

No named kernel (K-6). ROADMAP §2 names `make_valid`, `get_parts` filtered by type, and `to_crs`. The Python body is shapely's `force_2d`, `is_valid`, `make_valid(method="structure", keep_collapsed=True)`, the parts kept by dimension, `buffer(0)`, `GeoSeries.to_crs`, and `simplify(0, preserve_topology=False)`; the `method` argument of `make_valid` needs shapely 2.1 or later on GEOS 3.10 or later. R calls `sf::st_zm`, `sf::st_is_valid`, `sf::st_make_valid(geos_method = "valid_structure", geos_keep_collapsed = TRUE)`, `sf::st_buffer(x, 0)`, `sf::st_transform`, and `sf::st_simplify(preserveTopology = FALSE, dTolerance = 0)`, with `sf::sf_use_s2(FALSE)` for the whole call and the setting restored on exit.

## Preconditions

The function reads the geometry, whatever its column is named (G-14), and the CRS; it reads no attribute column, needs no `id` and no topology, and the input does not go through `hy()` or `as_hy`. The pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- `x` with no geometry (R: neither an sf object nor an sfc, `NULL` aside; Python: neither a GeoDataFrame with an active geometry column nor a GeoSeries, `None` included): stop with `check_valid_geometry_required`, a representation error in both languages.
- `out_prj` naming a CRS other than that of `x`, where `x` has no CRS: stop with `check_valid_crs_missing`. No CRS is read as `algorithms/st_compatibalize.md` (Definition) reads it: R `is.na(sf::st_crs(x))` or Python `x.crs is None`, or a CRS that is not geographic and whose axes carry no unit of length with a known factor to meters, such as the undefined Cartesian system a GeoPackage written without a CRS reads back with. Python raises `CRSError`. An `out_prj` with no CRS (R `NA`, Python `None`) is read as not given, so the coordinates keep the CRS of `x`.

A feature of a type outside the seven simple feature types of OGC 06-103r4 (a curve or a surface such as a TIN) stops in GEOS, through sf or shapely, with the library's text; this does not bind and has no case. A CRS pair with no transformation between them stops in PROJ, as in `st_compatibalize`; this does not bind either.

Otherwise the CRS is not checked: nothing is measured, so a geographic CRS is read on the plane as a projected one is (G-4 binds a distance-taking function), and the tolerances of the buffer and the simplification are zero in any unit.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: validates sf geometry, repairs invalid features, unifies geometry types, and optionally reprojects. Handles GEOMETRYCOLLECTION artifacts from `st_make_valid()` by keeping the parts of each feature's own geometry dimension.

This is the explicit repair step of SPEC G-13. Each output feature is its input feature taken through these six operations, in this order, each one per feature and on the plane whatever the CRS:

1. Z and M are dropped: the result has X and Y only.
2. A feature that is not valid, by GEOS's test of simple feature validity (OGC 06-103r4) on the plane, is replaced by GEOS's repair with the structure method, collapsed parts kept: R `sf::st_make_valid(geos_method = "valid_structure", geos_keep_collapsed = TRUE)`, the sf defaults, and Python `shapely.make_valid(method="structure", keep_collapsed=True)`. A valid feature is not repaired. A missing validity (R `NA`, a geometry GEOS cannot read) counts as not valid.
3. Each feature keeps its own dimension, read from its input type after step 1: 0 for `POINT` and `MULTIPOINT`, 1 for `LINESTRING` and `MULTILINESTRING`, 2 for `POLYGON` and `MULTIPOLYGON`, and for a `GEOMETRYCOLLECTION` the highest of its parts at any depth. An empty geometry has the dimension of its type, an empty collection none. After step 2, a feature of its own dimension that is not a collection is kept. A collection is replaced by its non-empty parts of the feature's dimension, at any depth and in stored order, with each multipart member split into its parts: one part as itself, more as the multipart type of that dimension holding them in that order. Any other feature, and a collection with no such part, is replaced by an empty geometry of the single type of the feature's dimension, `POINT EMPTY`, `LINESTRING EMPTY`, or `POLYGON EMPTY`. A feature with no dimension (an empty collection) is left as it is by this step and step 4.
4. Each feature of dimension 2 is buffered by zero with GEOS, as `sf::st_buffer(x, 0)` and `shapely.buffer(x, 0)` do: the polygon's area is unchanged, its rings and parts come back in the order, orientation, and start vertex GEOS writes them in (with GEOS 3.14, shells clockwise and holes counterclockwise), and a `MULTIPOLYGON` of one part becomes that `POLYGON`. A feature of another dimension is not buffered.
5. Where `out_prj` names a CRS other than that of `x`, the coordinates are transformed to it; the CRS library chooses the coordinate operation, as in `algorithms/st_compatibalize.md` (Algorithm step 3).
6. Each feature is simplified with GEOS's Douglas-Peucker simplifier at tolerance zero, without topology preservation: a vertex whose distance from the segment joining the vertices kept on either side is zero is removed, so a repeated vertex and an interior vertex on the straight line between its neighbors go, and a vertex where the line doubles back stays; the first and last vertex of each line and ring stay. A multipart feature of one part becomes that part.

The result therefore holds no `GEOMETRYCOLLECTION` but an empty collection given as input, and each feature has its input feature's dimension, so a polygon coverage comes back as polygons and a flowline network as lines, with one feature per input feature, and a polygon row among flowlines leaves every flowline a line. A feature that has nothing left of its dimension, such as a polygon of no area or a line of no length, comes back empty in its row, where a dropped row would misalign the result with the input (RULES B-1); the empty geometry is the signal, and G-13 makes a later geometry-requiring function stop on it. Nothing else changes a coordinate (G-12).

R reports "Found invalid geometry, attempting to fix." as a message in an interactive session when step 2 runs; the message does not bind, and Python emits none.

## Algorithm

1. Checks, as Preconditions state.
2. R: turn s2 off (`sf::sf_use_s2(FALSE)`) and restore it on exit.
3. Drop Z and M.
4. Find the features that are not valid and repair them (Definition, step 2).
5. Take each feature's dimension from the features of step 3, and keep the parts of it (Definition, step 3).
6. Buffer every feature of dimension 2 by zero.
7. Where `out_prj` names a CRS other than that of `x`, transform.
8. Simplify every feature at tolerance zero.
9. Return the geometry in the form of `x` (Signature).

Binding: the stops of step 1, the six operations of Definition with their GEOS methods and arguments, and their order, since the buffer, the transform, and the simplification do not commute on coordinates. There is no tie, no sentinel, and no D rule beyond D-14 (rows in input order).

## Postconditions

- The result has one feature per input feature, in input order. For a table, every other column has its input values and type, and the active geometry column its input name (G-14); Python on the index of `x`.
- Every feature of the result is valid by GEOS's test on the plane: R `sf::st_is_valid()` with s2 off, Python `shapely.is_valid()`.
- No feature of the result has Z or M.
- Every non-empty feature of the result has the dimension of its input feature, and no feature of the result is a `GEOMETRYCOLLECTION` but an empty collection given as input.
- No feature of the result is a multipart geometry of one part.
- The CRS of the result is `out_prj` where `out_prj` names a CRS and `x` has one; otherwise that of `x`.
- Where `x` has a CRS and `out_prj` is not given: each valid input polygon comes back with its area, within D-13; each valid input line comes back with a subset of its vertices in input order, its first and last vertex among them.
- R: `sf::sf_use_s2()` has the same value after the call as before.
- Python: `x` is unchanged after the call.
- A zero-row `x` that meets the Preconditions returns zero rows, in the CRS `out_prj` names where it is given (I-11).

## Complexity

O(v log v) time in the number of vertices for the validity test, the repair, and the buffer, each GEOS operation per feature; O(v) for the transform and the simplification. O(v) space for the copy.

## Edge cases

- The worked example: a valid square, a bowtie, a square with a spike, a square with a collinear vertex and a hole, a `MULTIPOLYGON` of one part, and a polygon of no area (`check_valid_worked_example`).
- Polygons beside collections and lines (`check_valid_collections`): each row keeps its own dimension. A collection of a square and a line comes back as the square; a collection of a line alone comes back as the line, and a `LINESTRING` as itself; a two-part `MULTIPOLYGON` keeps both parts, in the order GEOS's buffer writes them; `POLYGON EMPTY` stays; a collection of two squares comes back as a `MULTIPOLYGON` of both, and a collection of a two-part `MULTIPOLYGON` and a nested collection of a square as a `MULTIPOLYGON` of the three, each in the order GEOS's buffer writes them; a collection of an empty polygon and a square comes back as the square. R 1.3.0 cast the table to its most common type and dropped every row of another type, so this table came back as its one `MULTIPOLYGON` row, with a warning. Every row is kept now (RULES B-1).
- A polygon row among flowlines, such as a waterbody in a flowline table, comes back as a polygon, and every flowline as a line: a row's dimension is its own, so no row empties another (REVIEW_12092026-M6h-run1 item 5). The lines of `check_valid_collections`, beside its polygons, show the rule.
- Lines (`check_valid_lines`): a repeated vertex and a collinear vertex are removed; a line of no length, which GEOS finds not valid and repairs to a `POINT`, comes back as `LINESTRING EMPTY`, where R 1.3.0 returned the point among the lines; a `MULTILINESTRING` of one line becomes a `LINESTRING`; a two-part one stays; a line that doubles back keeps its vertices.
- A polygon of no area in a polygon table, repaired to a `LINESTRING`, comes back as `POLYGON EMPTY` (row 6 of the worked example), where R 1.3.0 returned the line.
- Lines with Z come back two-dimensional (`check_valid_lines_z`); Z and M are dropped from every feature. A 3DHP flowline, whose vertices carry elevations, comes back without them, so a caller who needs the elevations reads them before the call.
- Points (`check_valid_points`): returned as they are, a `MULTIPOINT` of one point as that `POINT`.
- A geographic CRS (`check_valid_geographic`): a bowtie in EPSG:4326 is repaired on the plane into its two triangles. R 1.3.0 tested and repaired on the sphere with s2 when `sf::sf_use_s2()` was on, its default, and returned one triangle; the two languages now agree, on the plane, as the R buffer step already ran with s2 off.
- No CRS (`check_valid_no_crs`): the geometry is repaired and returned with no CRS. With an `out_prj` (`check_valid_no_crs_out_prj`), stop with `check_valid_crs_missing`. R 1.3.0 stopped in sf ("cannot transform sfc object with missing crs") where `x` had no CRS at all, and its R session ended inside `sf::st_transform` for the undefined Cartesian CRS of a GeoPackage (sf 1.1.3, PROJ 9.9.0); the check now comes before any transform.
- `out_prj` (`check_valid_out_prj`): the worked example in EPSG:4326, transformed after the buffer and before the simplification; compared within 1e-8 degrees, about a millimeter.
- Zero rows (`check_valid_zero_rows`, I-11), and zero rows with an `out_prj` (`check_valid_zero_rows_out_prj`), which come back in the CRS `out_prj` names.
- No geometry (`check_valid_no_geometry`, `check_valid_geometry_required`): a table read without geometry stops. R 1.3.0 stopped with "check_valid requires sf or sfc input".
- A real network (`check_valid_new_hope`): New Hope's 746 flowlines, valid `LINESTRING`s in EPSG:5070, come back with all 7904 of their vertices.
- A real catchment coverage (`check_valid_walker_catchments`): the 62 Walker Lake catchments, a generalized sample of NHDPlusV2 catchments (about 15 vertices each) and not the raw NHDPlusV2 polygons, valid `POLYGON`s in EPSG:4326, come back from the buffer and the simplification with all 942 of their vertices and the start vertex of each ring.
- Each feature is simplified alone (step 6), so on a raster-derived catchment coverage such as NHDPlusV2's, a vertex on a straight run of one catchment's boundary that is a corner of its neighbor is removed from that catchment and kept in the neighbor: the coverage keeps no gaps and no overlaps, but the two boundaries no longer share that vertex. The Walker Lake catchments have no such vertex.
- What `dissolve_polygons` receives from its own `check_valid` call: every catchment row, a catchment of no area as `POLYGON EMPTY`, and a catchment whose repair gives a collection as its polygon parts. G-13 makes a later geometry-requiring function stop on the empty one; what `dissolve_polygons` does with it is decided in its own description. The WBD dissolve benchmark found no HUC12 polygon that is not valid in four HU2 regions (13,010 rows), so on that data every catchment comes back non-empty, of its type, and never from a collection (`benchmarks/wbd/RESULTS.md`, "`check_valid` on the HUC12 input"); an empty catchment comes only from an input that is not valid, as in the fixtures here.
- A table with one row (`check_valid_one_row`): its one feature, a polygon of no area, comes back as `POLYGON EMPTY`.
- Only empty collections (`check_valid_empty_collections`): no row has a dimension, so each comes back as `GEOMETRYCOLLECTION EMPTY`, as it was.
- R 1.3.0 repaired every feature when any one was not valid, ran the buffer only when the whole column was of one polygon type, and returned the repair's output unbuffered otherwise, so a valid polygon beside an invalid one could come back with another start vertex; now each feature is repaired only when it is not valid and every polygon is buffered. Where repair failed in GEOS, R 1.3.0 warned and returned the invalid geometry; the GEOS error now stops the call with GEOS's text (RULES B-1), which does not bind and has no case, since GEOS 3.14's structure repair has no input known to fail.
- R: an sfc and an sf table get the same operations, where R 1.3.0's sfc method skipped the `MULTILINESTRING` demotion the sf method made (the simplification of step 6 makes it for both). `tests/testthat/test_check_valid.R` checks the sfc method, the restored s2 setting, and the keyed text; Python tests the GeoSeries form in its own suite, since the harness reads every fixture as a table.
- Python: a missing geometry (`None`) in `x` stays missing and has no dimension; R has no missing geometry.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| `x` with no geometry | `check_valid_geometry_required` |
| `out_prj` given and `x` with no CRS | `check_valid_crs_missing` |

Both were drafted for these stops (agent-drafted, for the M6 read; RULES P-4).

## References

- R source: `R/check_valid.R` (`check_valid`, `geom_dim`, `keep_dim`, `simple_parts`, `get_empty`), `R/utils.R` (`crs_undefined`), and its caller `R/dissolve_polygons.R`.
- Tests: `tests/testthat/test_check_valid.R`.
- OGC Simple Feature Access, Part 1 (OGC 06-103r4): the geometry types, their dimensions, and the validity rules for polygons and lines.
- GEOS contributors, GEOS computational geometry library, Open Source Geospatial Foundation, https://libgeos.org/: `MakeValid` and its structure method, `IsValid`, `Buffer`, and `DouglasPeuckerSimplifier`.
- Douglas, D. H., and Peucker, T. K., 1973, Algorithms for the reduction of the number of points required to represent a digitized line or its caricature: Cartographica 10(2), 112-122, doi:10.3138/FM57-6770-U75U-7727.
- sf documentation: `st_make_valid`, `st_is_valid`, `st_buffer`, `st_simplify`, `st_zm`, `st_transform`, and `sf_use_s2` (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)); shapely 2.1 documentation: `make_valid`, `is_valid`, `buffer`, `simplify`, `force_2d`, `get_parts`.
- PROJ contributors, PROJ coordinate transformation software library, https://proj.org/, doi:10.5281/zenodo.5884394.
- Descriptions: `algorithms/st_compatibalize.md` (no CRS, the transform), `algorithms/get_node.md` (an sf table or an sfc in, a GeoDataFrame or a GeoSeries in Python), `algorithms/hy_capabilities.md` (`any` with `geom`).
- SPEC A-9, A-10, D-13, D-14, G-4, G-12, G-13, G-14, I-11, K-6, S-4; RULES B-1, B-3, B-5, P-3, P-4.

## Worked example

Fixture `fixtures/check_valid_polygons.gpkg`, EPSG:5070, six polygons with an integer `a`, the geometry stored as `geometry`. `check_valid(x)` returns:

| a | input | result |
| --- | --- | --- |
| 1 | POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0)) | POLYGON ((0 0, 0 10, 10 10, 10 0, 0 0)) |
| 2 | POLYGON ((20 0, 30 10, 30 0, 20 10, 20 0)) | MULTIPOLYGON (((20 0, 20 10, 25 5, 20 0)), ((25 5, 30 10, 30 0, 25 5))) |
| 3 | POLYGON ((40 0, 50 0, 50 10, 50 20, 50 10, 40 10, 40 0)) | POLYGON ((40 0, 40 10, 50 10, 50 0, 40 0)) |
| 4 | POLYGON ((60 0, 65 0, 70 0, 70 10, 60 10, 60 0), (62 2, 62 8, 68 8, 68 2, 62 2)) | POLYGON ((60 0, 60 10, 70 10, 70 0, 60 0), (62 2, 68 2, 68 8, 62 8, 62 2)) |
| 5 | MULTIPOLYGON (((80 0, 90 0, 90 10, 80 10, 80 0))) | POLYGON ((80 0, 80 10, 90 10, 90 0, 80 0)) |
| 6 | POLYGON ((100 0, 110 0, 105 0, 100 0)) | POLYGON EMPTY |

Square 1 is valid and comes back with its shell clockwise from (0 0), as GEOS's buffer writes it. The bowtie, 2, crosses itself at (25 5); the repair splits it into its two triangles. The spike of 3, out to (50 20) and back, is removed by the repair, which keeps the square. The collinear vertex (65 0) of 4 is removed by the simplification, and the buffer writes the hole counterclockwise. The one-part `MULTIPOLYGON`, 5, becomes a `POLYGON`. Polygon 6 has no area; the repair collapses it to a line, which is of a lower dimension than its own, so it comes back empty in its row. Every `a` is as it was, in input order.
