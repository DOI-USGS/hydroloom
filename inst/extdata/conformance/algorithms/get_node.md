---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# get_node

## Signature

R: `get_node(x, position = "end")`.

| argument | type | default |
| --- | --- | --- |
| `x` / `lines` | lines with a geometry (R: an sf table or an sfc geometry list; Python: a GeoDataFrame with an active geometry column, or a GeoSeries), each feature a `LINESTRING` or `MULTILINESTRING` | required |
| `position` | text, `"start"` or `"end"`: which end of each line is returned; R `character` length one, Python `str` | `"end"` |

Python (ROADMAP §2, phase 3; SPEC A-9): `get_node(lines, *, position="end")`, returning a GeoDataFrame. The first argument is R's `x`, named for its operand, `lines`, as phase-3 functions are (A-9); `position` is keyword-only with R's default. No R argument is dropped (RULES B-5). Python takes a GeoSeries as R takes an sfc, since a geometry list alone gives the same points; a pandas DataFrame or anything else stops (Preconditions). The input is not changed.

Return: one point per input feature, in input row order (D-14), in a table whose one column is its geometry, named `geometry` (G-14 does not apply: the input's geometry is not returned, and the result's column has the name both languages give a new geometry column). Each point is a two-dimensional `POINT` (x and y), in the CRS of the input, an input with no CRS giving a result with none. No input attribute column is returned. R returns an sf data.frame with row names 1 to n, of class `sf` whatever the class of `x` (an `hy` table gives a plain sf table); Python a GeoDataFrame on the index of `lines` (RULES B-4, one row per input row).

The expectation layer holds the geometry alone, under `geometry: true`, compared exactly, and the case's `geometry_name` is `geometry` (S-4). The points are coordinates copied from the input, not computed, so no case needs a tolerance (G-12). A point result stored as `x` and `y` columns (RULES P-3) is the form for a geometry list returned without a table, as `get_hydro_location` returns; this function returns a table, and its layer keeps the type, dimension, and CRS that `x` and `y` columns would lose.

No named kernel (K-6). ROADMAP §2 names shapely's `get_point(0)` and `get_point(-1)`, which give this answer for a `LINESTRING`; shapely gives a missing point for a `MULTILINESTRING`, so the body reads the first and last coordinate of each feature across its parts (Definition), as `shapely.get_coordinates` with `return_index=True` gives them.

## Preconditions

The function reads the geometry, whatever its column is named (G-14), and the CRS; it needs no `id` and no topology, and the input does not go through `hy()` or `as_hy`. It reads one attribute column, the `id`, and only to name the features a feature stop names: the column that name alignment reads as `id` (R `align_names`, Python the alignment `as_hy` applies), a source alias such as NHDPlus `COMID` included (RULES B-4). A column named `id` is read first. Two aliases of `id` align: the later in map order is read as `id` (`algorithms/align_names.md`, step 5), so a table with `COMID` and `featureid` names the features by `featureid`. A table whose names do not align, as one with three aliases of `id` (`COMID`, `featureid`, and `nhdplusid`), is read under its own names, so the stop is the geometry stop and not an alignment stop. A table with two attribute columns named `id` stops with `column_name_duplicate`, naming both, where a feature stop would name the features, since either column could be the `id` (RULES B-4); Python raises `KeyError`. The check runs only where a feature stop is reached, so such a table with every feature a line returns its points. The pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- `x` with no geometry (R: neither an sf object nor an sfc; Python: neither a GeoDataFrame with an active geometry column nor a GeoSeries): stop with `get_node_geometry_required`, a representation error in both languages.
- `position` that is not `"start"` or `"end"`: stop with `get_node_position_invalid`. R stops on a value that is not `character`, has length other than one, is missing, or is any other string; Python on anything other than the `str` `"start"` or `"end"`. Case matters: `"End"` stops. Python raises `HydroloomError`.
- A feature with empty geometry (Python: empty or missing): stop with `get_node_geometry_empty_ids`, giving the `id` of each such feature once, in input row order, where the input has an `id`; with `get_node_geometry_empty`, giving the number of such features, where it has none (G-13). Python raises `HydroloomError`.
- A feature whose geometry is not empty and not a `LINESTRING` or `MULTILINESTRING`: stop with `get_node_geometry_type_invalid_ids`, giving each such feature's `id` with its type, as `12 (POINT)`, in input row order, where the input has an `id`; with `get_node_geometry_type_invalid`, giving each such geometry type once, in input row order, where it has none. A type is its upper-case simple feature name (`POINT`, `POLYGON`) (G-10). Python raises `HydroloomError`.

The two feature stops name the features by `id` where the input has one, and give a count and the types where it has none, as an sf geometry list, a GeoSeries, or a table with no `id` column has none; a row's position is not named (RULES B-2). The result has one row per input row, so the fix each key names removes the rows, and the caller's own identifiers follow them.

The CRS is not checked: nothing is measured, so a geographic CRS and no CRS are read as they are (G-4 binds a distance-taking function), and the coordinates pass through in the input's units.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: given one or more lines, returns a particular node from the line.

Each feature's coordinates, in stored order, run from the first point of its first part to the last point of its last part; a `LINESTRING` has one part. The start of a feature is its first coordinate and the end its last. `get_node(x, "start")` returns the start of every feature and `get_node(x, "end")` the end, x and y only: a Z or M value is not returned. For a flowline digitized in the direction of flow, the start is its upstream end and the end its downstream end, as `make_attribute_topology` reads them (`algorithms/make_attribute_topology.md`, Definition).

The parts of a `MULTILINESTRING` are read in stored order and not joined or reordered: where the last part is not the downstream part, the end is the last point of that part all the same, as in R (G-10). A closed loop and a zero-length line have the same start and end.

## Algorithm

1. Checks, as Preconditions state.
2. Zero rows: return a zero-row table with a `POINT` geometry column `geometry` in the input's CRS (I-11).
3. For each feature in input row order, take its coordinates in stored order across its parts and keep the first (`"start"`) or the last (`"end"`), x and y. R: cast every feature to `MULTILINESTRING`, so `sf::st_coordinates()` numbers every feature in its `L2` column, a table that mixes `LINESTRING` and `MULTILINESTRING` included, and take the first or last row of each `L2`. Python: `shapely.get_coordinates(..., return_index=True)` and the first or last coordinate of each index.
4. Return the points, one per feature in input order, as the geometry column `geometry` of a new table in the input's CRS.

Binding: the stops of step 1, the first and last coordinate of step 3 across the parts in stored order, x and y only, and the row order and CRS of step 4. No coordinate is rounded, snapped, or transformed (G-12). There is no tie, no sentinel, and no D rule beyond D-14.

## Postconditions

- The result has one row per input feature, in input row order; R row names 1 to n, Python the index of `lines`.
- The result's one column is its active geometry column, named `geometry`; every geometry is a two-dimensional `POINT`.
- For `"start"`, each point's x and y equal the first coordinate of its input feature; for `"end"`, the last; equal exactly (G-12).
- For a `LINESTRING` the start and the end are its first and last vertex; for a `MULTILINESTRING`, the first vertex of its first part and the last vertex of its last part.
- The result's CRS is the input's; an input with no CRS gives a result with none.
- Python: `lines` is unchanged after the call.
- Zero-row input returns a zero-row table of `POINT` geometry in the input's CRS (I-11).

## Complexity

O(v) time in the total number of vertices v, since R lists every coordinate before it keeps one per feature; O(v) space in R, O(n) for the result.

## Edge cases

- Starts and ends of the `make_attribute_topology` worked example, where the two flowlines below a divergence (where flow splits) share their start and a confluence's two share their end (`get_node_worked_example`, the default `"end"`; `get_node_start`).
- `MULTILINESTRING` flowlines, one with two parts whose first part ends near nothing: the first point of the first part and the last point of the last part (`get_node_multilinestring_start`, `_end`).
- A table that mixes `LINESTRING` and `MULTILINESTRING` (`get_node_mixed`). R 1.3.0 stopped inside sf (`not implemented for objects of class sfc_GEOMETRY`); R's `sf::read_sf()` promotes such a layer to `MULTILINESTRING` on read, so the case reaches the mixed path in Python, and `test_utils.R` builds the mixed sfc in memory.
- Lines with Z: the points are two-dimensional, Z not returned (`get_node_xyz`). M is not returned either; no case stores M, which shapely does not read.
- A closed loop, a zero-length line, and a 2 m line: a start equal to the end for the first two (`get_node_own_start`).
- A geometry column named `shape`: the result's column is `geometry` (`get_node_shape`).
- A geographic CRS: the points in degrees, the CRS that of the input (`get_node_geographic`); no CRS: the points in the input's coordinates with no CRS (`get_node_no_crs`).
- A real network: the start of each of New Hope's 746 `MULTILINESTRING` flowlines (`get_node_new_hope`).
- Zero rows: zero rows (`get_node_zero_rows`, I-11). R 1.3.0 stopped inside data.table (`object 'L1' not found`).
- Empty geometry: stop. A table with an `id` gets the `id` values (`get_node_geometry_empty_ids`, key `get_node_geometry_empty_ids`), and so does one whose `id` is `COMID` (`get_node_geometry_empty_comid`); a table with no attribute column gets the count (`get_node_geometry_empty`, key `get_node_geometry_empty`). R 1.3.0 dropped the feature and returned fewer points than lines, so the points no longer lined up with the rows (RULES B-1).
- Points: stop. A table with an `id` gets each `id` with its type (`get_node_points_ids`, `get_node_geometry_type_invalid_ids`); a table with no attribute column gets the types (`get_node_points`, `get_node_geometry_type_invalid`). R 1.3.0 stopped inside data.table. A polygon stops the same way; R 1.3.0 returned the first vertex of its outer ring. No case stores a polygon.
- Two attribute columns named `id` and a feature with empty geometry: stop with `column_name_duplicate` and not the feature stop; R, before this stop, read the first `id` and named the features by it. No shared case: a GeoPackage cannot hold two columns of one name, so `test_utils.R` builds the table in memory and the Python test does the same.
- No geometry column: stop (`get_node_no_geometry`, `get_node_geometry_required`).
- `position` another string, two strings, no value, or a missing value: stop (`get_node_position_other`, `_position_two`, `_position_null`, `_position_na`, `get_node_position_invalid`). R 1.3.0 returned every vertex of every line as a point for any string other than `"start"` and `"end"`, and stopped in `if` for the others. The `_na` case passes R a logical `NA` and Python a one-element list holding `None`.
- R: an sfc returns the same points as the sf table it came from; an `hy` table returns a plain sf table. `fix_flowdir` and `make_attribute_topology` call this function on lines they have checked.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no geometry | `get_node_geometry_required` |
| `position` not `"start"` or `"end"` | `get_node_position_invalid` |
| a feature with empty or missing geometry, in a table with an `id` | `get_node_geometry_empty_ids` |
| a feature with empty or missing geometry, with no `id` | `get_node_geometry_empty` |
| a feature that is not a `LINESTRING` or `MULTILINESTRING`, in a table with an `id` | `get_node_geometry_type_invalid_ids` |
| a feature that is not a `LINESTRING` or `MULTILINESTRING`, with no `id` | `get_node_geometry_type_invalid` |
| two attribute columns named `id`, where a feature stop is reached | `column_name_duplicate` |

The first six keys were drafted for these stops (agent-drafted, for the M6 read; RULES P-4); `column_name_duplicate` is `align_names`'s, whose text holds for two columns named `id`. `make_attribute_topology`'s `geometry_required`, `geometry_empty`, and `geometry_type_invalid` are not reused: their text names `make_attribute_topology()` and its flowlines by `id`.

## References

- R source: `R/utils.R` (`get_node`, `check_get_node` and `get_node_ids`, and `fix_flowdir`, which calls it on one flowline), `R/align_names.R` (`align_names`, which reads a source alias as `id`), `R/make_attribute_topology.R` (`attribute_topology`, which reads every start and end through it).
- Tests: `tests/testthat/test_utils.R` (New Hope starts and ends, as `MULTILINESTRING` and cast to `LINESTRING`).
- sf documentation: `st_coordinates`, whose `L1` and `L2` columns number the parts and features of a `MULTILINESTRING` (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)); shapely documentation: `get_point`, `get_coordinates`.
- OGC Simple Feature Access, Part 1 (OGC 06-103r4): a `LineString`'s start and end points, and a `MultiLineString` as an ordered collection of `LineString`s.
- NHDPlus Version 2 User Guide (McKay and others, 2012): flowlines are digitized in the direction of flow, so a flowline's start is its upstream end and its end its downstream end; the source `make_attribute_topology.md` cites for the convention.
- Descriptions: `algorithms/make_attribute_topology.md` (the start and end of a flowline, and the geometry stops), `algorithms/rename_geometry.md` and `algorithms/st_compatibalize.md` (`geometry_name`, `any` with `geom`), `algorithms/hy_capabilities.md`.
- SPEC A-9, A-10, D-14, G-4, G-10, G-12, G-13, G-14, I-11, K-6, S-4; RULES B-1, B-2, B-3, B-4, B-5, P-3.
- `algorithms/align_names.md` step 5 (two aliases of one term, the later in map order taken), and `column_name_duplicate`.

## Worked example

Fixture `fixtures/make_attribute_topology_worked_example.gpkg`, EPSG:5070, seven lines with an `id`. `get_node(x)`, the default `"end"`, returns, and `get_node(x, "start")` returns:

| row | line (`id`) | end | start |
| --- | --- | --- | --- |
| 1 | 1 | POINT (0 100) | POINT (0 0) |
| 2 | 9 | POINT (100 200) | POINT (0 100) |
| 3 | 10 | POINT (-100 200) | POINT (0 100) |
| 4 | 3 | POINT (0 300) | POINT (100 200) |
| 5 | 4 | POINT (0 300) | POINT (-100 200) |
| 6 | 5 | POINT (0 400) | POINT (0 300) |
| 7 | 6 | POINT (500 100) | POINT (500 0) |

Each result is a table of seven points in EPSG:5070 with one column, `geometry`; `id` is shown for reading and is not returned. The end of 1 is the start of 9 and of 10, a divergence, and 3 and 4 end at the start of 5, a confluence.
