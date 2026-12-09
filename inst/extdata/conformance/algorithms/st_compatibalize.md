---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# st_compatibalize

## Signature

R: `st_compatibalize(sf1, sf2)`.

| argument | type | default |
| --- | --- | --- |
| `sf1` | a table with a geometry column (sf; Python GeoDataFrame), any geometry type: the table returned | required |
| `sf2` | a table with a geometry column (sf; Python GeoDataFrame): the table whose CRS and geometry column name the result takes; its rows are not read | required |

Python (ROADMAP §2, phase 3; SPEC A-9): `st_compatibalize(sf1, sf2)`, returning a GeoDataFrame. Both arguments are data and stay positional, with R's names: neither is a network, and `sf1` is any table with geometry, as `rename_geometry`'s `g` is (`algorithms/rename_geometry.md`, Signature). No R argument is dropped (RULES B-5). Python takes GeoDataFrames with an active geometry column and nothing else; a GeoSeries, a pandas DataFrame, or a pyproj `CRS` in place of either stops (Preconditions). Python returns a new GeoDataFrame and leaves both inputs unchanged, as R does by value.

Return: `sf1` with its geometry in the CRS of `sf2` and its active geometry column named as the active geometry column of `sf2` (G-14). Every other column, the column order, and the rows and their order are those of `sf1`; the geometry column keeps its place among the columns. R returns an object of the class of `sf1` (an `hy` table stays `hy`); Python a GeoDataFrame on the index of `sf1`.

The expectation layer holds the attribute columns and the geometry, and the case's `geometry_name` gives the name the result's active geometry column must have (S-4, S-7). Transformed coordinates compare under `compare: tolerance` within the case `atol`, in the units of the CRS, since two PROJ builds need not agree to the last bit; coordinates that are not transformed compare exactly.

No named kernel (K-6). Python's body is `GeoDataFrame.to_crs` followed by `rename_geometry` (ROADMAP §2).

## Preconditions

The function reads the geometry column of each table, whatever its name (G-14), and the CRS of each; it reads no attribute column, needs no `id` and no topology, and neither input goes through `hy()` or `as_hy`. The pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- `sf1` or `sf2` with no geometry column (R: not an sf object, an `sfc` or a `crs` included; Python: not a GeoDataFrame with an active geometry column): stop with `compatibalize_geometry_required`, naming the argument, a representation error in both languages.
- One of the two with a CRS and the other without (Definition, "no CRS"): stop with `compatibalize_crs_missing`, naming the argument that has none. Python raises `CRSError`.
- The geometry column name of `sf2` already the name of a column of `sf1` other than its geometry column: `rename_geometry` stops with `geometry_name_taken` (`algorithms/rename_geometry.md`, Preconditions).

A CRS on each side with no transformation between them, such as two engineering CRSs, stops in the CRS library, PROJ through sf or pyproj, with its own text; this does not bind and has no case.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: makes sf1 compatible with sf2 by projecting into the projection of 2 and ensuring that the geometry columns are the same name.

The result holds the features of `sf1` with their coordinates expressed in the CRS of `sf2`, under the geometry column name of `sf2`, so the two tables can be joined, bound, or compared by geometry. Nothing is measured: the CRS may be geographic or projected on either side, and G-4 and G-5 do not bind (RULES B-3).

No CRS: R `is.na(sf::st_crs(x))` or Python `x.crs is None`, or a CRS that is not geographic and whose axes carry no unit of length with a known factor to meters, as G-4 reads it. The undefined Cartesian system a GeoPackage written without a CRS reads back with is one (its axis unit is `unknown`, factor 0); an engineering CRS in meters or feet has a CRS. Where neither table has a CRS, `sf1` is already in the CRS of `sf2` as far as either table can say, so the result is `sf1` renamed, its coordinates and its CRS unchanged (RULES B-1: the output can be formed, so the function returns it).

Where both tables have the same CRS (R `sf::st_crs(sf1) == sf::st_crs(sf2)`, Python `sf1.crs == sf2.crs`), the coordinates are those of `sf1`, value for value (G-12).

## Algorithm

1. Checks, as Preconditions state.
2. Where neither table has a CRS, or both have the same CRS, keep the geometry of `sf1`.
3. Otherwise transform the geometry of `sf1` to the CRS of `sf2`: R `sf::st_transform(sf1, sf::st_crs(sf2))`, Python `sf1.to_crs(sf2.crs)`. The CRS library chooses the coordinate operation; hydroloom names none.
4. Rename the geometry column of the result to the name of the active geometry column of `sf2` with `rename_geometry` (`algorithms/rename_geometry.md`), which keeps the table unchanged where the name is already that.

Binding: the stops of step 1, the pass-through of step 2, that step 3 changes only the coordinates and the CRS, and that step 4 changes only the name. There is no tie, no sentinel, and no D rule beyond D-14 (rows in input order).

## Postconditions

- The active geometry column of the result is named as that of `sf2`: R `attr(result, "sf_column") == attr(sf2, "sf_column")`, Python `result.geometry.name == sf2.geometry.name`.
- Where `sf2` has a CRS, the result's CRS equals it: R `sf::st_crs(result) == sf::st_crs(sf2)`, Python `result.crs == sf2.crs`. Where neither has one, the result's CRS is that of `sf1`.
- The result has the rows of `sf1` in input order, and the attribute columns of `sf1` in order with their values and types.
- The column names of the result are those of `sf1` with its geometry column's name replaced by that of `sf2`, in the same positions.
- Each feature of the result has the geometry type and the number of coordinates of the same feature of `sf1`; where the CRS is the same or neither has one, its coordinates are those of `sf1` exactly.
- Python: `sf1` and `sf2` are unchanged after the call.
- Zero-row `sf1` returns zero rows in the CRS of `sf2`, renamed (I-11).

## Complexity

O(v) time in the number of coordinates of `sf1` for the transform, none where it is skipped; O(n) space in rows for the copy.

## Edge cases

- Points in EPSG:5070 transformed to UTM zone 14N, geometry column `geom` renamed `geometry` (`st_compatibalize_worked_example`).
- The same CRS on both sides, lines stored as `shape` given the name `geometry`: coordinates unchanged (`st_compatibalize_same_crs`).
- Zero rows (`st_compatibalize_zero_rows`, I-11).
- Neither table with a CRS, both read from GeoPackages written without one: `sf1` renamed, coordinates and CRS unchanged (`st_compatibalize_no_crs`). R 1.3.0 did the same for two undefined Cartesian tables and stopped in sf for two with no CRS at all.
- `sf1` with no CRS and `sf2` with one, or the reverse: stop (`st_compatibalize_sf1_no_crs`, `st_compatibalize_sf2_no_crs`, `compatibalize_crs_missing`). R 1.3.0 stopped in sf or GDAL with text that named no argument.
- `sf1` or `sf2` with no geometry column: stop (`st_compatibalize_sf1_no_geometry`, `st_compatibalize_sf2_no_geometry`, `compatibalize_geometry_required`). R 1.3.0 stopped in sf for an `sf1` data frame and for an `sf2` data frame, and for an `sfc` or `crs` as `sf2` returned `sf1` with no geometry name sf could read.
- A geographic CRS on either side is transformed like any other; nothing is measured, so no G-4 stop applies.
- `sf1` with an attribute column named as the geometry column of `sf2`: stop (`geometry_name_taken`, from `rename_geometry`). No shared case holds this table: the Python harness reads each fixture's geometry as `geometry` and drops a text column of that name (BACKLOG M6, the Python harness row), so R tests it in `tests/testthat/test_utils.R` and Python in its own suite.
- R: an `hy` table keeps its classes and `orig_names`.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| `sf1` or `sf2` with no geometry column | `compatibalize_geometry_required` |
| one of `sf1` and `sf2` with a CRS and the other without | `compatibalize_crs_missing` |
| the geometry column name of `sf2` already a column of `sf1` | `geometry_name_taken` (raised by `rename_geometry`) |

`compatibalize_geometry_required` and `compatibalize_crs_missing` were drafted for these stops (agent-drafted, for the M6 read; RULES P-4). `geometry_name_taken` is `rename_geometry`'s and names `g` and `name`, its arguments.

## References

- R source: `R/utils.R` (`st_compatibalize`, `rename_geometry`).
- Tests: `tests/testthat/test_utils.R` (the roxygen example's transform and rename).
- sf documentation: `st_transform`, `st_crs`, and the `sf_column` attribute (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)); geopandas documentation: `GeoDataFrame.to_crs` and the active geometry column; PROJ documentation: coordinate operations.
- Descriptions: `algorithms/rename_geometry.md` (the rename and its stops), `algorithms/hy_capabilities.md` (`any` with `geom`).
- SPEC A-9, A-10, D-13, D-14, G-4, G-5, G-12, G-14, I-11, K-6, S-4, S-7; RULES B-1, B-3, B-5, P-3.

## Worked example

`sf1` is `fixtures/rename_geometry_worked_example.gpkg`: three points in EPSG:5070 with an integer `a` and a text `b`, the geometry column stored as `geom` (`algorithms/rename_geometry.md`, Worked example). `sf2` is `fixtures/st_compatibalize_utm.gpkg`: one point in EPSG:26914, NAD83 / UTM zone 14N, the geometry column stored as `geometry`. `st_compatibalize(sf1, sf2)` returns, coordinates to the millimetre:

| a | b | geometry |
| --- | --- | --- |
| 1 | x | POINT (807542.870 2546667.680) |
| 2 | y | POINT (807641.053 2546669.690) |
| 3 | z | POINT (807638.965 2546771.655) |

The geometry column is `geometry` and the CRS is EPSG:26914; `a`, `b`, and the row order are as they were. The first point is the Albers origin, 96° W 23° N, 3° east of the zone's central meridian, 99° W, so it lies east of the zone's 500 km false easting. Python's harness reads the stored `geom` column of `sf1` as `geometry`, so in Python the rename is a no-op; the result is the same.
