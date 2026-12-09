---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# rename_geometry

## Signature

R: `rename_geometry(g, name)`.

| argument | type | default |
| --- | --- | --- |
| `g` | a table with a geometry column (sf; Python GeoDataFrame), any geometry type | required |
| `name` | text: the new name of the geometry column; R `character` length one, Python `str` | required |

Python (ROADMAP §2, phase 3; SPEC A-9): `rename_geometry(g, *, name)`, returning a GeoDataFrame. The first argument keeps R's name, `g`: A-9's exemption renames an R `x` that is a network or an operand, and `g` is any table with geometry, not a network. `name` is keyword-only (A-9: data first, then keyword-only) and has no default, as in R. No R argument is dropped (RULES B-5). Python takes a GeoDataFrame with an active geometry column and nothing else: a GeoSeries, a pandas DataFrame, and a GeoDataFrame with no active geometry column stop (Preconditions). Python returns a new GeoDataFrame and leaves `g` unchanged, as R does by value; `inplace` has no counterpart.

Return: `g` with its active geometry column named `name` (G-14). Every other column, the column order, the rows and their order, the geometry values, and the CRS are those of `g`; the renamed column keeps its place among the columns. R returns an object of the class of `g` (an `hy` table stays `hy`), with its other attributes; Python a GeoDataFrame on the index of `g`. Where `name` is already the geometry column's name, the return equals `g`.

The expectation layer holds the attribute columns and the geometry, and the case's `geometry_name` gives the name the result's active geometry column must have; neither harness stores the column's name in the layer (S-4, S-7).

No named kernel (K-6). Python's body is `GeoDataFrame.rename_geometry` (ROADMAP §2), which stops where `name` is already a column, the geometry column included, so the call where `name` equals the current name returns a copy without calling it.

## Preconditions

The function reads the geometry column, whatever its name (G-14), and no other column; it needs no `id` and no topology, and the input does not go through `hy()` or `as_hy`. The pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- No geometry column (R: `g` is not an sf object, an `sfc` included; Python: not a GeoDataFrame with an active geometry column): stop with `rename_geometry_required`, a representation error in both languages.
- `name` that is not one non-empty string: stop with `geometry_name_invalid`. R stops on a value that is not `character`, has length other than one, is missing, or is `""`; Python on anything other than a `str` that is not `""`. Python raises `HydroloomError`.
- `name` that is the name of a column of `g` other than its active geometry column: stop with `geometry_name_taken`, naming `name`. A second geometry column counts as a column. Python raises `HydroloomError`.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: correctly renames the geometry column of a sf object.

The result is `g` with one change: the column sf reads as the geometry (`sf_column`) or geopandas as the active geometry column is called `name`, and the table records it as the geometry column under that name. Nothing is computed from the geometry, and no coordinate is touched (G-12). A name compares as text, case included, so `Geometry` is not a column named `geometry`.

## Algorithm

1. Checks, as Preconditions state.
2. Where `name` equals the name of the active geometry column, return `g` (Python: a copy).
3. Otherwise rename that column to `name` in place in the column list and set the table's geometry column to `name`. R: replace the name in `names(g)` and set `attr(g, "sf_column")`. Python: `GeoDataFrame.rename_geometry(name)`.

Binding: the stops of step 1, the no-op of step 2, and that step 3 changes nothing but the name. There is no tie, no sentinel, and no D rule beyond D-14 (rows in input order).

## Postconditions

- The active geometry column of the result is named `name`: R `attr(result, "sf_column") == name` and `name %in% names(result)`; Python `result.geometry.name == name`.
- The result has the rows of `g` in input order, the attribute columns of `g` in order with their values and types, and the geometry of `g` in its CRS, value for value.
- The column names of the result are those of `g` with the geometry column's name replaced by `name`, in the same positions; no two are equal.
- Where `name` equals the current geometry column's name, the result equals `g`.
- Python: `g` is unchanged after the call.
- Zero-row input returns zero rows with the columns renamed (I-11).

## Complexity

O(c) time in the number of columns; the rows are not visited. R copies the table on modify; Python returns a copy, O(n) space in rows.

## Edge cases

- A rename on points with integer and text attributes (`rename_geometry_worked_example`).
- Lines with the geometry column `shape`, renamed `geometry`, the R roxygen example's direction (`rename_geometry_to_geometry`).
- `name` equal to the current name: the table unchanged (`rename_geometry_same_name`, on a fixture whose geometry column is stored as `geometry`).
- Zero rows: zero rows, renamed (`rename_geometry_zero_rows`, I-11).
- No geometry column: stop (`rename_geometry_no_geometry`, `rename_geometry_required`).
- `name` already an attribute column: stop (`rename_geometry_name_taken`, `geometry_name_taken`). R 1.3.0 returned a table with two columns of that name whose geometry sf could not find.
- `name` empty, a number, two strings, no value, or a missing value: stop (`rename_geometry_name_empty`, `_name_number`, `_name_two`, `_name_null`, `_name_na`, `geometry_name_invalid`). R 1.3.0 returned a table whose geometry sf could not find, with a warning for two strings. The `_na` case passes R a logical `NA` and Python a one-element list holding `None`.
- A table with a second geometry column, renamed to that column's name: stop (`geometry_name_taken`). A GeoPackage layer holds one geometry column, so no case stores this table.
- A name that differs from another column only in case, such as `Geometry` beside `geometry`: renamed, since names compare with case. `hy()` and `align_names()` compare names lowercased and stop on such a table later (`column_name_duplicate`).
- R: an `sfc` or a plain data frame stops (`rename_geometry_required`); 1.3.0 returned it with an `sf_column` attribute and no renamed column. An `hy` table keeps its classes and `orig_names`.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no geometry column | `rename_geometry_required` |
| `name` not one non-empty string | `geometry_name_invalid` |
| `name` already a column other than the geometry | `geometry_name_taken` |

All three keys were drafted for these stops (agent-drafted, for the M6 read; RULES P-4).

## References

- R source: `R/utils.R` (`rename_geometry`, and `st_compatibalize`, which calls it with the geometry column name of a second table).
- Tests: `tests/testthat/test_utils.R` (the roxygen example's rename).
- geopandas documentation: `GeoDataFrame.rename_geometry` and the active geometry column; sf documentation: the `sf_column` attribute (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)).
- Descriptions: `algorithms/make_attribute_topology.md` (the geometry preconditions and their keys), `algorithms/hy_capabilities.md` (`any` with `geom`).
- SPEC A-9, A-10, D-14, G-12, G-14, I-11, K-6, S-4, S-7; RULES B-1, B-3, B-5, P-3.

## Worked example

Fixture `fixtures/rename_geometry_worked_example.gpkg`, EPSG:5070, three points with an integer `a` and a text `b`, the geometry column stored as `geom`. `rename_geometry(g, name = "shape")` returns:

| a | b | shape |
| --- | --- | --- |
| 1 | x | POINT (0 0) |
| 2 | y | POINT (100 0) |
| 3 | z | POINT (100 100) |

The geometry column is now `shape`; `a`, `b`, the points, their order, and EPSG:5070 are as they were. Python's harness reads the stored `geom` column as `geometry`, so in Python the case renames `geometry` to `shape`; the result is the same.
