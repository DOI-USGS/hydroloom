# Findings — get_hydro_location — spec — 2026-12-06

Description at dbef49e (last changed 6c9072c); Python commit 5f80dce. `pixi run gate get_hydro_location`: pass (26 cases). `pixi run lint`: pass. `pixi run test-summary`: 4745 passed, 134 skipped.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist S-7 | tests/python/test_get_hydro_location.py:`test_worked_example_in_nhdplus_names`, `test_measure_outside_the_range_names_the_rows_by_position` (the `ok` assert), `test_multipart_warning_names_each_flowline_once_in_flowpath_row_order` (the `_xy` assert), `test_inverse_of_index_points_to_lines_on_the_worked_example` | These tests assert computed points inline for inputs that manifest cases already cover (`get_hydro_location_worked_example`, `_tolerance`, `_multipart`). | Keep the stop-text and warning-text asserts; drop the inline point asserts, or compare to another call's result, and leave the values to the manifest. The `index_points_to_lines` round trip can stay as a cross-function property if it compares to the input projection, not literals. |
| S-02 | should | description §Preconditions | tests/python/test_get_hydro_location.py:`test_legacy_point_id_layout_stops_in_python` | The test asserts `KeyError` only. §Preconditions says the condition is `name_alias_conflict`; any other `KeyError` from the call would pass. | Assert `str(info.value)` equals `msg("name_alias_conflict", columns=..., names="id")` (or contains the catalog fix text). |
| S-03 | verify | description §Edge cases | inst/extdata/conformance/manifest/get_hydro_location.yaml | No manifest case covers three Edge cases: a flowline measure missing (the Postconditions name it; `_missing` has only an index id and measure missing), a repeated `id` that no row names, and a duplicated row of `indexes`. Python tests cover the first two; none covers the duplicated row. | Description side: add cases, or have the Edge cases cite the Python tests. |
| S-04 | verify | checklist helper reuse | src/hydroloom/measures.py:`_numeric` | `_numeric` (Series to float64, `pd.NA` to NaN) sits beside the existing `_numbers` (ArrayLike to float64, None to NaN). They differ for nullable pandas dtypes, so one may be right, but a maintainer will ask why two. | Say in a comment why `_numbers` does not serve, or fold one into the other. |

## Checked against the description, no finding

- Signature: `get_hydro_location(indexes, flowpath)`, both positional, no keyword-only (A-9, A-16 phase 3). `@requires` patterns hy, topo, node, flownetwork and columns match the front matter; `via` empty.
- Preconditions: every stop uses the catalog key and class of §Remedies. Unknown ids, repeated ids, invalid geometry, and measure rows are named once or by 1-based position as stated. Repeated-id comparison is WKB plus both measures, first row read where rows agree. Range stop precedes outside stop. A row with any of the three values missing is checked by neither. `lines_multipart_combined` lists named flowlines once in flowpath row order, with `_stack_level()` (A-11).
- Algorithm: m 100 is the first vertex and m 0 the last, exactly. A zero-length line is its first vertex. Multipart parts are joined in stored order with the gap segment counted. Z is not read. A missing id, measure, or bound gives `None`.
- Postconditions: index of `indexes`, CRS of `flowpath`, zero rows an empty GeoSeries with the CRS (I-11), inputs unchanged (A-8). The properties cover order, missing-only-where-missing, distance along the line, D-7 permutation of both arguments, and index and CRS.
- Harness `points_to_layer` (tests/python/conformance.py:302): a GeoSeries goes to float64 `x`, `y` in row order, with `None` and empty points as NaN, which is the frame §Signature stores. The new `isinstance(result, gpd.GeoSeries)` branch sits before the `pd.Series` branch. No other exported function returns a GeoSeries, so no other function's comparison changes. `test_api` needed no edit (it reads the manifest). The regenerated `expected/hy_capabilities.gpkg` is the only expectation file in the diff.
- Doctest present; `__all__` updated; changelog fragment present.

## Description silent on

- Whether `lines_multipart_combined` is issued before or after the stops of Algorithm step 4. Step 3 places the warning ahead of the measure checks; the code warns only after every stop passes, so a call that stops does not warn. Binding order is not stated for a warning and a stop on one input.
- `indexes` that is not a table, or has a non-numeric `aggregate_id_measure` or flowline measure: the code lets `align_names` or `pd.to_numeric` raise their own errors, with no catalog key.
- How the harness turns a GeoSeries into the `x`, `y` frame. §Signature gives the frame and says the harness converts; the empty-point and `None` to NaN rule is the implementer's reading.
- A flowline with a missing measure whose `id` a row names: the row is `None`, and the range and outside checks skip it, as "any of the three values missing" says. The multipart warning still counts that flowline as named.
- An `indexes` row with a missing `id` but a present measure: `None`, and not checked for range. Decided by Postconditions; the description does not give a case.
- The composed docstring of `flowpath` carries R's `frommeas` and `tomeas` wording where Python's names are `aggregate_id_from_measure` and `aggregate_id_to_measure`; §Signature gives the roxygen text but not a Python substitution.

Merge question: a geopandas maintainer would likely merge the function body as written; the inline-value tests in S-01 are the part they would ask to trim.

VERDICT: APPROVED
