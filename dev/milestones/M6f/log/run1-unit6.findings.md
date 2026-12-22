# Findings — add_measures (M6f run 1 unit 6) — spec reviewer — 2026-12-06

Checked: description at 0a9d548 (all binding sections), `git diff 0a9d548 d63477e`, SPEC G-2, G-4, G-5, G-9, G-10, G-13, G-14, K-1, K-4 to K-6, K-9, A-9, A-10, A-16, A-17, D-7, D-14, I-7, I-11, S-6, S-7, and `.kiro/context/pr-checklist.md`. `pixi run gate add_measures` passes (30 cases). `pixi run gate make_attribute_topology` passes (32 cases). `pixi run lint` passes (ruff, format, import-linter, mypy). `pixi run test-summary`: 4623 passed, 131 skipped.

Binding sections: signature `add_measures(lines)` matches §Signature and A-9/A-16. `@requires` registers the four patterns and `columns=["aggregate_id", "geom"]` as the front matter states. Every raise and warning site uses a §Remedies key. The linear rule (`chain_depth`), the step-3 link rule (own-start exclusion, radius 0.0001/scale, unrounded exact-tie ranking), the lengths (`shapely.length`, no segment between parts), the step-5 measures (100·B/T, exact 0 and 100, shared boundary, T = 0 gives 0 and 0), the missing values and the row order all match.

`match_endpoints` with `tie_tol=None`: the rounded path computes `np.round((distance * scale) / tie_tol)`, the same operations in the same order as before, so `make_attribute_topology` is unchanged (its description names no kernel, K-6; `match.py` is language-local). `along.py` imports numpy only (K-9), has no identifier or column name (K-5), uses -1 as the group sentinel (K-4), int64 and float64 (K-6), and no unstable sort (D-3).

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | description §Edge cases (Duplicated row) | tests/python/test_add_measures.py (`test_rows_of_one_id_carry_equal_measures`) | The Edge case "Duplicated row: one flowline, both rows carrying its measures" is covered by no manifest case and no Python test. The property filters `both.duplicated(["id", "toid"])`, so an exactly repeated (id, toid) pair is never run. That is the pair the `np.unique` in `_add_measures_impl` removes; without it the repeat reads as two links down. A repeated row in a table with no `toid` column is not run either. | Add a test that repeats a row with a non-empty `toid` and one in a table without `toid`, and compare with the unrepeated call. Or add a manifest case. |
| S-02 | should | checklist S-7 | tests/python/test_add_measures.py (`test_worked_example_values`, `test_multipart_lines_sum_their_parts_and_not_the_gap_between`, `test_missing_aggregate_id_gives_missing_measures`, `test_source_names_replace_the_input_measure_columns`) | These tests assert computed values inline on inputs the manifest covers (`add_measures_worked_example`, `_multilinestring`, `_aggregate_missing`, `_source_names_python`). | Keep the interface assertions (column names, order, dtype, NaN positions). Drop the literal measure values, or compare with another call's result. |
| S-03 | should | checklist A-13 | tests/python/test_docstrings.py (`EXPECTED_FIRES`, `sf data\.frame` 15 to 16) | The composed `add_measures` docstring carries R wording ("sf data.frame", "hydroloom_names", "make_attribute_topology is used to create one"), and the allowlist count was raised to admit it. The text is maintainer-authored (docstrings.json), so the implementer cannot fix it. | Maintainer edits the `add_measures` entries in docstrings.json, then the count returns to 15. |

## Description silent on
- A flowline on two rows with different `aggregate_id`: the first row decides ("taken from its first row", step 3), so a later row with a present `aggregate_id` gets NaN, which contradicts "missing exactly where `aggregate_id` is missing" (Postconditions). Say whether this is a stop.
- A flowline on two rows with different geometry: only the first row is measured, but `measures_geometry_invalid` is checked on every row. Say which.
- An empty-string `aggregate_id`: the code treats `""` as a feature, not as missing. The description names only R `NA` and Python `NaN`.
- A `toid` naming no `id` of the table: the code drops the pair as no link. Step 3 says "every (`id`, `toid`) pair" and does not say.
- A leveled table (`hy_leveled`): the code takes the topo body (implementer's list). `requires` does not name it.
- Order in `@requires`: `TOPO` is registered first although the front matter lists `hy` first. It has no effect with all four registered.
- A table with no geometry column and no `id`: `measures_geometry_required` is raised before `no_id_column` (§Preconditions says the order does not bind, so this is decided).

Decided by the description or SPEC, not gaps: the start and end of a `MULTILINESTRING` (step 3 uses `make_attribute_topology`'s Definition, first point of the first part and last point of the last), a `toid` column that links nothing (step 3 reads `toid` whenever the table has it), a `toid` equal to the flowline's own `id` (a cycle, step 4), and the restored index (Signature, "the input's rows and index").

The merge question: a pandas or geopandas maintainer would merge the numpy code as written, once the duplicate-row path is tested.

VERDICT: APPROVED
