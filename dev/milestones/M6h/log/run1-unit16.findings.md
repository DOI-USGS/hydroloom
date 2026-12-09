# Findings — add_measures Python follow-up (M6h run 1 unit 16, commit 4628f86) — spec — 2026-11-09

Checked: `git diff 996801b 4628f86` (only `tests/python/test_add_measures.py`; no `inst/`,
`src/`, or changelog file touched), description `add_measures.md` at the parent (unchanged by
the commit), `hy.md` Preconditions and Algorithm step 6 for the pair rule,
`manifest/add_measures.yaml`, BACKLOG M6 row "Python `add_measures` review items" (line 32).
`pixi run test-fn add_measures`: 116 passed, 3 skipped. `pixi run lint`: passed (the first
run stopped at import-linter with "Could not find package 'hydroloom'", straight after the
reinstall that `test-fn` runs; a second run passed all four checks).

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | description §Edge cases ("Duplicated row"); SPEC S-6 via `hy.md` §Preconditions and Algorithm step 6 | `inst/extdata/conformance/algorithms/add_measures.md` Edge cases, last-but-six bullet | The bullet reads as if any exactly repeated row reaches the function. `as_hy` stops on a repeated (`id`, `toid`) pair (`id_toid_pair_repeated`), the pair read after the outlet fill, so a repeated row stops in every table that has a `toid` column, outlet rows included. The bullet holds only for a table with no `toid` column, and for a second row of the same `id` with another `toid` (a flownetwork, which is a different edge case). Preconditions of `add_measures` already say the input goes through `as_hy`, so the bullets conflict only in wording. | Description-side unit: restrict the bullet to a table with no `toid` column, name `id_toid_pair_repeated` for a table with `toid`, and add a no-`toid` manifest case (`order: exact`, rows repeated) so the Python tests are not the only cover. |
| S-02 | verify | BACKLOG M6 row, first test | `dev/plan/BACKLOG.md:32` | The row asks for a test "repeating a row with a non-empty `toid` ... compared with the unrepeated call". That test cannot exist (S-01). The unit replaced it with a `toid`-table stop test and a second-row-with-another-`toid` test, and recorded why in `followup-notes.md`. The row's wording still describes the impossible test. | Maintainer: close the row's first part as done by `test_repeated_row_with_no_toid_...`, `test_repeated_row_with_another_toid_...`, `test_row_repeated_with_its_toid_stops_in_as_hy`, with S-01 as the open description edit. |
| S-03 | verify | pr-checklist S-7 | `tests/python/test_add_measures.py` `test_worked_example_rows_in_reverse_have_the_same_measures` | The new test repeats what manifest case `add_measures_worked_example_shuffled` (reversed rows, D-7, `supported_by: [r, python]`) already compares against R's expectation. It compares two Python calls, which S-7 allows, but adds no cover. | None needed; keep or drop at the maintainer's choice. |

Row part 2 (S-7 inline values, spec S-02 of the finding): applied for all four tests.
`test_worked_example_values` no longer holds literals; `test_multipart_...` compares with a
call on one 90 m line (a counted 10 m gap would make the lengths 100 and 90 and change the
measures, so the test still distinguishes the Definition's rule); `test_missing_aggregate_id_...`
keeps the NaN pattern and compares the rest with the call on the table without the row;
`test_source_names_...` keeps the column list and compares with the hydroloom-named call. The
manifest cases `add_measures_worked_example`, `_multilinestring`, `_aggregate_missing`, and
`_source_names_python` are `supported_by` python and hold the values.

No binding section is broken: the commit edits tests only. Checklist: S-7 met; A-8, I-1,
I-2, I-9, D-3, K-5, A-9, A-10, A-11, A-13, A-18 not touched; no changelog fragment needed
(no user-visible change). The merge question: a pandas or geopandas maintainer would merge
these tests, as they compare calls and check the interface.

## Description silent on

- Whether a repeated row can reach `add_measures` in a table with `toid`: the Edge case does
  not say it stops in `as_hy` (S-01).
- Rows of one `id` that differ in `aggregate_id` or geometry in a table with no `toid`.
  Algorithm step 3 takes the flowline "from its first row", and step 7 writes the first row's
  measures on every row of that `id`. Postcondition 2 says both measures are missing exactly
  where `aggregate_id` is missing, so a second row with a missing `aggregate_id` under a
  first row that has one carries measures, and the two sentences disagree. The geometry of a
  later row is not read at all and not checked against the first.
- The printed SPEC S-6 (`pixi run spec S-6`) gives only the lead sentence on boundary
  fixtures. The repeated-pair rule is stated in `hy.md` (S-6, D3-57), so a reader of the
  SPEC alone cannot find it. This is a SPEC print or text gap, not a description one.

VERDICT: APPROVED
