# Findings — index_points_to_lines (M6h run 1 unit 13, 1929553..52b72b0) — spec — 2026-12-09

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | verify | source dev/plan/BACKLOG.md line 27; dev/milestones/M6e/log/run1-unit2.findings.md S-02 | dev/plan/BACKLOG.md:27 | The row says "`pd.factorize` in place of `_byte_rank`", the reverse of finding S-02, which found `pd.factorize(id_text, sort=True)` at the old geometry.py:571 and asked for `_byte_rank`. The implementer applied the finding. The result ranks in byte order as D-1 and Algorithm step 6 bind: `_byte_rank` over the uniques is code-point order, equal ids share a rank, and the stable `lexsort` is unchanged. | The maintainer corrects the row wording when closing it; no code change. |
| S-02 | verify | checklist changelog fragment | changelog.d/+index_points_to_lines_numpy_integers.changed.md:1 | The fragment names numpy integers only, but `numpy.float32` also stops now, where `_is_number` accepted every `np.floating` before. | Add `numpy.float32` to the sentence, or say "a numpy scalar other than `numpy.float64`". |
| S-03 | verify | checklist S-7 | tests/python/test_index_points_to_lines.py:529-540 | `test_ids_keep_the_named_flowline_only` still asserts `len(out) == 2` and that point 3 has no row, a computed result that `index_points_to_lines_worked_example_ids` covers. The new property `test_ids_give_the_named_flowline_alone` also checks which points have a row. | Drop the two assertions and keep the per-row `id` check, or leave them; the property covers the same. |

## Checks

Row parts. Six inline-row tests (S-01 of the finding): each now compares with another call or checks the interface; `test_zero_length_flowline_names_each_once_in_result_order` keeps `id_measure == 0`, the Postcondition's value. `_byte_rank` (S-02): applied as the finding means, see S-01 above. Four Postcondition properties (S-03): `test_equal_rank_rows_are_in_identifier_byte_order` (rank order with the boundary rule), `test_ids_give_the_named_flowline_alone`, `test_aggregate_ids_give_flowlines_that_carry_them`, `test_aggregate_id_measure_lies_between_the_two_measures` cover the four listed in the finding. Narrowing (S-04): `_positive_python_number` and `_is_whole` take `int` or `float` and refuse `bool`, which is what §Preconditions says for `search_radius`, `precision`, and `max_matches`; `numpy.float64` is a `float` and stays. All four parts of the row are applied.

Binding sections. Signature, Preconditions, and Postconditions are unchanged by the diff; no file under `inst/` changed, so the description and manifest are as at the parent. The narrowed checks use the keys `search_radius_invalid`, `precision_invalid`, and `max_matches_invalid` through `msg()` (A-10). Step 6's tie order is as the description binds: identifier byte order (D-1), with the rank rounded to `tie_tol` and the boundary rule after it. `_byte_rank(uniques)[codes]` gives the same ranks as `sort=True` for every present id. The kernel and `_boundary_order` are untouched.

Commands. `pixi run test-fn index_points_to_lines`: 168 passed, 3 skipped. `pixi run lint`: pass on the second run; the first run ran while `pixi` was reinstalling the package, and import-linter reported it could not find `hydroloom`.

Checklist on the diff: A-8, I-1, I-2, I-9, D-3, K-5, A-9, A-11, A-13, A-18 are not touched by the diff or pass with no finding. A-10 holds (no text at a raise site). S-7 holds but for S-03. Helper reuse holds: `_byte_rank` is the existing helper, imported at geometry.py:41. The changelog fragment is present (S-02).

Merge question: a geopandas maintainer would merge this, since the code change is 20 lines and each test change replaces a literal with a comparison or a property.

## Description silent on

- A `numpy.float32` (or any numpy scalar that is not a `float` subclass) for `search_radius`, `precision`, or `max_matches`. §Preconditions says Python refuses "anything other than an `int` or `float`" for the first two and accepts "an `int`, or a `float`" for `max_matches`, so the text decides it: `numpy.float32` and `numpy.integer` stop with the same keys. The description does not say that `numpy.float64` counts as a `float` because it subclasses it; the code accepts it. One sentence in Preconditions naming both would close S-04 of the earlier review for good.
- A missing `id` value in the flowlines. §Preconditions covers no `id` column (`no_id_column`) and `ids` values that are missing, but not a missing value inside the `id` column. `pd.factorize` gives it code -1, so `_byte_rank(uniques)[-1]` ranks it last among the ids, where `sort=True` ranked it first. The description sets no order for it, so neither is wrong; if `as_hy` stops on it first, this never runs. No case or test covers it, and I could not tell from the diff whether `as_hy` stops.
- `_is_whole` changed for every caller in `geometry.py`. The diff shows no other caller, and `index_points_to_waterbodies` has no `max_matches`; I did not check callers outside this file.

VERDICT: APPROVED
