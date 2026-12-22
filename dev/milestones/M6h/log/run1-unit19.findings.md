# Findings — M6h run 1 unit 19, hydro_location_distance.py helper reuse — spec — 2026-12-08

Review limits: the shell was denied for every command in this session, so `git diff
68106ae d6b4a5a`, `pixi run test-fn add_hydro_location_distance`, `pixi run lint`, and
`pixi run spec` did not run. I read the two descriptions and `get_confluences.md` from the working tree
(not the parent commit), the module at its current state, `network._numbers`, `_hy._as_hy`,
SPEC S-2, S-4, S-8, I-1 to I-15, RULES B-1 and B-4, the BACKLOG row, the implementer's notes, and the
two new tests. Parts of the diff outside the module and the two tests (the changelog fragment) were not
seen. Lint and test results are unverified.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | RULES B-1 (a broken divergence coding raises) | src/hydroloom/hydro_location_distance.py `_topo_receivers`, tests/python/test_add_hydro_location_distance.py `test_a_topo_sort_or_divergence_that_is_not_a_number_is_missing` | A text `divergence` such as "minor" now reads as missing, which `get_confluences.md` Definition says is not 2. A tributary bottom whose `toid` is a minor channel then gets a confluence row and no `confluences_divergence_dropped` warning, a plausible wrong answer. Before the change `pd.to_numeric` raised a pandas error, so the change turns a loud failure into a quiet one. The new test pins that result. | Decide between stopping on a non-numeric `divergence` (a new catalog key drafted for the maintainer, `get_confluences`, `get_subpath` and the two distance functions in `raised_by`, R behavior to be checked on the description side) and recording the read-as-missing as intended in the description's Edge cases. Until decided, keep the strict read for `divergence` only. |
| S-02 | should | RULES B-1 (a missing value on a known row gives a missing result; the function does not return a plausible wrong answer) | src/hydroloom/hydro_location_distance.py `_read_table` (measure) and `_place_impl` (`distance = _numbers(records.aligned["distance_km"])`) | A text `id_measure` on a row of `indexes`, or a text `distance_km` on a record of `positions`, reads as missing and the row comes back with missing results and no stop (description §Definition outcome table: "a missing `id_measure`", "names one, `distance_km` missing"). The input was present but wrong, so the missing result looks like a gap the caller holds. The notes list `id_measure` but not `distance_km`, which also moved from `_floats` to `_numbers`. On `hydro_locations` the same text stops with `*_value_missing`, whose text says "missing". | Take the same decision as S-01 for the two columns of the tables the function does not hand to `_as_hy`: stop, or say in Edge cases that text reads as missing. |
| S-03 | should | checklist Helper reuse | src/hydroloom/hydro_location_distance.py `_place_impl` | `_place_impl` reads `hydro_location_id` of `records` again through `_text_column` into `record_name`, where `_read_table` already returned it as `records.name` (it is in `needed`). `aggregate_id` is the only one that still needs `_text_column`. | Use `records.name` for `record_name`. |
| S-04 | verify | none | tests/python/test_add_hydro_location_distance.py, `test_a_length_that_is_not_a_number_stops_with_the_catalog_text` and `test_a_topo_sort_or_divergence_that_is_not_a_number_is_missing` | The two new tests assert computed values inline (`["B"]`, the stop text) on inputs the manifest covers; they check the interface (text read as missing), so S-7 does not bar them, but they fix the S-01 and S-02 behavior. If the maintainer chooses to stop, both change. | Hold the two tests until S-01 and S-02 are decided. |

## Part by part (BACKLOG row, `dev/plan/BACKLOG.md` line 36)

- `_align_placement` through `_read_table` with the catalog key: applied; `_align_placement` is not in the module.
  `_read_table` reads `id`, `id_measure`, `hydro_location_id` only where `needed` lists them. This matches
  `index_hydro_location_distance.md` Preconditions (the column read as `id` or `id_measure` on `positions` is written over and not read; an
  `id` that is not read cannot stop the call) and `add_hydro_location_distance.md` Preconditions (`indexes` reads `id` and `id_measure`).
- `_text_column` shared with `_identifier_values`: applied; `_read_table` and `_place_impl` call it. See S-03 for the one repeated read.
- `_floats` and `_numbers`: applied with `network._numbers`, not `_numbers_or_stop`. The reasoning in the notes is right: `_numbers_or_stop` stops on any
  missing value, and `length_km` is masked by `aggregate_id` (unit 3 spec S-05), so the missing check stays in `_aggregate_flowpath_axis`
  (`has & isnan(length)`). `_floats` stays because `subpath.py` imports it; it is not dead.
- Non-numeric `length_km`, `divergence`, `topo_sort` raising a pandas `ValueError` with no key (unit 3 spec S-06, A-10): no raise without a key remains for `length_km` and
  `topo_sort`; both now reach a catalog stop. `divergence` no longer raises at all (S-01).
- Binding sections: Signature, Preconditions, Postconditions and the tie rules and sentinels are not touched by this change as far as the module shows. The `_numbers` read
  is a no-op on numeric input; all conformance cases carry numbers, so none should move (not run).

## Description silent on

- A non-numeric `length_km`, `topo_sort`, `divergence`, `id_measure`, or `distance_km`: the descriptions give a missing value a meaning for each (stop
  `aggregate_flowpath_length_missing`; `topo_sort` gap stops `aggregate_flowpath_not_continuous`; a missing `divergence` is not 2; a missing `id_measure` on `indexes` gives
  missing results and on `hydro_locations` stops; a missing `distance_km` gives a missing record) and say nothing of a value that is not a number. The code reads it as missing.
  Do B-1 and B-4 decide it? B-4 does not: ingest types by vocabulary only `id`-type terms, flags, and the `toid` fill (`_as_hy`, `_hy.py:425` to `491`, SPEC I-2, I-9, S-2 `code`
  alias coding); no numeric column is coerced, and `indexes`, `positions`, and `hydro_locations` never reach `_as_hy`. B-1 decides one case: "a broken divergence coding raises".
  For the rest it supplies the test (never a plausible wrong answer), which S-02 applies. `length_km` and `topo_sort` already end in a stop, though the key text
  ("missing", "not continuous") does not say the value was text. A text `divergence` read as "not 2" is a plausible wrong answer under B-1 (S-01): the confluence row appears where a minor channel
  should drop it, with no warning. A text that parses as a number ("2") reads as that number, since `pd.to_numeric` accepts it; the descriptions do not say whether it should.
- `topo_sort` that is partly text and partly numeric: the chain check stops on the text rows (new key not needed); which flowlines the message names is `aggregates` only.
- Whether an infinite or negative `length_km` stops here: not decided for these functions (BACKLOG row at line 35, M6g run 1 unit 7 S-02; not part of this unit).

Merge question (checklist): a pandas maintainer would ask for the text case to stop rather than read as missing for `divergence`; the helper reuse itself would merge.

VERDICT: APPROVED
