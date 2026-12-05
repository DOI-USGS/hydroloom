# Findings — is_dendritic (M6d run 1 unit 2, 85793de..bfe02e8) — merged — 2026-12-05

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| S-01 | should | description §Preconditions | src/hydroloom/_hy.py:698 | The description says Python "requires `bool` and raises `validate_data_not_bool` on any other value", and the catalog condition reads "validate_data is not a bool". `isinstance(validate_data, bool \| np.bool_)` accepts `numpy.bool_`, which is not a `bool`, so the code passes a value the text says raises. The test `test_validate_data_numpy_bool_counts_as_bool` fixes that reading in place. | Either test `isinstance(validate_data, bool)` only and drop the `bool(...)` conversion and the numpy test, or have the maintainer amend §Preconditions to admit `numpy.bool_` (and the catalog `condition`) so the code and the description agree. | not applied: APPROVED opens no fix round and no later unit in this run edits is_dendritic; BACKLOG M6 row added in the run's housekeeping commit |

## 2. Description

- Order of the `validate_data` check against alignment and ingest. The code checks first, so a bad `validate_data` wins over `name_alias_conflict`, `no_id_column`, `id_missing`, and the other ingest keys. §Preconditions orders only the ingest conditions among themselves ("After alignment the ingest conditions stop, in this order") and says both languages "align names first"; it does not place the argument check. No manifest case pairs a bad `validate_data` with a bad table, so the order is held only by a language-local test (`test_validate_data_checked_before_data_and_early_return`). The call is consistent with A-10's treatment of an argument error, and `make_index_ids` checks `mode` first.
- Whether the check runs when a `divergence` 2 would return early. §Preconditions says R reaches its base error "only when the divergence test has not already returned" and that Python "raises ... on any other value". That favors an unconditional check, which the code does, but the text does not say so for the early-return case. Postcondition "If `divergence` is present and contains 2, the result is `FALSE` for both values of `validate_data`" speaks of the two valid values only.
- `numpy.bool_` (see S-01): the description does not say whether it counts as a `bool`.
- Integers other than 0 (`1`, `2`): §Preconditions names `0` as rejected and "any other value" generally, so `1` is rejected by the text, but no case or example names a truthy non-bool.
- Use of `repr(validate_data)` for the `{value}` placeholder: the catalog `placeholders` entry says "as repr() shows it", so the code follows it; the description does not mention the placeholder.

## 3. Idiom without anchor

none

VERDICT: APPROVED
