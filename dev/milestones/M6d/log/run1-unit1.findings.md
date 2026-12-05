# Findings — M6d run 1 unit 1 is_dendritic validate_data type: remedies key and case — merged — 2026-12-05

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| D-01 | should | RULES P-2 | inst/extdata/conformance/manifest/is_dendritic.yaml:5-7 | The header comment still says "every case is shared; the shared cases are [r, python]". The new Python-only case makes that false. | Add a clause to the header, e.g. "except is_dendritic_validate_data_not_bool_python, which is [python] only (SPEC A-10, RULES B-5)". | applied in the run's housekeeping commit (P-2) |
| H-01 | should | description §Preconditions | manifest/is_dendritic.yaml case is_dendritic_validate_data_not_bool_python | The one new case passes `"no"`, a value that would read as true and run the checks; no case passes `None` or `0`, the values that would read as false and skip the repeated-id and shared-fromnode checks, which is the silent wrong answer B-1 guards against. | Add a Python-only case with `validate_data: null` or `0` on a fixture whose answer differs between the two settings, raising `validate_data_not_bool`. | listed in the unit 2 brief, answered there |

## 2. Description

- Whether `validate_data_not_bool` is checked before alignment and the ingest conditions, or after them. This decides which key a call raises when the table is bad and `validate_data` is not a `bool`. Preconditions §Preconditions orders the five ingest conditions but does not place this one.
- Whether the check runs when a `divergence` value of 2 would return `FALSE` early. The R `NA` sentence says R raises only when the divergence test has not returned. The Python sentence says "any other value" and does not say whether the early return applies.
- Whether `numpy.bool_` counts as a `bool`. Its truth value is not in doubt, but `isinstance(np.True_, bool)` is false.
- Where `validate_data_not_bool` falls in the Preconditions order: before name alignment and the five ingest conditions, or after them. A table that trips `id_missing` called with `validate_data="no"` raises one key or the other, and §Preconditions does not say which.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| D-02 | verify | none | inst/extdata/remedies.json:1440-1452 | `python_class` is `HydroloomError`. Sibling Python-only argument keys use the builtin that fits the fault: `direction_invalid` is `ValueError`, and `identifier_mixed_type` is `TypeError` (SPEC A-10). A wrong-typed argument is a `TypeError` in Python usage. | For the maintainer's M6 read: keep `HydroloomError`, or use `TypeError` with unit 2's raise matching. |
| H-02 | verify | description §Remedies | is_dendritic.md § Remedies, paragraph after the table | "was drafted in M6d run 1 unit 1 ... for the M6 read" is run history in the contract text; `algorithms/changes/` holds the history. | Maintainer to decide whether the run reference stays once the key is approved. |

VERDICT: APPROVED
