# Findings — dissolve_polygons number arguments that are not numbers (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | prose Term, then gloss | remedies.json dissolve_number_invalid message (R) | "A text, a logical, or more than one value" uses "a text" for what an R user calls a character string, and the description's Preconditions say "a character string" for the same thing. | Proposed for the maintainer: "A character string, a logical, or more than one value is not read as a number." |  |
| H-02 | should | description §Edge cases | algorithms/dissolve_polygons.md §Edge cases, rows for hole_area_null and the text/vector cases | "R before M6h run 5" dates a released behavior by an internal milestone label, where the neighbouring rows say "R 1.3.0"; a reader of NEWS has no M6h. | Write "R 1.3.0" for the text comparison, the text and vector gap stops, and TRUE read as 1; keep the milestone label only if the NULL stop came from unreleased run-4 code. |  |
| S-01 | should | description §Preconditions (a Python `int` is a number; "not otherwise checked"); SPEC A-10 | src/hydroloom/dissolve.py:`_check_numbers`, the `math.isnan(value)` line | An `int` too large for a float (`10**400`) passes the type test, then `math.isnan` raises `OverflowError` with no catalog key. Such a `max_hole_area` is a valid area that keeps no hole. I read this from `math.isnan`'s behavior and did not run it, since the shell here runs only the listed tasks. | Test NaN without converting the int: `isinstance(value, float \| np.floating) and math.isnan(value)`, or `value != value`. Add a test with `10**400`. |  |

## 2. Description

- Which key and argument stop first when one argument is missing and the other invalid, such as max_hole_area "400" with gap_tolerance NaN; "max_hole_area where both are" covers only both missing or both invalid.
- Python numeric types outside int and float (numpy 0-d array, decimal.Decimal, fractions.Fraction) and numpy.bool_: stop as invalid or accepted.
- A negative max_hole_area or gap_tolerance, and Inf for gap_tolerance: the one-number rule passes them; the description does not say what an area or distance below zero does.
- A `Decimal` NaN: the code stops it as `dissolve_number_invalid`, since `Decimal` is not an `int` or `float`; the description names no `Decimal`.
- `np.bool_`, `complex`, and tuples: invalid. The description says "a `bool`" and "a list"; `np.bool_` is not an `np.integer`, so it falls under "not an int or a float".
- numpy integers and floats are numbers; a numpy float NaN (`float32` and `float64`) is missing, as the description says for NaN.
- Which argument a call names when `max_hole_area` is invalid and `gap_tolerance` is missing, or the reverse. The code checks `max_hole_area` (missing, then invalid) before `gap_tolerance`, so `max_hole_area="x", gap_tolerance=NaN` names `max_hole_area` as invalid. The description fixes only "both missing" and "both invalid".
- Python `[nan, 1]` or `[None]`: the description's "an argument that is both, as `c(NA, 1)`, is missing" has an R reading only; in Python a list is invalid.
- A zero-dimensional or length-one numpy array: not an `np.floating`, so invalid.
- An `int` beyond float range (S-01).
- Where the number checks sit among the other stops: after the `fns` checks, before the polygon and CRS checks. The description says order among stops does not bind.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| H-03 | verify | description §Preconditions | remedies.json dissolve_number_missing and dissolve_number_invalid message | Both messages say gap_tolerance is read in meters, while R with a geographic working CRS reads it in degrees for one minor release (§Preconditions, dissolve_crs_geographic_degrees); the warning covers it, so this is wording only. | None needed unless the maintainer wants "in meters of the working CRS". |
| H-04 | verify | description §Edge cases | manifest dissolve_polygons_hole_area_text | The Edge case states the 1.3.0 wrong polygon on the holes fixture ("400" removing the 10,000 m² hole), but the case runs on the squares fixture, so the case shows the stop and not the failure that motivates it. | Optionally move the case to dissolve_polygons_holes.gpkg with group_id grp so the stop sits on the data where 1.3.0 went wrong. |
| S-02 | verify | prose Avoid | changelog.d/+dissolve_polygons_number_invalid.fixed.md | "a `str`, a `bool`, a list, or a `Decimal` is no longer compared with areas or distances" describes R's old text comparison. In Python a `str` already raised `TypeError` from `math.isnan`, and a `bool` was read as 1. | Maintainer: say a `bool` is no longer read as 1 and a `str`, list, or `Decimal` now stops with a message, not a `TypeError`. |

VERDICT: APPROVED
