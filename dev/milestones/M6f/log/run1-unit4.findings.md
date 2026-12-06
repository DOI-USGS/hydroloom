# Findings — rescale_measures — spec — 2026-12-06

Description `inst/extdata/conformance/algorithms/rescale_measures.md` at `6d72a2b` (unchanged to HEAD, as are `remedies.json` and the manifest). Diff `6d72a2b..e686848`. `pixi run gate rescale_measures` passes (11 cases). `pixi run lint` passes (ruff, format, import-linter, mypy). `pixi run test-summary`: 4494 passed, 128 skipped.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist S-7 | tests/python/test_rescale_measures.py:`test_measure_at_to_is_the_step_four_value`, `test_stops_skip_missing_elements` | Both assert a computed value as a literal (`99.999999999999986`, `!= 100.0`, `result[1] == 40.0`) for inputs the manifest already holds (`rescale_measures_upper_end_rounding`, `rescale_measures_missing`). | Keep only the comparison to another call's result (`100 * (third - 0) / (third - 0)`) and the NaN pattern; drop the literal expectations. |
| S-02 | should | description §Edge cases | tests/python/test_rescale_measures.py:`test_tolerance_float64_kept_side`, `test_infinite_values` | The manifest has no case for the keep side of the float64 tolerance (`100.1 - 100`, which the description §Algorithm names) or for an infinite value (§Edge cases), so the Python tests hold computed literals (`[100.0]`, `[0.0]`, NaN) that SPEC S-7 puts in the manifest. The Python side cannot write the manifest. | Description side adds a keep-side tolerance case and infinite-value cases (R must agree); the Python tests then drop the literals. |
| S-03 | should | description §Postconditions | src/hydroloom/measures.py:62-66 | An infinite bound returns NaN for a present element (`rescale_measures(10, -inf, 50)`, `rescale_measures(inf, 0, inf)`). The code follows §Edge cases ("the IEEE result of the arithmetic") but breaks two Postconditions: every present result is in `[0, 100]`, and a result is missing exactly where an input is missing. §Algorithm writes the tolerance as a keep form (`< 0.1`) and a stop form (`>= 0.1`), which disagree on a NaN difference; the code uses the stop form. | Description side decides: restrict the two Postconditions to finite input, or make a NaN difference stop. Python follows the decision. |
| S-04 | verify | checklist helper reuse | src/hydroloom/measures.py:25-33 | `_numbers` and `_positions` are new private helpers. I could not check `_hy.py` for an existing 1-based position or float64 reader (grep is denied to this reviewer); `_join` is reused. | Maintainer or implementer confirms no existing helper does this. |
| S-05 | verify | description §Preconditions | src/hydroloom/measures.py:26 | `np.asarray(x, dtype=float64)` also reads numeric strings (`"1.5"`) and booleans as numbers, where the description says only a value conversion cannot read raises. | None needed unless the maintainer wants strings refused. |

Checks that passed: signature `rescale_measures(measure, from_, to)`, all positional, A-9 and Signature; returns 1-D `float64` ndarray, no index; no `@requires`, no `_route` (pattern `none`); stop order lengths, then `measure_range_invalid` on every element, then `measure_outside_range`, positions 1-based after recycling; step 4 `100 * (m - f) / (t - f)` in the stated order, step 5 `np.clip` with no set-to-100; strict `>= 0.1` on float64 differences; missing elements exempt from the stops; every raise uses `msg(key)` with a key in §Remedies (A-10); inputs not copied into or written (`broadcast_to` views are read-only, the result is new, A-8); hypothesis properties cover each Postcondition including D-7; manifest cases cover §Edge cases except as S-02 says; docstring composed by `@doc` with `from_="from"`, hand-written doctest, Notes line; `__all__` updated; changelog fragment present; `tests/python/conformance.py` maps `from` to `from_` and an ndarray to a `value` frame as the Signature says.

Merge question: a pandas or numpy maintainer would merge this, with the test literals trimmed.

## Description silent on
- Arguments of more than one dimension: the code flattens them with `ravel()`. Decided by nothing; the Signature says "numeric vector".
- A NaN difference in the tolerance test (an infinite bound or measure against an infinite bound): keep form and stop form give opposite outcomes; the code stops only on `>= 0.1` (S-03).
- Postconditions against infinite bounds (S-03).
- numpy `RuntimeWarning`s: the code suppresses `invalid` and `divide` over the whole computation. The description does not say whether a warning is allowed, and `overflow` (finite values near the float64 limit in `100 * (m - f)`) is not suppressed.
- Inputs numpy reads as numbers without error: numeric strings, booleans, pandas nullable `Float64` with `pd.NA` (S-05). The Preconditions name only a `ValueError` or `TypeError` from conversion.
- Whether a pandas Series input keeps its index: the Signature says "no index", so the result is a bare array; the description does not say a Series argument is read by position and not by index alignment, which the code does.
- The manifest has no scalar case, so the length-1 array for a scalar call is tested only in Python.

VERDICT: APPROVED
