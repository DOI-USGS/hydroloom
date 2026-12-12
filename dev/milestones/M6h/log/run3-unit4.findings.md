# Findings — divergence labels read on ingest (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | SPEC B-2 | accumulate_downstream.md § Preconditions (the added I-16 sentence and the next one) | Under I-16 a column of "None", "Main", "Minor" (title case, as a spreadsheet or attribute table export often gives) stays text, and accumulate_downstream reads any value other than 2 as not a minor path with no check, so "Minor" routes the full total down the minor channel with no stop or warning. This is the 1.3.0 defect the unit fixes for "minor", one capital letter away; B-2 says a coding the function reads with no physical reading is refused. | Have accumulate_downstream refuse a present `divergence` with no numeric reading, as get_confluences does (Preconditions, `confluences_divergence_not_number` or a key drafted for it), with a case on a "Minor" fixture; or state in I-16 that case-folded labels are read. |  |
| H-02 | should | SPEC P-3 | hy.md § Postconditions, the I-16 bullet | The bullet binds a label column with a missing value to R `integer` with `NA` and Python `float64` with `NaN`, and SPEC I-16 binds the same, but neither `hy_divergence_labels` nor `hy_divergence_labels_text` holds a missing value, so no case compares that type. A real extract with a blank divergence on a coastline or pipeline flowline meets this path first. | Add a case (e.g. `hy_divergence_labels_missing`) on a labels fixture with one missing `divergence`, `columns: [id, divergence]`, comparing the stored type. |  |

## 2. Description

- An empty string `""` in a text `divergence` column, which GeoPackage and CSV readers often give for a missing value: I-16 and hy.md step 5 make it other text, so a column of labels and blanks stays text and get_confluences stops on `""`; neither says whether `""` is missing.
- Labels with surrounding spaces ("minor "): get_confluences.md says the reading of spaces does not bind for number text, but I-16 says only "as the vocabulary writes it", so a trailing space is other text by implication, not by statement.
- R `dendritic` stamp (hy.md step 7, "any value 2") on a mixed column after replacement, where the value is the text "2" rather than the integer 2.
- Whether any function that reads `divergence` without going through `hy()`/`as_hy` exists; I-16 and B-4 assume every reader passes the ingest.
- A label column with no missing value takes `int32`. I-9 decides it (the Python integer type for a computed integer column), and I-16 says only "an integer dtype". The Python cell of I-16 could say `int32`, as it names `float64` for the missing case.
- A categorical or pandas string-dtype column of labels is read like an object column (step 5 says "`character` or factor", Python `str`). The result of an all-label column is `int32` or `float64`. The result of a mixed column is object dtype, not categorical or `string`. Step 5 and I-16 do not name the categorical or `string` dtype.
- An object column that mixes a label with a non-text value, such as `["minor", 1]`, goes down the "other text" path. The label becomes "2", and the number 1 stays a number in the object column, so the column holds `str` and `int` together. Step 5 reads only "other text" and does not decide a column mixing labels with numbers.
- A missing value in a mixed (text) column stays as it arrived (`None`, `NaN`, or `pd.NA`). Step 5 says a missing value stays missing in the integer case only.
- An unhashable value in an object column, such as a list, raises a bare `TypeError` from `code_of.get` in the mixed path. Step 5 says "Nothing stops here", so this contradicts it only for input no vocabulary type admits.
- The ingest applies to every vocabulary term of type `code` with a `values` map, not to `divergence` by name. I-16 says "a `code` column whose term has a `values` map", so this is decided; at present only `divergence` has such a map.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| H-03 | verify | source remedies.json `confluences_divergence_not_number` message | remedies.json `confluences_divergence_not_number` | A user whose column holds "Minor" now gets a message that says only "not a number" and points to add_divergence() or source numbers; it does not say the lowercase labels "none", "main", "minor" are read, which is the one-edit fix for that table. Message text is the maintainer's (P-4). | Maintainer to consider a clause naming the accepted labels. |
| H-04 | verify | source is_dendritic.md § Edge cases, text `divergence` | is_dendritic.md § Edge cases | With labels now read, a title-case or misspelled label still compares unequal to 2 in R and answers `TRUE` (dendritic) silently with `validate_data = FALSE`; the Edge case calls this captured behavior, not contract, so a Python port may differ from R on the same table. | Decide whether is_dendritic refuses text with no number reading or binds the R reading. |
| H-05 | verify | source SPEC B-4, last paragraph | dev/plan/SPEC.md B-4 (RULES text) | B-4 still says "until then a label is refused as text with no number reading"; with I-16 at ingest the condition is met, and the sentence now reads as a live rule that contradicts I-16 to a reader who does not know the condition passed. | Maintainer to retire or rewrite the sentence as history. |
| S-01 | verify | description §Edge cases | tests/python/test_code_labels.py:25 | Two binding behaviors have no manifest case and are checked only by the inline tests here: a label column with a missing value (float64 with NaN, step 5) and "Minor" read as other text (I-16). | Add a manifest case for each if the maintainer wants them in both languages; otherwise leave them as language-local tests. |
| S-02 | verify | checklist Helper reuse | src/hydroloom/_hy.py:397 | The second guard in `_code_values` (`is_numeric_dtype` or `is_bool_dtype`) cannot be reached after the object, StringDtype, and CategoricalDtype test above it, since none of those is numeric or bool. | Delete the second guard. |

VERDICT: APPROVED
