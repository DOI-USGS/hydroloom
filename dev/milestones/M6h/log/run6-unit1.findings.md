# Findings — accumulate_downstream divergence column beside divergence_fraction (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| D-01 | should | prose Shape | NEWS.md:379-384 | The rewritten bullet is one sentence of about 58 words with two "where" clauses ("where the table has `divergence_fraction`, which it reads ... , where it stopped"), so it is unclear which clause attaches to what. Both routes (total = TRUE, and total = FALSE with `divergence_fraction`) and the neither-column stop are stated correctly. | Split into two sentences: what no longer stops, then "With neither column, `total = FALSE` still stops." |  |

## 2. Description

- Whether a `divergence_fraction` column that is present but missing a value on a split, with no `divergence` column, stops with `accumulate_value_missing` naming `divergence_fraction`. The missing-value bullet implies that it does (the column is read), but no case covers the combination where the `divergence` column is absent.
- None for this part of the diff.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| H-01 | verify | description §Preconditions | accumulate_downstream.md § Preconditions, missing-column stop | With neither column, the R text ("requires id, toid, <var>, divergence hydroloom attributes.") and the Python `KeyError` carrying `divergence` both point only at `divergence`. A user who holds SPARROW-style diversion fractions would get the same result by adding `divergence_fraction`, and neither message says so. The text is the maintainer's and has no catalog key (P-4). | Proposal only: the maintainer could have the R text list "divergence or divergence_fraction". Python's `KeyError` would stay `divergence` unless that changes too. |
| H-02 | verify | description §Edge cases | accumulate_downstream.md § Edge cases, `accumulate_downstream_fraction_no_divergence` | The neighboring rows cite "R 1.3.0" for an earlier behavior, but this row says "the development version stopped". From the description alone, a reader cannot tell whether released 1.3.0 also stopped on this table. | Name the release in which the stop applied, or state that 1.3.0 also stopped, if that is what happened. |
| D-02 | verify | none | inst/extdata/docstrings.json | The diff leaves `docstrings.json` unchanged while the roxygen "Required attributes" sentence changed in `R/accumulate_downstream.R:12` and `man/accumulate_downstream.Rd:47`. I did not confirm whether the composed docstrings hold that sentence. | Confirm `docstrings-diff.yaml` shows no drift for `accumulate_downstream`. |
| D-03 | verify | none | R/accumulate_downstream.R:166-172 | With `var = "divergence"` on a split network that has `divergence_fraction`, the old code removed `divergence` from `read_atts` and dropped the column, which lost `var`. The new code keeps it as `var`, checks it, and accumulates it. This looks like a fix, and nothing covers it. | None needed unless the maintainer wants a case. |

VERDICT: APPROVED
