# Findings — accumulate_downstream divergence beside divergence_fraction (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | description §Preconditions | accumulate_downstream.md § Preconditions, the new sentence "The `divergence` column is required on that route whether or not the table has `divergence_fraction`" | The column is now required on a route that does not read it, while the same section waives it under `total` true "since total routing does not read it (RULES B-2, B-3)". A table carrying diversion fractions and no divergence code, as a SPARROW-style or derived-fabric extract does, stops with no reading reason. | Either waive the column where `divergence_fraction` is present (a B-3 named change with NEWS) or say in the sentence why it stays required, so the asymmetry with `total` true is stated rather than implied. |  |
| H-02 | should | SPEC B-2 (a raise site raises the key whose condition describes the input) | remedies.json accumulate_value_missing `condition` and `placeholders.column` | The condition still says divergence and divergence_fraction are read "where present" on a split with total = FALSE; after this diff divergence is read only where the table has no divergence_fraction, so a missing divergence beside a fraction is an input the condition says stops and the function passes. | Propose (maintainer's text, P-4): "...and on a network where flow splits with total = FALSE, divergence_fraction where the table has it and divergence where it does not." |  |
| H-03 | should | SPEC B-2 | remedies.json accumulate_value_missing `message`, and accumulate_value_inconsistent `placeholders.column` | The message says "divergence and divergence_fraction decide how a split divides that value"; a hydrologist reads that both are applied. Only one is read, the fraction where present. The inconsistent key's column order lists divergence, which is no longer compared beside the fraction. | Propose: "with total = FALSE, divergence_fraction, or divergence where the table has no fraction, decides how a split divides that value"; in the inconsistent placeholder add "divergence only where the table has no divergence_fraction". |  |

## 2. Description

- Whether a missing-column stop for `divergence` fires when the table has `divergence_fraction` but the column is absent entirely, given that a present-but-missing value now passes; Preconditions says it fires (H-01), and no case tests a fraction-only flownetwork or node table.
- None from this part of the diff.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| D-01 | verify | ROADMAP §4 | NEWS.md:369-378 | The edited bullet says with the fraction the missing and inconsistent-rows stops do not read `divergence`, but not that rows of one flowline disagreeing on `divergence` beside a fraction now return one value per row. The §4 row says it. | Maintainer decides whether the bullet needs a clause for this result. |
| D-02 | verify | prose Shape | NEWS.md:369-378 | The first sentence of the bullet runs about 85 words with three nested qualifiers. | Maintainer may split it after "the same way". |
| D-03 | verify | unit 2 text | commit 888bb1b | The cases commit precedes the R commit 167e655, so at 888bb1b the two new R conformance cases fail against the old R. | None if the run only gates at head. |

VERDICT: APPROVED
