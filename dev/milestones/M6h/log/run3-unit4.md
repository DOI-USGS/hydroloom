### divergence labels read on ingest (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `7f5918a`..`3bb48a7` · commits `f640399` `87327e7` `6d2e940` `b198006` `15d7f49` `3bb48a7` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `15d7f49`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run3-unit4.findings.md`: 0 blocker, 2 should, 5 verify (`record`), 10 description-silent notes

The divergence labels none, main, and minor are read as 0, 1, and 2 on ingest in R and Python, through hy_vocab.json values of any code term (SPEC I-16, after the flag rule I-9; RULES B-2, B-4), so every function that reads divergence reads them as their codes. A ROADMAP section 4 row and the I-16 row (f640399); one Preconditions sentence in each of ten descriptions and the get_confluences refusal lifted (87327e7); R ingest_codes() in hy() and is_dendritic(), NEWS, two conditions (6d2e940); twelve divergence_labels cases on seven fixtures, each equal to its numeric twin, fixture row c1 changed from minor to ?, and the R harness keeping unreadable code text as text (b198006); the BACKLOG row rewritten (15d7f49); then Python: _code_values in _as_hy, the harness rule, five ingest tests (3bb48a7). In 1.3.0 add_return_divergence returned all FALSE on minor where the brief assumed a stop; the section 4 row says so. Both reviewers approved. Hydro H-01 (a title-case Minor is still routed as a main path by accumulate_downstream) goes to a BACKLOG M6 row; H-02 (a case for the missing-value type) is the housekeeping commit's. Checks: validate 69; r-test 8940; test 6086 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | SPEC B-2 | A title-case "Minor" stays text and `accumulate_downstream` routes the total down the minor path with no stop, a plausible wrong answer outside this unit's change: BACKLOG M6 row at the end of the run (refuse a `divergence` with no number reading, as `get_confluences` does). | backlog M6 |
| H-02 | should | SPEC P-3 | A bound Postcondition (label column type with a missing value) with no case: `hy_divergence_labels_missing` in the run's housekeeping commit. | P-3 |

Second review: not required
