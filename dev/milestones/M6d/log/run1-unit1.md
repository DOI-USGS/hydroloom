### is_dendritic validate_data type: remedies key and case — 2026-12-05 — suite-v0.1.0

Diff `45b514e`..`1b87a77` · commits `79191ca` `1b87a77` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort medium · read `1b87a77`
Rounds 1 review + 0 fix · verdict APPROVED · reviewers `hl-diff-reviewer`, `hl-hydro-reviewer`
Findings `dev/milestones/M6d/log/run1-unit1.findings.md`: 0 blocker, 2 should, 2 verify (`record`), 4 description-silent notes

Adds the Python-only remedies key validate_data_not_bool and the raise case is_dendritic_validate_data_not_bool_python, and states in the Signature, Preconditions and Remedies of is_dendritic.md that Python raises it when validate_data is not a bool; parity records python_only 1. Checks: pixi run validate 50 passed; R conformance 3732 passed, 0 failed; Python 1 failed, the new case, until unit 2 implements the raise. The description is silent on three points, carried to unit 2: where the check sits against alignment and the ingest conditions, whether it runs when a divergence value of 2 returns early, and whether numpy.bool_ counts as a bool.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| D-01 | should | RULES P-2 | applied in the run's housekeeping commit (P-2) | record |
| H-01 | should | description §Preconditions | listed in the unit 2 brief, answered there | record |

Second review: not required
