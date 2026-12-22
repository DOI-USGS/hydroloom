### is_dendritic (Python): validate_data bool check — 2026-12-05 — suite-v0.1.0

Diff `85793de`..`bfe02e8` · commits `bfe02e8` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review + 0 fix · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6d/log/run1-unit2.findings.md`: 0 blocker, 1 should, 0 verify (`record`), 5 description-silent notes

Python is_dendritic raises validate_data_not_bool before alignment on any validate_data that is not a bool, including where a divergence 2 returns early; numpy.bool_ is accepted (S-01 says the Preconditions text rejects it); a pytest covers None, 0, 1, "no", "", nan, [True] (answers unit 1 hydro H-01); the gate passes all 40 cases; lint clean; test 3867 passed, 106 skipped. Description silent on: (1) the order of the validate_data check against alignment and ingest, which the code checks first so a bad validate_data wins over name_alias_conflict, no_id_column and id_missing, held only by a language-local test; (2) whether the check runs when a divergence 2 would return early, which the code does unconditionally; (3) whether numpy.bool_ counts as a bool; (4) whether integers other than 0, such as 1, are rejected, which no case names although the text says any other value; (5) the use of repr(validate_data) for the {value} placeholder, which the catalog placeholders entry sets and the description does not mention.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Preconditions | not applied: APPROVED opens no fix round and no later unit in this run edits is_dendritic; BACKLOG M6 row added in the run's housekeeping commit | record |

Second review: not required
