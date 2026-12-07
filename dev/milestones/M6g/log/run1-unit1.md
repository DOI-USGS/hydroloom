### get_hydro_location reads id_measure (follow-up) — 2026-12-07 — suite-v0.1.0

Diff `d54b73d`..`a3ea4ac` · commits `d40c2a5` `2d577d0` `f806b45` `9b2f2c2` `a3ea4ac` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `a3ea4ac`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit1.findings.md`: 0 blocker, 6 should, 6 verify (`record`), 9 description-silent notes

R 1.3.0 and the M6f run 1 description stopped with hydro_location_indexes_columns_missing on an index with no aggregate_id_measure, refusing index_points_to_lines output on a network without aggregate measures. Under the disposition reverse in REVIEW_12062026-M6f-run1 (RULES P-1, SPEC G-9), the description (d40c2a5, which also opens M6g.md) reads aggregate_id_measure where indexes has it and otherwise id_measure through rescale_measures(id_measure, 0, 100), the choice made once per table; flowpath's aggregate measures are required and compared only where aggregate_id_measure is read, so requires.columns is [geom]; the ROADMAP section 4 row and BACKLOG rows (2d577d0); R with NEWS, the @param indexes sentence, man, docstrings.json, and the two agent-drafted key texts (f806b45); the case get_hydro_location_id_measure with one new R layer, the old stop case moved to a fixture with neither measure, no existing layer changed, and the BACKLOG M6 row removed (9b2f2c2); Python from that head with the BACKLOG M6 Python review-item row applied (unit 8 spec S-01, S-02), and hy_capabilities.gpkg staged into the commit by the orchestrator (a3ea4ac). Both reviewers approved; the should rows go to BACKLOG at the end of the run, since no later unit edits the function: H-01 to the Any time row the builder added, H-02 H-03 S-01 S-02 to an M6 row; H-04 (changelog fragment names neither end) to the housekeeping commit. Checks: validate 59 passed; r-test conformance 5254 passed; r-test hydro_location 18 passed; Python 4972 passed, 134 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | prose Error messages | Recorded on APPROVED; the builder's BACKLOG Any time row (2d577d0) holds the key text. | backlog Any time |
| H-02 | should | description § Definition | Recorded on APPROVED; no later unit edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| H-03 | should | SPEC P-4 | Recorded on APPROVED; a Signature sentence, so a BACKLOG M6 row holds it with H-02. | backlog M6 |
| H-04 | should | source calibration, Conventions (G-9) | Recorded; the changelog fragment changes no behavior and goes to the housekeeping commit (P-2). | record |
| S-01 | should | description §Postconditions | Recorded on APPROVED; BACKLOG M6 row with H-02. | backlog M6 |
| S-02 | should | description §Preconditions (`hydro_location_id_repeated`) | Recorded on APPROVED; BACKLOG M6 row with H-02. | backlog M6 |

Second review: not required
