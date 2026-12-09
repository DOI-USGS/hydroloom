### get_node description and cases — 2026-12-09 — suite-v0.1.0

Diff `bbb903d`..`63df00c` · commits `33dc9a4` `1795ed0` `14d8452` `63df00c` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `63df00c`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit6.findings.md`: 0 blocker, 6 should, 4 verify (`record`), 3 description-silent notes

R 1.3.0 get_node returned the first or last point of each line, dropped empty geometries silently so the points no longer lined up with the rows, and read other geometry types without a stop. The first description (33dc9a4) binds one point per row at the start or end of each line, multipart lines read from the first part's start and the last part's end, and Z dropped; R adds check_get_node with four agent-drafted keys as accidents fixed with NEWS only (RULES B-1, B-3) (1795ed0); 19 cases, fixtures get_node_mixed and get_node_xyz, the R layers, and an R harness fix in layer_columns() that keeps the row count of a result whose only column is its geometry, under which no other layer changed (14d8452); a BACKLOG Any time row for the roxygen (63df00c). Two calls go to the review file: the empty-geometry and type stops name a count and geometry types, since the input need not carry an id (B-2), and the layers store point geometry rather than P-3's x and y columns. The orchestrator wrote the review brief in the same tool batch as the two reviewer dispatches; both read it. Both reviewers approved. H-01 and H-02 (References and wording outside the binding sections) go to the housekeeping commit; H-03 and D-03 to the BACKLOG M6 remedies row; H-05 to the Any time roxygen row; H-04 and D-01 to the review file item on P-3. Checks: validate 66 passed; r-test conformance 6211 passed; r-test utils 42 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | source usgs_hydrofabric_theme.md, Flowlines | Non-binding References sentence; to the run's housekeeping commit. | P-2 |
| H-02 | should | prose Term, then gloss | Non-binding wording; to the run's housekeeping commit. | P-2 |
| H-03 | should | prose Error messages | Drafted key text; added to the BACKLOG M6 remedies row for the read. | backlog M6 |
| H-04 | should | SPEC P-3 | The point-geometry storage is a review file item (P-3); accepted, REVIEW_12092026-M6h-run1 (2026-12-09), P-3 line added. | P-3 |
| H-05 | should | calibration What you flag, graph vocabulary standing alone | Added to the Any time get_node roxygen row (63df00c). | P-4 |
| D-01 | should | RULES P-3 | Same call as H-04; accepted, REVIEW_12092026-M6h-run1 (2026-12-09). | P-3 |

Second review: not required
