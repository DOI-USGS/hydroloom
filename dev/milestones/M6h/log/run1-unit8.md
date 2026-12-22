### fix_flowdir description and cases — 2026-12-09 — suite-v0.1.0

Diff `9232ba7`..`5650c7c` · commits `1c5fa27` `6e90d02` `c123b92` `5650c7c` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `5650c7c`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit8.findings.md`: 0 blocker, 9 should, 3 verify (`record`), 6 description-silent notes

R 1.3.0 fix_flowdir reversed every headwater (none of 20 New Hope headwaters came back as given), checked an outlet against only the first upstream flowline, reversed a MULTILINESTRING part by part so it still ended upstream, and reversed a flowline with nothing to check against. The first description (1c5fa27) binds the reversal test against the downstream flowline's start or the upstream flowlines' ends; the plan commit lets a case arg be a map of literals and fixture paths for fn_list (SPEC S-4, schema) and adds BACKLOG rows (6e90d02); R fixes the four with NEWS only (RULES B-1, B-3), keeps returning a try-error where Python raises (B-5), and drafts four keys (c123b92); 32 cases (17 with R layers, 15 Python-only raise cases), 8 fixtures, and two R harness changes (5650c7c). Both reviewers approved. H-03 holds that the no-neighbor stop changes a call a user relied on, so B-3 asks for a section 4 row, added in the end-of-run plan commit. D-01 (double-encoded section signs), H-06 (References), and D-03 (testthat for the get_node stops through fix_flowdir) go to the housekeeping commit; H-02, H-05 and D-02 to the BACKLOG M6 remedies row; H-01 (a coastal distributary) and H-04 (planar intersects bound where R with s2 tests on the sphere) to a BACKLOG M6 row. The try-error call and the S-4 map arg are review file items. Checks: validate 67 passed; r-test conformance 6301 passed; r-test utils 78 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Edge cases | Edge case and fixture for a coastal distributary; BACKLOG M6 row at the end of the run. | backlog M6 |
| H-02 | should | prose Error messages | Drafted key text; to the BACKLOG M6 remedies row. | backlog M6 |
| H-03 | should | SPEC B-3 | A behavior a user could rely on; section 4 row in the end-of-run plan commit. | B-3 |
| H-04 | should | description §Postconditions | Binding planar intersects against R s2 on geographic input; BACKLOG M6 row at the end of the run. | backlog M6 |
| H-05 | should | prose Error messages | Drafted key text; to the BACKLOG M6 remedies row. | backlog M6 |
| H-06 | should | source usgs_hydrofabric_theme.md, Flowlines | References sentence; to the housekeeping commit. | P-2 |
| D-01 | should | description §References | Encoding fix, no behavior; to the housekeeping commit. | P-2 |
| D-02 | should | RULES B-2 | Drafted key text; to the BACKLOG M6 remedies row. | backlog M6 |
| D-03 | should | description §Edge cases ("`test_utils.R` checks the R text") | testthat expectations, no behavior; to the housekeeping commit. | P-2 |

Second review: not required
