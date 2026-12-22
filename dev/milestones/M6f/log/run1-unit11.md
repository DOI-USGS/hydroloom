### navigate_connected_paths description, cases, and R change — 2026-12-06 — suite-v0.1.0

Diff `abe5f36`..`cd38dec` · commits `a0f9677` `97e9e0d` `7a73d85` `cd38dec` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `a0f9677`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer`, `hl-diff-reviewer`
Findings `dev/milestones/M6f/log/run1-unit11.findings.md`: 0 blocker, 12 should, 6 verify (`record`), 8 description-silent notes

R 1.3.0 navigate_connected_paths returned index positions in path, read a one-flowline chain (a terminal or the flowline just above one) as a terminal so the pair (1, 4) of the worked example gave 8 km where the path is 3, paired outlets on separate trees, dropped siblings and an outlet with itself, errored on one outlet and node tables, gave NA for a missing length_km, and could not reach its dendritic stop. The description (first read at a0f9677) measures outlet to outlet over the symmetric difference of the two downstream chains, returns path as identifiers in walk order from id_1 to id_2, keeps 1.3.0's pair order bound order: exact, gives pairs meeting at their outlets 0 km and an empty path, returns no row for an unconnected pair, and stops on a missing length_km and a repeated id (B-1), under a new ROADMAP section 4 row (97e9e0d) with NEWS and four drafted keys (7a73d85); all 15 walker example distances are unchanged. Nineteen cases, 15 fixtures, a 128 KiB layer storing path as comma-joined text through a new R harness branch, and the manifest schema and R case_args accepting nested sequences for the froms-and-tos form (cd38dec); no other function's layer changed. The BACKLOG M6 A-4 row gains the function (a hy_capabilities row is needed, not added) and an Any time roxygen row is added. It reads none of the four 3DHP fields. Both reviewers approved; the should rows (hydro H-01 to H-06, diff D-01 to D-06) are recorded and listed in the unit 12 brief. Five builder calls go to the review file: path in walk order, a node table converted with add_toids, path stored as joined text, the Python outlets forms, and the schema accepting nested sequences. Checks: validate 59 passed; r-test conformance 5248 passed; r-test navigate_connected 1659 passed with remedies and utils; Python 2 failed (test_api and test_table_fires_as_counted, until unit 12), 4867 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Definition | Recorded on APPROVED; listed in the unit 12 brief. | record |
| H-02 | should | source vignettes/articles/indexing.Rmd, Network distance between indexes | Recorded on APPROVED; listed in the unit 12 brief. | record |
| H-03 | should | RULES B-1; calibration What you flag (a divergence on a real network) | Recorded on APPROVED; listed in the unit 12 brief. | record |
| H-04 | should | calibration What you flag (fixtures against a real network) | Recorded on APPROVED; listed in the unit 12 brief. | record |
| H-05 | should | SPEC G-9 (signed distance convention, calibration); description §Signature | Recorded on APPROVED; listed in the unit 12 brief. | record |
| H-06 | should | calibration Conventions (path length follows NHDPlus VAA); description §Postconditions | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-01 | should | description §Preconditions (R `NULL` stops with `connected_paths_outlets_form`); DESCRIPTION `Depends: R (>= 4.1.0)` | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-02 | should | description §Algorithm step 2 and §Preconditions (cycle stops with `network_cycle`) | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-03 | should | RULES P-3 (every D rule a description cites has a fixture tagged with it) | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-04 | should | kickoff M6f-run-1 unit 11 ("cases on `index_points_to_lines` output") | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-05 | should | AGENTS review brief (NEWS entry for a user-visible change); changes/navigate_connected_paths.md lists it as "NEWS only" | Recorded on APPROVED; listed in the unit 12 brief. | record |
| D-06 | should | AGENTS rule 5 (done means `pixi run test` passes) | Recorded on APPROVED; listed in the unit 12 brief. | record |

Second review: not required
