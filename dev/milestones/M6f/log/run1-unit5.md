### add_measures description, cases, and R change — 2026-12-06 — suite-v0.1.0

Diff `59fa62a`..`8825b2e` · commits `8738917` `b50ac24` `b5e29d4` `bc354db` `8825b2e` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `8738917`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer`, `hl-diff-reviewer`
Findings `dev/milestones/M6f/log/run1-unit5.findings.md`: 0 blocker, 10 should, 5 verify (`record`), 7 description-silent notes

R 1.3.0 add_measures summed every aggregate's vertices in sort_network order with the jumps between flowlines, counted a flowline at a split once per toid row (4 new_hope flowlines off NHDPlus FromMeas by more than 1, up to 23), returned values for splits, confluences, and gaps inside one aggregate, NaN for a zero-length aggregate, recursed without end on a flownetwork, and measured geographic input in degrees. The description (first read at 8738917) stops on an aggregate that is not one line (aggregate_id_not_linear, B-1, G-9) under a new ROADMAP section 4 row (b50ac24), gives a zero-length aggregate 0 and 0 with measures_line_zero_length (S-6 row), warns on geographic input in R and raises in Python (G-4 row, B-5), and fixes the rest as accidents with NEWS (b5e29d4); after it every new_hope flowline is within 0.45 of NHDPlus FromMeas. The BACKLOG M6 own-start row is answered: the exclusion is intended and captured as add_measures_own_start, and the row is removed (8825b2e). BACKLOG rows added: the M6 crs_missing row extended to add_measures, and an Any time roxygen row (bc354db). Thirty cases, 22 fixtures, a 184 KiB layer. It reads none of the four 3DHP fields and needs no A-4 row. Both reviewers approved; the should rows (hydro H-01 to H-06, diff D-01 to D-04) are recorded and listed in the unit 6 brief; diff D-01 and D-04 (section 4 row and NEWS wording) and D-06 (the eight drafted keys on the remedies row) go to the end of the run. Three builder calls go to the review file: the Python argument lines, internal links ranked on unrounded distances with exact ties rather than make_attribute_topology's 1 m rule, and the Python result index. Checks: validate 56 passed; r-test conformance 4701 passed; r-test add_measures 3 passed, 1 skipped; Python 4 failed (test_api, test_table_fires_as_counted, and two harness tests for the Python-generated layer, until unit 6), 4523 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | SPEC G-9 | Recorded on APPROVED; listed in the unit 6 brief. | record |
| H-02 | should | source CONCEPT-mainstems.md, Mainstems and Drainage Basins and ref_rivers README | Recorded on APPROVED; listed in the unit 6 brief. | record |
| H-03 | should | prose Claims are earned | Recorded on APPROVED; listed in the unit 6 brief. | record |
| H-04 | should | prose Error messages | Recorded on APPROVED; listed in the unit 6 brief. | record |
| H-05 | should | source calibration.md, What you flag (fixtures: divergence, non-dendritic junction) | Recorded on APPROVED; listed in the unit 6 brief. | record |
| H-06 | should | SPEC G-10 | Recorded on APPROVED; listed in the unit 6 brief. | record |
| D-01 | should | RULES B-3 (a named change has a §4 row and NEWS); kickoff unit 5 ("§4 row and NEWS") | Recorded on APPROVED; listed in the unit 6 brief. | record |
| D-02 | should | SPEC P-3 (a Postcondition no case compares is given a case or moved to Edge cases) | Recorded on APPROVED; listed in the unit 6 brief. | record |
| D-03 | should | SPEC P-3 (every D rule a description cites has a fixture tagged with it) | Recorded on APPROVED; listed in the unit 6 brief. | record |
| D-04 | should | prose Claims are earned | Recorded on APPROVED; listed in the unit 6 brief. | record |

Second review: not required
