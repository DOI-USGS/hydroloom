### get_subpath description and cases — 2026-12-08 — suite-v0.1.0

Diff `90bf1ba`..`c432bf6` · commits `c62e432` `5516731` `1856075` `c432bf6` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `c62e432`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit8.findings.md`: 0 blocker, 7 should, 4 verify (`record`), 11 description-silent notes

R 1.3.0 listed subpath pieces downstream first, cut them from km so a whole flowline brought a sliver of about 1e-15 km from its neighbour (86 of 679 new_hope flowlines), dropped a subpath with a missing end, and recursed on a flownetwork. The first description (c62e432) cuts pieces by flowline order and the positions' own measures, returns them in walk order from from to to under RULES B-4's path line, gives one row of missing values for a missing end (B-1), stops on an infinite or negative length_km (unit 7 spec S-02), and binds the geometry cut to 1e-9 coordinate units; lwgeom and shapely gave identical coordinates on 679 new_hope cuts. A ROADMAP section 4 row and BACKLOG rows (5516731); R with NEWS, eight drafted keys, and a changed testthat test (1856075); 34 cases on 25 fixtures, 16 layers, no other function's layer changed (c432bf6). Both reviewers approved; the hydro reader accepts walk order. Should rows: the section 4 row text (D-01, D-02) and the roxygen Any time row (D-03) go to the end-of-run plan: commit; the from roxygen sentence (H-01) to the housekeeping commit; missing cases (D-04, H-02) and the key text (H-03) to BACKLOG M6. The piece order goes to the review file. Checks: validate 63 passed; r-test conformance 6054 passed; r-test get_subpath 28 passed, 3 skipped; test-fn get_subpath 17 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | RULES B-4 (a path lists its identifiers in walk order from the first to the second); description §Postconditions (swapping `from` and `to` reverses the pieces) | Recorded on APPROVED; the from roxygen sentence is wrong under walk order, a correctness edit for the housekeeping commit with its Signature quote (P-2). | record |
| H-02 | should | calibration What you flag (fixtures and Edge cases that do not match a real network: a divergence with and without an attribute, a non-dendritic junction); source hydrofabric theme, Network | Recorded on APPROVED; a divergence case on the aggregate flowpath goes to the BACKLOG M6 row with D-04. | backlog M6 |
| H-03 | should | prose Error messages (what is wrong, which rows, the one call that fixes it) | Recorded on APPROVED; the drafted key text joins the BACKLOG M6 remedies row (P-4). | backlog M6 |
| D-01 | should | RULES B-3 | Recorded on APPROVED; the ROADMAP section 4 row text moves the missing-end NA row from accidents to named changes in the end-of-run plan: commit (P-2). | record |
| D-02 | should | RULES B-3 | Recorded on APPROVED; the same plan: commit names the infinite or negative length_km stop in the row, agreeing with the BACKLOG row. | record |
| D-03 | should | prose; AGENTS.md rule 9; RULES P-4 | Recorded on APPROVED; the two roxygen sentences join the Any time roxygen row in the end-of-run plan: commit (P-4). | backlog Any time |
| D-04 | should | RULES P-3; description §Postconditions (stops "exactly where") | Recorded on APPROVED; the raise cases above 100 and on to go to a BACKLOG M6 row, a description-side change no later unit makes. | backlog M6 |

Second review: not required
