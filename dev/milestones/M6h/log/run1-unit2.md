### rename_geometry description and cases — 2026-12-09 — suite-v0.1.0

Diff `fcae077`..`56b4bf9` · commits `c4638aa` `2336272` `87089b6` `56b4bf9` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `56b4bf9`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit2.findings.md`: 0 blocker, 7 should, 4 verify (`record`), 3 description-silent notes

R 1.3.0 rename_geometry renamed the active geometry column, and on a name already a column, a number, two strings, NA, or an empty string returned an sf whose geometry sf could not find; a data.frame or sfc came back as given. The first description (c4638aa) binds the rename, a same-name no-op, and three stops; R raises them as accidents fixed with NEWS only (RULES B-1, B-3), with the roxygen @param g correction and three agent-drafted keys, rename_geometry_required, geometry_name_invalid, geometry_name_taken (2336272); the plan commit adds the optional geometry_name case field to SPEC S-4, since neither harness stores the geometry column's name in a layer (a bin 3 call, in the review file), and a BACKLOG M6 row for the Python harness reading every fixture's geometry as geometry (87089b6); 11 cases, 2 fixtures, 4 R layers, the schema field and its R harness check, and parity.md (56b4bf9). Both reviewers approved and found the field needed and scoped. The should rows go to the unit 3 brief; D-01 is answered by B-3, D-03 goes to the housekeeping commit, and H-04 joins the BACKLOG M6 remedies row. Checks: validate 64 passed; r-test conformance 6116 passed; r-test utils 21 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Preconditions | Recorded on APPROVED; listed in the unit 3 brief. | record |
| H-02 | should | RULES P-3 | Recorded on APPROVED; listed in the unit 3 brief. | record |
| H-03 | should | RULES P-3 | Recorded on APPROVED; listed in the unit 3 brief. | record |
| H-04 | should | RULES B-2 | Remedies text is the maintainer's; added to the BACKLOG M6 remedies row for the read. | backlog M6 |
| D-01 | should | kickoff unit 2 ("R change where decided, with a §4 row in a `plan:` commit and NEWS"); ROADMAP §4 | The three stops are accidents no user could rely on, fixed with NEWS only and no section 4 row. | B-3 |
| D-02 | should | RULES P-3; description §Postconditions (third bullet), §Signature (Return) | Recorded on APPROVED; listed in the unit 3 brief. | record |
| D-03 | should | AGENTS.md Style (`if` one-liner without braces only) | To the run's housekeeping commit (no behavior change). | P-2 |

Second review: not required
