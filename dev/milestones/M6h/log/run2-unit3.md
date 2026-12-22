### get_node names id values (follow-up) — 2026-12-09 — suite-v0.1.0

Diff `a6b3420`..`4c31690` · commits `9721418` `ced9b6b` `b563221` `4c31690` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `b563221`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run2-unit3.findings.md`: 0 blocker, 3 should, 4 verify (`record`), 6 description-silent notes

The get_node geometry stops name id values where the table has an id and keep the count and types otherwise (REVIEW_12092026-M6h-run1 item 3, reversed; RULES B-2). id is read after alignment (B-4): a column named id first, then the column alignment reads as id, such as COMID; a table whose names do not align gets the count form. get_node.md Preconditions, Edge cases, and Remedies say which form a table gets, and fix_flowdir.md Preconditions say its network form, whose rows always carry id from hy(), raises the id keys while an fn_list flowline with no id keeps the count keys (9721418); R check_get_node with a get_node_ids helper, NEWS, raised_by and condition of the unit 1 keys, test_utils.R (ced9b6b); three id-form raise cases, the count-form cases moved to fixtures with no id, and the two fix_flowdir raise keys changed (b563221); then Python in utils.py, with tests for the no-id, COMID, and id-before-COMID forms and a changelog fragment (4c31690). Both reviewers approved. Spec S-01 (the Preconditions example of names that do not align is wrong, since align_names renames the later alias), S-02 (no case for the fn_list count form), and S-03 (two columns named id raise AttributeError) are recorded on APPROVED and go to BACKLOG at the end of the run, since no later unit edits get_node; hydro H-02 (the id messages do not name the column the ids came from) is the maintainer's text (P-4). Checks: validate 68; r-test conformance 6390, utils 92, remedies 2080; test 5849 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Preconditions (get_node) | Recorded on APPROVED; a binding sentence no later unit edits: BACKLOG M6 row at the end of the run. | backlog M6 |
| S-02 | should | description §Preconditions (fix_flowdir) | Recorded on APPROVED; a case no wrong answer motivates: BACKLOG After parity at the end of the run. | backlog M6 |
| S-03 | should | description §Preconditions (get_node) | Recorded on APPROVED; a stop a user can hit with untyped text: BACKLOG M6 row at the end of the run. | backlog M6 |

Second review: not required
