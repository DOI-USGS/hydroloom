### get_node review items (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `bae0ebf`..`5b4cac4` · commits `35e3d5b` `81a4867` `1f594b1` `5b4cac4` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `1f594b1`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`
Findings `dev/milestones/M6h/log/run3-unit6.findings.md`: 0 blocker, 1 should, 1 verify (`record`), 0 description-silent notes

The get_node review items of M6h run 2 unit 3. Spec S-01: the get_node.md Preconditions example of a table whose names do not align is now three aliases of id, since align_names.md step 5 reads the later of two as id (35e3d5b). Spec S-03: a table with two attribute columns named id stops with column_name_duplicate where a feature stop is reached; R get_node_ids() read the first and went on, an accident fixed with NEWS only (B-3), and the key gains get_node and fix_flowdir in raised_by and a second r_text (81a4867); the BACKLOG row rewritten, with a bin 2 row for fix_flowdir.md listing the key (1f594b1); then Python in _feature_ids, where a bare AttributeError was raised (5b4cac4). No shared case can hold two columns of one name, so testthat and an in-code Python test check it. The reviewer approved; H-01 (Python tests for the two alias sentences) goes to After parity and H-02 (the key's "ignoring case" read for two exact id columns) to an Any time row. Checks: validate 69; r-test utils and conformance pass; test 6106 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Preconditions | A Python test for two alias sentences testthat already checks, no wrong answer behind it: BACKLOG After parity at the end of the run. | backlog M6 |

Second review: not required
