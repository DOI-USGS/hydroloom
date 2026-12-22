### accumulate_downstream divergence beside divergence_fraction (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `bfaba1e`..`77aa80a` · commits `0755f37` `b08329f` `888bb1b` `167e655` `77aa80a` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `167e655`
Rounds 1 (both APPROVED) · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5); hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run5-unit2.findings.md`: 0 blocker, 3 should, 3 verify (`record`), 2 description-silent notes

The BACKLOG M6 row of accumulate_downstream reading divergence beside divergence_fraction (M6h run 4 unit 4 hydro H-02, spec S-01), first option, the whole row. On the split with total false and a divergence_fraction column, divergence is not read, so under RULES B-2 it leaves the missing-value stop and the inconsistent-rows stop; without the fraction both still read it. A ROADMAP §4 row (0755f37), then the description (b08329f), cases accumulate_downstream_fraction_missing_divergence on the run 4 fraction node table and _fraction_inconsistent_divergence on a flownetwork, since a node table has one row per flowline (888bb1b), and R with the unreleased NEWS bullet rewritten and testthat (167e655): R stopped naming 3 and 1, and returns 1, 2.75, 4.25, 3.75, 16 and the same per row. Python (77aa80a) reads divergence only where the table has no fraction; silent list empty. Hydro and diff APPROVED. Checks: validate 69; r-test accumulate 62, conformance 6803; test 6156 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Preconditions | The divergence column is still required beside divergence_fraction, a stop this unit does not name; a BACKLOG M6 row (B-2, §4). | backlog M6 |
| H-02 | should | SPEC B-2 (a raise site raises the key whose condition describes the input) | The condition field of accumulate_value_missing, made false by this unit, is corrected in the run's housekeeping commit (P-2); the message text stays the maintainer's. | P-2 |
| H-03 | should | SPEC B-2 | Message text of accumulate_value_missing and accumulate_value_inconsistent, the maintainer's (P-4); a BACKLOG Any time row with the proposals. Accepted and applied in the run 5 close-out (2026-12-12). | P-4 |

Second review: not required
