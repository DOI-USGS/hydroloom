### accumulate_downstream divergence with no number reading (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `7018ff9`..`a42e854` · commits `e42be66` `4de7515` `dac7ad2` `936945e` `0aa6478` `0f1dc5a` `bba10dc` `2e0f7a2` `54e7f4d` `a42e854` · Assisted-by `Kiro (claude-opus-5.5); general-task-execution (claude-opus-5.5); general-task-execution (claude-sonnet-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `bba10dc`
Rounds 2 (diff REVISE, one fix round; hydro and spec APPROVED) · verdict APPROVED (after one fix round) · reviewers `hl-hydro-reviewer (claude-opus-5.5); hl-diff-reviewer (claude-sonnet-5.5); hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run4-unit4.findings.md`: 2 blocker, 2 should, 2 verify (`record`), 7 description-silent notes

The BACKLOG M6 row of accumulate_downstream and a divergence text with no number reading (M6h run 3 unit 4 hydro H-01), first option, the whole row. A ROADMAP §4 row (e42be66), then the description, the key accumulate_divergence_not_number (agent-drafted, P-4; confluences_divergence_not_number not reused, its text speaks of a confluence), cases on three fixtures, and the R stop with NEWS (4de7515, dac7ad2, 936945e). On the split with total false, a present divergence with no numeric reading after SPEC I-16, such as Minor, stops naming the flowlines; text 2.0 reads as 2; R 1.3.0 read both as not 2 and gave 1, 3, 5, 4, 17. The builder's first draft also stopped where the table has divergence_fraction; there divergence is not read, so RULES B-2 decides the stop is skipped, applied before the Python unit with a case (0aa6478, 0f1dc5a, bba10dc). Python (2e0f7a2): _numbers_or_stop takes text_is_value for divergence and _not_number moves to network.py, shared with get_confluences, unchanged. Diff REVISE on the §4 row and NEWS missing the fraction condition, fixed (54e7f4d, a42e854); hydro and spec APPROVED. Checks: validate 69; r-test accumulate 58, conformance 6785; test 6140 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | prose Error messages | Key text proposal for accumulate_divergence_not_number, carried into the BACKLOG M6 row of keys drafted in M6h run 4 for the maintainer's read. | backlog M6 |
| H-02 | should | SPEC B-2 | The missing-value stop still reads divergence where divergence_fraction is present, a behavior this unit does not name; a BACKLOG M6 row with spec S-01 (the inconsistent-rows check there). | backlog M6 |
| D-01 | blocker | kickoff M6h-run-4 unit 4 (B-2 correction); ROADMAP §4 | Applied: the §4 row says the stop does not fire with divergence_fraction and names the fraction case (54e7f4d). | accept |
| D-02 | blocker | ROADMAP §4 (NEWS entry for a user-visible change) | Applied: the NEWS bullet's first sentence carries the divergence_fraction condition (a42e854). | accept |

Second review: orchestrator read of 54e7f4d and a42e854 against D-01 and D-02
