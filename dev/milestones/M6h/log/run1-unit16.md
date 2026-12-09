### add_measures review items (Python follow-up) — 2026-12-09 — suite-v0.1.0

Diff `996801b`..`4628f86` · commits `4628f86` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit16.findings.md`: 0 blocker, 1 should, 2 verify (`record`), 3 description-silent notes

The BACKLOG M6 row of Python add_measures review items (M6f run 1 unit 6 spec S-01, S-02), the whole row (4628f86): three tests for a repeated row (in a table with no toid and with a different toid, each giving the unrepeated call's measures; with the same toid, stopping with id_toid_pair_repeated), and the four inline-value tests compare with a second call (checklist S-7). An exactly repeated row with a non-empty toid stops in as_hy (SPEC S-6) before add_measures runs, so the row's first test cannot exist; the silent list named this, so the spec reviewer ran and approved. S-01 (the Edge case Duplicated row disagrees with the S-6 pair rule for a table with a toid; restrict it to tables with no toid and add a no-toid manifest case) is a description change and goes to a BACKLOG M6 row. Checks: Python 5831 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Edge cases ("Duplicated row"); SPEC S-6 via `hy.md` §Preconditions and Algorithm step 6 | Description Edge case and a manifest case; BACKLOG M6 row at the end of the run (S-6 wins, P-1). | backlog M6 |

Second review: not required
