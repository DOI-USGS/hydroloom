### accumulate_downstream divergence column beside divergence_fraction (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `bfc8a12`..`b3e1299` · commits `aa88600` `5a781f2` `a5b98cc` `ae1a6e3` `b3e1299` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `ae1a6e3`
Rounds 1 (both APPROVED) · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5); hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run6-unit1.findings.md`: 0 blocker, 1 should, 4 verify (`record`), 2 description-silent notes

The BACKLOG M6 row of accumulate_downstream requiring a divergence column beside divergence_fraction (M6h run 5 unit 2 builder and hydro H-01), first option, the whole row. On the split route with total false, divergence is not read where the table has divergence_fraction, so under RULES B-2 the column is no longer required there, as total = TRUE already waives it; with neither column R stops with its pre-catalog text and Python raises KeyError, unchanged. A ROADMAP §4 row and the M6h Plan line (aa88600), the description (5a781f2), case accumulate_downstream_fraction_no_divergence on a flownetwork with fractions and no divergence column, 1, 1, 2.75, 4.25, 3.75, 16 (a5b98cc), and R with the roxygen Required attributes line corrected, NEWS, and testthat (ae1a6e3): R stopped naming the required attributes. Python (b3e1299) raises KeyError only where neither column is present; silent list empty. Hydro and diff APPROVED. Checks: validate 69; r-test accumulate 65, conformance 6825; docstrings-check matches; test 6172 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| D-01 | should | prose Shape | APPROVED; recorded. The NEWS bullet is accurate; splitting the sentence is wording, left for the release's NEWS pass. | record |

Second review: not required
