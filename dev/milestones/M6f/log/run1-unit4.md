### rescale_measures (Python) — 2026-12-06 — suite-v0.1.0

Diff `6d72a2b`..`e686848` · commits `e686848` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6f/log/run1-unit4.findings.md`: 0 blocker, 3 should, 2 verify (`record`), 7 description-silent notes

rescale_measures ported to Python (e686848): src/hydroloom/measures.py, exported, no kernel and no as_hy, from spelled from_; the harness passes case arg from as from_ and reads a 1-D ndarray as the value frame. Every one of the 11 shared cases passes; no inst/ file changed and parity already read r, python from unit 3's regeneration. The unit 3 should rows were answered: H-05 and H-07 pinned by tests; H-04 and D-01, an infinite bound returning NaN for a present element, followed as the description's Edge cases give it. The spec reviewer approved; its should rows (S-01 inline literals the manifest already holds, pr-checklist S-7; S-02 no case for the kept float64 side or infinite values; S-03 the infinite-bound contradiction between Edge cases and Postconditions, with unit 3 hydro H-04 and diff D-01) go to a BACKLOG M6 row, since no later unit in the run edits the function. Checks: gate 11 cases; Python 4494 passed, 128 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist S-7 | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-02 | should | description §Edge cases | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-03 | should | description §Postconditions | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |

Second review: not required
