### index_points_to_waterbodies (Python) — 2026-12-06 — suite-v0.1.0

Diff `65e16f4`..`788ff76` · commits `496ab98` `788ff76` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6e/log/run1-unit4.findings.md`: 0 blocker, 4 should, 2 verify (`record`), 7 description-silent notes

Python `index_points_to_waterbodies(waterbodies, points, flines=None, *, search_radius=None)` is exported from `src/hydroloom/geometry.py`. It calls the named kernel `project_point_to_line` on each ring of the waterbody boundary at its signature, with no second kernel (G-6, K-6), and reuses the `index_points_to_lines` helpers. The gate passes 25 cases, and the parity row reads `r, python` (25 | 3 | 2) as written in unit 3; no layer under `inst/` changed, so the unit had no follow-up commit. The first implementer session stopped on an authentication failure before committing; a second session finished from its working tree. The harness commit `496ab98` reads the waterbody identifier columns of a stored layer as text, since R stores them as integers and ten round trips failed without it (I-1). The composed docstring already read language-neutrally, and `EXPECTED_FIRES` counts 179 " In R," and 4 "If missing or NULL" fires (BACKLOG M6 row from `d3e3c99`). The PR body answers the unit 3 recorded rows: H-01 and D-01, D-02 applied as Python tests, H-02 and D-03 description-side. The spec reviewer approved with four `should` rows recorded: inline row assertions (S-7), a permutation property that shuffles only the waterbodies, no test of a repeated waterbody identifier, and a repeated geometry check; no later unit of the run edits the function, so they go to BACKLOG M6 at the end of the run. `pixi run lint` is clean and `pixi run test` reads 4301 passed, 128 skipped.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist S-7 | Recorded on APPROVED; no later unit of the run edits the function, so a BACKLOG M6 row holds it. | record |
| S-02 | should | description §Postconditions (row i does not depend on the waterbodies' or flowlines' row order) | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |
| S-03 | should | description §Edge cases (repeated waterbody identifier) | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |
| S-04 | should | checklist Helper reuse | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |

Second review: required: calls the named kernel project_point_to_line (K-6, ROADMAP M6 Record)
