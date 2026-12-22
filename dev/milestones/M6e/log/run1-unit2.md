### index_points_to_lines (Python) — 2026-12-05 — suite-v0.1.0

Diff `fc3157c`..`081a2c5` · commits `e0f372a` `fbafa04` `081a2c5` · Assisted-by `general-task-execution (claude-sonnet-5.5); hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6e/log/run1-unit2.findings.md`: 0 blocker, 4 should, 2 verify (`record`), 12 description-silent notes

Python `index_points_to_lines(lines, points, *, search_radius=None, precision=None, max_matches=1, ids=None, aggregate_ids=None)` is exported from `src/hydroloom/geometry.py`, with the named kernel `project_point_to_line(point_xy, line_xy, line_start)` in `src/hydroloom/_kernels/geom.py` at the description's signature (G-6, K-6), fractions exactly 0 and 1 at the end vertices and each pair's running length its own sum. The gate passes 43 cases (40 run, 3 R-only), and the parity row reads `r, python` (43 | 3 | 2). Three BACKLOG items land with it: the composed docstring reads language-neutrally through six new substitution pairs (A-13), `EXPECTED_FIRES` counts 176 " In R," fires with the `\Aunits distance ` row removed, and the harness (`e0f372a`) rounds an `aggregate_id_measure` returned under its caller's name, such as `REACHCODE_measure`, and compares it exactly (D-13). `hy_capabilities.gpkg` was regenerated for the 28-row registry and committed by the follow-up (`081a2c5`). The spec reviewer approved with four `should` rows recorded: inline row assertions in six tests (S-7), `pd.factorize` in place of `_byte_rank`, four Postconditions with no hypothesis property, and numpy integers accepted where Preconditions say `int` or `float`; no later unit of the run edits the function, so they go to BACKLOG M6 at the end of the run. The kernel is flagged for the second review (ROADMAP M6 Record). `pixi run lint` is clean and `pixi run test` reads 4179 passed, 125 skipped.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist S-7 | Recorded on APPROVED; no later unit of the run edits the function, so a BACKLOG M6 row holds it. | record |
| S-02 | should | checklist Helper reuse | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |
| S-03 | should | description §Postconditions | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |
| S-04 | should | description §Preconditions | Recorded on APPROVED; BACKLOG M6 row with S-01 (narrow to `int` and `float`, or amend Preconditions, as the `is_dendritic` `numpy.bool_` row). | record |

Second review: required: project_point_to_line is a named kernel (K-6, ROADMAP M6 Record)
