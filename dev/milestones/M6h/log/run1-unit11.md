### check_valid (Python) — 2026-12-09 — suite-v0.1.0

Diff `a853bb5`..`8922675` · commits `bc8d089` `8922675` · Assisted-by `general-task-execution (claude-sonnet-5.5); hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit11.findings.md`: 0 blocker, 4 should, 2 verify (`record`), 10 description-silent notes

Python check_valid, exported in src/hydroloom/utils.py, repairs with shapely make_valid(method='structure'), keeps each collection's parts at the input's highest dimension and every row, and transforms to out_prj, with all 12 cases passing on the R layers; hy_capabilities.gpkg (41 rows) staged into the implementer's commit by the orchestrator (bc8d089). The implementer's profile could not write pyproject.toml or the CI workflow, so a mechanical general-task-execution commit raised the shapely floor to 2.1 in pyproject.toml and pixi.lock, pinned shapely 2.1.0 in py-min-versions.yaml and dropped its numpy<2 constraint, and corrected the floor in DESIGN and VERIFICATION (8922675). The spec reviewer approved, and found the numpy<2 drop consistent with shapely 2.1 wheels. S-01 (the composed docstring keeps R's NULL and st_transform sentences, A-13), S-02 (inline geometry, S-7), S-03 (the no-Z property draws no Z), and S-04 (no test of an undefined Cartesian CRS) go to a BACKLOG M6 Python review-item row, since no later unit edits check_valid. Checks: validate 68 passed; Python 5815 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | SPEC A-13; checklist A-13 | No later unit edits check_valid; BACKLOG M6 row at the end of the run. | backlog M6 |
| S-02 | should | checklist S-7 | As S-01. | backlog M6 |
| S-03 | should | description §Postconditions (no Z or M) | As S-01. | backlog M6 |
| S-04 | should | description §Preconditions (no CRS), §Edge cases `check_valid_no_crs_out_prj` | As S-01. | backlog M6 |

Second review: not required
