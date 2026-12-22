### rename_geometry (Python) — 2026-12-09 — suite-v0.1.0

Diff `43f71f5`..`bf0f1ba` · commits `bf0f1ba` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit3.findings.md`: 0 blocker, 1 should, 2 verify (`record`), 9 description-silent notes

Python rename_geometry(g, *, name) in a new module src/hydroloom/utils.py, exported, returning a new GeoDataFrame with the three stops from the description at 56b4bf9 and a copy where name is the current geometry name; tests/python/conformance.py checks the new geometry_name case field (SPEC S-4) on every non-raise case; the sf data.table substitution pair dropped with the roxygen correction and EXPECTED_FIRES updated; the unit 2 should rows H-01, H-02, H-03 and D-02 applied as code and pytest tests; hy_capabilities.gpkg, which now lists rename_geometry (36 to 37 rows), staged into the implementer's commit by the orchestrator (bf0f1ba). The spec reviewer approved; S-01 (_active_geometry_name repeats _hy._geometry_name) goes to the unit 5 brief, which edits src/hydroloom/utils.py. Checks: validate 64 passed; Python 5499 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist Helper reuse | Recorded on APPROVED; listed in the unit 5 brief (st_compatibalize edits src/hydroloom/utils.py). | record |

Second review: not required
