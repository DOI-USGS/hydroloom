### get_node (Python) — 2026-12-09 — suite-v0.1.0

Diff `132f50b`..`a397be8` · commits `a397be8` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit7.findings.md`: 0 blocker, 1 should, 1 verify (`record`), 6 description-silent notes

Python get_node, exported in src/hydroloom/utils.py, returns one start or end point per line through geometry._endpoints, the read make_attribute_topology uses, with the stops from the description at 63df00c; the Python harness align_layers sorts a geometry-only layer on WKB under order: ignore; unit 5 spec S-01 applied as one CRS predicate, geometry._has_length_unit, and S-02 as interface asserts in test_transformed_values; hy_capabilities.gpkg (39 rows) staged into the implementer's commit by the orchestrator (a397be8). The spec reviewer approved and found the CRS behavior of make_attribute_topology, index_points_to_lines and st_compatibalize unchanged; S-01 (three tests assert coordinate literals the cases hold) goes to the unit 9 brief. Checks: validate 66 passed; Python 5638 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist S-7 | Recorded on APPROVED; listed in the unit 9 brief (fix_flowdir reads get_node). | record |

Second review: not required
