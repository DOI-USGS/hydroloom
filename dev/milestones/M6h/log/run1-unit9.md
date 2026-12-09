### fix_flowdir (Python) — 2026-12-09 — suite-v0.1.0

Diff `30cfef9`..`b9c38c2` · commits `b9c38c2` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit9.findings.md`: 0 blocker, 3 should, 2 verify (`record`), 11 description-silent notes

Python fix_flowdir, exported in src/hydroloom/utils.py, reads endpoints through get_node and raises where R returns a try-error (B-5), with all 32 cases passing, 17 on shared layers and 15 Python-only raise cases; the Python harness reads fixture paths inside a map arg and writes a GeoSeries of lines as a geometry layer; unit 7 spec S-01 applied in test_get_node.py; hy_capabilities.gpkg (40 rows) staged into the implementer's commit by the orchestrator (b9c38c2). The spec reviewer approved. S-01 (the front matter registers hy_topo only while Edge cases read a flownetwork, so capabilities() reports fix_flowdir unavailable on a flownetwork it runs on) is a description change and goes to a BACKLOG M6 row; S-02 (inline geometry literals, checklist S-7) and S-03 (no test of a non-default geometry name in the network form) go to a BACKLOG M6 Python review-item row, since no later unit edits fix_flowdir. Checks: validate 67 passed; Python 5737 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Preconditions and §Edge cases (A flownetwork), front matter `requires` | Description front matter or Edge cases change; BACKLOG M6 row at the end of the run. | backlog M6 |
| S-02 | should | checklist S-7 (and unit 7 S-01, applied in `test_get_node.py`) | No later unit edits fix_flowdir; BACKLOG M6 row at the end of the run. | backlog M6 |
| S-03 | should | description §Postconditions (first bullet), Signature (RULES B-4) | As S-02. | backlog M6 |

Second review: not required
