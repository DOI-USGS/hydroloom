### add_measures (Python) — 2026-12-06 — suite-v0.1.0

Diff `0a9d548`..`d63477e` · commits `d63477e` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6f/log/run1-unit6.findings.md`: 0 blocker, 3 should, 0 verify (`record`), 7 description-silent notes

add_measures ported to Python (d63477e): exported, as_hy, a new chain kernel src/hydroloom/_kernels/along.py, and match_endpoints taking tie_tol=None for the unrounded exact-tie links the description gives, with make_attribute_topology's rounded path unchanged (its 32 cases pass; its description names no kernel). The orchestrator staged into the commit the Python-generated layer add_measures_source_names_python and the regenerated hy_capabilities layer, whose _python capabilities cases now list add_measures (28 rows to 29). Python passes 27 of the 30 cases; 3 are R-only. The unit 5 should rows were answered: H-05 and D-02 given Python tests, H-06 and D-01 followed as the description gives them, the rest need no Python change. The spec reviewer approved; its should rows (S-01 no case for a repeated row, S-02 inline computed assertions, pr-checklist S-7; S-03 the composed docstring keeps R wording, P-4) go to a BACKLOG M6 row, since no later unit in the run edits the function. Checks: validate 56 passed; r-test conformance 4701 passed; Python 4623 passed, 131 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Edge cases (Duplicated row) | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-02 | should | checklist S-7 | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-03 | should | checklist A-13 | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |

Second review: not required
