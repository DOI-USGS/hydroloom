### get_hydro_location (Python) — 2026-12-06 — suite-v0.1.0

Diff `dbef49e`..`5f80dce` · commits `5f80dce` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6f/log/run1-unit8.findings.md`: 0 blocker, 2 should, 2 verify (`record`), 6 description-silent notes

get_hydro_location ported to Python (5f80dce): src/hydroloom/measures.py, exported, as_hy on flowpath and align_names on indexes, shapely line_interpolate_point on the fraction from the downstream end, the fix-round stops hydro_location_id_repeated and the two hydro_location_measure keys checked before rescale_measures; tests/python/conformance.py gains points_to_layer, a GeoSeries result to the x and y frame the R harness stores, changing no other function's comparison. The orchestrator staged into the commit the regenerated hy_capabilities layer (15 Python-generated layers, 29 rows to 30). Python passes the 23 shared cases; 3 are R-only. The spec reviewer approved; its should rows (S-01 inline computed assertions, pr-checklist S-7; S-02 a legacy-layout test asserting KeyError without the name_alias_conflict text) go to a BACKLOG M6 row, since no later unit in the run edits the function. Checks: validate 57 passed; Python 4745 passed, 134 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist S-7 | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-02 | should | description §Preconditions | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |

Second review: not required
