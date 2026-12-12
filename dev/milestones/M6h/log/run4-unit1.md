### remedies.json drafted keys read applied — 2026-12-12 — suite-v0.1.0

Diff `69ee5c9`..`2525686` · commits `2525686` · Assisted-by `general-task-execution (claude-sonnet-5.5);Kiro (claude-opus-5.5)` · effort medium
Rounds no review (orchestrator.md Running: text copied from an accepted disposition) · verdict APPROVED · reviewers none

The BACKLOG M6 row of the keys agent-drafted in M6h run 3, dispositioned 2026-12-12 (e416622), applied in one commit (2525686): dissolve_work_crs_default and dissolve_work_crs_required name EPSG:5070 as NAD83 / Conus Albers, the EPSG registry name (unit 2 hydro H-08), in remedies.json and the R warning; hydro_location_measure_number_invalid takes the fix sentence of unit 5 hydro H-02 and drops the clause of H-03, in remedies.json and the R stop. No test, Python file, or description quoted the old text. The roxygen and docstrings.json keep (CONUS Albers Equal Area), as D-01 accepted. The row leaves BACKLOG. Checks: validate 69; r-test dissolve 73, hydro_location 18 (6 skipped); test 6111 passed, 154 skipped.

Second review: not required
