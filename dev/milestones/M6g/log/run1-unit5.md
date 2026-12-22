### add_hydro_location_distance (Python) — 2026-12-07 — suite-v0.1.0

Diff `1aaca2a`..`c85eab5` · commits `c85eab5` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit5.findings.md`: 0 blocker, 1 should, 2 verify (`record`), 7 description-silent notes

The first Python port (fe2224e, amended to c85eab5 with hy_capabilities.gpkg staged by the orchestrator) exports add_hydro_location_distance, calling the unit 3 axis helper with its own name, with the nearest-location search in the new kernel _kernels/nearest.py and the km sum in _kernels/running.py. The first session ended on an authentication failure with the work uncommitted; the second kept and finished it, and the maintainer paused the run after the commit and added the test-fn task (aaec41f) before the review. A plain float64 sum of from_km gave 7 of 746 different hydro_location_id values on new_hope_midpoints; running_sum, rounded once, matches the R layer. The spec reviewer approved: S-01, that running_sum departs from the description's written float64 recurrence and that the shared chain_axis should use it, goes to a BACKLOG M6 row and to the unit 6 and 8 briefs; S-02, whether R's cumsum accumulation makes the layer platform dependent, goes to the unit 6 builder and the review file. Checks: gate 34 cases; test-fn 102 passed, 1 skipped; full Python suite 5205 passed, 136 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Algorithm step 3, §Definition, get_confluences.md Definition "The aggregate flowpath axis"; SPEC D-17 | Recorded on APPROVED; the axis km arithmetic is shared by units 6 and 8, so their briefs carry it, and the description edit for get_confluences and add_hydro_location_distance with the chain_axis change goes to a BACKLOG M6 row at the end of the run. | backlog M6 |

Second review: not required
