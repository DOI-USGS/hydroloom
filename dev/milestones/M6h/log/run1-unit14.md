### index_points_to_waterbodies review items (Python follow-up) — 2026-12-09 — suite-v0.1.0

Diff `24076e3`..`1cec6a5` · commits `1cec6a5` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds no review (orchestrator.md Running: follow-up, lint and test pass, silent list empty, no binding sentence changed) · verdict APPROVED · reviewers none

The Python parts of the BACKLOG M6 row of index_points_to_waterbodies review items (M6e run 1 unit 4 spec S-01 to S-04; M6f run 1 unit 2 hydro H-01, spec S-01) (1cec6a5): five tests compare with a second call or a shapely reference instead of literal rows (checklist S-7); the permutation property shuffles the waterbodies, the flowlines with topo_sort ties, and the points; a repeated waterbody identifier is compared with a call on each shape alone; _require_geometry runs once, in _waterbody_table; a table with both NHDPlusID and Permanent_Identifier, in either column order, returns the wbid table's frame with no conflict. The _nhdplushr manifest case generated from R stays in the row. The implementer's silent list was empty and no binding sentence changed, so no reviewer ran. Checks: Python 5828 passed, 138 skipped; lint clean.

Second review: not required
