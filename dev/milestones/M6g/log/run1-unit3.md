### get_confluences (Python) — 2026-12-07 — suite-v0.1.0

Diff `22a433f`..`f02c5de` · commits `3fe4166` `f02c5de` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review, 1 fix round · verdict REVISE · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit3.findings.md`: 1 blocker, 3 should, 2 verify (`record`), 8 description-silent notes

The first Python port (5118da0, amended to 3fe4166 with hy_capabilities.gpkg staged by the orchestrator, whose 15 layers carry the new get_confluences row) exports get_confluences and a private axis helper _aggregate_flowpath_axis(net, fun, *, node) for units 5, 7 and 9, in src/hydroloom/hydro_location_distance.py, with Hypothesis properties from the Postconditions. The spec reviewer returned REVISE on S-01: the level-synchronous walk and the link and chain checks sat in a pandas module, against SPEC K-1. The fix round (f02c5de) moves them to the numpy kernel chain_axis in src/hydroloom/_kernels/axis.py, the frame helper keeping column reads and raises (S-01); drops a redundant sort (S-02, checklist D-3); adds a property drawing broken chains for the stop Postconditions (S-03); and drops literal-row asserts on inputs the manifest covers (S-04, checklist S-7). The implementer's silent list (a missing topo_sort, a non-numeric or infinite value) is recorded in the findings file. Checks: gate 29 Python-run cases pass; lint clean with import-linter; Python 5095 passed, 135 skipped.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | blocker | SPEC K-1; description §Signature | applied: the walk and the one-chain checks are in `src/hydroloom/_kernels/axis.py` as `chain_axis`, taking and returning numpy arrays; `_aggregate_flowpath_axis` keeps the column reads, link building and raises | accept |
| S-02 | should | checklist D-3 | applied: the redundant `sort_values` in `_node_receivers` is dropped; the merge keeps the ascending order of the bottoms | accept |
| S-03 | should | description §Postconditions | applied: `test_stops_exactly_where_an_aggregate_flowpath_is_not_one_chain` draws forests with breaks (moved, deleted, missing length, `aggregate_id` None) and checks the stop text against a reference chain check, on both representations | accept |
| S-04 | should | checklist S-7 | applied: row literals removed from the four named tests and two others; rows are compared with another call's result, and column, dtype, index and message checks stay | accept |

Second review: not required
