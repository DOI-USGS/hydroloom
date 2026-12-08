### index_hydro_location_distance (Python) — 2026-12-08 — suite-v0.1.0

Diff `64d8694`..`88c7701` · commits `88c7701` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit7.findings.md`: 0 blocker, 2 should, 2 verify (`record`), 5 description-silent notes

The first Python port (92a3e24, amended to 88c7701 with hy_capabilities.gpkg staged by the orchestrator; a first session ended on an authentication failure and the second kept its work) exports index_hydro_location_distance with the placement search in the new kernel _kernels/placement.py, and changes the shared kernel chain_axis to take from_km from running_sum, as the unit 6 fix round's axis Definition says, so add_hydro_location_distance no longer recomputes it (unit 5 spec S-01, resolved). The spec reviewer approved: S-01 (_align_placement and _text_column repeat _read_table, helper reuse) and S-02 (an infinite length_km gives NaN from running_sum where the exact sum is infinite, in all three functions) go to the unit 8 and 9 briefs. Checks: gate 34 cases; test-fn 110 passed for this function, 111 for get_confluences, 103 for add_hydro_location_distance; full Python suite 5323 passed, 137 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist Helper reuse | Recorded on APPROVED; unit 9 edits the same module, so its brief lists it. | record |
| S-02 | should | get_confluences.md Definition, "The aggregate flowpath axis" (exact sum of the `length_km` below, rounded once); description §Edge cases (infinite `distance_km` only) | Recorded on APPROVED; listed in the unit 8 and 9 briefs, since get_subpath reads the same axis; what is left goes to a BACKLOG M6 row at the end of the run. | record |

Second review: not required
