### aggregate flowpath axis recurrence (follow-up) — 2026-12-08 — suite-v0.1.0

Diff `c814c0d`..`573cda9` · commits `a04aa43` `2f0d061` `19166ff` `2c057d8` `950ad01` `573cda9` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `950ad01`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`
Findings `dev/milestones/M6h/log/run1-unit1.findings.md`: 0 blocker, 2 should, 1 verify (`record`), 0 description-silent notes

1.3.0 and M6g run 1 took the aggregate flowpath axis from_km from cumsum, which on x86-64 R adds in long double and which Python matched only through the double-double kernel _kernels/running.py. Under the disposition reverse in REVIEW_12072026-M6g-run1 (RULES B-3, P-1), the three descriptions bind the float64 recurrence, from_km of f(j) = from_km of f(j - 1) + length_km of f(j - 1), and drop the platform sentences (2f0d061, after a04aa43 opened M6h.md); the ROADMAP section 4 row and the rewritten BACKLOG infinite length_km row (19166ff); R aggregate_flowpath_axis() with Reduce and NEWS (2c057d8); one regenerated layer, add_hydro_location_distance_new_hope_midpoints, where 7 of 746 nearest hydro locations flip between equal-distance ties below and above and 54 more rows change in the last place, the new exact case add_hydro_location_distance_axis_recurrence (0.6000000000000001 km where the exact sum gives 0.6), and the two BACKLOG rows removed (950ad01); Python chain_axis as a per-rank float64 recurrence with _kernels/running.py deleted (573cda9). The index_hydro_location_distance new_hope layers did not change at atol 1e-9. The hydrology reader approved; H-01 and H-02 go to a BACKLOG M6 row at the end of the run, since no later unit edits index_hydro_location_distance; H-03 (stale get_subpath.md sentences) is carried by the rewritten infinite length_km row. The implementer's silent list was empty and no binding sentence of a named kernel changed, so no spec review ran. Checks: validate 63 passed; r-test conformance 6070 passed; Python 5450 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Definition (get_confluences.md, "The aggregate flowpath axis") | Recorded; to a BACKLOG M6 row at the end of the run (no later unit edits index_hydro_location_distance). | backlog M6 |
| H-02 | should | SPEC P-3 | Recorded; to a BACKLOG M6 row at the end of the run. | backlog M6 |

Second review: not required
