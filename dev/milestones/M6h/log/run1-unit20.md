### get_subpath review items (Python follow-up) — 2026-12-09 — suite-v0.1.0

Diff `f690c05`..`4c78117` · commits `4c78117` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit20.findings.md`: 0 blocker, 2 should, 2 verify (`record`), 4 description-silent notes

The Python side of the BACKLOG M6 row of get_subpath review items (M6g run 1 unit 9 spec S-03 to S-06) and unit 19 spec S-03 (4c78117): the A-13 substitution keeps backticked x for get_subpath, with EXPECTED_FIRES 112 to 110 and a test of the composed text; a property that, where neither end snaps, a subpath's length_km sums to the km between its ends; the four inline tests compare with a second call (checklist S-7); one helper, _combined_lines in measures.py, for the multipart count, lines_multipart_combined warning, and join of _cut and get_hydro_location; _place_impl takes records.name. Unit 19 spec S-01 and S-02 (a text divergence, id_measure, or distance_km read as missing, B-1) did not land: no existing key fits and the implementer's profile cannot write remedies.json; the two drafted entries are in .kiro/workflow-output/get_subpath/followup-notes.md. The silent list named that, so the spec reviewer ran and approved, finding the get_hydro_location warning rows and results unchanged. S-01 (add_hydro_location_distance and index_hydro_location_distance also name their argument x and are rewritten to network) goes to a BACKLOG M6 row; S-02 (no changelog fragment for the changed get_subpath docstring) to the housekeeping commit. Checks: Python 5835 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | checklist A-13; description §Signature of add_hydro_location_distance and index_hydro_location_distance | No later unit edits the two distance functions; BACKLOG M6 row at the end of the run. | backlog M6 |
| S-02 | should | checklist `changelog.d/` fragment | A changelog fragment in the housekeeping commit. | P-2 |

Second review: not required
