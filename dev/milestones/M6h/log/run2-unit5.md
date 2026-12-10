### check_valid keeps the dimension of each row (follow-up) — 2026-12-09 — suite-v0.1.0

Diff `a89063a`..`87da74e` · commits `7331991` `a757d09` `5114f4d` `0cf0bd7` `87da74e` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `0cf0bd7`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`
Findings `dev/milestones/M6h/log/run2-unit5.findings.md`: 0 blocker, 2 should, 1 verify (`record`), 0 description-silent notes

check_valid keeps each row's own input dimension (REVIEW_12092026-M6h-run1 item 5; RULES B-1), so a polygon row in a flowline table no longer empties the flowlines (run 1 unit 10 hydro H-02). The ROADMAP section 4 row says so (7331991); check_valid.md Definition steps 3, 4, and 6, Algorithm steps 5 and 6, two Postconditions, and Edge cases for 3DHP Z, shared vertices, and what dissolve_polygons receives, citing benchmarks/wbd/RESULTS.md (a757d09); R check_valid.sfc keeps each row's dimension and buffers only polygon rows, NEWS edited in place, the roxygen sentence corrected (5114f4d); three nested-collection rows in check_valid_collections and four cases, check_valid_zero_rows_out_prj, check_valid_one_row, check_valid_empty_collections, and check_valid_walker_catchments on the 62 Walker Lake catchments, since no New Hope catchment fixture exists; two collection rows now come back as lines, and no other function's layer changed (0cf0bd7); then Python, with the composer dropping R's or NULL and st_transform sentences (S-01), the inline-geometry tests replaced (S-02), a no-Z property that draws Z (S-03), and a test of the undefined Cartesian CRS with out_prj (S-04) (87da74e). A row with no dimension, an empty collection, comes back as it is; nothing decides it, so it is a review file item (hydro H-03 accepts it). The reviewer approved; H-01 (Walker Lake is a generalized sample, not raw catchments) is a sentence outside the binding sections for the housekeeping commit, and H-02 (a case for shared boundary vertices) goes to After parity. Checks: validate 68; test 5887 passed, 138 skipped; test-fn check_valid 99; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Edge cases | Edge cases and fixtures/index.yaml wording, outside the binding sections; the run's housekeeping commit. | P-2 |
| H-02 | should | description §Edge cases | A case no wrong answer motivates: BACKLOG After parity at the end of the run. | backlog M6 |

Second review: not required
