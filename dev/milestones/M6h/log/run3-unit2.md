### dissolve_polygons description, cases, and R change — 2026-12-12 — suite-v0.1.0

Diff `de519ec`..`95b5f53` · commits `7483aa7` `c57dd38` `eb85a17` `95b5f53` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `95b5f53`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run3-unit2.findings.md`: 0 blocker, 11 should, 5 verify (`record`), 1 description-silent notes

dissolve_polygons described from the WBD benchmark note (benchmarks/wbd/RESULTS.md). The ROADMAP section 4 work_crs row rewritten (R warns on the 5070 default for a release; Python requires work_crs and names 5070), a second section 4 row (an empty polygon stops with dissolve_geometry_empty under G-13, gap_tolerance and max_hole_area read in meters on a CRS in feet under G-2, geometry named as the input, the group column keeps its type), and the SPEC S-4 field geometry_compare: area (7483aa7); the description, with the union bound as a point set and a coverage union allowed behind a validity-tested fallback, the gap buffer at 30 segments per quarter circle, holes in square meters, groups in first-appearance order (c57dd38); the R change with NEWS, testthat, roxygen, man, docstrings.json, and ten drafted keys (eb85a17); 28 cases on 11 fixtures, a 492 KiB layer file, parity, the schema and R harness field, and the BACKLOG empty-catchment row removed (95b5f53). Builder calls: missing group_id and .fns columns keep R's text and raise KeyError in Python (A-10); a missing group value is its own group (B-1), where 1.3.0 lost its polygons; a largest-part tie by bounding box (B-3 accident). Both reviewers approved. Hydro H-01 and H-03 to H-05 are Edge cases sentences and diff D-02 to D-05 small fixes for the housekeeping commit; H-06 goes to the unit 3 brief; H-02 goes to After parity; D-01 (roxygen rewritten beyond correctness) is a review file item. Checks: validate 69; r-test conformance 6664, dissolve_polygons 73; test-fn dissolve_polygons 18 passed, 28 skipped; test_api and test_docstrings counts fail until unit 3.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | source usgs_hydrofabric_theme.md, Catchments | Edge cases sentence (a real hole filled at the default, `max_hole_area = 0` keeps a coverage), outside the binding sections; the run's housekeeping commit. | P-2 |
| H-02 | should | calibration What you flag (fixtures that do not match a real network); source usgs_hydrofabric_theme.md, Catchments | A case no wrong answer motivates beyond the H-01 sentence: BACKLOG After parity at the end of the run. | backlog M6 |
| H-03 | should | source usgs_hydrofabric_theme.md, Accumulated Attributes and The fabric metaphor | Edge cases sentence (gap fill breaks the coverage; area from `.fns`); the run's housekeeping commit. | P-2 |
| H-04 | should | description § Postconditions (single_polygon; .fns columns) | Edge cases sentence (dropped parts still counted in `.fns`); the run's housekeeping commit. | P-2 |
| H-05 | should | source usgs_hydrofabric_theme.md, The Watershed Boundary Dataset | Edge cases wording ("no empty HUC12 polygon"); the run's housekeeping commit. | P-2 |
| H-06 | should | description § Signature (Return columns) | The Preconditions sentence contradicts the Signature, which drops the column; listed in the unit 3 brief, the Signature decides (P-1); the wording in the housekeeping commit. | P-1 |
| D-01 | should | AGENTS.md rule 9; prose § Who writes | Roxygen beyond correctness is the maintainer's (P-4): a review file item listing the changed sentences. Accepted as written, REVIEW_12122026-M6h-run3 item 1 (2026-12-12). | P-4 |
| D-02 | should | AGENTS.md Style (minimal diffs) | Encoding damage to an unchanged comment; the run's housekeeping commit. | P-2 |
| D-03 | should | ROADMAP §4 (the `work_crs` row), consistency inside the diff | Plan sentence names a case id wrong; the run's housekeeping commit. | P-2 |
| D-04 | should | description §Preconditions (`.fns` bullet); RULES P-3 | A raise case for a drafted key (desc-brief-common item 3); the run's housekeeping commit. | P-3 |
| D-05 | should | AGENTS.md Style (Visibility) | `@noRd` on four new helpers; the run's housekeeping commit. | P-2 |

Second review: not required
