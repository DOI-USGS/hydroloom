### R warns on a missing CRS (follow-up) — 2026-12-10 — suite-v0.1.0

Diff `d130039`..`9be3bee` · commits `fa4b1fe` `a79e5d7` `6ab3113` `a965319` `d9c2e77` `d2064e9` `9be3bee` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `a965319`
Rounds 1 review, 1 fix round · verdict REVISE · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run2-unit8.findings.md`: 3 blocker, 3 should, 4 verify (`record`), 1 description-silent notes

R warns on input with no CRS in make_attribute_topology, index_points_to_lines, index_points_to_waterbodies, add_measures, and get_hydro_location, and keeps every 1.3.0 reading of that input during the warning release (REVIEW_12052026-M6d-run1 item 1; RULES B-5), under a ROADMAP section 4 row that stops in the release after (fa4b1fe). A catalog key has one kind and a case one raises_key, so the Python error keys cannot also be the R warning: five agent-drafted R-only warning keys sit beside them, crs_missing_meters, index_crs_missing_meters, waterbodies_crs_missing_meters, measures_crs_missing_meters, and hydro_location_crs_missing_planar, as crs_geographic_degrees sits beside crs_geographic, and each function gains an R-only _no_crs_warning case while the _no_crs layer cases keep the 1.3.0 reading (a79e5d7, 6ab3113, a965319). The hydrology reader returned REVISE: with lon/lat coordinates and no CRS the branch rounded distances to one degree when ranking, so identifier order picked among candidates within half a degree where 1.3.0 picked the nearest (H-01 to H-03, checked against v1.3.0 with a probe). The fix round ranks on the unrounded distance where there is no CRS, adds R-only _no_crs_lonlat layer and warning cases for the three functions with 1.3.0's answers (H-04), and stops points with GDAL's undefined Cartesian CRS against a network with a CRS with index_crs_missing or waterbodies_crs_missing, which the section 4 row and the keys' condition already name, where R warned falsely and failed inside sf (H-05, SPEC A-10); the unreachable is.na return goes and the get_hydro_location Remedies count is corrected (D-02, D-04) (d9c2e77, d2064e9, 9be3bee). No Python change: the new cases are R-only, and Python already raises on both inputs. The diff reviewer approved; D-01 (the BACKLOG row) is the end-of-run plan commit. Checks: validate 68; r-test conformance 6552, full 8666 passed; test-fn 93, 169, 109, 109; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | blocker | description §Preconditions | Applied in the fix round: R ranks unrounded where there is no CRS (d2064e9). | accept |
| H-02 | blocker | description §Preconditions | As H-01. | accept |
| H-03 | blocker | description §Preconditions | As H-01. | accept |
| H-04 | should | source calibration, What you flag (fixtures that do not match a real network) | Applied: _no_crs_lonlat layer and warning cases for the three functions (9be3bee). | accept |
| H-05 | should | SPEC A-10 | Applied: the undefined Cartesian CRS on the points stops with the catalog key the section 4 row and the condition name (d2064e9). | accept |
| D-01 | should | BACKLOG.md header ("A row leaves this file in the commit that does the work") | The end-of-run plan commit removes the row. | accept |

Second review: not required
