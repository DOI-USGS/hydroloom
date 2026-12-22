### check_valid description and cases — 2026-12-09 — suite-v0.1.0

Diff `dbe81f7`..`aa55ba6` · commits `7493dc4` `3fe9774` `3ab828d` `aa55ba6` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `aa55ba6`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-diff-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit10.findings.md`: 0 blocker, 9 should, 3 verify (`record`), 6 description-silent notes

R 1.3.0 check_valid repaired with sf::st_make_valid and dropped rows when a repair gave a GEOMETRYCOLLECTION. The first description (7493dc4) binds make_valid with the structure method, the parts of each collection kept at the input's highest dimension, every row kept with an empty geometry where nothing of that dimension is left, Z dropped, and out_prj; a ROADMAP section 4 row names the change (3fe9774); R with NEWS, two drafted keys (check_valid_geometry_required, check_valid_crs_missing), the roxygen description sentence corrected because the old one became false, man and docstrings.json (3ab828d); 12 cases, 8 fixtures, R layers, and the R harness reading fixtures and layers with promote_to_multi = FALSE, under which no other layer changed (aa55ba6). Both reviewers approved. The cases the reviewers found missing (D-01 to D-03: a collection with several kept parts or a nested one, a zero-row case with out_prj, a one-row table) and the Edge cases and fixtures for 3DHP Z, a polygon row in a flowline table, shared coverage vertices, and a catchment coverage case (H-01 to H-04) go to a BACKLOG M6 row, since no later unit of this run edits the description; H-05 (what dissolve_polygons now receives) joins the WBD benchmark row; the roxygen sentence (D-04) is a correctness edit (rule 9) named in the review file for the maintainer to read as prose. The Python unit raises the shapely floor to 2.1. Checks: validate 68 passed; r-test conformance 6363 passed; r-test check_valid 39 passed; r-test dissolve 35 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | source usgs_hydrofabric_theme.md, Hydrofabric datasets (3DHP is z-enabled, every feature carries elevation) | Edge cases and fixtures; BACKLOG M6 row at the end of the run. | backlog M6 |
| H-02 | should | RULES B-1; description § Edge cases | As H-01. | backlog M6 |
| H-03 | should | source usgs_hydrofabric_theme.md, Catchments (a continuous coverage of polygons); description § Edge cases | As H-01. | backlog M6 |
| H-04 | should | calibration What you flag (fixtures that do not match a real network); P-3 | As H-01. | backlog M6 |
| H-05 | should | SPEC G-13; description § Definition, closing paragraph | Added to the BACKLOG M6 WBD benchmark row, read when dissolve_polygons is described. | backlog M6 |
| D-01 | should | description §Definition step 3, RULES P-3 | Description-side cases; BACKLOG M6 row at the end of the run. | backlog M6 |
| D-02 | should | description §Postconditions (zero-row `x`, I-11), RULES P-3 | As D-01. | backlog M6 |
| D-03 | should | description §Edge cases (A table with one row), RULES P-3 | As D-01. | backlog M6 |
| D-04 | should | AGENTS.md rule 9, prose "Who writes" | A correctness edit (AGENTS.md rule 9), named in the review file for the maintainer to read as prose. | P-4 |

Second review: not required
