# Review 2026-12-12: M6h, run 3

Commits `d06cfe8`..this file, none pushed. `pixi run test` passes (6111 passed, 154 skipped), `pixi run lint` is clean, `pixi run validate` passes 69, `devtools::test()` passes 8990, and conformance and vocabulary tests are green (1411). All 7 kickoff units landed: the accepted `remedies.json` read in one commit (`f719b4a`), `dissolve_polygons` at parity (units 2 and 3), the `divergence` labels read on ingest in R and Python (SPEC I-16), and the three other BACKLOG M6 rows. `Rscript dev/done_check.R M6h` fails on one open disposition cell, unit 2 diff D-01 (item 1). `Rscript dev/done_check.R M6` fails on no `dev/milestones/M6.md` record and 5 rows under `## M6`. Done-when items not met: the `py-v0.x` release is not in this run, and the keys drafted in this run wait for your read (BACKLOG M6). `pixi run r-check` gives the same 2 ERRORs, 3 WARNINGs and 4 NOTEs as runs 1 and 2, from the PDF manual, the tarball's tests step, and the unbumped version. The run added 5 BACKLOG rows under M6 (`dissolve_polygons` Python docstring and two unchecked inputs; a title-case "Minor" routed as a main path by `accumulate_downstream`; R stopping in dplyr on a text `length_km` off the axis; `fix_flowdir.md` listing `column_name_duplicate`; the drafted keys for your read), 6 under After parity, and 1 under Any time.

Workflow steps that failed or needed a hand fix:

- Unit 1: the builder's profile cannot edit `src/` and the implementer's cannot stage `inst/`, so both left the working tree uncommitted and the orchestrator made the one commit the kickoff asked for, with both trailers.
- Unit 3, `hl-spec-reviewer`: the first dispatch failed on "Client network error calling Q". A second dispatch finished the review.
- Unit 3, `hl-implementer`: `hy_capabilities.gpkg` regenerated for the new registry row, left unstaged and amended into the implementer's commit by the orchestrator.
- End, `pixi run r-check`: the tarball check runs in a temp directory R removes, so the counts had to be read from a filtered second run.
- No sub-agent session had `send_message`, as in run 2.

## Rules proposed

### `dissolve_polygons` roxygen edited beyond correctness

Unit 2's builder changed the `dissolve_polygons` roxygen and the three `docstrings.json` entries composed from it (`eb85a17`); diff D-01 says text past correctness is yours (P-4). The sentences: `max_hole_area` "(in square meters)" and `gap_tolerance` "(in meters)", where they read "in CRS units" (true now that R converts on a CRS in feet, §4 row); `work_crs` "In R, the default is 5070 (CONUS Albers Equal Area), and leaving `work_crs` unset warns; a later release will require it" (the §4 row); "In R, `group_id` is ignored for sfc input" in `polys` and `group_id`, where it said so with no "In R," (the composer drops "In R," sentences from the Python docstring, A-13); and `work_crs = 5070` added to the last example. Call taken: kept, since each follows from a behavior this run changed or from the composer's language marking. Reverse: restore the 1.3.0 wording of those lines in `R/dissolve_polygons.R`, `pixi run document`, and regenerate `docstrings.json`; the `test_docstrings` counts move back. No line proposed; P-4 already decides who writes it, and the open cell is D-01 in `dev/milestones/M6h/log/run3-unit2.md`.

Disposition: accept; the roxygen stays as `eb85a17` wrote it (2026-12-12). Each changed sentence states a behavior this run changed (meters and square meters under the G-2 row, the `work_crs` warning under the section 4 row, `work_crs = 5070` in the example so it runs without that warning) or carries the A-13 "In R," marking the composer reads; none is a style rewrite. No rule line; P-4 already decides who writes the text. The D-01 cell in `dev/milestones/M6h/log/run3-unit2.md` closes with this item. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

None new in this run.
