# Review 2026-12-09: M6h, run 1

Commits `c814c0d`..this file, none pushed. `pixi run test` passes (5835 passed, 138 skipped), `pixi run lint` is clean, R conformance is green (6363 passed), and `pixi run validate` passes 68. All 20 kickoff units landed. The aggregate flowpath axis is the float64 recurrence in both languages, and `_kernels/running.py` is gone; one layer changed (`add_hydro_location_distance_new_hope_midpoints`, 7 of 746 nearest hydro locations flipping between equal-distance ties). `rename_geometry`, `st_compatibalize`, `get_node`, `fix_flowdir` and `check_valid` each have a description, cases, R-generated expectations, and a Python port at parity (`r, python`). Units 12 to 20 applied the Python parts of nine BACKLOG M6 rows. Two parts did not land, because no catalog key fits and the `hl-implementer` profile cannot write `remedies.json`: the `string_score` raise (unit 15), and stops on a text `divergence`, `id_measure` or `distance_km` (unit 19 spec S-01, S-02). Both stay in BACKLOG with drafted keys. `Rscript dev/done_check.R M6h` fails one check: two empty disposition cells in `run1-unit6.md`, held by the item on point layers below. These Done-when items are not met:

- `dissolve_polygons` and the WBD benchmark: held by the maintainer for a later run.
- The `remedies.json` read by both readers is not in this run. The keys this run drafted joined the BACKLOG M6 `remedies.json` row.
- The `py-v0.x` release for the linear-referencing, aggregate-flowpath and geometry groups is not in this run.
- `pixi run r-check` gives 2 ERRORs, 3 WARNINGs and 4 NOTEs, and `devtools::test()` passes. One ERROR, one WARNING and two NOTEs come from the PDF manual (no pdflatex, no qpdf, the `.tex` left behind). The other ERROR is the tarball's tests step, which reports `[ FAIL 0 ]` and still fails; it fails the same way at `cf0db87`, so this run did not cause it. The other WARNING is CRAN incoming feasibility on the unbumped version. The remaining NOTEs come from the environment: missing suggests and an unverifiable clock.

The `check_valid` roxygen description sentence was rewritten in unit 10 because the old one became false (AGENTS.md rule 9). It is yours to read as prose (`R/check_valid.R`). The run added 7 BACKLOG rows under M6 and 3 under Any time. It closed 6 M6 rows and rewrote 6 to what is left.

Workflow steps that failed or needed a hand fix:

- Unit 1, `hl-implementer`: the first session ended on "Network unreachable" with its work uncommitted. A second session checked that work and finished it.
- Units 5 and 6: the orchestrator wrote the unit 5 implementer brief and the unit 6 review brief in the same tool batch that dispatched the agents. The agents read the finished briefs.
- Unit 11, `hl-implementer`: the profile denied writes to `pyproject.toml` and `.github/workflows/py-min-versions.yaml`. A mechanical `general-task-execution` commit raised the shapely floor to 2.1 (`8922675`).
- Units 15 and 20, `hl-implementer`: the profile denied writes to `inst/extdata/remedies.json`, which the kickoff assumed it could draft into. The parts needing a new key did not land.
- Unit 19, `hl-spec-reviewer`: every shell command was denied. It reviewed the working tree and ran no tests or lint.
- Units 4 and 8, `hl-diff-reviewer`: `pixi run gate` was denied, and in unit 4 so were `git show` and `Select-String`. Both reviewers read from the working tree.
- Units 7, 11, 13 and 16, `hl-spec-reviewer`: the first `pixi run lint` failed with "Could not find package 'hydroloom'" during the reinstall `test-fn` runs. A rerun was clean.
- No sub-agent session had `send_message`, though every profile asks for it.

## Rules proposed

### SPEC S-4 gained three case fields

The geometry wrappers produce output the case fields could not compare, so three plan commits extended SPEC S-4 and the manifest schema. `geometry_name` checks the active geometry column's name on the result (unit 2, `87089b6`). Under `compare: tolerance`, geometry is compared within `atol` in the units of the result's CRS (unit 4, `c062472`, `80c0e9e`). A case arg can be a map of literals and fixture paths, for `fix_flowdir`'s `fn_list` (unit 8, `6e90d02`). Both harnesses implement all three, and no other function's layer changed. Call taken: the fields as landed. Reverse: drop each field from S-4, the schema, and both harnesses, and move what its cases compare to Edge cases or to testthat and pytest tests. Proposed line, under P-3: "Where a function's output is a property a layer cannot store (a column name, coordinates within a tolerance, a structured argument), the case names it in a SPEC S-4 field that both harnesses check, and the field is added to S-4 in the run that needs it."

Disposition: accept (2026-12-09). The three fields stand as landed in S-4, the schema, and both harnesses. The line is added to RULES P-3. Done in this run's close-out in Claude Code, outside the orchestrator.

### `get_node` layers store point geometry

P-3 says a point result is stored as `x` and `y` columns. `get_node` returns a table of points in the input's CRS, so its 12 non-raise layers store point geometry under `geometry: true`, which also lets the CRS and 2D Postconditions be compared. Call taken (unit 6): geometry layers; both reviewers accepted the reason and asked you to rule (hydro H-04, diff D-01, the two open cells). Reverse: change `frame_to_layer` to write `x` and `y` for `get_node`, drop `geometry: true` from the 12 cases, and regenerate the layers. Proposed line, under P-3: "A function that returns a table of points in the input's CRS stores them as geometry; the `x` and `y` form is for a point inside a result that is not itself a point table."

Disposition: accept (2026-12-09). A table of points is a geometry result; `x` and `y` are for a point inside a result that is not itself a point table. The 12 layers stand; unit 6 H-04 and D-01 close on this item. The line is added to RULES P-3. Done in this run's close-out in Claude Code, outside the orchestrator.

### `get_node` names a count, not row ids, on an empty or wrong geometry

B-2 says a problem is named by the row's `id`. `get_node` takes any line table, which need not carry an `id`, so its empty-geometry and geometry-type stops give a count and the geometry types found. Call taken (unit 6): count and types. Reverse: name the `id` values where the table has an `id` column, and the count otherwise, in R, Python, and the two keys. Proposed line, under B-2: "A function that takes a table with no identifier names a problem by its count and kind; where the table has an `id`, it names the `id` values."

Disposition: reverse (2026-12-09). Where the table has an `id`, the stops name the `id` values; a table with no identifier is named by count and kind, in R, Python, and the two keys (`get_node_geometry_empty`, `get_node_geometry_type_invalid`), with a case for each form. A BACKLOG M6 row holds the follow-up unit; the count form as landed stands until it lands (P-1). The line is added to RULES B-2 as proposed. Done in this run's close-out in Claude Code, outside the orchestrator.

### R `fix_flowdir` keeps returning a `try-error`

R 1.3.0 wraps the body of `fix_flowdir` in `try()`, and reference-fabric pipelines test the result with `inherits(x, "try-error")`. Call taken (unit 8): R keeps returning a `try-error` on each new stop, and Python raises, so the 15 raise cases are Python-only and `test_utils.R` checks the R messages. Reverse: R raises with `stop()` under a §4 row that warns for a release, and the raise cases become shared. Proposed line, under B-5: "Where an R function returns a `try-error` that callers test for, R keeps that form for its stops and Python raises; the raise cases are Python-only and testthat checks the R text."

Disposition: accept (2026-12-09). Reference-fabric pipelines test for the `try-error`, so R keeps that form on every stop; Python raises; the 15 raise cases stay Python-only and `test_utils.R` checks the R text. The line is added to RULES B-5. Done in this run's close-out in Claude Code, outside the orchestrator.

### `check_valid` keeps every row

R 1.3.0 dropped rows when a repair gave a GEOMETRYCOLLECTION. Call taken (unit 10, under the §4 row `3fe9774` the builder added): every row is kept, holding the parts of the input's highest dimension, or an empty geometry where none is left. That way the output lines up with the input. The hydrology reader accepted this and noted that one polygon row in a flowline table empties every flowline (BACKLOG M6 `check_valid` row). Reverse: drop the rows with nothing left, as 1.3.0 did, in R and Python, and change the §4 row and the layers. Proposed line, under B-1: "A function that repairs geometry returns one row per input row; a row whose repair leaves nothing of the kept dimension gets an empty geometry, never a dropped row."

Disposition: accept (2026-12-09). One row per input row, with an empty geometry where the repair leaves nothing. The kept dimension changes from the table's highest to each row's own input dimension, so one polygon row cannot empty a flowline table (unit 10 hydro H-02); that is a description-side change, added to the BACKLOG M6 `check_valid` row. The line is added to RULES B-1. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

None new in this run.
