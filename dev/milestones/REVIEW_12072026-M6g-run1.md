# Review 2026-12-07: M6g, run 1

Commits `d54b73d`..this file, none pushed. `pixi run test` passes (5446 passed, 138 skipped), `pixi run lint` is clean, R conformance is green (6054 passed), and `pixi run validate` passes 63. All nine kickoff units landed. `get_hydro_location` now reads `id_measure` where an index has no `aggregate_id_measure`, with its Python review items applied. `get_confluences`, `add_hydro_location_distance`, `index_hydro_location_distance` and `get_subpath` each have a description, cases, R-generated expectations, R changes under ROADMAP §4 rows, and a Python port at parity (`r, python`). Units 2, 4 and 6 had a description fix round and unit 3 a Python fix round, which moved the shared axis walk into the kernel `_kernels/axis.py` (SPEC K-1). `Rscript dev/done_check.R M6g` passes its three checks. These Done-when items are not met:

- The `remedies.json` read by both readers is not in this run. The keys this run drafted joined the BACKLOG M6 `remedies.json` row.
- The `py-v0.x` release for the linear-referencing and aggregate-flowpath groups is not in this run.
- `pixi run r-check` gives 1 ERROR, 2 WARNINGs and 5 NOTEs, and the tests step reports `[ FAIL 0 | WARN 13 | SKIP 19 | PASS 7930 ]`. The ERROR and one WARNING are the PDF manual, since this machine has no pdflatex. The other WARNING is CRAN incoming feasibility on the unbumped version. The NOTEs come from the environment: missing suggests, an unverifiable clock, no `tidy`, and the manual `.tex` left behind.

The run added 5 BACKLOG rows under M6 and 6 under Any time. It closed 2 M6 rows: the `get_hydro_location` `id_measure` row and the Python `get_hydro_location` review-item row.

Workflow steps that failed or needed a hand fix:

- Units 5 and 7, `hl-implementer`: the first session ended on an authentication refresh failure with its work uncommitted. A second session checked that work and finished it.
- Units 4 and 6, `general-task-execution`: the maintainer paused the builder before any commit. A second session resumed from the uncommitted tree and a notes file (unit 6 `scratch/PAUSED.md`).
- Units 4 and 8: the orchestrator wrote the unit brief in the same tool batch that dispatched the builder. Both builders read the finished brief, but the brief should be written before the dispatch.
- Unit 2, `hl-diff-reviewer`: the orchestrator's brief named `pixi run r-test confluences`, which matches no test file. The reviewer ran `r-test hydro_location` instead.
- Unit 2, `hl-hydro-reviewer`: `git show` was denied, so the reader read the description from the working tree, which matched the named commit.
- Unit 1, `hl-spec-reviewer`: the shell could not list `.kiro/workflow-output/get_hydro_location/`, so it could not find the implementer's silent list. It recorded the gaps it found itself.
- Unit 9, `hl-spec-reviewer`: the first `pixi run lint` failed with "Could not find package 'hydroloom'" during a reinstall. A rerun was clean.
- No sub-agent session had `send_message`, though every profile asks for it.

## Rules proposed

### The aggregate flowpath axis sums lengths the way R's `cumsum` does

R's `aggregate_flowpath_axis()` takes `from_km` from `cumsum`, which adds in `long double` and rounds each partial sum once. On x86-64 that equals the exact sum rounded once, and a plain float64 running sum differs on 133 of 679 `new_hope` axis rows, enough to change 7 of 746 nearest hydro locations under D-17's exact tie. Call taken (unit 6 fix round, under unit 5's implementer finding): the `get_confluences` axis Definition and the two distance descriptions bind the exact sum rounded once, with `to_km` as `from_km` plus `length_km`. They also say a platform where `long double` is `double` can differ in the last place. Python's `chain_axis` uses `running_sum` to match. Reverse: bind the float64 recurrence in the three descriptions, replace `cumsum` in R with an explicit recurrence under a §4 row, regenerate `add_hydro_location_distance_new_hope_midpoints` and the two `index_hydro_location_distance` `new_hope` layers, and drop `running_sum` (unit 6 responses D-04). Proposed line, under P-3: "Where the R oracle's floating-point result depends on the platform, the description binds the result on x86-64 R and says where another platform can differ; cases on real networks compare with the harness atol, and a tie compared exactly is decided on an exact or synthetic case."

Disposition: reverse, no line (2026-12-08). `cumsum`'s extended precision is what R happened to do, not a promise (B-3), and a sequential float64 sum is the same on every platform in both languages, so R on aarch64 passes its own suite and the `running_sum` kernel goes. The three descriptions bind the recurrence, `from_km` of f(j) = `from_km` of f(j − 1) + `length_km` of f(j − 1) in float64, R replaces `cumsum` with it under a §4 row, the `new_hope` layers that change are regenerated, and the 7 nearest hydro locations that move are last-place ties either way. A BACKLOG M6 row holds the follow-up unit; the bindings as landed stand until it lands (P-1). The proposed sentence is not added to RULES. Done in this run's close-out in Claude Code, outside the orchestrator.

### Python does not measure a missing `length_km` from geometry

R's four aggregate-flowpath functions measure `length_km` from an sf network's geometry when the column is absent. Call taken (unit 2): Python reads `length_km` only and stops on a GeoDataFrame without it, naming the call that adds it. Reverse: let Python measure the lines under G-4 and G-5 and drop `get_confluences_geometry_python`. Proposed line, under B-5: "Python does not derive a missing attribute from geometry the way R falls back to it; it stops and names the call that adds the column."

Disposition: accept (2026-12-08). Python reads `length_km` and stops without it; `get_confluences_geometry_python` stays. The line is added to RULES B-5. Done in this run's close-out in Claude Code, outside the orchestrator.

### A flownetwork stops in the aggregate-flowpath functions

The axis needs one downstream link per flowline, and 1.3.0 recursed on a flownetwork until "evaluation nested too deeply". Call taken (units 2, 4, 6 and 8): stop with `needs_one_toid`, as `add_pathlength` does, rather than converting. Reverse: add `via: {hy_flownetwork: make_node_topology}` to each `requires`, the matching `hy_requires`, and a `.hy_flownetwork` method that converts. Proposed line, under B-1: "A function that reads one downstream link per flowline stops on a flownetwork with `needs_one_toid` and does not convert it, since the conversion chooses a main path the caller did not."

Disposition: accept (2026-12-08). The four functions stop with `needs_one_toid`, as `add_pathlength` does; the caller converts first and so chooses the main path. The line is added to RULES B-1. Done in this run's close-out in Claude Code, outside the orchestrator.

### `get_subpath` returns its pieces in walk order

1.3.0 listed subpath pieces downstream first whichever end the caller gave as `from`. Call taken (unit 8): pieces come back in walk order from `from` to `to`, reading B-4's path line as covering a subpath. The hydrology reader accepted this, and a §4 row and NEWS name it. Reverse: sort the pieces downstream first in R and Python, change the §4 row, and regenerate the `get_subpath` layers whose `from` is upstream. Proposed line, B-4 edited: "A path between two flowlines lists their identifiers, and a subpath its pieces, in walk order from the first to the second."

Disposition: accept (2026-12-08). Walk order from `from` to `to` stands. The B-4 path sentence is edited as proposed. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

None new in this run.
