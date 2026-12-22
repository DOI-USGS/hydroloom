# Review 2026-12-05: M6e, run 1

Commits `225231b`..`f6828a2` and this file, none pushed. `pixi run test` passes (4434 passed, 128 skipped), `pixi run lint` is clean, and R conformance is green (4469 passed). All six kickoff units landed. `index_points_to_lines`, `index_points_to_waterbodies` and `disambiguate_indexes` each have a description, cases, R-generated expectations, an R change under a ROADMAP §4 row, and a Python port at parity (`r, python`; 43, 25 and 20 cases). `abbreviations.json` is filled from USGS hydrolink's `clean_water_name` list (hydrolink commit `a34a5174`). The named kernels `project_point_to_line` and `string_score` are flagged for the second review in their Log entries. `Rscript dev/done_check.R M6e` passes its three checks. The Done-when items that are not met are listed here. The `remedies.json` read by both readers was not in this run; the 38 keys this run drafted joined the BACKLOG M6 `remedies.json` row. The `py-v0.x` release for the indexing group was not in this run. `pixi run r-check` gives 2 ERRORs, 2 WARNINGs and 4 NOTEs. One ERROR, one WARNING and the NOTEs come from the environment: no pdflatex, no CRAN index over SSL, and an unverifiable clock. The other ERROR is not explained: "Running the tests in 'tests/testthat.R' failed" with `[ FAIL 0 | WARN 13 | SKIP 53 | PASS 1589 ]` and `proc.time()` printed, so the test process exited nonzero after its tests finished. M6d run 1 did not report it. Two reviewers in unit 3 saw a V8 fatal-error line after `pixi run validate` printed its summary, and a crash at exit would fit. `devtools::test()` from the checkout passes (6041). The run added 3 BACKLOG rows under M6 and 6 under Any time, and closed the BACKLOG M6 A-13 `index_points_to_lines` row; four more M6 rows were opened and closed inside the run.

Workflow steps that failed or needed a hand fix:

- `pixi run record --responses` (unit 1): it failed with `KeyError: 'id'` on a responses file that Windows PowerShell 5 `Set-Content -Encoding UTF8` wrote with a byte-order mark. The orchestrator stripped the mark by hand. Later units wrote without one.
- Unit 1 builder: the Python round trip ignored a case's `atol`, so the builder made every case `compare: exact` and bound the kernel's order of floating-point operations to get round it. The hydro reviewer found this (H-04). `hl-implementer` fixed the harness inside the unit (`99ce706`), and the fix round went back to the D-13 tolerances.
- `hl-implementer` (unit 4): the first session ended on an authentication failure before it committed. A second session finished from the uncommitted tree.
- Kickoff, units 2, 4 and 6: the parity row already read `r, python` from the description unit's regeneration, so the planned `general-task-execution` parity step changed nothing. Only unit 2 needed a follow-up, to commit the `hy_capabilities` layer.
- `hl-diff-reviewer` (unit 1) and `hl-spec-reviewer` (unit 6): each ran shell commands outside its profile's list (`Get-Content`, `Select-String`, a `pixi run python` one-liner).
- `hl-hydro-reviewer` (unit 1): it could not open `new_hope.gpkg`, so blocker H-01 rests on the manifest comment.
- No sub-agent session had `send_message`, though every profile asks for it.
- `pixi run r-check`: the unexplained tests ERROR above.

## Rules proposed

### The 0.01° default during the geographic warning release

The ROADMAP §4 row "Geographic input to distance functions: warn one minor release, then raise; 0.01° default dropped" does not say whether the default goes in the warning release or with the raise. Call taken (units 1 and 3): during the warning release, R on geographic points keeps 1.3.0's reading in `index_points_to_lines` and `index_points_to_waterbodies`. That is degrees, the 0.01° default for a missing `search_radius`, and a units value that is not an angle read as its number. Python raises. Reverse: drop the default now and stop on a meters `search_radius` with geographic points, then regenerate the two R-only geographic cases. Proposed line, under B-5: "Where a §4 row warns for a release before it raises, R keeps every 1.3.0 reading of that input during the warning release, defaults included; the row's other changes land with the raise."

Disposition: accept (2026-12-06). R keeps the 0.01° default and every other 1.3.0 reading of geographic input during the warning release in both functions; the default goes with the raise. The line is added to RULES B-5. Done in this run's close-out in Claude Code, outside the orchestrator.

### Waterbody tables are not aligned

B-4 says every function aligns names before it reads them. `index_points_to_waterbodies` does not align the waterbodies table, because the `COMID` alias would make the waterbody identifier `id`, which is the flowline term. The waterbody identifier also keeps its R type, with no I-2 coercion; it is `str` in Python. Call taken (unit 3): read `wbid`, else `COMID`, by those literal names, and return `near_wbid`/`near_wb_COMID` to match. Reverse: give the waterbody layer its own alias map in the vocabulary (`COMID` to `wbid` for a waterbody table), align, and apply I-2 ingest. Proposed line, under B-4: "A table that is not a network (waterbodies, points) is aligned by its own alias map, not the flowline one; until the vocabulary has that map, the function reads the hydroloom name first and one named source column after it."

Disposition: accept (2026-12-06). The waterbodies are read by the literal names `wbid`, else `COMID`, with the `COMID` result names in both languages, until the vocabulary carries a waterbody alias map. The line is added to RULES B-4, and a BACKLOG M6 row holds the alias map, the alignment, and the I-2 ingest that follow from it. Done in this run's close-out in Claude Code, outside the orchestrator.

### A missing `topo_sort` on a waterbody's outlet stops

`index_points_to_waterbodies` stops with `waterbodies_outlet_topo_sort_missing` when a flowline of a reached waterbody has no `topo_sort`. 1.3.0 returned that flowline as the outlet. B-1's first sentence supports the stop, because a missing `topo_sort` could make a plausible wrong outlet. Its second sentence ("when the problem can be part of the output, it returns the output") supports a missing `wb_outlet_id` instead. Call taken (unit 3): stop. Reverse: rank a flowline with no `topo_sort` last, return a missing outlet when every candidate lacks one, and turn the raise case into a result case. Proposed line, under B-1: "A function that picks one row by an attribute stops when that attribute is missing on a candidate, since leaving it out could change which row wins."

Disposition: accept (2026-12-06). `index_points_to_waterbodies` stops on a reached waterbody's flowline with no `topo_sort`; the user fills the column and calls again. The line is added to RULES B-1. Done in this run's close-out in Claude Code, outside the orchestrator.

### G-16 "punctuation stripped" read as replaced by a space

SPEC G-16 says punctuation is stripped. Call taken (unit 5): punctuation becomes a space, so "N.Br." splits into words the abbreviation table can expand, and "Mill's" becomes "mill s". The description, R, and the §4 row read it this way, and the hydro reviewer accepted it. Reverse: delete punctuation, edit Algorithm step 3 and R `normalize_names`, and regenerate the `_normalization` layer. Proposed line, a SPEC G-16 edit rather than a RULES line: "punctuation replaced by a space".

Disposition: accept (2026-12-06). SPEC G-16 now reads "punctuation replaced by a space". Nothing else moves. Done in this run's close-out in Claude Code, outside the orchestrator.

### No exact-match preference in name disambiguation

G-16 selects "the closest candidate scoring ≥ 0.6, else the closest". hydrolink ranks an exact normalized match first, and G-16 does not adopt that. The hydro reviewer (unit 5 H-03) showed the cost: "Bear Creek" against "Mill Creek" scores exactly 0.6, so a gage on Bear Creek goes to Mill Creek when Mill Creek is 1 m nearer. Call taken: follow G-16 as written and record the case in Edge cases. Reverse: rank a score of 1 first, then the 0.6 rule, in the description's Algorithm step 5, R, and a new case. Proposed line, a SPEC G-16 edit: "`disambiguate_indexes` selects an exact normalized match first, then the closest candidate scoring ≥ 0.6, else the closest."

Disposition: reverse (2026-12-06). hydrolink's rule is adopted: an exact normalized match comes first, then the closest candidate scoring ≥ 0.6, else the closest. SPEC G-16 is edited in this close-out. The description's Definition and Algorithm step 5, R, Python, the Bear Creek and Mill Creek case, and the Edge cases bullet land in a follow-up unit from a BACKLOG M6 row, as P-1's second paragraph has the next description-side unit correct the description under P-2; until then the description's "G-16 does not" sentence is superseded by this disposition (P-1). Done in this run's close-out in Claude Code, outside the orchestrator.

### The G-9 boundary rule in the magnitude mode

Unit 5 applied SPEC G-9 inside a tie at a shared vertex in `disambiguate_indexes` (hydro H-01). In the name mode, rank orders the candidates. In the magnitude mode, the order is the drainage-area difference, and rank is only a condition. Call taken: the inlet candidate moves ahead of the outlet one only when both have the same difference and the same rank. Reverse: drop rank from the tie group in R `inlet_first()` and the step 5 paragraph, then regenerate `_confluence_magnitude`. Proposed line, under P-1: "A SPEC tie rule applies only among rows that every earlier key leaves tied."

Disposition: accept (2026-12-06). In the magnitude mode the boundary rule acts only between candidates of equal difference and equal rank, as unit 5 built it. The line is added to RULES P-1. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

None.
