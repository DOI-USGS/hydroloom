# Review 2026-12-10: M6h, run 2

Commits `7f84822`..this file, none pushed. `pixi run test` passes (5911 passed, 149 skipped; the 11 new skips are this run's R-only CRS cases), `pixi run lint` is clean, `pixi run validate` passes 68, and conformance and vocabulary tests are green. All 8 kickoff units landed, and 6 of the 8 BACKLOG M6 rows closed. The `remedies.json` row stays open for your disposition of the read. The WBD row is rewritten to the empty-catchment decision `dissolve_polygons` has to make. `Rscript dev/done_check.R M6h` fails on 45 open disposition cells: the 44 reader proposals of unit 1 (item 1) and unit 7 hydro H-02 (item 3). `Rscript dev/done_check.R M6` also fails, on no `dev/milestones/M6.md` record and 6 rows under `## M6`. Done-when items not met: the `remedies.json` read is not dispositioned (item 1), `dissolve_polygons` is not in this run, and the `py-v0.x` release is not in this run. `pixi run r-check` gives the same 2 ERRORs, 3 WARNINGs and 4 NOTEs as at the end of run 1, from the PDF manual, the tarball's tests step reporting `[ FAIL 0 ]` and still failing, and the unbumped version; `devtools::test()` passes. The run added 4 BACKLOG rows under M6, 1 under After parity, and 1 under Any time.

The WBD benchmark note is `benchmarks/wbd/RESULTS.md`. It covers 13,010 HUC12 in four HU2 regions. No HUC12 is invalid. `coverage_union_all` raises on some groups and returns an invalid result without raising on others, so the fallback has to test validity as well as catch exceptions. R's buffer uses 30 segments per quarter circle where shapely's default is 8.

Workflow steps that failed or needed a hand fix:

- Unit 4, `hl-spec-reviewer`: the first dispatch failed on "Auth refresh callback failed". A second dispatch finished the review.
- Units 6 and 7: the orchestrator wrote the unit 6 review brief and the unit 7 builder brief in the same tool batch that dispatched the agent. Both agents read the finished brief.
- Unit 5, `pixi run record`: a title holding an apostrophe broke pixi's argument quoting, and the record had to be rerun with a new title.
- Unit 6, `hl-diff-reviewer`: `git show v1.3.0:<path>` was denied. The orchestrator checked the 1.3.0 source for D-02.
- Unit 8, `hl-hydro-reviewer`: every shell command was denied. It read the working tree and did not run the validator.
- No sub-agent session had `send_message`, though every profile asks for it.

## Rules proposed

### The `remedies.json` read: 44 proposals on catalog text

Unit 1 drafted four keys. Then both readers read the 124 keys added and the 4 changed since `39cd61e`, with the ten in-row proposals and nine held M3 findings (`dev/milestones/M6h/log/run2-unit1.findings.md`). Their proposals on message text are yours (P-4). Hydro H-01 to H-20 and modeler M-01 to M-26 are open, and both readers say all ten in-row proposals still hold. Call taken: none applied; the count-form and drafted texts stand. Reverse: not applicable. No line proposed; P-4 already decides who writes the text. The disposition is per cell, as in REVIEW_11082026-M6c-run2.

Disposition: accept all (2026-12-10). Every one of the 44 proposals, H-01 to H-20 and M-01 to M-26, is accepted, and the Log cells read `accept`; M-02's glosses go in but aggregate feature and aggregate flowpath stay two terms, since the descriptions make them different things. The next run's first unit applies the proposed text to `remedies.json`, the R `stop()` texts and `test_utils.R` that repeat it, and the description Remedies tables in one commit, takes H-03 (`raised_by`) and H-08 (the `check_hy_graph` pointer) with it, and checks the five verify items (H-21, H-22, M-27 to M-29), applying M-27 to M-29 and H-21 and H-22 where the field name is confirmed wrong. No RULES line. Done in this run's close-out in Claude Code, outside the orchestrator.

### `check_valid` returns an empty collection as it is

Each row now keeps its own dimension (run 1 item 5), so a row with no dimension, an empty `GEOMETRYCOLLECTION`, has no type to become. Call taken (unit 5): it is returned as `GEOMETRYCOLLECTION EMPTY`. The hydrology reader accepted this, since G-13 stops any later geometry function on an empty row of any type, and noted that the table then writes as a mixed-type layer (H-03). Reverse: give it an empty geometry of the table's most common dimension in Definition step 3, R `keep_dim`, Python, and the `check_valid_empty_collections` layer. Proposed line, under B-1: "A repair that keeps each row's own dimension returns a row with no dimension, an empty collection, unchanged."

Disposition: accept (2026-12-10). An empty collection comes back as `GEOMETRYCOLLECTION EMPTY`; G-13 stops the next geometry function on it either way. No RULES line; the call is one function's. Done in this run's close-out in Claude Code, outside the orchestrator.

### `divergence` labels are refused in `get_confluences`

`hy_vocab.json` maps the labels "none", "main" and "minor" to `divergence` 0, 1 and 2. B-2 alone would read a label with one physical reading. Call taken (unit 7, on unit 4 hydro H-01): `get_confluences` refuses them with `confluences_divergence_not_number`, because no other function reads the labels and accepting them in one function would read one table two ways (B-4). A BACKLOG M6 row holds reading them package-wide. Unit 7 hydro H-02 asks that the Preconditions say the refusal departs from B-2 until that row is decided, rather than cite B-4 as requiring it. Reverse: read the labels through the `values` map in R `number_or_text` and Python, change fixture row c1 to "?", and add a case for a label that is read. Proposed line, under B-4: "A function reads a term's labels through its `values` map only once every function reading the term does; until then a label is refused as text with no number reading."

Disposition: accept (2026-12-10). `get_confluences` refuses the labels until the BACKLOG M6 row decides reading them package-wide; the Preconditions sentence says the refusal departs from B-2 until then (unit 7 hydro H-02), edited in the next run's remedies unit. The line is added to RULES B-4. Done in this run's close-out in Claude Code, outside the orchestrator.

### R warns on a missing CRS with keys of its own

The disposition (REVIEW_12052026-M6d-run1 item 1) said the error keys gain `languages: [r, python]` and that each `_no_crs` and `_no_crs_python` pair becomes one shared case. A catalog key has one `kind`, and a case has one `raises_key`. So a Python error key cannot also be the R warning, and the pairs cannot merge. Call taken (unit 8): five R-only warning keys beside the error keys (`crs_missing_meters` and four more), as `crs_geographic_degrees` sits beside `crs_geographic`. Each function gains an R-only `_no_crs_warning` case. The cases merge when R stops, in the release after. Reverse: give a case a per-language key, in SPEC S-4, the schema and both harnesses, and drop the five keys. Proposed line, under B-5: "Where R warns for a release and Python raises, R warns with a warning key of its own beside the Python error key, and the two meet in one case when R raises."

Disposition: accept (2026-12-10). Five R-only warning keys beside the Python error keys, each with an R-only `_no_crs_warning` case, merging when R stops in the release after. The line is added to RULES B-5. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

None new in this run.
