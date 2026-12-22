# Review 2026-12-05: M6d, run 1

Commits `57f9161`..`900c09e` and this file, none pushed. `pixi run test` passes (3975 passed, 122 skipped), `pixi run lint` is clean, R conformance is green (3906 passed), and `pixi run r-check` (`R CMD check --as-cran` on a tarball built from the checkout, not from `git archive`) gives 1 ERROR, 2 WARNINGs and 4 NOTEs, all from the environment: no pdflatex and its leftover `.tex`, `hydrogeofetch` and `geos` not installed, no `tidy`, and an unverifiable clock. `devtools::test()` passes (5227). All four kickoff units landed. `is_dendritic` raises the drafted key `validate_data_not_bool` in Python, and `make_attribute_topology` has a description, 32 cases, an R change under a new ROADMAP §4 row (`min_distance` in meters), and a Python port at parity (`r, python`, 32 cases). The done-check `Rscript dev/done_check.R M6d` fails on two Log cells, `run1-unit4.md` lines 13 and 14 (style S-03, spec SP-01), which item 2 holds. The `remedies.json` read by both readers is not met; the nine keys this run drafted joined the BACKLOG M6 `remedies.json` row. The run added two BACKLOG rows, both under M6: Python `is_dendritic` accepts `numpy.bool_`, which its Preconditions refuse (unit 2 spec S-01, recorded on APPROVED with no later unit editing the function), and `add_measures()` no longer matches a flowline's own start, a B-3 accident with NEWS, left for the `add_measures` description. The unit 3 R change had first reached `add_measures()` through the shared helper and also changed its tie rule; the housekeeping commit `4cc21fb` restored the 1.3.0 tie rule (`meters = NA`) with no case changed.

Workflow steps that failed or needed a hand fix:

- Kickoff: unit 1 named no reader, though the new key made a Preconditions sentence false; amended in `45b514e` before any unit started.
- `pixi run record` (units 1, 2, 4): it has no response option, so the aggregator typed the response cells into the merged findings by hand. A response that starts with "applied" maps to `accept`, so `--tie` was needed for `record` and `—` cells. Windows stripped double quotes from `--summary`, so `run1-unit2.md` was fixed by hand. In unit 4, pixi's shell parser rejected quotes and apostrophes, so the summary was reworded.
- `pixi run merge-findings` (unit 4): it does not renumber ids that collide between two reviewers. The aggregator renamed the spec rows SP-01 to SP-03 by hand.
- Unit 3 builder: the cases with an integer-id outlet were marked shared. Python failed 14 of them, and `6666e5d` marked them `r_only` as the `add_toids` precedent does, with a Python test in `9f16906`.
- `hl-hydro-reviewer` (unit 3): it could not open the GeoPackage fixtures with its tools, so its fixture judgments rest on manifest comments.
- Every sub-agent profile asks for `send_message`, which no sub-agent session had.
- `pixi run r-check` builds from the checkout. The kickoff template's Done-when line says `git archive`.

## Rules proposed

### R with no CRS reads coordinates as meters

A layer with no CRS, or GDAL's undefined Cartesian CRS, gives no factor to meters. R reads the coordinates as meters, as 1.3.0 did, while Python raises `crs_missing` (unit 3 builder, diff D-07; `make_attribute_topology_no_crs` is R-only with a `[python]` sibling). Call taken: R keeps the 1.3.0 behavior, since G-4 names only geographic input and a new R warning is user-visible (B-3). Reverse: an R warning or stop on `crs_missing` under a §4 row, `crs_missing` with `languages: [r, python]`, and one shared raise case. Proposed line, under B-5: "Where Python refuses an input R has always accepted without a word, such as coordinates with no CRS read as meters, R keeps its behavior until a §4 row names the change, and the case is split `r_only` and `[python]` (P-3)."

Disposition: accept the call, not the line (2026-12-05). R keeps reading coordinates with no CRS as meters, and the case stays split `r_only` and `[python]`. The proposed line is not added: B-5 already says R keeps its users' behavior and changes only under B-3, and B-4 says how a case is split when the languages differ (P-1). Since lon/lat coordinates with no CRS give R a plausible wrong answer (B-1), a BACKLOG M6 row holds a §4 change for R to warn on `crs_missing`. Done in this run's close-out in Claude Code, outside the orchestrator.

### A CRS that is neither projected nor geographic but has a unit of length

The `make_attribute_topology.md` Preconditions admit a projected CRS with a length unit and refuse one with no length unit. An engineering CRS in meters or feet is in neither group, and the first Python port raised `crs_missing` on it, whose text then says something false (unit 4 style S-03, spec SP-01; B-2). Call taken: Python admits a CRS that is not geographic and whose axes carry a unit of length, and converts by that unit's factor (`fca78d4`). R already does the same through `st_crs()$ud_unit`. The description's Preconditions gain that clause in the next unit that edits it, and the reader reads that diff. Reverse: raise `crs_missing` again and widen its condition and text to cover a CRS that is not projected. Proposed line, under B-1: "A distance-taking function reads any CRS that is not geographic and has axes in a unit of length as planar, converted by that unit's factor; `crs_missing` is for no CRS or no unit of length."

Disposition: accept (2026-12-05). The line goes in SPEC G-4, the CRS admission row, not under B-1. The `make_attribute_topology.md` Preconditions admit that CRS in this run's close-out, done in Claude Code outside the orchestrator, and the unit 4 style S-03 and spec SP-01 cells read `accept`.

## Citations needed

None.
