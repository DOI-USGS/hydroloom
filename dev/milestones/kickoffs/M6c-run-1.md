# Kickoff: M6c, run 1

Base `7bce3d6` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file.

Written by the orchestrator from `REVIEW_11072026-M6b-run5.md` (one item dispositioned: the
Pfafstetter code type stays R `double`, Python `float64`, and the proposed line goes under
B-4; the per-terminal coding stands; of the citations needed, the flowline fill and the
per-terminal coding are hydroloom's own rules, and the other three wait for the maintainer)
and the open BACKLOG M6 rows (P-5). The M6c done-check failed on one Log cell (M6c.md line 51,
B-03), which unit 1 fills, and on BACKLOG M6 rows that belong to later functions. The run
finishes the M6c function group with `accumulate_downstream` (units 2 and 3) and
`navigate_hydro_network` (units 4 and 5), whose upstreams (`get_bridge_flowlines`,
`add_levelpaths`, `add_pathlength`) are at parity. The `py-v0.x` release for phases 1 and 2
is not a unit: it waits for the `remedies.json` read and the per-release `scale` and `bench`
records. All units log in `dev/milestones/M6c.md`, whose Plan gets this kickoff's line in
unit 1's first commit. Effort is high because both functions get a first description and
`navigate_hydro_network` names a kernel flagged for the second review.

## Units, in dependency order

1. REVIEW_11072026-M6b-run5 disposition and citations. (a) `rules:` the B-4 line ("A code
   whose digits carry its meaning, as a Pfafstetter code, is a whole number stored as R
   `double` and Python `float64`; I-9's integer type covers counts, orders, and sort
   positions."), with REVIEW_11072026-M6b-run5 as its source; the M6c.md cell at line 51
   (B-03) reads `B-4`. (b) `add_pfafstetter.md`, non-binding sections only: References and
   Definition say the fill from the first coded flowline downstream and the per-terminal
   coding are hydroloom's own rules (Verdin and Verdin code areas and number a continent's
   coastal basins along the coastline), in place of a citation; the Changes line on the type
   cites B-4 in place of "an item for the unit's review file"; the other three citations stay
   needed.
2. `accumulate_downstream` description and cases — first description (dendritic triangular
   solve, bridge-aware `total = TRUE` on non-dendritic input), naming any kernel by signature
   (K-6) before unit 3; cases and fixtures, R-generated expectations; R change where one is
   decided, with the §4 row and NEWS; the missing-value stop (BACKLOG M6, §4 row "Missing
   `weight_attribute` raises naming the row"), with `missing_weight.gpkg` as a raise case and
   the §4 row closed; the `bridge_junctions_unrepresentable` route rethrown with ids, or the
   positions mapped back, and `raised_by` filled; catalog keys drafted for the M6 read (P-4);
   the A-13 roxygen pass for `accumulate_downstream`.
3. `accumulate_downstream` (Python) — exported, any named kernel at the description's
   signature; every shared case passes; parity row `r, python`; phase-1 cases whose
   `prepare` or conversion route is `accumulate_downstream` go `[r, python]` with it.
4. `navigate_hydro_network` description and cases — first description naming the
   navigation kernel by signature (K-6), the UT, UM, DM, and DD modes with distance limits;
   the G-3 units conformance case (ROADMAP M6 Deliverable); cases and fixtures,
   R-generated expectations; R change where one is decided, with the §4 row and NEWS;
   catalog keys drafted for the M6 read (P-4).
5. `navigate_hydro_network` (Python) — exported, the kernel at the description's
   signature; every shared case passes; parity row `r, python`; phase-1 cases whose
   `prepare` or conversion route is `navigate_hydro_network` go `[r, python]` with it.

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit, one commit for the M6c Plan
  line and the Log cell, one description commit for the non-binding edits);
  `hl-style-reviewer` on the diff, one fix round on REVISE. No reader: no binding section
  changes.
- Units 2 and 4: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change, the §4 row in a `plan:` commit, NEWS, catalog keys
  drafted for the M6 read, P-4); `hl-hydro-reviewer` reads the whole description (first
  read), one fix round; `hl-style-reviewer` on the R diff; `inst/` layers committed by the
  builder.
- Units 3 and 5: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round on REVISE. A `general-task-execution`
  follow-up stages the implementer's `inst/` files and regenerates parity in R.

Each unit is one Log entry in `dev/milestones/M6c.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit. The `navigate_hydro_network` kernel is flagged for
the second review in its Log entry (ROADMAP M6 Record), and so is any kernel the
`accumulate_downstream` description names.

## BACKLOG rows pulled in

- R `accumulate_downstream()` on a missing value in `var` stops naming the flowlines by
  `id` (BACKLOG M6; §4 row exists, closed in unit 2).
- `remedies.json` row, the `accumulate_downstream` part only: `bridge_junctions_unrepresentable`
  reached through `get_bridge_flowlines()` with positions for ids (BACKLOG M6; the row
  stays open for the readers' read).
- A-13 language-neutral pass, the `accumulate_downstream` docstring only (BACKLOG M6; the
  row stays open for `index_points_to_lines`).
- Four 3DHP Flowline aliases, only for a field units 2 or 4 read (BACKLOG M6; D3-205).

Not pulled in: the A-4 code-table row (`get_confluences` only), the readers' read of
`remedies.json`, the Python `is_dendritic` `validate_data` type check, the PR CI scale job,
the WBD benchmark, the HU04 0204 asset (Owner David), the article build for
`non-dendritic.Rmd` and `network_navigation.Rmd`, and the `sf (>= 1.0-8)` floor.

## Last logged read per description

| description | read SHA |
| --- | --- |
| add_pfafstetter.md | `18f0cb4` (first read); frozen (P-4); unit 1 edits non-binding sections only; no reader |
| accumulate_downstream.md | none (first read) |
| navigate_hydro_network.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `accumulate_downstream` and
  `navigate_hydro_network`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on a tarball built from `git archive`: report the result and which
  notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6c`, reading the `## M6` BACKLOG section.
