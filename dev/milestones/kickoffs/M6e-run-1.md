# Kickoff: M6e, run 1

Base `7c433ce` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on description units; claude-sonnet-5.5
for `hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and `general-task-execution`
on mechanical follow-ups, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12052026-M6d-run1.md` (both items dispositioned
`accept` and applied in `6be2d02`, `d7aee7f`, `0676560`, `7c433ce`) and the open BACKLOG
rows (P-5). `Rscript dev/done_check.R M6d` passes at `7c433ce`, so M6d is closed. The
BACKLOG `## M6d` section is empty and no review file names the next units, so they are the
next ROADMAP §2 group not at parity: indexing (`index_points_to_lines`,
`index_points_to_waterbodies`, `disambiguate_indexes`, phase 3), whose upstream (`hy`,
`sort_network` for `topo_sort`) is at parity. Unit 1's first commit opens
`dev/milestones/M6e.md` with `## Summary`, `## Plan` (this kickoff's line), and the `## Log`
pointer line; Log entries are files under `dev/milestones/M6e/log/`. Effort is high because
each function gets a first description, G-6 to G-8 and G-16 bind, and
`project_point_to_line` and the `disambiguate_indexes` Levenshtein are named kernels.

## Units, in dependency order

1. `index_points_to_lines` description and cases — first description: the candidate
   search within `search_radius` (G-4 units, G-6 to G-8), `aggregate_ids` exclusive with
   `ids`, `id_measure` on every call, `max_matches`, the tie rules and sentinels, and
   `project_point_to_line` named by signature (K-6); cases and fixtures with geometry,
   including the state-plane case (ROADMAP M6, G-4) and the G-7 cases; R-generated
   expectations; the R change under the existing §4 rows "Projection-based point indexing
   in place of nearest vertex" (G-6, with the indexing article's sections G-6 names),
   "Geographic input to distance functions" (G-4) as it reaches this function, and
   "Zero-length geometry yields measure 0 with a warning" (S-6) where it applies, each
   with NEWS; catalog keys drafted for the M6 read (P-4); the A-13 points of the BACKLOG
   row answered in the description.
2. `index_points_to_lines` (Python) — exported, `project_point_to_line` at the
   description's signature; every shared case passes; parity row `r, python`; the
   composed docstring passes A-13 on the BACKLOG row's points.
3. `index_points_to_waterbodies` description and cases — first description:
   point-in-polygon, the multipart refusal, the outlet flowline as the lowest `topo_sort`
   carrying the waterbody's `wbid`, `near_wb_dist` (the description decides whether G-6's
   projection applies, ROADMAP §2), the result with and without `flines`; cases,
   fixtures, R-generated expectations; R change where decided, §4 row and NEWS; drafted
   keys.
4. `index_points_to_waterbodies` (Python) — exported; every shared case passes; parity
   row `r, python`.
5. `disambiguate_indexes` description and cases — first description: G-16, the
   magnitude and name (Levenshtein `string_score`, named by signature, K-6) modes and
   their ties; cases and fixtures on `index_points_to_lines` output, with the G-16 case;
   R-generated expectations; the R change G-16 describes (normalization from
   `abbreviations.json`, the 0.6 rule, the indexing article's by-name paragraph; D-16)
   with a §4 row in a `plan:` commit and NEWS; drafted keys. `abbreviations.json` is
   filled from hydrolink here if it is still the M1 stub (ROADMAP M1).
6. `disambiguate_indexes` (Python) — exported, the Levenshtein kernel at the
   description's signature; every shared case passes; parity row `r, python`.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself and stages Python-generated `inst/` layers where a unit has no
description-side builder (orchestrator.md Recording, Running).

- Units 1, 3, 5: builder `general-task-execution` (opus, effort high: description,
  cases, fixtures, R-generated expectations, R change, the §4 row in a `plan:` commit,
  NEWS, drafted keys); `hl-hydro-reviewer` reads the whole description (first read), one
  fix round on REVISE; `hl-diff-reviewer` on the R and case parts; `inst/` layers
  committed by the builder. Unit 1's first commit opens `M6e.md`.
- Units 2, 4, 6: `hl-implementer` (sonnet, medium); `hl-spec-reviewer` alone, which also
  works `pr-checklist.md` and runs `pixi run lint`; one fix round on REVISE; a
  `general-task-execution` follow-up (sonnet, medium) stages any `inst/` files the
  implementer wrote and regenerates `parity.md` in R.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and any `plan:` commit.

Each unit is one Log entry under `dev/milestones/M6e/log/`. The named kernels
`project_point_to_line` and the Levenshtein are flagged for the second review in their
Log entries (ROADMAP M6 Record).

## BACKLOG rows pulled in

- A-13 language-neutral pass on the composed `index_points_to_lines` docstring, in its
  port (BACKLOG M6; units 1 and 2; §4 row not needed). The row leaves BACKLOG in the
  commit that lands it.

Not pulled in: the four 3DHP aliases (read as each description lands; unit builders
report whether a description reads one), the A-4 `get_confluences` row, the `remedies.json`
confirmation read (waits for R reading the catalog), the WBD benchmark, the `add_measures`
own-start row (waits for its description), the `is_dendritic` `numpy.bool_` row and the R
`crs_missing` warning row (functions outside this run), the PR CI scale job, the HU04 0204
asset, and the `r-floors` rerun.

## Last logged read per description

| description | read SHA |
| --- | --- |
| index_points_to_lines.md | none (first read) |
| index_points_to_waterbodies.md | none (first read) |
| disambiguate_indexes.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity rows read `r, python` for the three functions.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: the indexing group landing calls for a `py-v0.x` release (ROADMAP M6); not
  in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`, built from the checkout): report the
  result and which notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6e`.
