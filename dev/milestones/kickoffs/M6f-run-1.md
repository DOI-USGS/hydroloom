# Kickoff: M6f, run 1

Base `776e399` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on description and R behavior units;
claude-sonnet-5.5 for `hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and
`general-task-execution` on mechanical commits, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12052026-M6e-run1.md` and the open BACKLOG rows
(P-5). All six items are dispositioned (five `accept`, the exact-match item `reverse`), and
the maintainer transcribed them in `aca846f`: the B-1, B-4, B-5, and P-1 lines, the SPEC
G-16 edit, and two BACKLOG M6 rows. No `rules:` commit is left for this run. The
maintainer's instruction puts those two rows first, the exact-match change as one follow-up
unit. `Rscript dev/done_check.R M6e` passed at `f6828a2`, so the next units after the two
rows are the next ROADMAP §2 group not at parity: linear referencing (`rescale_measures`,
`add_measures`, `get_hydro_location`, `get_partial_length`, `navigate_connected_paths`,
phase 3), in the order R calls them (`get_hydro_location` and `get_partial_length` call
`rescale_measures`; `add_measures` calls `make_attribute_topology`'s internal topology;
`navigate_connected_paths` calls `get_partial_length`). Their upstream (`hy`, `add_toids`,
`make_attribute_topology`, `index_points_to_lines`, `navigate_network_dfs`) is at parity.
The run logs in `dev/milestones/M6f.md`, as M6d run 1 logged its `is_dendritic` follow-up
in M6d; unit 1's first commit opens it with `## Summary`, `## Plan` (this kickoff's line),
and the `## Log` pointer line, and Log entries are files under `dev/milestones/M6f/log/`.
Effort is high because units 1 and 2 change R behavior under §4 rows and five functions get
a first description with the SPEC G-9 measure conventions binding.

## Units, in dependency order

1. `disambiguate_indexes` exact match first (follow-up) — the BACKLOG M6 row as written:
   the description's Definition paragraph, Algorithm step 5 (a score of exactly 1 as the
   first key, before the 0.6 class), the Binding line, the Postconditions by-name bullet,
   and the Edge cases bullet on Bear Creek and Mill Creek, with the "G-16 does not"
   sentence removed and a `changes/disambiguate_indexes.md` line; R; the case
   `disambiguate_indexes_exact_match` (a "Bear Creek" point at the Bear Creek and Mill
   Creek confluence keeps Bear Creek though Mill Creek is a meter nearer) with its
   R-generated layer, and `_worked_example` and `_confluence` checked for a changed row;
   NEWS and the text of the existing §4 G-16 row in a `plan:` commit; then Python from
   that head. Superseded description sentence: the disposition wins until it lands (P-1).
2. `index_points_to_waterbodies` waterbody alias map (follow-up) — the BACKLOG M6 row as
   written: a waterbody alias map in `hy_vocab.json` (`COMID` and the NHDPlusHR and 3DHP
   waterbody identifier fields as aliases of `wbid` for a waterbody table) with its JSON
   Schema; the waterbodies aligned through it in both languages with I-2 ingest of the
   identifier; the result columns always under the hydroloom names; the `_comid` case and
   the description's Signature, Preconditions, and Edge cases rewritten, with a
   `changes/` line; a new §4 row in a `plan:` commit and NEWS; then Python from that head,
   with the `COMID` result renaming removed from Python (B-5). A source field the builder
   cannot cite from a named source document is left out and named in the Log entry.
3. `rescale_measures` description and cases — first description: the G-9 measure
   conventions (0 downstream, 100 upstream, B-4), the rescaling arithmetic and its range
   checks; cases and fixtures; R-generated expectations; R change where one is decided,
   with a §4 row in a `plan:` commit and NEWS; catalog keys drafted for the M6 read (P-4).
4. `rescale_measures` (Python) — exported; every shared case passes; parity row
   `r, python`.
5. `add_measures` description and cases — first description, which takes the BACKLOG M6
   own-start row (the internal topology excludes a flowline's own start, where 1.3.0
   kept it) as an accident under B-3 and captures it as a case or not, as the row says;
   aggregate-id measures from lengths along an `aggregate_id` (ROADMAP §2); cases,
   fixtures with geometry, R-generated expectations; R change where decided, §4 row and
   NEWS; drafted keys.
6. `add_measures` (Python) — exported; every shared case passes; parity row `r, python`.
7. `get_hydro_location` description and cases — first description: the point at the
   fraction from `from_measure`/`to_measure` along the flowline, G-9 orientation, and any
   kernel named by signature (K-6); cases on `index_points_to_lines` output with geometry;
   R-generated expectations; R change where decided, §4 row and NEWS; drafted keys.
8. `get_hydro_location` (Python) — exported, any named kernel at the description's
   signature; every shared case passes; parity row `r, python`.
9. `get_partial_length` description and cases — first description: the length above and
   below an indexed point on its flowline, units (G-2); cases, R-generated expectations;
   R change where decided, §4 row and NEWS; drafted keys.
10. `get_partial_length` (Python) — exported; every shared case passes; parity row
    `r, python`.
11. `navigate_connected_paths` description and cases — first description: network
    distance between indexed points, the path and its tie rules, the `status` output;
    cases on `index_points_to_lines` output; R-generated expectations; R change where
    decided, §4 row and NEWS; drafted keys.
12. `navigate_connected_paths` (Python) — exported; every shared case passes; parity row
    `r, python`.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Units 1 and 2 (follow-up): builders `general-task-execution` (opus, effort high:
  description sentences, case, R change, NEWS, the §4 text in a `plan:` commit, and in
  unit 2 the vocabulary map), then `hl-implementer` (sonnet, medium) from that head;
  `hl-hydro-reviewer` reads the binding diff since the read SHA below (P-4), and
  `hl-spec-reviewer` on the Python, since both descriptions name a kernel
  (`string_score`; `project_point_to_line`); one fix round on REVISE; `inst/` layers
  committed by the description-side builder; one Log entry each. The unit 1 and unit 2
  briefs list the `should` items of the BACKLOG M6 rows for the same function (unit 6 and
  unit 4 spec S-01 to S-04), to be answered in the response column, not applied.
- Units 3, 5, 7, 9, 11: builder `general-task-execution` (opus, effort high: description,
  cases, fixtures, R-generated expectations, R change, the §4 row in a `plan:` commit,
  NEWS, drafted keys); `hl-hydro-reviewer` reads the whole description (first read), one
  fix round on REVISE; `hl-diff-reviewer` on the R and case parts; `inst/` layers
  committed by the builder. Each builder reports whether its description reads one of the
  four 3DHP fields of the BACKLOG M6 alias row and whether an A-4 code-table row is
  needed.
- Units 4, 6, 8, 10, 12 (Python): builder `hl-implementer` (sonnet, medium); reviewer
  `hl-spec-reviewer` alone, which also works `pr-checklist.md` and runs `pixi run lint`,
  one fix round on REVISE; `inst/` layers staged by the orchestrator into the
  implementer's commit; no follow-up agent.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and any `plan:` commit.

## BACKLOG rows pulled in

- `disambiguate_indexes` by name selects an exact normalized match first (BACKLOG M6;
  unit 1; §4 row exists, its text edited).
- The waterbodies table has no alias map (BACKLOG M6; unit 2; §4 row added).
- `add_measures()` on a table with no `toid` excludes a flowline's own start (BACKLOG M6;
  unit 5; §4 row not needed, B-3 accident, NEWS bullet exists).

Each row leaves BACKLOG in the commit that lands it.

Not pulled in: the Python review-item rows for `index_points_to_lines`,
`index_points_to_waterbodies`, and `disambiguate_indexes` (listed in the unit 1 and 2
briefs, not applied), the four 3DHP aliases (read as each description lands), the A-4
`get_confluences` row (aggregate-flowpath group), the `remedies.json` confirmation read
(waits for R reading the catalog), the WBD benchmark, the `is_dendritic` `numpy.bool_` row
and the R `crs_missing` warning row (functions outside this run), and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| disambiguate_indexes.md | 37b60d5 |
| index_points_to_waterbodies.md | 3558823 |
| rescale_measures.md | none (first read) |
| add_measures.md | none (first read) |
| get_hydro_location.md | none (first read) |
| get_partial_length.md | none (first read) |
| navigate_connected_paths.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity rows read `r, python` for the five functions, with
  `disambiguate_indexes` and `index_points_to_waterbodies` still `r, python` after units
  1 and 2.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: the indexing and linear-referencing groups call for a `py-v0.x` release
  (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`, built from the checkout): report the
  result, which notes come from the environment, and whether the M6e run 1 tests-step
  ERROR (`FAIL 0`, nonzero exit) recurs.
- Done-check: `Rscript dev/done_check.R M6f`.
