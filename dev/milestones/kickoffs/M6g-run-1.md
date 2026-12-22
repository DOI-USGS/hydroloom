# Kickoff: M6g, run 1

Base `08c7d4c` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on description and R behavior units;
claude-sonnet-5.5 for `hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and
`general-task-execution` on mechanical commits, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12062026-M6f-run1.md` and the open BACKLOG rows
(P-5). All ten items are dispositioned, and the maintainer transcribed them in `1b616de`:
the B-1, B-4, and P-3 lines, the SPEC A-9 keyword sentence, and one BACKLOG M6 row, the
`get_hydro_location` `id_measure` reading, which the disposition names as the follow-up
unit. No `rules:` commit is left for this run. `Rscript dev/done_check.R M6f` passed at
`ec47672`, so the units after the follow-up are the next ROADMAP §2 group not at parity:
aggregate-flowpath referencing (`get_confluences`, `add_hydro_location_distance`,
`index_hydro_location_distance`, `get_subpath`, phase 3). The four share R's internal
`aggregate_flowpath_axis()` (cumulative `length_km` per `aggregate_id`, bottom first), and
the hydro-location tables the two distance functions read are, in their examples,
`get_confluences()` output, so `get_confluences` goes first. Their upstream (`hy`,
`add_toids`, `make_node_topology`, `sort_network`) is at parity. The run logs in
`dev/milestones/M6g.md`, as M6f run 1 logged its follow-ups in M6f; unit 1's first commit
opens it with `## Summary`, `## Plan` (this kickoff's line), and the `## Log` pointer line,
and Log entries are files under `dev/milestones/M6g/log/`. Effort is high because unit 1
changes R behavior under a §4 row and four functions get a first description with the G-9
placement and sign rules and the D-17 tie binding.

## Units, in dependency order

1. `get_hydro_location` reads `id_measure` (follow-up) — the BACKLOG M6 row as written:
   where `aggregate_id_measure` is absent, the position is `id_measure` on its flowline,
   measures 0 at the outlet and 100 at the inlet (G-9), and
   `hydro_location_indexes_columns_missing` names only a missing `id` or a row with
   neither measure; the description's Signature `indexes` row, the Preconditions bullet,
   and the Edge cases sentence, with a `changes/get_hydro_location.md` line; R; the case
   `get_hydro_location_id_measure` on `index_points_to_lines` output from a network
   without aggregate measures, with its R-generated layer, and the existing layers checked
   for a changed row; the §4 row in a `plan:` commit and NEWS; then Python from that head,
   which also applies the BACKLOG M6 `get_hydro_location` Python review-item row (unit 8
   spec S-01, S-02). The `hydro_location_indexes_columns_missing` text changes with the
   stop (agent-drafted, for the M6 read, P-4).
2. `get_confluences` description and cases — first description: the confluence rows of
   the aggregate flowpath axis, both representations (`hy_topo`, `hy_node`); the builder
   decides whether the description names the axis as a kernel by signature (K-6), and
   where it does the three later descriptions cite it; cases and fixtures, R-generated
   expectations; R change where decided, with a §4 row in a `plan:` commit and NEWS;
   catalog keys drafted for the M6 read (P-4); the A-4 code-table row for
   `get_confluences` corrected (BACKLOG M6 A-4 row).
3. `get_confluences` (Python) — exported, any named kernel at the description's
   signature; every shared case passes; parity row `r, python`.
4. `add_hydro_location_distance` description and cases — first description: the signed
   distance along the aggregate flowpath from each index to its nearest hydro location,
   G-9 placement and sign rules, the D-17 tie, the `status` values; cases on
   `index_points_to_lines` and `get_confluences` output; R-generated expectations; R
   change where decided, §4 row and NEWS; drafted keys.
5. `add_hydro_location_distance` (Python) — exported; every shared case passes; parity
   row `r, python`.
6. `index_hydro_location_distance` description and cases — first description: positions
   given as distance from a hydro location, placed back on the aggregate flowpath, the
   same axis and sign rules; cases; R-generated expectations; R change where decided, §4
   row and NEWS; drafted keys.
7. `index_hydro_location_distance` (Python) — exported; every shared case passes; parity
   row `r, python`.
8. `get_subpath` description and cases — first description: the flowlines between two
   positions on the axis, `snap_m` in meters (G-2), and the optional geometry cut (G-11;
   R `lwgeom::st_linesubstring()`, Python `shapely.ops.substring`); cases with geometry
   where the cut is compared; R-generated expectations; R change where decided, §4 row
   and NEWS; drafted keys.
9. `get_subpath` (Python) — exported; every shared case passes; parity row `r, python`.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Unit 1 (follow-up): builders `general-task-execution` (opus, effort high: description
  sentences, case, R change, NEWS, the §4 row in a `plan:` commit, the drafted key text),
  then `hl-implementer` (sonnet, medium) from that head; `hl-hydro-reviewer` reads the
  binding diff since the read SHA below (P-4); `hl-spec-reviewer` only if the
  implementer's "Description silent on" is not empty, since the description names no
  kernel; one fix round on REVISE; `inst/` layers committed by the description-side
  builder; one Log entry.
- Units 2, 4, 6, 8: builder `general-task-execution` (opus, effort high: description,
  cases, fixtures, R-generated expectations, R change, the §4 row in a `plan:` commit,
  NEWS, drafted keys); `hl-hydro-reviewer` reads the whole description (first read), one
  fix round on REVISE; `hl-diff-reviewer` on the R and case parts; `inst/` layers
  committed by the builder. Each builder reports whether its description reads one of the
  four 3DHP fields of the BACKLOG M6 alias row and whether an A-4 code-table row is
  needed.
- Units 3, 5, 7, 9 (Python): builder `hl-implementer` (sonnet, medium); reviewer
  `hl-spec-reviewer` alone, which also works `pr-checklist.md` and runs `pixi run lint`,
  one fix round on REVISE; `inst/` layers staged by the orchestrator into the
  implementer's commit; no follow-up agent.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and any `plan:` commit.

## BACKLOG rows pulled in

- `get_hydro_location` stops on an index with no `aggregate_id_measure` (BACKLOG M6;
  unit 1; §4 row added).
- Python `get_hydro_location` review items (BACKLOG M6; unit 1, Python part; §4 row not
  needed).
- A-4 code table rows corrected as each description lands, the `get_confluences` part
  (BACKLOG M6; unit 2; §4 row not needed). The row stays for the rest of its list.

Each row leaves BACKLOG in the commit that lands it.

Not pulled in: the R `navigate_connected_paths` cycle-before-empty and `NULL` outlets row,
the `rescale_measures` infinite-value row, and the Python review-item rows for
`index_points_to_lines`, `index_points_to_waterbodies`, `disambiguate_indexes`,
`add_measures`, and `navigate_connected_paths` (functions outside this run); the four 3DHP
aliases (read as each description lands); the flowline `wbid` aliases; the
`remedies.json` confirmation read (waits for R reading the catalog); the WBD benchmark;
the `is_dendritic` `numpy.bool_` row and the R `crs_missing` warning row; and the Any
time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| get_hydro_location.md | 94499ee (fix round to 39a8034; the binding diff is read from 39a8034) |
| get_confluences.md | none (first read) |
| add_hydro_location_distance.md | none (first read) |
| index_hydro_location_distance.md | none (first read) |
| get_subpath.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity rows read `r, python` for the four functions, with
  `get_hydro_location` still `r, python` after unit 1.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: the linear-referencing and aggregate-flowpath groups call for a `py-v0.x`
  release (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`, built from the checkout): report the
  result and which notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6g`.
