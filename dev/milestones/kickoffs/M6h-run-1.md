# Kickoff: M6h, run 1

Base `cf0db87` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on description and R behavior units;
claude-sonnet-5.5 for `hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and
`general-task-execution` on mechanical commits, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12072026-M6g-run1.md`, the open BACKLOG rows, and
the maintainer's message of this run (P-5). All four items are dispositioned and were
transcribed in `cf0db87`: the B-1, B-4, and B-5 lines, and one BACKLOG M6 row, the axis
recurrence, which the disposition names as one follow-up unit. No `rules:` commit is left
for this run. `Rscript dev/done_check.R M6g` passed at the end of M6g run 1, so the units
after the follow-up are the next ROADMAP §2 group not at parity: the geometry wrappers
(`rename_geometry`, `st_compatibalize`, `get_node`, `fix_flowdir`, `check_valid`, phase 3),
in dependency order: `st_compatibalize` calls `rename_geometry`, and `fix_flowdir` calls
`get_node`. The maintainer holds `dissolve_polygons` and the WBD benchmark for a later run.
The run ends on the BACKLOG M6 Python review-item rows, each a sonnet `hl-implementer`
unit that applies the row's Python parts; a part that adds a manifest case, edits a
description, or changes R stays in its row, which is rewritten to what is left. The run
logs in `dev/milestones/M6h.md`, as M6g run 1 logged its follow-up in M6g; unit 1's first
commit opens it with `## Summary`, `## Plan` (this kickoff's line), and the `## Log`
pointer line, and Log entries are files under `dev/milestones/M6h/log/`. Effort is high
because unit 1 changes R behavior under a §4 row and binding sentences in three frozen
descriptions, and five functions get a first description.

## Units, in dependency order

1. Aggregate flowpath axis recurrence (follow-up) — the BACKLOG M6 row as written: the
   `get_confluences` axis Definition and the `add_hydro_location_distance` and
   `index_hydro_location_distance` descriptions bind `from_km` of f(j) = `from_km` of
   f(j − 1) + `length_km` of f(j − 1) in float64 and drop the platform sentences, with a
   `changes/<function>.md` line each; R `aggregate_flowpath_axis()` replaces `cumsum` with
   the recurrence under a §4 row in a `plan:` commit, with NEWS; the `new_hope` layers of
   the two distance functions and any `get_confluences` layer that changes regenerated
   from R, the nearest hydro locations that move listed for the Log entry; then Python from
   that head: `chain_axis` takes a plain float64 running sum, `_kernels/running.py` and its
   tests are deleted. The BACKLOG M6 row "A manifest case that pins the aggregate flowpath
   axis arithmetic" is read against the new binding and either closed by a case on a chain
   whose float64 recurrence differs from the exact sum, or rewritten.
2. `rename_geometry` description and cases — first description; cases and fixtures,
   R-generated expectations; R change where decided, with a §4 row in a `plan:` commit and
   NEWS; drafted keys.
3. `rename_geometry` (Python) — exported; every shared case passes; parity row
   `r, python`.
4. `st_compatibalize` description and cases — first description (the CRS transform and
   the geometry column name of the second table); as unit 2.
5. `st_compatibalize` (Python).
6. `get_node` description and cases — first description (`position` start or end, one
   point per line, multipart lines as R reads them); as unit 2.
7. `get_node` (Python).
8. `fix_flowdir` description and cases — first description (the reversal test against
   the downstream flowline's start or the upstream flowline's end, `fn_list`, a terminal
   or headwater flowline); as unit 2.
9. `fix_flowdir` (Python).
10. `check_valid` description and cases — first description (`make_valid`, the parts kept
    by geometry type, `out_prj`, `sf` and `sfc` input); as unit 2.
11. `check_valid` (Python).
12. Python `is_dendritic` accepts `numpy.bool_` — the check narrows to `bool`, since the
    Preconditions bind it (P-1).
13. Python `index_points_to_lines` review items — the whole row; numpy integers stop, as
    unit 12 (P-1).
14. Python `index_points_to_waterbodies` review items — the Python parts: tests compared
    with a second call (S-7), the permutation property over both tables, a repeated
    waterbody identifier test, `_require_geometry` once, the Python test of a table with
    both `NHDPlusID` and `Permanent_Identifier`; the `_nhdplushr` case stays in the row.
15. Python `disambiguate_indexes` review items — the Python parts: `string_score` raises
    from a catalog key (A-10), tests (S-7), "Bear Creek" in `NAMES`; the three manifest
    cases and the A-13 Docstring sentence stay in the row.
16. Python `add_measures` review items — the whole row, the repeated-row edge case as a
    Python test.
17. Python `get_hydro_location` follow-up review items — S-01 and S-02; H-02 and H-03
    stay in the row.
18. Python `navigate_connected_paths` tests — S-01 and S-02 of the R review-item row;
    the R parts and the raise case stay in the row.
19. Python helper reuse in `hydro_location_distance.py` — the whole row.
20. Python `get_subpath` review items — the Python side: the A-13 substitution
    exemption for `get_subpath` with `EXPECTED_FIRES` updated (a roxygen rewording is the
    maintainer's, P-4), S-04, S-05, and the shared multipart cut helper with
    `get_hydro_location` (S-06); the description side stays in the row.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Unit 1 (follow-up): builders `general-task-execution` (opus, effort high: description
  sentences, R change, NEWS, the §4 row in a `plan:` commit, regenerated layers, the
  arithmetic case where one is added), then `hl-implementer` (sonnet, medium) from that
  head; `hl-hydro-reviewer` reads the binding diff of the three descriptions since
  `cf0db87` (P-4); `hl-spec-reviewer` because the descriptions name the axis kernel by
  signature (K-6); one fix round on REVISE; `inst/` layers committed by the
  description-side builder; one Log entry.
- Units 2, 4, 6, 8, 10: builder `general-task-execution` (opus, effort high: description,
  cases, fixtures, R-generated expectations, R change, the §4 row in a `plan:` commit,
  NEWS, drafted keys); `hl-hydro-reviewer` reads the whole description (first read), one
  fix round on REVISE; `hl-diff-reviewer` on the R and case parts; `inst/` layers
  committed by the builder. Each builder reports whether an A-4 code-table row is needed
  and whether its description reads one of the four 3DHP fields of the BACKLOG M6 alias
  row.
- Units 3, 5, 7, 9, 11 (Python): builder `hl-implementer` (sonnet, medium); reviewer
  `hl-spec-reviewer` alone, which also works `pr-checklist.md` and runs `pixi run lint`,
  one fix round on REVISE; `inst/` layers staged by the orchestrator into the
  implementer's commit; no follow-up agent.
- Units 12 to 20 (Python follow-ups): builder `hl-implementer` (sonnet, medium); reviewer
  by orchestrator.md Running: none when lint and test pass, the silent list is empty, and
  no binding sentence changed, else `hl-spec-reviewer`; one fix round on REVISE; a catalog
  key the unit needs is staged by the orchestrator into the implementer's commit and
  listed for the M6 read.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and any `plan:` commit.

## BACKLOG rows pulled in

- The aggregate flowpath axis recurrence (BACKLOG M6; unit 1; §4 row added).
- A manifest case that pins the aggregate flowpath axis arithmetic (BACKLOG M6; unit 1;
  §4 row not needed).
- Python `is_dendritic` `numpy.bool_` (BACKLOG M6; unit 12).
- Python `index_points_to_lines` review items (BACKLOG M6; unit 13).
- Python `index_points_to_waterbodies` review items, Python parts (BACKLOG M6; unit 14).
- Python `disambiguate_indexes` review items, Python parts (BACKLOG M6; unit 15).
- Python `add_measures` review items (BACKLOG M6; unit 16).
- `get_hydro_location` follow-up review items, S-01 and S-02 (BACKLOG M6; unit 17).
- `navigate_connected_paths` R review items, Python S-01 and S-02 (BACKLOG M6; unit 18).
- Python helper reuse in `hydro_location_distance.py` (BACKLOG M6; unit 19).
- `get_subpath` review items, Python side (BACKLOG M6; unit 20).

A row leaves BACKLOG in the commit that lands its last part; a row with parts left is
rewritten in that commit to what is left. None of units 12 to 20 needs a §4 row.

Not pulled in: `dissolve_polygons` and the WBD benchmark (held by the maintainer); the
A-4 code-table row (read as each description lands); the four 3DHP aliases and the
flowline `wbid` aliases; the `remedies.json` confirmation read; the R `crs_missing`
warning row; the `rescale_measures` infinite-value row; the infinite or negative
`length_km` row; and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| get_confluences.md | 8bc249a (changed since in unit 6 fix round to 4123bbc; the binding diff is read from cf0db87) |
| add_hydro_location_distance.md | be3e2ad (changed since to 4123bbc; read from cf0db87) |
| index_hydro_location_distance.md | 5da46e5 (fix round to 4123bbc; read from cf0db87) |
| rename_geometry.md | none (first read) |
| st_compatibalize.md | none (first read) |
| get_node.md | none (first read) |
| fix_flowdir.md | none (first read) |
| check_valid.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity rows read `r, python` for the five wrappers, with the
  aggregate-flowpath four still `r, python` after unit 1.
- `dissolve_polygons`: held for a later run; report as not met.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: the linear-referencing, aggregate-flowpath, and geometry groups call for a
  `py-v0.x` release (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`, built from the checkout): report the
  result and which notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6h`.
