# Kickoff: M6h, run 2

Base `26e3d73` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on key drafting, description and R
behavior units, and the benchmark; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-diff-reviewer`, `hl-modeler-reader`, and `general-task-execution`
on mechanical commits, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12092026-M6h-run1.md`, the open BACKLOG M6 rows,
and the maintainer's message of this run (P-5). All five items are dispositioned and were
transcribed in `849f620` and `26e3d73` (the P-3, B-2, B-5, and B-1 lines, the `get_node`
id-naming row, the per-row kept dimension in the `check_valid` row), so no `rules:` commit
is left. The maintainer's message names the units: the eight BACKLOG M6 rows, the
`remedies.json` read first with the text-divergence and `get_node` keys drafted into it,
then the WBD benchmark as its own unit, then the other six rows; nothing from `## After
parity`. `dissolve_polygons` is not a unit: the benchmark is the one ROADMAP M6 names
"before `dissolve_polygons`", and the description and port of `dissolve_polygons` come in a
later run that reads the benchmark note. The run logs in `dev/milestones/M6h.md` as run 2;
its Plan gains this kickoff's line in unit 1's first commit. Effort is high because units 3
to 8 change R behavior or binding sentences, four under a §4 row.

## Units, in dependency order

1. `remedies.json` drafted keys and the read by both readers. First, one commit drafting
   into `inst/extdata/remedies.json` (agent-drafted, P-4): `confluences_divergence_not_number`
   and `hydro_location_distance_number_invalid` from the drafts in
   `.kiro/workflow-output/get_subpath/followup-notes.md`, with `raised_by` as the BACKLOG
   text-divergence row gives it; and the `get_node` id form of the empty-geometry and
   geometry-type stops (REVIEW_12092026-M6h-run1 item 3, B-2), either as an id-form text
   in `get_node_geometry_empty` and `get_node_geometry_type_invalid` or as two keys beside
   them, whichever keeps every existing `r_text` true at the commit (the count form stands
   until unit 3, P-1). Every test stays green: a drafted text R does not yet raise is not
   asserted by any test until its unit. Then `hl-hydro-reviewer` (moment `docs`) and
   `hl-modeler-reader` read every key added or changed in `git diff 39cd61e <draft SHA> --
   inst/extdata/remedies.json` (the last read was M6c run 2 unit 7, applied through
   `39cd61e`), less the four the maintainer accepted on 2026-12-05 (`needs_one_toid`,
   `levelpath_cycle`, `needs_one_row_per_id`, `node_rows_repeated`), and confirm each
   against the descriptions that raise it. They also answer the reader findings the
   BACKLOG row holds: the in-row proposals (M6f, M6g, M6h run 1) and the nine M3 findings
   copied to `.kiro/workflow-output/M6h-run-2/unit-1/held-findings.md`, each still holds
   or not at the current text. Findings are proposals for the maintainer's text (P-4); no
   agent edits `remedies.json` from them.
2. WBD dissolve benchmark (VERIFICATION §5, "WBD dissolve benchmark"; ROADMAP M6). WBD
   HUC12 polygons for several HUC2 regions, dissolved to HUC8 and HUC4; `union_all`,
   `coverage_union_all`, and `GeoDataFrame.dissolve` in Python against `sf::st_union` and
   the `geos` path in R, on wall time, validity, and hole and gap counts before and after
   the fill steps of R `dissolve_polygons`; the same inputs through `check_valid` as it
   now stands (M6h run 1 unit 10), counting the rows that come back empty or from a
   `GEOMETRYCOLLECTION`. The result is a note under `benchmarks/` and the scripts that
   produced it, not a test. The BACKLOG row is rewritten to what is left for the
   `dissolve_polygons` unit (what it does with an empty catchment, G-13); the
   `check_valid.md` Edge cases sentence on what `dissolve_polygons` receives moves to
   unit 5. If the WBD data cannot be fetched, the unit is skipped (P-5) and the row stays.
3. `get_node` id naming (follow-up) — the BACKLOG row as written: R `check_get_node` and
   the Python check name `id` values where the table has an `id` and the count and types
   otherwise, with the unit 1 keys; one case for each form, the count-form cases kept;
   Edge cases say which form a table gets; the `test_utils.R` assertions follow.
4. Text `divergence`, `id_measure`, `distance_km` (follow-up) — the BACKLOG row: R's
   behavior on the same input checked first on the description side. A value with no
   numeric reading is refused (B-1, B-2: a coding with no physical reading), so the stops
   with the unit 1 keys land in R where R reads it as missing (§4 row in a `plan:` commit,
   NEWS) and in Python; a raise case for each; the two pinning tests change. If R already
   stops, Python follows R's text and the keys' `r_text`.
5. `check_valid` (follow-up) — the BACKLOG row: Definition step 3 to each row's own input
   dimension (REVIEW_12092026-M6h-run1 item 5), the §4 row (ROADMAP §4, `check_valid`)
   rewritten in a `plan:` commit, R with NEWS, the `check_valid_collections` layers
   regenerated; the cases D-01 to D-03; Edge cases for H-01 to H-03 and the unit 2
   sentence on what `dissolve_polygons` receives; H-04's catchment coverage case where a
   fixture under 1 MiB serves; then Python: per-row dimension, S-01 (composer or roxygen
   correctness, not `docstrings.json`), S-02 to S-04.
6. `navigate_connected_paths` R items — the BACKLOG row: the cycle check before the empty
   return in R with NEWS (B-3 accident), the raise case on the cycle fixture with outlets
   `["1", "1"]`, `is.null(outlets)` in `connected_paths_pairs()` with a testthat
   expectation. Python already raises; `hl-implementer` runs only if the shared case fails.
7. Infinite or negative `length_km` on the aggregate flowpath axis (follow-up) — the
   BACKLOG row as written: the Definition sentence in `get_confluences.md`, the
   `get_subpath.md` Preconditions sentence rewritten, the §4 row in a `plan:` commit, the
   R stop moved into `aggregate_flowpath_axis`, `raised_by` of
   `aggregate_flowpath_length_invalid` gaining the three functions, a raise case for each
   on `get_subpath_length_infinite` and `_length_negative`; then Python: the stop in the
   shared axis helper.
8. R `crs_missing` warning (follow-up) — the BACKLOG row: a §4 row in a `plan:` commit
   (REVIEW_12052026-M6d-run1 item 1: R warns on a missing or undefined CRS for one minor
   release, then stops), R warnings with NEWS in `make_attribute_topology`,
   `index_points_to_lines`, `index_points_to_waterbodies`, `add_measures`, and
   `get_hydro_location`, R keeping every 1.3.0 reading during the warning release (B-5);
   each key gains `languages: [r, python]` with its `r_text`; the `_no_crs` and
   `_no_crs_python` cases become one case each where the harness can compare an R warning
   and a Python raise, else stay apart with the R case asserting the warning. Python
   changes only if a case fails.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Unit 1: builder `general-task-execution` (opus, effort high) for the drafted keys, one
  commit; then `hl-hydro-reviewer` (moment `docs`) and `hl-modeler-reader` in parallel on
  that SHA, findings under `.kiro/workflow-output/M6h-run-2/unit-1/`; record only, no fix
  round. Every disposition cell is the maintainer's (P-4) and stays `—`; the review file
  carries them as one item.
- Unit 2: builder `general-task-execution` (opus, effort high); no reviewer: the diff is
  benchmark scripts and a note, no package code and no contract file; its gate is the
  scripts running end to end and `pixi run lint`.
- Units 3, 4, 5, 7 (follow-ups): builders `general-task-execution` (opus, effort high:
  description sentences, R change, §4 row, NEWS, cases, R-generated layers committed by
  the builder), then `hl-implementer` (sonnet, medium) from that head; reviewer by
  orchestrator.md Running: `hl-hydro-reviewer` on the binding diff since the read SHA
  below where a binding sentence changed, `hl-spec-reviewer` where the implementer's
  silent list is not empty or the description names a kernel (unit 7, K-6); one fix round
  on REVISE; one Log entry.
- Units 6 and 8: builder `general-task-execution` (opus, effort high); `hl-diff-reviewer`
  on the R and case parts; `hl-hydro-reviewer` on a binding diff if one changed;
  `hl-implementer` only if a shared case fails in Python; one fix round on REVISE.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and the `plan:` commit that rewrites or removes the eight rows.

## BACKLOG rows pulled in

- `remedies.json`: the read by both readers (BACKLOG M6; unit 1; §4 row not needed; the
  row stays open for the maintainer's disposition of the read).
- WBD dissolve benchmark (BACKLOG M6; unit 2; §4 row not needed).
- `get_node` stops name `id` values (BACKLOG M6; units 1 and 3; §4 row not needed).
- A text `divergence`, `id_measure`, or `distance_km` (BACKLOG M6; units 1 and 4; §4 row
  added if R changes).
- `check_valid` review items (BACKLOG M6; unit 5; the existing §4 row rewritten).
- `navigate_connected_paths` R review items (BACKLOG M6; unit 6; §4 row not needed, B-3).
- An infinite or negative `length_km` (BACKLOG M6; unit 7; §4 row added).
- R `make_attribute_topology()` and four others read no CRS as meters (BACKLOG M6; unit 8;
  §4 row added).

A row leaves BACKLOG in the commit that lands its last part; a row with parts left is
rewritten in that commit to what is left.

Not pulled in: every `## After parity` row, the M7 rows, and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| get_node.md | 63df00c (M6h run 1 unit 6) |
| get_confluences.md | 950ad01 (M6h run 1 unit 1) |
| add_hydro_location_distance.md | 950ad01 (M6h run 1 unit 1) |
| index_hydro_location_distance.md | 950ad01 (M6h run 1 unit 1) |
| get_subpath.md | c62e432 (M6g run 1 unit 8) |
| check_valid.md | aa55ba6 (M6h run 1 unit 10) |
| navigate_connected_paths.md | a0f9677 (M6f run 1 unit 11) |
| make_attribute_topology.md | a0d23ad (M6d run 1 unit 3) |
| index_points_to_lines.md | 684ea41 (M6e run 1 unit 1) |
| index_points_to_waterbodies.md | 3558823 (M6e run 1 unit 3) |
| add_measures.md | 8738917 (M6f run 1 unit 5) |
| get_hydro_location.md | 94499ee (M6f run 1 unit 7) |

## Done-when items the script does not check

- `remedies.json` read by both readers dispositioned in the Log: the read lands in unit 1;
  the disposition is the maintainer's, so report it as not met.
- `dissolve_polygons`: not in this run; report as not met.
- Per release: the `py-v0.x` release for the linear-referencing, aggregate-flowpath, and
  geometry groups (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`): report the result and which notes come
  from the environment.
- Done-check: `Rscript dev/done_check.R M6h`, and `Rscript dev/done_check.R M6` for the
  eight rows.
