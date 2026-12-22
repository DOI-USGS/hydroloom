# Kickoff: M6h, run 4

Base `e416622` on `python-port` (the review file's disposition, `3529b71`, and the BACKLOG
M6 drafted-keys row dispositioned, `e416622`). Effort high. Model claude-opus-5.5 for the
orchestrator, `hl-hydro-reviewer`, and `general-task-execution` on description and R
behavior units; claude-sonnet-5.5 for `hl-implementer`, `hl-spec-reviewer`,
`hl-diff-reviewer`, and `general-task-execution` on text a disposition gives, from the
`model` field of each agent file.

Written by the orchestrator from `REVIEW_12122026-M6h-run3.md`, the open BACKLOG M6 rows,
and the maintainer's message of this run (P-5). The review file's one item (D-01) is
dispositioned and was closed in `3529b71`, so no `rules:` commit is left. The maintainer's
message names the units: the dispositioned remedies keys row in one commit, then the four
BACKLOG M6 rows owned by the M6 run, one unit each; nothing from `## After parity`. The run
logs in `dev/milestones/M6h.md` as run 4; its Plan gains this kickoff's line in unit 1's
commit.

## Units, in dependency order

1. `remedies.json` drafted keys read applied (BACKLOG M6, owner David, dispositioned
   2026-12-12) — in one commit: "EPSG:5070, NAD83 / Conus Albers" in place of "CONUS
   Albers Equal Area" in `dissolve_work_crs_default` and `dissolve_work_crs_required`
   (H-08, every field that carries it: `message`, `message_python`, `r_text`);
   in `hydro_location_measure_number_invalid` the fix sentence "Give each listed row a
   measure from 0 to 100, percent along the flowline from its downstream end, then call
   again." in place of "Give each listed row a number, then call again." (H-02) and the
   clause "and reading the text as missing would stop on a value that was given" dropped
   (H-03); the R warning and `stop()` texts (`R/dissolve_polygons.R`,
   `R/hydro_location_distance.R`) and any testthat or Python assertion that repeats them;
   any description Remedies table that quotes them. The roxygen and `docstrings.json`
   "(CONUS Albers Equal Area)" stays (D-01 accepted, P-4). The BACKLOG row leaves in this
   commit.
2. `dissolve_polygons` Python review items (follow-up) — the BACKLOG M6 row, description
   sentence first: a stop and its key (agent-drafted, P-4) where a `fns` key equals the
   `group_id` column or the geometry column, and where `max_hole_area` or `gap_tolerance`
   is NaN (R `NA`), each in Preconditions and Remedies with a raise case; the R stop where
   R gives the same wrong answer (an accident, B-3, NEWS); then the Python stops and the
   A-13 substitution pairs (with their `EXPECTED_FIRES` counts) for the R names the
   composed docstring carries (`polys`, `list(AreaSqKM = sum)`, "Anything accepted by
   `st_crs`", "Table with geometry or geometry column"). The roxygen is not edited (P-4).
3. `fix_flowdir.md` names `column_name_duplicate` (follow-up, mechanical sync) — the
   BACKLOG M6 row as written: the key added to the Preconditions list of `get_node`'s keys
   and to the Remedies table, as the five `get_node` geometry keys are; no case.
4. `accumulate_downstream` and a `divergence` text with no number reading (follow-up, R
   behavior, §4 row) — the BACKLOG M6 row, first option: a present `divergence` with no
   numeric reading after SPEC I-16 (a title-case "Minor") stops, as `get_confluences`
   does, with `confluences_divergence_not_number` where its text fits or a key drafted
   for it (P-4); a raise case on a "Minor" fixture; R and Python; NEWS; the §4 row in a
   `plan:` commit before the R change. The I-16 case-fold option is not taken: it changes
   every function that reads `divergence`, which is more than this unit.
5. `get_subpath` and a text `length_km` in R (follow-up, R accident) — the BACKLOG M6
   row, first option: R reads a text `length_km` as its number on the axis and not at all
   off it, as Python does since `1a0f1bf` (B-3, NEWS), then the case on
   `get_confluences_worked_example` with `length_km` as text and "unknown" on u1 and u2,
   equal to the numeric network's result. `hl-implementer` only if the case fails in
   Python. The row's `§4: yes` is read as B-3 (an accident, NEWS only).

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Unit 1: builder `general-task-execution` (sonnet, effort medium: text a disposition
  gives), everything in one working tree, left uncommitted; the orchestrator runs the gate
  and makes the one commit. No reviewer (text copied from an accepted disposition);
  `pixi run validate`, `pixi run r-test`, and `pixi run test` are its gate.
- Unit 2: builder `general-task-execution` (opus, effort high) for the description, case,
  key, and R commits, `inst/` layers committed by the builder; then `hl-implementer`
  (sonnet, medium) from that head for the Python stops and the substitution pairs;
  `hl-hydro-reviewer` on the binding diff since `95b5f53`; `hl-spec-reviewer` if the
  implementer's silent list is not empty; one fix round on REVISE; one Log entry.
- Unit 3: builder `general-task-execution` (sonnet, effort medium); no reviewer
  (mechanical sync); `pixi run validate` and `pixi run test` are its gate.
- Unit 4: builder `general-task-execution` (opus, effort high), then `hl-implementer`
  (sonnet, medium) from that head; `hl-hydro-reviewer` on the binding diff since
  `15d7f49`, `hl-diff-reviewer` on the R and case part; `hl-spec-reviewer` if the silent
  list is not empty; one fix round on REVISE; one Log entry.
- Unit 5: builder `general-task-execution` (opus, effort high) for the R change, NEWS,
  and case, `inst/` layers committed by the builder; `hl-diff-reviewer` (no Python);
  `hl-implementer` only if the Python case fails; one Log entry.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and the `plan:` commit that rewrites or removes the rows.

## BACKLOG rows pulled in

- `remedies.json` keys agent-drafted in M6h run 3 (BACKLOG M6; unit 1; §4 row not needed).
- `dissolve_polygons` Python review items (BACKLOG M6; unit 2; §4 row not needed, B-3).
- `fix_flowdir.md` names `column_name_duplicate` (BACKLOG M6; unit 3; §4 row not needed).
- `accumulate_downstream` and a `divergence` text with no number reading (BACKLOG M6;
  unit 4; §4 row added).
- `get_subpath` and a text `length_km` column in R (BACKLOG M6; unit 5; §4 row not
  needed, B-3).

A row leaves BACKLOG in the commit that lands its last part; a row with parts left is
rewritten in that commit to what is left.

Not pulled in: every `## After parity` row, the M7 rows, and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| dissolve_polygons.md | 95b5f53 (M6h run 3 unit 2) |
| fix_flowdir.md | b563221 (M6h run 2 unit 3) |
| accumulate_downstream.md | 15d7f49 (M6h run 3 unit 4) |
| get_subpath.md | 2068c55 (M6h run 3 unit 5) |

## Done-when items the script does not check

- Per release: the `py-v0.x` release for the linear-referencing, aggregate-flowpath, and
  geometry groups (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`): report the result and which notes come
  from the environment.
- Done-check: `Rscript dev/done_check.R M6h`, and `Rscript dev/done_check.R M6`.
