# Kickoff: M6h, run 6

Base `4b963d5` on `python-port` (the maintainer's run 5 texts read applied). Effort high.
Model claude-opus-5.5 for the orchestrator, `hl-hydro-reviewer`, and
`general-task-execution` on the description and R behavior; claude-sonnet-5.5 for
`hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and `general-task-execution` on
the end-of-run commits, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12122026-M6h-run5.md`, the open BACKLOG M6 row,
and the maintainer's message of this run (P-5). The review file holds no item, so no
`rules:` commit is left. The maintainer's message names one unit; nothing from `## After
parity`. The run logs in `dev/milestones/M6h.md` as run 6; its Plan gains this kickoff's
line in the unit's first commit.

## Units, in dependency order

1. `accumulate_downstream` and the `divergence` column beside `divergence_fraction`
   (follow-up, R behavior, §4 row) — the BACKLOG M6 row, first option (B-2 decides it: the
   function does not read `divergence` where the table has `divergence_fraction`, as
   `total = TRUE` already waives the column for the same reason): on the split route with
   `total` false, a table with `divergence_fraction` and no `divergence` column no longer
   stops (R's pre-catalog text, Python `KeyError`); without either column the stop stays.
   The §4 row in a `plan:` commit before the R change; the Preconditions bullet and any
   sentence that lists the columns read; a case on a flownetwork with fractions and no
   `divergence` column, returning the fraction-routed answer; R and Python; NEWS.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself, writing their input files as UTF-8.

- Unit 1: builder `general-task-execution` (opus, effort high) for the §4 row,
  description, case, R, and NEWS, `inst/` layers committed by the builder; then
  `hl-implementer` (sonnet, medium) from that head; `hl-hydro-reviewer` on the binding
  diff since `167e655`, `hl-diff-reviewer` on the R, case, §4 and NEWS part;
  `hl-spec-reviewer` if the implementer's silent list is not empty; one fix round on
  REVISE; one Log entry.
- End of run: `general-task-execution` (sonnet, medium) makes the housekeeping commit
  (P-2) if one is needed and the `plan:` commit that removes the row.

## BACKLOG rows pulled in

- `accumulate_downstream` still requires a `divergence` column beside
  `divergence_fraction` (BACKLOG M6; unit 1; §4 row added).

Not pulled in: every `## After parity` row, the M7 rows, and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| accumulate_downstream.md | 167e655 (M6h run 5 unit 2) |

## Done-when items the script does not check

- Per release: the `py-v0.x` release for the linear-referencing, aggregate-flowpath, and
  geometry groups (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`): report the result and which notes come
  from the environment.
- Done-check: `Rscript dev/done_check.R M6h`, and `Rscript dev/done_check.R M6`.
