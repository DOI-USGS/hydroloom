# Kickoff: M6d, run 1

Base `9ca4cde` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, `hl-diff-reviewer`, and `hl-aggregator`, from the
`model` field of each agent file.

Written by the orchestrator from `REVIEW_11092026-M6c-run3.md` (both items dispositioned
`accept` and applied in `15f0e9d`, `ba9bfe5`, `39cd61e`) and the open BACKLOG rows (P-5).
M6c is closed (`0ace72a`). No review file names the next units, so they are the BACKLOG
`## M6d` row, then the next ROADMAP §2 group not at parity: `make_attribute_topology`
(topology, phase 3), whose upstream (`hy`, `hy_reverse`, `add_toids`) is at parity. This is
the first run with per-unit Log files (`dev/milestones/M6d/log/run1-unit<k>.md`, written by
`pixi run record`). Unit 1's first commit opens `dev/milestones/M6d.md` with `## Summary`,
`## Plan` (this kickoff's line), and the `## Log` pointer line. Effort is high because
`make_attribute_topology` gets a first description and the D-10 endpoint rule binds.

## Units, in dependency order

1. `is_dendritic` `validate_data` type — remedies key and case. A drafted
   `remedies.json` key for a `validate_data` that is not a `bool`, `raised_by`
   `is_dendritic` (Python), the text drafted for the M6 read (P-4); a `[python]` raise
   case with that `raises_key`; the `is_dendritic.md` Remedies row, and the Preconditions
   sentence "Neither is a hydroloom condition", which the key makes false for Python (P-2).
   No R change: R's `NA` stop stays the base error the sentence names.
2. `is_dendritic` (Python) — the check at the Preconditions sentence, raising the unit 1
   key; every shared case passes. Follow-up Python unit.
3. `make_attribute_topology` description and cases — first description: endpoint
   matching of each flowline's end to the other flowlines' starts within `min_distance`,
   the D-10 tie rule (`tie_tol` 1 m, identifier byte order), the terminal fill, and any
   kernel named by signature (K-6) before unit 4; cases and fixtures with geometry (G
   anchors the description cites), R-generated expectations; R change where one is
   decided, with the §4 row and NEWS; catalog keys drafted for the M6 read (P-4).
4. `make_attribute_topology` (Python) — exported, any named kernel at the description's
   signature; every shared case passes; parity row `r, python`.

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (opus, effort medium; one commit opening
  `M6d.md`, one commit for the key, case, and Remedies row); `hl-diff-reviewer` on the
  diff, one fix round on REVISE; `hl-hydro-reviewer` reads the Preconditions diff (P-4).
- Unit 2: `hl-implementer` (sonnet, medium); no reviewer when `pixi run lint` and
  `pixi run test` pass and "Description silent on" is empty, `hl-spec-reviewer` alone
  otherwise; one fix round on REVISE. No `inst/` layers expected.
- Unit 3: builder `general-task-execution` (opus, effort high: description, cases,
  fixtures, R-generated expectations, R change, the §4 row in a `plan:` commit, NEWS,
  drafted keys); `hl-hydro-reviewer` reads the whole description (first read), one fix
  round; `hl-diff-reviewer` on the R and case parts; `inst/` layers committed by the
  builder.
- Unit 4: `hl-implementer` (sonnet, medium); `hl-style-reviewer` and `hl-spec-reviewer`
  on the diff, one fix round on REVISE; a `general-task-execution` follow-up stages any
  `inst/` files the implementer wrote and regenerates parity in R.
- End of run: `general-task-execution` makes the one housekeeping commit (P-2) and any
  `plan:` commit.

Each unit is one Log entry under `dev/milestones/M6d/log/`, written by `hl-aggregator` in
mode `record` before the unit's last commit. A kernel the `make_attribute_topology`
description names is flagged for the second review in its Log entry (ROADMAP M6 Record).

## BACKLOG rows pulled in

- Python `is_dendritic` does not check that `validate_data` is a `bool` (BACKLOG M6d,
  units 1 and 2; §4 row not needed: Python only).
- A-4 code-table row, only if unit 3 adds a `make_attribute_topology` row (BACKLOG M6;
  the row stays open for `get_confluences`).

Not pulled in: the four 3DHP aliases (`make_attribute_topology` reads none), the
`remedies.json` confirmation read (waits for R reading the catalog), the WBD benchmark,
the A-13 pass on `index_points_to_lines`, the PR CI scale job, the HU04 0204 asset, and the
`r-floors` rerun (before `python-port` merges).

## Last logged read per description

| description | read SHA |
| --- | --- |
| is_dendritic.md | frozen (P-4); unit 1 edits one Preconditions sentence and Remedies; reader reads that diff |
| make_attribute_topology.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `make_attribute_topology`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: no release in this run.
- `R CMD check --as-cran` on a tarball built from `git archive`: report the result and which
  notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6d`, reading the `## M6d` BACKLOG section.
