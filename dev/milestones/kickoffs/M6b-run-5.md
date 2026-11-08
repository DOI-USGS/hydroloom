# Kickoff: M6b, run 5

Base `e1d2ab1` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file.

Written by the orchestrator from `REVIEW_11072026-M6b-run4.md` (two items dispositioned:
`add_return_divergence` reversed to NHDPlus `RtnDiv` as a B-1 fix in R, with no B-3 line;
the builder-call line accepted under P-2; the `RtnDiv`, `StreamOrde` equals `StreamCalc`,
and river-profile citations resolved by section) and the open BACKLOG M6 rows (P-5). The
M6b done-check failed on the ten Log cells that review file holds, which unit 1 fills, and
on BACKLOG M6 rows that belong to later functions. The first disposition changes the frozen
`add_return_divergence` description by instruction (P-1, P-4) in units 2 and 3. The run then
opens the M6c group with `add_pfafstetter` (units 4 and 5), the first named kernel of the
group (ROADMAP M6 Record), whose upstream `add_levelpaths` is at parity. Units 1 to 3 log in
`dev/milestones/M6b.md`; units 4 and 5 log in `dev/milestones/M6c.md`, whose Plan gets this
kickoff's line in unit 4's first commit. `accumulate_downstream` is the next run's. Effort is
high because the run carries a binding change to a frozen description and the first read of
a named-kernel description.

## Units, in dependency order

1. REVIEW_11072026-M6b-run4 dispositions and citations. (a) `rules:` the P-2 line of item 2
   ("A builder call on citation form, where a NEWS bullet or §4 row sits, the anchors a §4
   row cites, fixture-index text, or the wording of a step that does not bind is the
   builder's; its Log cell reads `P-2`, and a citation only the maintainer can supply goes
   under Citations needed."), with REVIEW_11072026-M6b-run4 as its source; M6b.md cells at
   lines 696, 699, 700, 733, 792, 794, 795, 870, and 880 read `P-2`, and the cell at line
   871 (B-15) reads `see REVIEW_11072026-M6b-run4`. (b) References only, from the review
   file's Citations needed: `add_streamorder.md` cites the EROM velocity section,
   "Guidelines and Caveats for Using the Velocities and Computing Time-of-Travel", caveat 2,
   for `StreamOrde` equal to `StreamCalc` as the dendritic part of the network;
   `add_pathlength.md` cites "Example 3: Profile Plots" (Figure 19) for `PathLength` as the
   axis of a river profile. `add_streamlevel.md` keeps the `walker` question (level path
   10000002, COMID 5329303) as needed.
2. `add_return_divergence` to NHDPlus `RtnDiv` — R fix (item 1, B-1): mark every junction
   where two flowlines of a split's main or diverted set meet, at least one of them
   diverted, in place of one return per split; regenerate `add_return_divergence.gpkg`,
   each moved layer explained in the Log; `new_hope` 746 of 746 and `coastal_example` 535
   of 535 must match NHDPlus `RtnDiv`; roxygen loses the "except in the rare case" clause;
   the description's departure paragraph goes, its Algorithm and Postconditions state the
   rule, and References cite the PlusFlowlineVAA `RtnDiv` entry and Appendix A as the
   review file gives them, with the Coastline 9 stated without a cited definition; a
   Changes line; NEWS; the ROADMAP §4 row on the one-return departure corrected in a
   `plan:` commit.
3. `add_return_divergence` (Python) — the unit 2 rule as the description now binds it;
   every shared case passes; parity row `r, python`.
4. `add_pfafstetter` description and cases — description naming the sequential kernel by
   signature (K-6; the kernel gate holds before unit 5), cases and fixtures, R-generated
   expectations, R change where one is decided, with a §4 row for any user-visible R
   change and NEWS; catalog keys drafted for the M6 read (P-4); the A-4 code table row for
   its drainage-area columns; the `\donttest` example join fixed (`FEATUREID` to character
   before the join, then `devtools::document()`).
5. `add_pfafstetter` (Python) — exported, the kernel at the description's signature; every
   shared case passes; parity row `r, python`; phase-1 cases whose `prepare` or conversion
   route is `add_pfafstetter` go `[r, python]` with it.

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit, one Log-cell commit, one
  description commit for the References edits); `hl-style-reviewer` on the diff, one fix
  round. No reader: no binding section changes.
- Units 2 and 4: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change, the §4 row in a `plan:` commit, NEWS, catalog keys
  drafted for the M6 read, P-4); `hl-hydro-reviewer` reads the binding diff since `691c284`
  for unit 2 and the whole description for unit 4 (first read), one fix round;
  `hl-style-reviewer` on the R diff; `inst/` layers committed by the builder.
- Unit 3: `hl-implementer`; `hl-spec-reviewer` alone on the diff (a follow-up Python unit),
  one fix round on REVISE. A `general-task-execution` follow-up stages the implementer's
  `inst/` files and regenerates parity in R.
- Unit 5: `port-function`. `hl-implementer`; `hl-spec-reviewer` and `hl-style-reviewer` on
  the diff, one fix round on REVISE. A `general-task-execution` follow-up stages the
  implementer's `inst/` files and regenerates parity in R.

Each unit is one Log entry, written by `hl-aggregator` in mode `record` before the unit's
last commit: units 1 to 3 in `dev/milestones/M6b.md`, units 4 and 5 in
`dev/milestones/M6c.md`. The `add_pfafstetter` kernel is flagged for the second review in its
Log entry (ROADMAP M6 Record).

## BACKLOG rows pulled in

- A-4 code table rows, the `add_pfafstetter` drainage-area columns only (BACKLOG M6; the row
  stays open for `get_confluences`).
- The `add_pfafstetter` `\donttest` example join (BACKLOG Any time; §4 row not needed).

Not pulled in: the four 3DHP Flowline aliases (`add_pfafstetter` reads none of
`uplevelpath`, `arbolatesum`, `terminalpath`, `terminalflag`), the `remedies.json` readers'
read, the `accumulate_downstream` missing-value stop, the Python `is_dendritic`
`validate_data` type check (no rule chooses between a drafted key and a Preconditions
sentence), the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David), the
A-13 pass on `index_points_to_lines` and `accumulate_downstream`, the article build for
`non-dendritic.Rmd` and `network_navigation.Rmd`, and the `sf (>= 1.0-8)` floor.

## Last logged read per description

| description | read SHA |
| --- | --- |
| add_return_divergence.md | `691c284` (first read); frozen (P-4); unit 2 binding edit by disposition (P-1) |
| add_pfafstetter.md | none (first read) |
| add_streamorder.md, add_pathlength.md | unit 1 edits References only; no reader |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_return_divergence` and
  `add_pfafstetter`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
- Done-check for both records: `Rscript dev/done_check.R M6b` and
  `Rscript dev/done_check.R M6c`, each reading the `## M6` BACKLOG section.
