# Kickoff: M6b, run 3

Base `790b1ad` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file; run 2's session logs showed the field honored (REVIEW_11062026-M6b-run2).

Written by the orchestrator from `REVIEW_11062026-M6b-run2.md` (three items dispositioned:
the stream order minor-tie increment reversed as an R accident fix, B-1, with the proposed
line kept under B-3; an I-9 `plan:` edit and no RULES line; the coastal line under B-2,
with the call reversed in the next description-side unit; the stream-order and 3DHP
citations resolved) and the open BACKLOG M6 rows (P-5). The M6b done-check failed on the
ten Log cells that review file holds, which unit 1 fills, and on BACKLOG M6 rows that
belong to later functions. The first and third dispositions change two frozen descriptions
by instruction (P-1, P-4): `add_streamorder` in units 2 and 3, `add_streamlevel` in units
4 and 5. The rest of the run continues the attributes group in ROADMAP §2 order with
`add_divergence`, which needs the node pattern and D-9; the `is_dendritic` node-table
detection and its `id_missing` check land first, as their BACKLOG rows say they land with
`add_divergence` (units 6 and 7). `add_return_divergence` is the next run's. Effort is
high because the run carries three binding changes to frozen descriptions and one first
read. The record is `dev/milestones/M6b.md`.

Who does what. The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit, one `plan:` commit);
  `hl-style-reviewer` on the diff, one fix round. No reader: no description changes.
- Units 2, 4, 6, and 8: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change where a §4 row, a disposition, or B-3 decides it,
  the §4 row in a `plan:` commit, NEWS, catalog keys drafted for the M6 read, P-4,
  vocabulary aliases the §4 row names); `hl-hydro-reviewer` reads the binding diff since
  the SHA in the table below for units 2, 4, and 6 and the whole description for unit 8
  (first read), one fix round; `hl-style-reviewer` on the R diff; `inst/` layers
  committed by the builder.
- Units 3, 5, 7, and 9: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round. A `general-task-execution` follow-up
  stages the implementer's `inst/` files and regenerates parity in R (orchestrator.md
  Running).

Each unit is one Log entry in `dev/milestones/M6b.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## Units, in dependency order

1. REVIEW_11062026-M6b-run2 dispositions. (a) `rules:` the B-3 line of item 1 as the
   review file words it ("Where no source settles whether an R rule matches the source
   product it imitates, ...") and the B-2 line of item 3 ("A flag read for a level path
   comes from the rows that reach its terminal; where those rows disagree the call stops,
   naming the level path."), each with REVIEW_11062026-M6b-run2 as its source; the ten
   M6b.md cells (lines 252, 253, 262, 263, 287, 349, 350, 358, 369, 383, after this
   kickoff's Plan line) read `see REVIEW_11062026-M6b-run2`. (b) `plan:` SPEC I-9 reads
   "stream level at 1" in place of "stream level at 0" (item 2).
2. `add_streamorder` minor-tie increment — R accident fix (item 1, B-1): drop the
   `!any_calc_zero` condition in `R/add_streamorder-level.R` (line 175), regenerate
   `add_streamorder_minor_tie` (8 at order 3, stream calculator 3), New Hope unchanged;
   description §Algorithm step 6 loses "no `c` is 0", the tie rules and §Definition and
   §Edge cases state the increment and lose the unconfirmed sentences; §References takes
   the User Guide citations the review file gives (PlusFlowlineVAA p. 54, Example 5 p. 91,
   Appendix A step 10 pp. 109 to 110, the main-path check p. 159, and the E2NHDPlusV2
   StreamCalc definition), drops the Pierson and others (2008) entry, which the User Guide
   replaces as the source and which a search could not confirm, and keeps the NHDPlus HR
   pages marked needed; a Changes line; the §4 row in a `plan:` commit, with NEWS.
3. `add_streamorder` (Python) — the step 6 increment as the description now binds it;
   every shared case passes; parity row `r, python`.
4. `add_streamlevel` coastal rows — item 3 reversed under the new B-2 line: the call stops
   when the `coastal` values read for a terminal level path disagree, naming the level
   path; description Preconditions, Algorithm, Edge cases, Remedies; a drafted catalog key;
   a raise case and its expectation; R change; §References cites the 3DHP flowline
   specification for `streamlevel` and `dnlevelpath` and SPEC I-9 for the start value of
   1; a Changes line; the §4 row in a `plan:` commit, with NEWS. The `walker` question
   (level path 10000002, COMID 5329303) stays a citation needed.
5. `add_streamlevel` (Python) — the same stop from the catalog key; every shared case
   passes; parity row `r, python`.
6. `is_dendritic` node-table detection and `id` ingest — R `is_dendritic()` aligns names
   first (`align_names()` at the top) and checks `id` as ingest does (`id_missing`), and a
   node table whose divergences show only as a repeated `fromnode`, with no `divergence`
   column, is not dendritic; description Preconditions, Postconditions, Edge cases; cases
   and expectations; the two §4 rows in a `plan:` commit, with NEWS.
7. `is_dendritic` (Python) — the node-table detection as the description now binds it;
   every shared case passes; parity row `r, python`.
8. `add_divergence` description and cases — description, cases and expectations, R change
   where one is decided; the A-4 code table row; a 3DHP alias only where the description
   reads one (§4 row, D3-205).
9. `add_divergence` (Python) — exported; every shared case passes; parity row
   `r, python`; the phase-1 cases whose `prepare` or conversion route is `add_divergence`
   go `[r, python]` with it.

## BACKLOG rows pulled in

- `is_dendritic()` on a node table with divergences shown only by a repeated `fromnode`
  (BACKLOG M6; §4 row added in unit 6).
- R `is_dendritic()` reads `id` without `hy()` (BACKLOG M6; §4 row added in unit 6).
- A-4 code table rows, the `add_divergence` row only (BACKLOG M6; the row stays open for
  the rest).
- Four 3DHP Flowline fields to alias, only an entry `add_divergence` reads (BACKLOG M6;
  §4 row exists, D3-205; the row stays open for the rest).

Not pulled in: the `accumulate_downstream` missing-value stop, the `remedies.json`
readers' read, the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David),
the A-13 pass on `index_points_to_lines` and `accumulate_downstream`, and the two Any time
rows to land before `python-port` merges (the `add_pfafstetter` example join and the
`sf (>= 1.0-8)` floor).

## Last logged read per description

| description | read SHA |
| --- | --- |
| add_streamorder.md | `9074375` (first read); frozen (P-4); unit 2 binding edit by disposition (P-1) |
| add_streamlevel.md | `2202962` (first read); frozen (P-4); unit 4 binding edit by disposition (P-1) |
| is_dendritic.md | `7e21308` (M3); frozen (P-4); unit 6 binding edit by BACKLOG rows the maintainer decided (2026-11-05) |
| add_divergence.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_streamorder`,
  `add_streamlevel`, `is_dendritic`, and `add_divergence`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
