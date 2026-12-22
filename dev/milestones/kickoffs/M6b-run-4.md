# Kickoff: M6b, run 4

Base `c7b2182` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file.

Written by the orchestrator from `REVIEW_11072026-M6b-run3.md` (three items dispositioned:
the headwater split accepted with a B-1 line; the dropped `toid` accepted with a B-2 line;
`add_divergence` tests 3 and 8 fixed in R to the User Guide rule sequence, B-1; page-number
citations dropped from six descriptions, and the `add_streamlevel` and `add_streamorder`
citation forms given) and the open BACKLOG M6 rows (P-5). The M6b done-check failed on the
two Log cells that review file holds, which unit 1 fills, and on BACKLOG M6 rows that belong
to later functions. The third disposition changes the frozen `add_divergence` description by
instruction (P-1, P-4) in units 2 and 3. The two `is_dendritic` rows the run 3 builder and
hydrology reader opened land in units 4 and 5, both decided (B-1, B-3) and both needing a §4
row. The run then finishes the ROADMAP §2 row `add_divergence`, `add_return_divergence`
(units 6 and 7), with the BACKLOG row on its routes. `add_pfafstetter` is the next run's.
Effort is high because the run carries binding changes to two frozen descriptions and one
first read. The record is `dev/milestones/M6b.md`.

## Units, in dependency order

1. REVIEW_11072026-M6b-run3 dispositions and citations. (a) `rules:` the B-1 line of item 1
   ("A split no flowline reaches is still a split: the rules that read only the downstream
   flowlines settle it.") and the B-2 line of item 2 ("A function that recomputes the main
   path drops a `toid` that encodes the old one, and says how to rebuild it; a `toid` that
   is not a main-path choice, as on a flownetwork, passes through."), each with
   REVIEW_11072026-M6b-run3 as its source; the two M6b.md cells B-13 and B-14 (lines 630
   and 631, after this kickoff's Plan line) read `see REVIEW_11072026-M6b-run3`.
   (b) References only, under the review file's Citations needed: `add_streamlevel.md`,
   `add_levelpaths.md`, `add_pathlength.md`, `add_streamorder.md`, `add_divergence.md`, and
   `is_dendritic.md` cite the NHDPlusV2 User Guide by section and attribute name with no
   page; `add_divergence.md` cites `Divergence` 0, 1, 2 to the PlusFlowlineVAA table and the
   rule sequence to Appendix A, "Main path at a flow split" (Data Model Version 2.1);
   `add_streamlevel.md` cites the 3DHP page by title with no revision date, and keeps the
   `walker` question (level path 10000002, COMID 5329303) as needed; `add_streamorder.md`
   cites the NHDPlus HR User's Guide by its `StreamOrde` and `StreamCalc` attribute entries.
2. `add_divergence` rule sequence — R accident fix (item 3, B-1): drop step 5 test 3 (same
   name alone) and make test 8 a named stream/river, artificial path, or connector, so the
   sequence is the guide's with the diverted-fraction test skipped; regenerate
   `add_divergence_main_rules` (component 8: 83 main) and any other layer the change moves,
   each explained in the Log; `new_hope` 746 of 746 and `coastal_example` 535 must still
   match NHDPlus `Divergence`; description §Definition and §Algorithm step 5 lose the
   sentences that say the body differs from the roxygen and cite the guide; roxygen
   correctness for the rule list; a Changes line; the §4 row in a `plan:` commit, with NEWS.
3. `add_divergence` (Python) — the step 5 sequence as the description now binds it; every
   shared case passes; parity row `r, python`.
4. `is_dendritic` divergence column with no 2, and R ingest — (a) where a `divergence`
   column holds no 2 (all missing, or 0 and 1 only) beside flowlines that share a
   `fromnode`, the shared-`fromnode` rule is read and the answer is `FALSE`
   (`is_dendritic_node_split_divergence_missing` moves to `FALSE`; the Edge cases bullet
   that states the captured `TRUE` goes), B-1; (b) R `is_dendritic()` raises the ingest
   conditions Python raises (`identifier_not_whole`, `identifier_not_finite`,
   `flag_value_not_binary`, `no_id_column`), with raise cases where none exist, B-3;
   description Preconditions, Definition, Edge cases; the two §4 rows in a `plan:` commit,
   with NEWS.
5. `is_dendritic` (Python) — the unit 4 (a) rule as the description now binds it; every
   shared case passes; parity row `r, python`.
6. `add_return_divergence` description and cases — description, cases and expectations, R
   change where one is decided: the `hy` and `hy_topo` routes stop with the key
   `add_divergence` raises (`needs_node_topology`, M6b.md B-11), and a flownetwork input is
   read or stops as the description settles, never recursing (B-1, B-3, A-10); the A-4 code
   table row; a 3DHP alias only where the description reads one (§4 row, D3-205); a §4 row
   for any user-visible R change, with NEWS.
7. `add_return_divergence` (Python) — exported; every shared case passes; parity row
   `r, python`; phase-1 cases whose `prepare` or conversion route is
   `add_return_divergence` go `[r, python]` with it.

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit, one description commit for
  the References edits); `hl-style-reviewer` on the diff, one fix round. No reader: no
  binding section changes.
- Units 2, 4, and 6: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change, the §4 row in a `plan:` commit, NEWS, catalog keys
  drafted for the M6 read, P-4); `hl-hydro-reviewer` reads the binding diff since the SHA
  in the table below for units 2 and 4 and the whole description for unit 6 (first read),
  one fix round; `hl-style-reviewer` on the R diff; `inst/` layers committed by the builder.
- Units 3, 5, and 7: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round. A `general-task-execution` follow-up
  stages the implementer's `inst/` files and regenerates parity in R (orchestrator.md
  Running).

Each unit is one Log entry in `dev/milestones/M6b.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## BACKLOG rows pulled in

- `is_dendritic()` returns `TRUE` where a `divergence` column holds no 2 beside flowlines
  that share a `fromnode` (BACKLOG M6; §4 row added in unit 4).
- R `is_dendritic()` checks only two of the ingest conditions (BACKLOG M6; §4 row added in
  unit 4).
- `add_return_divergence` shares the `hy` and `hy_topo` routes and has no `hy_flownetwork`
  method (BACKLOG M6; §4 row added in unit 6 where the change is user-visible).
- A-4 code table rows, the `add_return_divergence` row only (BACKLOG M6; the row stays open
  for the rest).
- Four 3DHP Flowline fields to alias, only an entry `add_return_divergence` reads (BACKLOG
  M6; §4 row exists, D3-205; the row stays open for the rest).

Not pulled in: the `accumulate_downstream` missing-value stop, the `remedies.json` readers'
read, the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David), the A-13
pass on `index_points_to_lines` and `accumulate_downstream`, the article build for
`non-dendritic.Rmd` and `network_navigation.Rmd`, and the two Any time rows to land before
`python-port` merges (the `add_pfafstetter` example join and the `sf (>= 1.0-8)` floor).

## Last logged read per description

| description | read SHA |
| --- | --- |
| add_divergence.md | `0a06b35` (first read); frozen (P-4); unit 2 binding edit by disposition (P-1) |
| is_dendritic.md | `4c77893`; frozen (P-4); unit 4 binding edit by BACKLOG rows a rule decides (B-1, B-3) |
| add_return_divergence.md | none (first read) |
| add_streamlevel.md, add_levelpaths.md, add_pathlength.md, add_streamorder.md | unit 1 edits References only; no reader |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_divergence`,
  `is_dendritic`, and `add_return_divergence`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
