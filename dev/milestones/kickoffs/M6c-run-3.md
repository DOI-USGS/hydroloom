# Kickoff: M6c, run 3

Base `928d0dd` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, `hl-modeler-reader`, and `hl-aggregator`, from the
`model` field of each agent file.

Written by the orchestrator from `REVIEW_11082026-M6c-run2.md` (one item dispositioned: all
99 readers' proposals on `remedies.json` accepted, the P-4 line added with "what the
maintainer accepts" in place of "what he accepts", the `accumulate_downstream` R change kept
as the B-3 accident it is recorded as, and M6b run 1 S-10 settled for the release: the scale
gate accepts an entry naming the tag's commit or its first parent; the `add_streamlevel`
citation resolved, with "VPU 16" corrected to VPU 18) and the open BACKLOG M6 rows (P-5). The
M6c done-check failed on the 99 unit 7 Log cells, which unit 1 fills, and on 9 BACKLOG M6
rows. This run closes the M6c function group: it applies the accepted text to
`remedies.json` and brings both packages' raise sites to it, aligns the description Remedies
tables to the catalog (D3-146), closes the `accumulate_downstream` carry row, and puts
`pixi run scale` and `pixi run bench` on record for the `py-v0.x` tag. Tagging stays the
maintainer's. All units log in `dev/milestones/M6c.md`, whose Plan gets this kickoff's line
in unit 1. Effort is high: unit 2 changes the text of most catalog keys and the R stops that
print them.

## Units, in dependency order

1. REVIEW_11082026-M6c-run2 dispositions and citation. (a) `rules:` the P-4 line ("In a
   reader's proposal on `remedies.json`, an agent applies without asking a `raised_by`
   correction, an R name replaced by its Python name in `message_python` (or the reverse in
   `r_text`), and a key raised by nothing being removed; the maintainer disposes the rest in
   the Log, and an agent applies what the maintainer accepts in one commit."), with
   REVIEW_11082026-M6c-run2 as its source. (b) The 99 cells of the M6c.md entry "remedies.json
   read by both readers (run 2 unit 7)", H-01 to H-42 and M-01 to M-57, read `accept`; the
   Plan gets this kickoff's line. (c) `plan:` VERIFICATION §5 Cadence and the §7 gate list
   say the `benchmarks/results/scale/` entry names the tag's commit or its first parent
   (M6b run 1 S-10). (d) `add_streamlevel.md`, outside the binding sections: "VPU 16"
   becomes VPU 18 (Walker Creek, reachcode HUC4 1805), and References cite the NHDPlusV2
   User Guide introduction's VAA paragraph (VAAs calculated for coastline features), the
   `PlusFlow (table)` entry, and Appendix A `StreamLevel`, by section and attribute, no page;
   the Edge cases walker sentence says level path 10000002 is the coastline's, which is why
   NHDPlus and hydroloom agree on `StreamLeve` 1 there.
2. `remedies.json` text, and the R stops that print it. The 99 accepted proposals applied to
   `inst/extdata/remedies.json` in one commit, each to the field it names; where a proposal
   changes `message` of a key R raises, R's `stop()`/`warning()` text and `r_text[0]` follow
   in the same commit, so `test_remedies.R` holds, and `message_python` is dropped where it
   would equal `message`; a new placeholder is supplied at every R raise site of its key.
   New keys `needs_one_toid` (H-01) and `levelpath_cycle` (H-09) are raised by R where the
   proposals say, and the manifest `raises_key` of any case that raised the old key follows;
   `node_main_needs_flownetwork` is removed (H-19), and `sort_missed_features` is removed
   if nothing raises it (H-41). One NEWS bullet: the stop and warning text of the listed
   keys is reworded (disposition, REVIEW_11082026-M6c-run2). R conformance and testthat
   green; Python may fail until unit 3.
3. Python raise sites (`hl-implementer`): every new placeholder supplied, `needs_one_toid`
   and `levelpath_cycle` raised where unit 2's manifest cases expect them, nothing raising a
   removed key; every shared case passes. No binding change.
4. Description Remedies tables aligned to the catalog (D3-146): every `algorithms/*.md`
   Remedies row says what its key's text now says, cites the key as renamed or split in
   unit 2, and drops a removed key. Remedies is outside the binding sections, so no reader.
5. `accumulate_downstream` carry row (M6c run 2 unit 3 hydro H-02, P-3): a
   `_split_outlet_fraction` case, divergence-apportioned routing on the fixture whose minor
   path leaves to its own outlet, keeping the sum across outlets where the fractions sum to
   one (SPEC S-2), and the matching clause in the Definition sentence; R-generated layer;
   both harnesses pass.
6. Release records: after the end-of-run housekeeping and `plan:` commits, `pixi run scale`
   and `pixi run bench` on the run's last commit, results committed under
   `benchmarks/results/`, so the measured commit or the results commit can carry the
   `py-v0.x` tag (VERIFICATION §5, §7 as unit 1 edits them).

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit; one record commit for the
  Plan line and the 99 cells; one `plan:` commit for VERIFICATION; one commit for
  `add_streamlevel.md`); `hl-style-reviewer` on the diff, one fix round on REVISE. No
  reader: no binding section changes.
- Unit 2: builder `general-task-execution` (`remedies.json`, R stops, manifest `raises_key`,
  NEWS, testthat); `hl-style-reviewer` on the diff, one fix round on REVISE. A call two
  proposals on one field force is the builder's, recorded with how to reverse it.
- Unit 3: `hl-implementer`; `hl-spec-reviewer` alone (follow-up Python unit), one fix round
  on REVISE.
- Unit 4: builder `general-task-execution`; `hl-style-reviewer` on the diff, one fix round
  on REVISE.
- Unit 5: builder `general-task-execution` (fixture or case, R-generated layer, Definition
  clause); `hl-implementer` only if the Python harness fails the new case;
  `hl-style-reviewer` on the diff, one fix round on REVISE. Definition does not bind, so no
  reader.
- Unit 6: builder `general-task-execution`; no reviewer (records only).
- End of run, before unit 6: `general-task-execution` makes the one housekeeping commit
  (P-2) and any `plan:` commit: the BACKLOG M6 `remedies.json` row keeps only what waits for
  the milestone where R reads the catalog, and the carry row leaves.

Each unit is one Log entry in `dev/milestones/M6c.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## BACKLOG rows pulled in

- `remedies.json`: the maintainer's disposition of the 99 rows, then the description
  Remedies tables aligned (BACKLOG M6, units 1, 2, 3, 4; §4 row not needed: the
  disposition names the text change; the row keeps the confirmation read held for the
  milestone where R reads the catalog).
- Review findings recorded on APPROVED in M6c runs 1 and 2, `accumulate_downstream` hydro
  H-02 (BACKLOG M6, unit 5; §4 row not needed: a case and a non-binding clause).

Not pulled in: the A-4 code-table row (`get_confluences` only), the four 3DHP aliases (no
unit reads one), the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David),
the A-13 pass on `index_points_to_lines`, and the Python `is_dendritic` `validate_data`
check (an M6b-group function).

## Last logged read per description

| description | read SHA |
| --- | --- |
| accumulate_downstream.md | `b8aefe0` (run 2 unit 3, binding diff since `61b474d`); unit 5 edits Definition only; no reader |
| add_streamlevel.md | frozen (P-4); unit 1 edits Edge cases and References only; no reader |
| every other `algorithms/*.md` | frozen; unit 4 edits Remedies only; no reader |

## Done-when items the script does not check

- Per function: the parity row reads `r, python` for `add_pfafstetter`,
  `accumulate_downstream`, and `navigate_hydro_network`, and stays so after units 2 to 5.
- `remedies.json` read by both readers dispositioned in the Log: met by unit 1.
- Per release: `pixi run scale` and `pixi run bench` on record (unit 6); the tag is the
  maintainer's.
- `R CMD check --as-cran` on a tarball built from `git archive`: report the result and which
  notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6c`, reading the `## M6` BACKLOG section.
