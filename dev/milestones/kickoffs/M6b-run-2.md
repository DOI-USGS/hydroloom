# Kickoff: M6b, run 2

Base `621f8b9` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file (`d1d52eb`); run 1's trailers showed the field honored.

Written by the orchestrator from `REVIEW_11062026-M6b-run1.md` (five rules dispositioned,
all `accept`; four citations settled in `621f8b9`) and the open BACKLOG M6 rows (P-5). The
M6b done-check failed on the seven disposition cells that review file holds, which unit 1
fills, and on BACKLOG M6 rows that belong to later groups. The fourth disposition reverses
run 1's call on a missing `length_km` value in the next description-side unit, so
`add_pathlength` changes by disposition (P-1) though its description is frozen (P-4); that
is units 2 and 3. The rest of the run continues the attributes group in ROADMAP §2 order:
`add_streamorder`, then `add_streamlevel`. `add_streamorder` reads `id`, `toid`, and
`divergence` (or the node columns); `add_streamlevel` reads `levelpath` and `dn_levelpath`
and needs the leveled pattern, from `add_levelpaths`, at parity. Neither is a named kernel.
Effort is high because the run carries two first-read descriptions and a binding change to
a frozen one. The record is `dev/milestones/M6b.md`.

Who does what. The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit, one `plan:` commit, one
  descriptions commit); `hl-style-reviewer` on the descriptions diff, one fix round. No
  reader: the `add_levelpaths.md` and `add_pathlength.md` edits are in Definition,
  References, and Remedies prose, outside the binding sections (frozen, P-4).
- Units 2, 4, and 6: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change where a §4 row, a disposition, or B-3 decides it,
  NEWS, catalog keys drafted for the M6 read, P-4, vocabulary aliases the §4 row names);
  `hl-hydro-reviewer` reads the binding diff since `7c09b5e` for unit 2 and the whole
  description for units 4 and 6 (first read), one fix round; `hl-style-reviewer` on the R
  diff; `inst/` layers committed by the builder.
- Units 3, 5, and 7: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round. A `general-task-execution` follow-up
  stages the implementer's `inst/` files and regenerates parity in R (orchestrator.md
  Running).

Each unit is one Log entry in `dev/milestones/M6b.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## Units, in dependency order

1. REVIEW_11062026-M6b-run1 dispositions and the citation wording. (a) `rules:` four lines
   under B-3 (one level-path weight; R row order outside D-14 changes only through a §4
   row; G-4 and G-5 bind only a function that measures geometry; a node table converted
   with `add_toids()` where the code table gives `via: add_toids`, with NEWS) and one under
   B-1 (a missing value in a column summed along the network stops, naming the flowlines
   by `id`), each as the disposition words it and with REVIEW_11062026-M6b-run1 as its
   source; the seven M6b.md cells (lines 40, 56, 57, 135, 136, 141, 157, after this kickoff's Plan line) read
   `see REVIEW_11062026-M6b-run1`. (b) `plan:` SPEC D-11 reads "Name match, then the one
   `weight_attribute` the caller passes; ties fall through to identifier byte order.", and
   `add_pathlength` leaves the measuring list of G-5. (c) `add_levelpaths.md` §Definition
   and §References take the User Guide two-tier rule (Appendix A, PDF p. 108), the middle
   name tier stated as hydroloom's own, and the corrected PDF pages; `add_pathlength.md`
   §Remedies lists `lengthkm` (3DHP, ENHD v3) and `LENGTHKM` (NHDPlusV2, E2NHDPlusV2) as
   names of `length_km` the vocabulary already matches, and §References takes the four
   corrected PDF pages; a Changes line in each. If the vocabulary does not match one of
   those names, that is a BACKLOG M6 row, not a vocabulary edit here.
2. `add_pathlength` missing `length_km` — description (Preconditions, Edge cases,
   Remedies), a drafted catalog key, a raise case and its expectation, R change: the call
   stops on a missing `length_km` value naming the flowlines by `id` (disposition 4, new
   ROADMAP §4 row in a `plan:` commit), with NEWS.
3. `add_pathlength` (Python) — the same stop from the catalog key; every shared case
   passes; parity row `r, python`.
4. `add_streamorder` description and cases — description, cases and expectations, R change
   where one is decided; the A-4 code table row; the 3DHP `streamorder` and
   `streamcalculator` aliases if the description reads them (§4 row, D3-205).
5. `add_streamorder` (Python) — exported; every shared case passes; parity row
   `r, python`.
6. `add_streamlevel` description and cases — description, cases and expectations, R change
   where one is decided; the A-4 code table row; the 3DHP `streamlevel` and `dnlevelpath`
   aliases if the description reads them (§4 row, D3-205).
7. `add_streamlevel` (Python) — exported; every shared case passes; parity row
   `r, python`.

## BACKLOG rows pulled in

- A-4 code table rows, the `add_streamorder` and `add_streamlevel` rows only (BACKLOG M6;
  the row stays open for the rest).
- Eight 3DHP Flowline fields aliased as the description that reads each lands, the
  `streamorder`, `streamcalculator`, `streamlevel`, and `dnlevelpath` entries only
  (BACKLOG M6; §4 row exists, D3-205; the row stays open for the rest).

Not pulled in: `is_dendritic` node-table detection and its `id_missing` check (land with
`add_divergence`), the `accumulate_downstream` missing-value stop, the `remedies.json`
readers' read, the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David),
the A-13 pass on `index_points_to_lines` and `accumulate_downstream`.

## Last logged read per description

| description | read SHA |
| --- | --- |
| add_levelpaths.md | `6f80b2a`; frozen (P-4); unit 1 edits outside the binding sections |
| add_pathlength.md | `7c09b5e`; frozen (P-4); unit 1 edits outside the binding sections; unit 2 binding edit by disposition (P-1) |
| add_streamorder.md | none (first read) |
| add_streamlevel.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_pathlength`,
  `add_streamorder`, and `add_streamlevel`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
