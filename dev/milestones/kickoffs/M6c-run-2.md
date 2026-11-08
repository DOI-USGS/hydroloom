# Kickoff: M6c, run 2

Base `0082788` on `python-port`. Effort medium. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, `hl-modeler-reader`, and `hl-aggregator`, from the
`model` field of each agent file.

Written by the orchestrator from `REVIEW_11082026-M6c-run1.md` (two items dispositioned: the
one-value-per-flowline line goes under B-4 as proposed; the `{value, unit}` line goes under
P-3 as proposed, and `pint` joins the pixi `dev` feature so the Python harness builds a
`pint.Quantity` in place of its stand-in; three of the four citations resolved, with
`add_streamlevel` still open) and the open BACKLOG M6 rows (P-5). The M6c done-check failed
on 7 Log cells, which unit 1 fills, and on BACKLOG M6 rows that belong to later functions or
to the readers' read. Every M6c function is at parity, so this run applies the dispositions,
closes the findings recorded on APPROVED for the next unit that edits each function, and runs
the readers' read of `remedies.json`, the last M6 Done-when item a run can do before the
`py-v0.x` release. The release itself, with `pixi run scale` and `pixi run bench` on record
for its tag, is not a unit: tagging is the maintainer's. All units log in
`dev/milestones/M6c.md`, whose Plan gets this kickoff's line in unit 1. Effort is medium:
one description has a binding diff, and the rest are follow-ups and a read.

## Units, in dependency order

1. REVIEW_11082026-M6c-run1 dispositions and citations. (a) `rules:` the B-4 line ("A
   function whose answer is one value per flowline returns R a vector in input row order and
   Python a Series on the input index, named for the column it reads; its expectation layer
   is a one-column `value` frame compared under `returns: frame`.") and the P-3 line ("A value
   with units in a case is the map `{value, unit}`; each harness builds it as its language's
   users would pass it, and neither package imports a unit library to read it."), each with
   REVIEW_11082026-M6c-run1 as its source. (b) M6c.md cells at lines 171, 172, 195, 196 read
   `B-4` and at lines 277, 296, 297 read `P-3` (line numbers at `0082788`: run 1 unit 2
   B-12 and B-13, unit 3 B-12 and B-13, unit 4 B-23, unit 5 B-23 and SP-01); the Plan gets
   this kickoff's line. (c)
   References only, no binding section: `accumulate_downstream.md` cites the NHDPlusV2 User
   Guide section "Total Upstream Accumulation and Divergence-Routed Accumulation" and the
   `TotDASqKm` and `DivDASqKm` entries of the `CumulativeArea` table under NHDPlusAttributes,
   by section and attribute, not page; `navigate_hydro_network.md` cites the six attributes
   as entries of the `PlusFlowlineVAA` table under NHDPlusAttributes (Appendix A Steps 6 and
   10 for how they are built) and says the NLDI publishes no statement of its distance rule,
   so the `nldi-py` citation stands; `add_pfafstetter.md` says Verdin and Verdin (1999) state
   none of the 2m + 1 interbasin rule, digit 1 at finer levels, or the level-path main river:
   the first two are hydroloom's extensions (§3 subdivides until four tributaries can no
   longer be found), the main river is a departure from §3's main stem by greater drainage
   area (D-11 ranks name before area), and the per-terminal coding cites §4 as a precedent,
   not a source.
2. `pint` in the Python harness. The pixi `dev` feature gains `pint` and `pixi.lock` is
   relocked; `tests/python/conformance.py` builds a `pint.Quantity` from a `{value, unit}`
   case argument in place of the stand-in `Quantity` class, its unit table, and its
   `DimensionalityError`, and the converter test follows. No package imports `pint`, and
   `pyproject.toml` dependencies do not change (G-3, P-3). The three `_units_*` cases pass.
3. `accumulate_downstream` description, cases, and R change — the M6c run 1 findings
   recorded on APPROVED: a fixture whose minor path leaves to its own outlet and never
   rejoins (hydro H-02, P-3); a case on a node table with a split and no `divergence` column
   (H-03, P-3); `total = TRUE` no longer requires a `divergence` column it does not read,
   fixed in R with NEWS as an accident, with the Preconditions edit (H-05, B-3), and the
   Changes and NEWS sentences that disagree with Preconditions corrected with it (H-04).
   R-generated expectations; any new key drafted for the unit 7 read (P-4).
4. `accumulate_downstream` (Python) — follows the unit 3 Preconditions; every shared case,
   the new ones included, passes; parity row `r, python`.
5. `navigate_hydro_network` (Python) — the M6c run 1 unit 5 findings recorded on APPROVED:
   the repeated missing-value helper is replaced by `_numbers_or_stop` (style S-01), and the
   kernel's typed-text `ValueError` the public function cannot reach is removed or raised by
   catalog key (S-02, K-5, A-10). No binding change; every shared case passes.
6. `add_pfafstetter` (Python) — the M6b run 5 unit 5 findings recorded on APPROVED:
   `_pfafstetter_columns` uses `_numbers_or_stop` for the missing-value stop, keeping inline
   only the non-numeric `levelpath` handling (style ST-01); a property in
   `test_code_postconditions` for Postconditions bullet 7, the 2/4/6/8 level-path outlets in
   upstream order and no unchosen eligible tributary with a larger `total_da_sqkm` than the
   smallest chosen (spec SP-01). No binding change; every shared case passes.
7. `remedies.json` read by both readers (ROADMAP M6 Done when; D3-178, D3-179). The
   hydrology reader in moment `docs` and the modeler reader read `remedies.json` whole, after
   units 3 to 6 so any key they draft is read, with the questions the BACKLOG M6
   `remedies.json` row lists for the read. Findings are proposals for the maintainer's text
   (P-4); no agent edits `remedies.json` in this unit.

## Who does what

The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (one `rules:` commit; one record commit for the
  Plan line and the seven cells; one commit for the three References edits);
  `hl-style-reviewer` on the diff, one fix round on REVISE. No reader: no binding section
  changes.
- Unit 2: builder `general-task-execution` for `pixi.toml` and `pixi.lock`, its own commit
  (the implementer's profile cannot run `pixi add`); then `hl-implementer` for
  `tests/python/`; `hl-style-reviewer` on the unit's diff, one fix round on REVISE.
- Unit 3: builder `general-task-execution` (description, fixtures, cases, R-generated
  expectations, R change, NEWS, any key drafted); `hl-hydro-reviewer` reads the binding
  diff of `accumulate_downstream.md` since `61b474d`, one fix round on REVISE;
  `hl-style-reviewer` on the R diff; `inst/` layers committed by the builder.
- Units 4, 5, 6: `hl-implementer`; `hl-spec-reviewer` alone (follow-up Python units), one
  fix round on REVISE. A `general-task-execution` follow-up stages any `inst/` file the
  implementer leaves and regenerates parity in R.
- Unit 7: `hl-hydro-reviewer` (moment `docs`) and `hl-modeler-reader` in parallel, each
  reading `remedies.json` only, findings under `.kiro/workflow-output/M6c-run-2/unit-7/`;
  `hl-aggregator` in mode `record` writes the Log entry. Every disposition cell is the
  maintainer's (P-4) and stays `—`; the review file carries them as one item.
- End of run: `general-task-execution` makes the one housekeeping commit (P-2) and any
  `plan:` commit, including moving `navigate_hydro_network` style S-03 (the composed
  docstring's "in x", a maintainer-authored substitution pair) from the BACKLOG M6 carry row
  to the Any time roxygen row.

Each unit is one Log entry in `dev/milestones/M6c.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## BACKLOG rows pulled in

- Review findings recorded on APPROVED in M6c run 1, `accumulate_downstream` H-02 to H-05
  (units 3 and 4) and `navigate_hydro_network` style S-01 and S-02 (unit 5); S-03 moves to
  the Any time roxygen row (BACKLOG M6; §4 row not needed: H-05 is an accident, NEWS only;
  the row leaves BACKLOG at the end of the run).
- `remedies.json`, the readers' read only (BACKLOG M6, unit 7; the row stays open for the
  maintainer's disposition and the D3-146 alignment of the Remedies tables that follows it).

Not pulled in: the A-4 code-table row (`get_confluences` only), the four 3DHP aliases (no
unit reads one), the PR CI scale job, the WBD benchmark, the HU04 0204 asset (Owner David),
the A-13 pass on `index_points_to_lines`, the Python `is_dendritic` `validate_data` check
(an M6b-group function), the article build for `non-dendritic.Rmd` and
`network_navigation.Rmd`, and the `sf (>= 1.0-8)` floor.

## Last logged read per description

| description | read SHA |
| --- | --- |
| accumulate_downstream.md | `61b474d` (first read); unit 3 changes Preconditions; the reader reads the binding diff since `61b474d` |
| navigate_hydro_network.md | `d50907f` (first read); frozen (P-4); unit 1 edits References only; no reader |
| add_pfafstetter.md | `18f0cb4` (first read); frozen (P-4); unit 1 edits References only; no reader |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_pfafstetter`,
  `accumulate_downstream`, and `navigate_hydro_network`.
- `remedies.json` read by both readers dispositioned in the Log: the read lands in unit 7;
  the disposition is the maintainer's, so report it as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run.
- `R CMD check --as-cran` on a tarball built from `git archive`: report the result and which
  notes come from the environment.
- Done-check: `Rscript dev/done_check.R M6c`, reading the `## M6` BACKLOG section.
