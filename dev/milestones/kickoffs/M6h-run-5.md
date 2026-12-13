# Kickoff: M6h, run 5

Base `31af28a` on `python-port` (the BACKLOG M6 run 4 drafted-keys row dispositioned).
Effort high. Model claude-opus-5.5 for the orchestrator, `hl-hydro-reviewer`, and
`general-task-execution` on description and R behavior units; claude-sonnet-5.5 for
`hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and `general-task-execution` on
text a disposition gives, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12122026-M6h-run4.md`, the open BACKLOG M6 rows,
and the maintainer's message of this run (P-5). The review file holds no item, so no
`rules:` commit is left. The maintainer's message names the units: the dispositioned run 4
keys row in one commit, then the two BACKLOG M6 rows owned by the M6 run, one unit each;
nothing from `## After parity`. The run logs in `dev/milestones/M6h.md` as run 5; its Plan
gains this kickoff's line in unit 1's commit. Units run one after another, so each Log
entry's commit range holds only its own unit (REVIEW_12122026-M6h-run4, `pixi run record`).

## Units, in dependency order

1. `remedies.json` run 4 drafted keys read applied (BACKLOG M6, owner David,
   dispositioned 2026-12-12) — in one commit, the four texts of the row: "missing (NA or
   NaN)" in the R text of `dissolve_number_missing` (unit 2 hydro H-01); the H-02 opening
   sentence "A .fns entry is called {names}, the same as the group_id column or the
   geometry column of polys, ..." in `dissolve_fns_name_taken`, R and Python (with
   `polygons` for `polys` in the Python text); in `accumulate_divergence_not_number` the
   tail after "NHDPlus Divergence included." dropped (unit 4 H-01), and the fix sentence
   gains "or add divergence_fraction, which accumulate_downstream() reads in its place"
   before "then call again" (D-03). Every field that carries them (`message`,
   `message_python`, `fix`, `r_text`); the R `stop()` texts; any testthat, Python, or
   description Remedies text that repeats them. The BACKLOG row leaves in this commit.
2. `accumulate_downstream` and `divergence` beside `divergence_fraction` (follow-up, R
   behavior, §4 row) — the BACKLOG M6 row, first option (B-2 decides it: a value the
   function does not read passes through): where the table has `divergence_fraction`,
   `divergence` leaves the missing-value stop (`accumulate_value_missing`) and the
   inconsistent-rows stop (`accumulate_value_inconsistent`); the description's
   Preconditions bullets and Algorithm step 3; a case each (a missing `divergence`, and
   rows of one flowline that disagree on `divergence`, each beside a fraction, returning
   the fraction-routed answer); R and Python; NEWS; the §4 row in a `plan:` commit before
   the R change.
3. `dissolve_polygons` and a number argument that is not a number (follow-up) — the
   BACKLOG M6 row, description sentence first: `None` and `pd.NA` (R `NA` of any type)
   read as missing under `dissolve_number_missing`; a value that is not a number (a
   string, R character) stops with a catalog key, reused where its text fits or drafted
   (P-4); Preconditions and Remedies, a raise case where the case schema can hold the
   input; R where R gives a wrong answer or an internal error (B-3, NEWS); then Python,
   with the two tests of run 4 unit 2 spec S-01 (two clashing `.fns` names in reverse
   column order; both numbers NaN names `max_hole_area`).

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself, writing their input files as UTF-8.

- Unit 1: builder `general-task-execution` (sonnet, effort medium: text a disposition
  gives), everything in one working tree, left uncommitted; the orchestrator runs the gate
  and makes the one commit. No reviewer (text copied from an accepted disposition);
  `pixi run validate`, `pixi run r-test`, and `pixi run test` are its gate.
- Unit 2: builder `general-task-execution` (opus, effort high), then `hl-implementer`
  (sonnet, medium) from that head; `hl-hydro-reviewer` on the binding diff since
  `bba10dc`, `hl-diff-reviewer` on the R, case, §4 and NEWS part; `hl-spec-reviewer` if
  the implementer's silent list is not empty; one fix round on REVISE; one Log entry.
- Unit 3: builder `general-task-execution` (opus, effort high), then `hl-implementer`
  (sonnet, medium) from that head; `hl-hydro-reviewer` on the binding diff since
  `c077094`; `hl-spec-reviewer` if the silent list is not empty; one fix round on REVISE;
  one Log entry.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and the `plan:` commit that rewrites or removes the rows.

## BACKLOG rows pulled in

- `remedies.json` keys agent-drafted in M6h run 4 (BACKLOG M6; unit 1; §4 row not needed).
- `accumulate_downstream` reads `divergence` beside `divergence_fraction` (BACKLOG M6;
  unit 2; §4 row added).
- `dissolve_polygons` number arguments that are not numbers (BACKLOG M6; unit 3; §4 row
  not needed).

A row leaves BACKLOG in the commit that lands its last part; a row with parts left is
rewritten in that commit to what is left.

Not pulled in: every `## After parity` row, the M7 rows, and the Any time rows.

## Last logged read per description

| description | read SHA |
| --- | --- |
| accumulate_downstream.md | bba10dc (M6h run 4 unit 4) |
| dissolve_polygons.md | c077094 (M6h run 4 unit 2) |

## Done-when items the script does not check

- Per release: the `py-v0.x` release for the linear-referencing, aggregate-flowpath, and
  geometry groups (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`): report the result and which notes come
  from the environment.
- Done-check: `Rscript dev/done_check.R M6h`, and `Rscript dev/done_check.R M6`.
