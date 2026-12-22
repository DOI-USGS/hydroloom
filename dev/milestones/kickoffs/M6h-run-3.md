# Kickoff: M6h, run 3

Base `2695ef7` on `python-port` (`57cc6f6`, the review file's dispositions, plus the
maintainer's CI commit). Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution` on description and R behavior units;
claude-sonnet-5.5 for `hl-implementer`, `hl-spec-reviewer`, `hl-diff-reviewer`, and
`general-task-execution` on the remedies unit, from the `model` field of each agent file.

Written by the orchestrator from `REVIEW_12102026-M6h-run2.md`, the open BACKLOG M6 rows,
and the maintainer's message of this run (P-5). All four items are dispositioned, and the
B-4 and B-5 lines and the 44 Log cells were transcribed in `57cc6f6`, so no `rules:`
commit is left. The maintainer's message names the units: the accepted remedies read
applied in one commit, then `dissolve_polygons` from the benchmark note (description and
cases, then Python), then the four remaining BACKLOG M6 rows; nothing from `## After
parity`. The run logs in `dev/milestones/M6h.md` as run 3; its Plan gains this kickoff's
line in unit 1's commit.

## Units, in dependency order

1. `remedies.json` read applied (REVIEW_12102026-M6h-run2 item 1, accept all) — in one
   commit: the proposed texts of hydro H-01 to H-20 and modeler M-01 to M-26
   (`dev/milestones/M6h/log/run2-unit1.findings.md`) in `inst/extdata/remedies.json`,
   M-02's glosses with aggregate feature and aggregate flowpath kept as two terms; the R
   `stop()` texts and `tests/testthat/test_utils.R` assertions that repeat them; the
   description Remedies tables that quote them; H-03 (`confluences_divergence_not_number`
   in `get_confluences.md` Preconditions and Remedies, `get_subpath` out of `raised_by`)
   and H-08 (the `check_hy_graph.md` pointer to "the key's `r_text`"); the verify items
   H-21, H-22, M-27 to M-29, each applied where the field name is confirmed wrong; and the
   `get_confluences.md` Preconditions sentence that the label refusal departs from B-2
   until the BACKLOG M6 `divergence` labels row is decided (item 3, unit 7 hydro H-02).
   A placeholder a proposal adds (H-18 `{id}`, H-19 `{function}` and `{argument}`, or
   `fix_flowdir` keys of its own) is filled at the R and Python raise sites in the same
   commit; the BACKLOG `remedies.json` row leaves in it.
2. `dissolve_polygons` — description and cases, from `benchmarks/wbd/RESULTS.md`:
   ROADMAP §2 (`coverage_union_all` with `union_all` fallback, where the fallback tests
   validity as well as catching an exception; holes by `get_interiors` and `Polygon`
   rebuild; gaps by `buffer(+d).buffer(-d)`, with the segment count R uses; largest part
   by `get_parts` and `area`; `groupby` for summaries; G-5); the §4 row on the
   `work_crs` default (deprecated, then required), R warning with NEWS where it lands;
   what it does with an empty catchment from `check_valid` (BACKLOG M6 row, G-13);
   drafted keys; cases and fixtures under 1 MiB, R-generated layers.
3. `dissolve_polygons` — Python.
4. `divergence` labels package-wide (follow-up) — the BACKLOG M6 row: one ingest rule
   (SPEC, in a `plan:` commit, with the §4 row) reading "none", "main", "minor" as 0, 1,
   2 through `hy_vocab.json` `divergence.values` in every function that reads
   `divergence`, R and Python; a sentence in each description that reads it; the
   `get_confluences` refusal of labels lifted, fixture row c1 kept as "?"; a case each
   where a label changes an answer; NEWS.
5. A text `id_measure` on `get_subpath`, `add_hydro_location_distance`,
   `index_hydro_location_distance` (follow-up) — the BACKLOG M6 row as written: the
   M6h run 2 unit 4 rule on those three tables, `hydro_location_distance_number_invalid`
   widened or a key of their own (agent-drafted, P-4); R's stop for the base R error an
   accident (B-3), NEWS only; a raise case each.
6. `get_node` review items (follow-up) — the BACKLOG M6 row: the Preconditions example
   corrected to what `align_names.md` step 5 does (a binding sentence); a table with two
   columns named `id` stops with a catalog key, not `AttributeError` (A-10).
7. `get_subpath` text `length_km` off the axis (follow-up) — the BACKLOG M6 row: a
   flowline with no `aggregate_id` is not read, so its text `length_km` raises nothing in
   Python; a case if the description's sentence has none.

## Who does what

The orchestrator builds nothing (P-5). It runs `pixi run merge-findings` and
`pixi run record` itself.

- Unit 1: builder `general-task-execution` (sonnet, effort medium: text a disposition
  gives) for everything outside `src/` and `tests/python/`, left uncommitted; then
  `hl-implementer` (sonnet, medium) on the same working tree for the Python raise sites
  and tests a new placeholder needs, uncommitted; the orchestrator runs the gate and makes
  the one commit with both trailers. No reviewer: text copied from an accepted
  disposition (orchestrator.md Running); `pixi run validate`, `pixi run r-test`, and
  `pixi run test` are its gate.
- Unit 2: builder `general-task-execution` (opus, effort high); `hl-hydro-reviewer`
  (first read, whole file) and `hl-diff-reviewer` (R and case parts) in parallel; one fix
  round on REVISE; `inst/` layers committed by the builder.
- Unit 3: builder `hl-implementer` (sonnet, medium); reviewer `hl-spec-reviewer` alone,
  one fix round on REVISE; `inst/` layers staged by the orchestrator into the
  implementer's commit; no follow-up agent.
- Units 4 to 6 (follow-ups): builders `general-task-execution` (opus, effort high), then
  `hl-implementer` (sonnet, medium) from that head; reviewer by orchestrator.md Running:
  `hl-hydro-reviewer` on the binding diff where one changed, `hl-spec-reviewer` where the
  implementer's silent list is not empty; one fix round on REVISE; one Log entry.
- Unit 7 (follow-up, Python only unless the description lacks the case):
  `hl-implementer` (sonnet, medium); no reviewer when lint and test pass, the silent list
  is empty, and no binding sentence changed.
- End of run: `general-task-execution` (sonnet, medium) makes the one housekeeping commit
  (P-2) and the `plan:` commit that rewrites or removes the rows.

## BACKLOG rows pulled in

- `remedies.json`: the accepted read applied (BACKLOG M6; unit 1; §4 row not needed).
- `dissolve_polygons` and an empty catchment (BACKLOG M6; unit 2; §4 row exists for
  `work_crs`; added if the empty-catchment call changes R).
- `divergence` as the labels of its codes (BACKLOG M6; unit 4; §4 row added).
- A text `id_measure` outside the text-`divergence` row's two tables (BACKLOG M6; unit 5;
  §4 row not needed, B-3).
- `get_node` review items from M6h run 2 unit 3 (BACKLOG M6; unit 6; §4 row not needed).
- `get_subpath` text `length_km` off the axis (BACKLOG M6; unit 7; §4 row not needed).

A row leaves BACKLOG in the commit that lands its last part; a row with parts left is
rewritten in that commit to what is left.

Not pulled in: every `## After parity` row, the M7 rows, and the Any time rows.

## Last logged read per description

From the Log entry headers that name the function. Unit 4 touches every description that
reads `divergence`; its reader reads the unit's binding diff, and the builder names any
binding change between a description's read SHA and the base.

| description | read SHA |
| --- | --- |
| dissolve_polygons.md | none (first read) |
| get_confluences.md | d3c8208 (M6h run 2 unit 7) |
| get_subpath.md | d3c8208 (M6h run 2 unit 7) |
| add_hydro_location_distance.md | 5da46e5 (M6g run 1 unit 6) |
| index_hydro_location_distance.md | 950ad01 (M6h run 1 unit 1) |
| get_node.md | b563221 (M6h run 2 unit 3) |
| check_valid.md | 0cf0bd7 (M6h run 2 unit 5) |
| accumulate_downstream.md | bed69b6 (M6c run 2) |
| add_return_divergence.md | 2cbedfb (M6c run 3) |
| add_divergence.md | 2cbedfb (M6c run 3) |
| add_toids.md | a0f9677 (M6f run 1 unit 11) |
| navigate_connected_paths.md | a0f9677 (M6f run 1 unit 11) |
| make_attribute_topology.md | a965319 (M6h run 2 unit 8) |

## Done-when items the script does not check

- `remedies.json` read by both readers dispositioned in the Log: dispositioned
  2026-12-10; applied in unit 1.
- `dissolve_polygons` at parity: units 2 and 3.
- Per release: the `py-v0.x` release for the linear-referencing, aggregate-flowpath, and
  geometry groups (ROADMAP M6); not in this run; report as not met.
- `R CMD check --as-cran` (`pixi run r-check`): report the result and which notes come
  from the environment.
- Done-check: `Rscript dev/done_check.R M6h`, and `Rscript dev/done_check.R M6`.
