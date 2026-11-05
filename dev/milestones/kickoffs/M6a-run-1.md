# Kickoff: M6a, run 1

Base `357adbd` on `python-port`. Effort high. Model claude-opus-5.5.

Written by the orchestrator from `REVIEW_11042026-run5.md` (no rules proposed, no
citations needed, so no Disposition line to fill) and the open BACKLOG M6 rows (P-5).
M6a is the first phase-2 group, the topology functions the phase-1 parity exceptions wait
on: `check_hy_graph` and `to_flownetwork` (ROADMAP §2, M5 Done-when moved to M6 by P-5).
Effort is high because the run carries the first phase-2 description and the first R
ingest change of M6. The record is `dev/milestones/M6a.md`.

Who does what. The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` (R, description Changes line, manifest,
  expectations, NEWS); reviewer `hl-style-reviewer` on the diff, one fix round; `inst/`
  layers committed by the builder. No reader: `check_hy_graph.md` binding sections already
  state the R behavior this unit lands (frozen, P-4).
- Unit 2: builder `general-task-execution`, as unit 1. `hy.md` binding sections change only
  where they say R waits for M6; `hl-hydro-reviewer` reads the binding diff of `hy.md`
  since its last logged read, findings `record` unless one shows a sentence the §4 row
  added to be false.
- Unit 3: `port-function`. `hl-implementer`; `hl-spec-reviewer` and `hl-style-reviewer` on
  the diff, one fix round. Python-generated layers, if any, staged and committed by a
  `general-task-execution` builder inside the unit.
- Unit 4: builder `general-task-execution` (description, cases, R-generated expectations,
  R remedies keys, A-4 code-table row, navigate_network_dfs.md edit the P-1 BACKLOG row
  decides); `hl-hydro-reviewer` reads `to_flownetwork.md` whole (first read), one fix round;
  `hl-style-reviewer` on the R diff.
- Unit 5: `port-function` as unit 3. The parity regeneration runs in R and goes to
  `general-task-execution` inside the unit.

Each unit is one Log entry in `dev/milestones/M6a.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## Units, in dependency order

1. `check_hy_graph` repeated-pair table in R — R change (§4 S-6 row, D3-166, D3-209). R
   returns the repeated-pair table (`id`, `toid`, one row per distinct pair, first-row
   order), checked after the divergence check and before the cycle check. Case
   `check_hy_graph_duplicated_edge` regenerates to the pair table and is `[r, python]`
   (P-5 2026-11-04: not a B-5 raise, so R closes under B-3 and no `[python]` case is
   added). `check_hy_graph.md` Changes line and the "R in M6" sentences restated as landed
   (P-2).
2. Repeated pair and missing `id` raise at R ingest — R change (§4 S-6 row; §4 row added for
   the missing `id`, BACKLOG M6 row, B-1, D3-191). R `hy()` raises `id_toid_pair_repeated`
   and `id_missing` as Python does. Case `hy_network_type_duplicated_edge` becomes a raise
   case under `hy` or is dropped (BACKLOG row). `is_dendritic` no longer reads a repeat as
   a divergence (§4 S-6 row). `check_hy_graph` keeps listing pairs (its ingest skips the
   raise, as Python's does).
3. `check_hy_graph` (Python) — exported, wrapping the SCC kernel in `_kernels/walk.py`;
   every shared case passes; parity row `r, python`.
4. `to_flownetwork` description and cases — description, cases and expectations, R change
   (A-10 §4 row: R error text from new catalog keys for its typed stops, agent-drafted,
   P-4). `navigate_network_dfs.md` states the `hy_node` main-direction route as the
   `to_flownetwork` conversion R does, replacing `node_main_needs_flownetwork` (BACKLOG M6
   row, P-1).
5. `to_flownetwork` (Python) — exported; the five `navigate_network_dfs` main-direction
   node cases and the two `make_index_ids` flownetwork cases go `[r, python]`;
   `navigate_network_dfs` converts in place of raising `node_main_needs_flownetwork`;
   parity regenerates and `make_index_ids`, `navigate_network_dfs`, `to_flownetwork`
   read `r, python`.

## BACKLOG rows pulled in

- R side of the repeated (`id`, `toid`) pair raise at ingest (BACKLOG M6; §4 row exists).
- R `hy()` keeps a missing `id` value (BACKLOG M6; §4 row added in unit 2's `plan:`
  commit).
- The `check_hy_graph` Python-only `supported_by: [python]` raise case (BACKLOG M6; §4 row
  not needed). Closed by unit 1 under P-5 2026-11-04: the case is shared, not Python-only.
- The five `navigate_network_dfs` cases on a `hy_node` table in a main direction (BACKLOG
  M6; §4 row not needed).
- The two `make_index_ids` cases whose `prepare` is `to_flownetwork` (BACKLOG M6; §4 row
  not needed).
- A-4 code table rows, the `to_flownetwork` row only (BACKLOG M6; the row stays open for
  the rest).

Not pulled in: `is_dendritic` node-table detection (lands with `add_divergence`), the 3DHP
aliases (no unit reads them), the `remedies.json` read (David), the WBD benchmark, the
A-13 pass on `index_points_to_lines` and `accumulate_downstream`.

## Last logged read per description

| description | read SHA |
| --- | --- |
| check_hy_graph.md | `7e21308`; frozen (P-4) |
| hy.md | from its last Log entry; frozen (P-4); unit 2 changes binding text by §4 row (P-1) |
| navigate_network_dfs.md | `9cfc1da`; frozen (P-4); unit 4 changes binding text by BACKLOG row (P-1) |
| to_flownetwork.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `check_hy_graph` and
  `to_flownetwork`, with the seven moved phase-1 cases `[r, python]`.
- `remedies.json` read by both readers: not in this run (David); report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run,
  report as not applicable.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
