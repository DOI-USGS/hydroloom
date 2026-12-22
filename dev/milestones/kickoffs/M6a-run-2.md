# Kickoff: M6a, run 2

Base `36a1e2e` on `python-port`. Effort high. Model claude-opus-5.5.

Written by the orchestrator from `REVIEW_11052026.md` (both rules dispositioned, `accept`
and `accept with edit`; both citations settled with wording for the next description-side
unit) and the open BACKLOG M6 rows (P-5). M6a is the topology group of ROADMAP §2; run 1
landed `check_hy_graph` and `to_flownetwork`, and this run lands the rest of the group:
`make_node_topology`, `subset_network`, and `get_bridge_flowlines`. All three call only
phase-1 functions and `to_flownetwork`, which are at parity (ROADMAP M6 Do not touch).
`get_bridge_flowlines` is a named kernel (SPEC K-6, bridge detection in
`_kernels/sequential.py`), so its description states the kernel signature before the
implementer starts (ROADMAP §1 kernel gate) and its Log entry is flagged for the second
review (ROADMAP M6 Record). Effort is high because the run carries three first-read
descriptions. The record is `dev/milestones/M6a.md`.

Who does what. The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution`; reviewer `hl-style-reviewer` on the diff of the
  wording and cases commits, one fix round; `inst/` layers committed by the builder. No
  reader: the `to_flownetwork.md` edits are in Definition and References, outside the
  binding sections (frozen, P-4; the disposition is the instruction, P-1).
- Units 2, 4, 6: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change where a §4 row or B-3 decides it, NEWS, catalog keys
  drafted for the M6 read, P-4); `hl-hydro-reviewer` reads the description whole (first
  read), one fix round; `hl-style-reviewer` on the R diff; `inst/` layers committed by the
  builder.
- Units 3, 5, 7: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round. The orchestrator stages Python-generated
  `inst/` layers into the implementer's commit (orchestrator.md Running). The parity
  regeneration runs in R and goes to `general-task-execution` inside the unit.

Each unit is one Log entry in `dev/milestones/M6a.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## Units, in dependency order

1. REVIEW_11052026 dispositions and the carried-over description-side work — three
   commits. (a) `rules:` the accepted B-1 line on a missing `id`, the B-5 decided case
   without the repeated pair, and the B-1 line on a connection leaving the table, each with
   REVIEW_11052026 as its source; the M6a.md cells unit 2 S-01 and unit 4 B-01 read
   `see REVIEW_11052026`. (b) `to_flownetwork.md` Definition `upmain` and References
   PlusFlow bullet take the wording the citation dispositions give, with a Changes line;
   the Any time `upmain` `plain` row takes the UpHydroSeq fact. (c) The two S-6 cases on
   a valid flownetwork fixture: `hy_capabilities` read through `hy()` and the `add_toids`
   `toid_already_present` stop (D3-38), `[r, python]` where both harnesses run the
   `prepare`.
2. `make_node_topology` description and cases — description, cases and expectations,
   R change where one is decided; the flownetwork `make_node_topology` via key of the A-4
   code table.
3. `make_node_topology` (Python) — exported; every shared case passes; parity row
   `r, python`.
4. `subset_network` description and cases — description, cases and expectations, R change
   where one is decided.
5. `subset_network` (Python) — exported; every shared case passes; parity row
   `r, python`.
6. `get_bridge_flowlines` description and cases — description with the bridge-detection
   kernel signature (K-6), cases and expectations, R change where one is decided.
7. `get_bridge_flowlines` (Python) — exported, the kernel in `_kernels/sequential.py`;
   every shared case passes; parity row `r, python`; Log entry flagged for the second
   review.

## BACKLOG rows pulled in

- `hy_capabilities` has no case on a flownetwork read through `hy()` (BACKLOG M6; §4 row
  not needed).
- `add_toids` has no case for the D3-38 `toid_already_present` stop on a flownetwork
  (BACKLOG M6; §4 row not needed).
- A-4 code table rows, the flownetwork `make_node_topology` via key only (BACKLOG M6; the
  row stays open for the rest).
- The `hy_vocab.json` `upmain` `plain` sentence (BACKLOG Any time; the row gains the fact,
  the sentence stays David's, P-4).

Not pulled in: `is_dendritic` node-table detection and its `id_missing` check (land with
`add_divergence`), the 3DHP aliases (no unit reads them), the `remedies.json` readers'
read, the WBD benchmark, the A-13 pass on `index_points_to_lines` and
`accumulate_downstream`.

## Last logged read per description

| description | read SHA |
| --- | --- |
| to_flownetwork.md | `f78f9a0`; frozen (P-4); unit 1 edits outside the binding sections |
| make_node_topology.md | none (first read) |
| subset_network.md | none (first read) |
| get_bridge_flowlines.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `make_node_topology`,
  `subset_network`, and `get_bridge_flowlines`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run,
  report as not applicable.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
