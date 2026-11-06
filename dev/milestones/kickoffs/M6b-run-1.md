# Kickoff: M6b, run 1

Base `d1d52eb` on `python-port`. Effort high. Model claude-opus-5.5 for the orchestrator,
`hl-hydro-reviewer`, and `general-task-execution`; claude-sonnet-5.5 for `hl-implementer`,
`hl-spec-reviewer`, `hl-style-reviewer`, and `hl-aggregator`, from the `model` field of each
agent file (`d1d52eb`). Each Log entry's Assisted-by line records the model the commit
trailers name, so the run shows whether dispatch honors the field.

Written by the orchestrator from `REVIEW_11062026.md` (three rules dispositioned, all
`accept`; three citations settled, two with wording for the next description-side unit) and
the open BACKLOG M6 rows (P-5). M6a, the topology group, has every function at parity; its
done-check fails only on the seven cells REVIEW_11062026 holds, which unit 1 fills, and on
BACKLOG M6 rows that belong to later groups. M6b is the attributes group of ROADMAP §2, in
its order: this run lands `add_levelpaths` and `add_pathlength`. `add_levelpaths` calls only
phase-1 functions and `to_flownetwork`, all at parity; `add_pathlength` reads `topo_sort`
and `toid`. `add_levelpaths` is a named kernel (K-6), so its description states the kernel
signature before the implementer starts (ROADMAP §1 kernel gate), and its Log entry is
flagged for the second review (ROADMAP M6 Record). asv and the scale harness arrive with it
(ROADMAP M6 Deliverable, VERIFICATION §5). Effort is high because the run carries two
first-read descriptions and the first sequential kernel of M6b. The record is
`dev/milestones/M6b.md`.

Who does what. The orchestrator builds nothing (P-5).

- Unit 1: builder `general-task-execution` for (a) and (b); `hl-implementer` for the Python
  in (c), its own commit; `hl-style-reviewer` on the diff of (b) and (c), one fix round;
  `inst/` layers committed by the `general-task-execution` builder. No reader: the
  `make_node_topology.md` and `subset_network.md` edits are in References, outside the
  binding sections (frozen, P-4), and the `get_bridge_flowlines.md` Signature edit is the
  disposition's instruction (P-1).
- Units 2 and 5: builder `general-task-execution` (description, cases, fixtures,
  R-generated expectations, R change where a §4 row or B-3 decides it, NEWS, catalog keys
  drafted for the M6 read, P-4); `hl-hydro-reviewer` reads the description whole (first
  read), one fix round; `hl-style-reviewer` on the R diff; `inst/` layers committed by the
  builder.
- Units 3 and 6: `port-function`. `hl-implementer`; `hl-spec-reviewer` and
  `hl-style-reviewer` on the diff, one fix round. A `general-task-execution` follow-up
  stages the implementer's `inst/` files and regenerates parity in R (orchestrator.md
  Running).
- Unit 4: builder `general-task-execution` (`benchmarks/`, the scale harness, the `scale`
  and `bench` pixi tasks, and pooch as a dependency); `hl-style-reviewer` on the diff, one
  fix round. The harness edits no `src/` or `tests/python/` file; a change there goes to
  `hl-implementer` in the same unit, as its own commit.

Each unit is one Log entry in `dev/milestones/M6b.md`, written by `hl-aggregator` in mode
`record` before the unit's last commit.

## Units, in dependency order

1. REVIEW_11062026 dispositions and the citation wording. (a) `rules:` the B-4 line on
   `capabilities` with the count dropped, the B-1 line on node columns read wherever the
   table carries them, and the B-4 line on a set of flowlines returned as a pandas `Index`
   of `str` named `id`, each with REVIEW_11062026 as its source; the seven M6a.md cells
   (lines 162, 165, 275, 334, 342, 346, 347) read `see REVIEW_11062026`. (b)
   `make_node_topology.md` References NHDPlus bullet gains the page (User Guide p. 53 to
   54); `subset_network.md` References NHDPlus bullet takes the sink wording the citation
   disposition gives; a Changes line in each. (c) `get_bridge_flowlines.md` Signature names
   the returned `Index` `id`, and Python `get_bridge_flowlines` returns it named `id` (B-4
   line, P-1).
2. `add_levelpaths` description and cases — description with the level-path kernel
   signature (K-6), cases and expectations, R change: level-path ties fall through to
   identifier byte order (§4 row, D-11) and a missing `weight_attribute` value raises
   naming the row (§4 S-6 row), each with NEWS.
3. `add_levelpaths` (Python) — exported, the kernel in `_kernels/sequential.py`; every
   shared case passes; parity row `r, python`; Log entry flagged for the second review.
4. Scale harness and asv — `pixi run scale` against New Hope with `HYDROLOOM_SCALE_FIXTURE`
   unset, comparing every ported function in R and Python in memory and writing the JSON
   evidence file under `benchmarks/results/scale/`; asv timing and `peakmem` on New Hope
   under `benchmarks/`, `pixi run bench`; pooch in the dependencies with the registry
   entry for HU04 0204 left for the `fixtures-v1` release asset, which the maintainer
   uploads (a BACKLOG row, Owner David).
5. `add_pathlength` description and cases — description, cases and expectations, R change
   where one is decided; the A-4 code table row gains `length_km`.
6. `add_pathlength` (Python) — exported; every shared case passes; parity row `r, python`.

## BACKLOG rows pulled in

- A-4 code table rows, the `add_pathlength` `length_km` row only (BACKLOG M6; the row
  stays open for the rest).

Not pulled in: `is_dendritic` node-table detection and its `id_missing` check (land with
`add_divergence`), the 3DHP aliases (neither description reads one), the `remedies.json`
readers' read, the WBD benchmark, the A-13 pass on `index_points_to_lines` and
`accumulate_downstream`.

## Last logged read per description

| description | read SHA |
| --- | --- |
| make_node_topology.md | `cd7295b`; frozen (P-4); unit 1 edits outside the binding sections |
| subset_network.md | `6bd6e9f`; frozen (P-4); unit 1 edits outside the binding sections |
| get_bridge_flowlines.md | `a0bcc7d`; frozen (P-4); unit 1 Signature edit by disposition (P-1) |
| add_levelpaths.md | none (first read) |
| add_pathlength.md | none (first read) |

## Done-when items the script does not check

- Per function: description, cases, R expectations, and Python are logged rounds on
  `python-port`, and the parity row reads `r, python` for `add_levelpaths` and
  `add_pathlength`.
- `remedies.json` read by both readers: not in this run; report as not met.
- Per release: `pixi run scale` and `pixi run bench` on record; no release in this run;
  report whether unit 4 put a New Hope entry on record.
- `R CMD check --as-cran` on the tarball: report the result and which notes come from the
  environment.
