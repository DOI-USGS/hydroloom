---
requires:
  pattern: [hy_topo, hy_node, hy_flownetwork]
  columns: [divergence, levelpath]
  via: {}
---

# to_flownetwork

## Signature

R: `to_flownetwork(x, warn_dendritic = TRUE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_leveled`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `warn_dendritic` | R only: flag, R `logical` length one | `TRUE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `to_flownetwork(network)`. `network` is R's `x` (A-9). SPEC A-16 has no row for the function, a phase-2 one. Python has no `warn_dendritic` (RULES B-5): the argument only silences the `toid_dendritic` warning, which Python's `warnings` filters do, as for the dropped `silent` (Changes).

Return: one row per connection between two flowlines, with these columns in this order.

| column | type | when |
| --- | --- | --- |
| `id` | identifier, the type of `id` (I-1, I-2) | always |
| `toid` | identifier, the type of `id` | always |
| `upmain` | flag: R `logical`, Python `bool` (I-8) | unless the input is the `hy_node` pattern without `divergence` or `levelpath` |
| `downmain` | flag: R `logical`, Python `bool` (I-8) | as `upmain` |

No input column passes through, and geometry is dropped, since a flowline above a divergence has more than one row. Column names are the hydroloom names whatever the input names were; R does not restore them. R returns class `hy_flownetwork` with no `orig_names` or `dendritic` attribute. Python returns a DataFrame, never a GeoDataFrame, and attaches nothing; `representation()` (A-2) of the result is `hy_flownetwork` when an `id` repeats and `hy_topo` otherwise.

No named kernel (K-6). The work is two joins on `id` and no CSR index is built.

## Preconditions

The input goes through `hy(x, clean = TRUE)` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier checks). It must then be one of three patterns, each with `divergence` and `levelpath`:

- `hy_topo`, `id` unique with `toid` (`hy_leveled` included, A-3): read as given; the `toid_dendritic` warning below applies.
- `hy_node`, `fromnode`/`tonode` without `toid`: converted first with every downstream connection kept, the connections `add_toids(return_dendritic = FALSE)` returns (`algorithms/add_toids.md`), with no deprecation warning.
- `hy_flownetwork`, `id` repeating with `toid` (I-6): read as given.

`divergence` and `levelpath` are flowline attributes and hold one value per `id`. What is raised, in check order:

- `hy_topo` without `levelpath`, or `hy` (an identifier and no topology) without `levelpath`: stop with the representation guidance (`needs_leveled`). `hy` with `levelpath`: stop with `needs_topo` where `id` is unique, and `needs_one_row_per_id` where it repeats. R classes each `hydroloom_representation_error`; Python raises `RepresentationError`.
- `hy_node` without `divergence` or without `levelpath`: warn (`node_to_flownetwork_no_main`) and return `id` and `toid` only, every downstream connection kept, with no `upmain` or `downmain`. R `warning()`; Python `HydroloomWarning` (A-11).
- `hy_topo` with `levelpath`, `id` unique: warn (`toid_dendritic`) before any check below, so a call that then stops has warned. R warns only with `warn_dendritic = TRUE`; Python always warns.
- no `divergence` (`hy_topo` with `levelpath`, or `hy_flownetwork`): stop (`flownetwork_divergence_required`).
- no `levelpath` (`hy_flownetwork`): stop (`flownetwork_levelpath_required`).
- one `id` with more than one value of `divergence` or of `levelpath` across its rows: stop naming those flowlines by `id` (`flownetwork_attribute_inconsistent`). A `hy_topo` or a converted `hy_node` cannot meet this.
- `levelpath` missing on a flowline at either end of a connection whose `toid` is an `id` in the table: stop naming those flowlines by `id` in input row order (`levelpath_missing`, I-9). A missing `levelpath` on a flowline at no such connection is not read.
- `divergence` missing on the downstream flowline of a connection whose `toid` is an `id` in the table: stop naming those flowlines by `id` in input row order (`flownetwork_divergence_missing`, I-9). A missing `divergence` on a flowline no such connection drains to is not read.
- more than one connection of one flowline with `downmain` TRUE (Definition): stop naming the downstream flowlines of each such flowline by `id` (`downmain_divergence_conflict`).
- more than one connection into one flowline with `upmain` TRUE: stop naming the upstream flowlines of each such flowline by `id` (`upmain_levelpath_conflict`).

Every stop but `needs_leveled` is `HydroloomError` in Python. In both languages the text comes from `remedies.json` by key (A-10).

## Definition

Roxygen: converts an `hy` object into a flownetwork with "id", "toid", "upmain" and "downmain attributes. `divergence` holds 0, 1, or 2: 0 where there is only one downstream connection, 1 for the main connection downstream of a diversion, and 2 for a secondary connection downstream of a diversion. `levelpath` is an identifier, integer or, beyond 32 bits, character, with one and only one matching value upstream at each confluence.

A flownetwork lists each connection from a flowline to the flowline it drains to as one row, so a flowline above a divergence (a split into a main channel and one or more minor channels) has a row per downstream flowline. The two flags mark the main river through each split and each confluence. `divergence` is the NHDPlus coding, read on the downstream flowline: 1 on the main path below a divergence, 2 on a minor path, 0 on a flowline below no divergence. `levelpath` identifies the flowlines of one main river, from its headwater to where it ends at an outlet or joins a larger river (NHDPlus `LevelPathI`); a minor path starts a levelpath of its own at the divergence.

`downmain` on a connection to a flowline in the table is TRUE when that flowline is not a minor path (`divergence` other than 2), so at a divergence it is TRUE on the connection into the main path and FALSE on each connection into a minor path. A connection to a flowline outside the table (a terminal, I-4) has no `divergence` to read. It is TRUE when no other connection of the same flowline into the table is TRUE and it is that flowline's only connection leaving the table, and FALSE otherwise. An outlet's row is therefore TRUE. Where a clipped network keeps a divergence whose minor path leaves the table, the connection inside it is the main path and the one leaving it is not. Where two or more connections of one flowline leave the table and none inside is the main path, the table does not say which of them is, so each is FALSE.

`upmain` is TRUE on a connection whose downstream flowline is in the table and carries the upstream flowline's `levelpath`: the upstream flowline is the main river that continues through the confluence. It is FALSE on the connections of the joining tributaries, on a connection into the start of a minor path, whose levelpath begins there, and on a connection leaving the table. Walking `upmain` upstream thus follows one levelpath to its top. It differs from NHDPlus UpHydroSeq, which at the start of a minor path names the flowline above the divergence.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x, clean = TRUE)`, then dispatch; nothing is restored on return. `hy`: re-classify and dispatch, or stop with `needs_leveled` without `levelpath`, `needs_topo` with it and unique `id`, and `needs_one_row_per_id` with `id` repeated. Python: `as_hy`, then `_route` with native bodies for `hy_topo`, `hy_node`, and `hy_flownetwork`.
2. `hy_node` body: without both `divergence` and `levelpath`, warn `node_to_flownetwork_no_main` and return `id` and `toid` from `add_toids(return_dendritic = FALSE)` on `id`, `fromnode`, `tonode`. With both, build the same connections, carrying `divergence` and `levelpath` on every row of a flowline, and go on at step 4.
3. `hy_topo` body: without `levelpath`, stop with `needs_leveled`. With it, warn `toid_dendritic` (R: when `warn_dendritic`). `hy_flownetwork` body: no warning.
4. Check `divergence`, then `levelpath`, present (Preconditions). Keep `id`, `toid`, `divergence`, `levelpath`; drop geometry.
5. Take one (`id`, `divergence`, `levelpath`) per flowline; stop if an `id` has more than one (`flownetwork_attribute_inconsistent`).
6. Join each connection to its downstream flowline's `divergence` and `levelpath` by `toid`. A connection is inside the table when its `toid` is an `id` (I-4). Stop with `levelpath_missing` where a flowline at either end of an inside connection has no `levelpath`, then with `flownetwork_divergence_missing` where the downstream flowline of an inside connection has no `divergence`.
7. `downmain`: on an inside connection, the downstream `divergence` is not 2; on a connection leaving the table, no inside connection of the same `id` has `downmain` TRUE and no other connection of that `id` leaves the table. `upmain`: the connection is inside and the downstream `levelpath` equals the upstream one.
8. Stop if any `id` has two `downmain` rows (`downmain_divergence_conflict`, naming the downstream flowlines) or any `toid` two `upmain` rows (`upmain_levelpath_conflict`, naming the upstream flowlines). R's `new_hy_flownetwork()` checks the same two invariants again.

Row order, binding (D-14): the function sorts nothing. On the `hy_topo` and `hy_flownetwork` routes, output rows are the input rows in input order. On the `hy_node` route they are the connections in `add_toids(return_dendritic = FALSE)` order: the input order of the upstream flowline, and a flowline's connections in the input order of its downstream flowlines (`add_toids.md` step 7). This is the only tie rule; at a divergence the order of a flowline's rows is never identifier order. Named rows in each stop follow the same order. No sentinel: outlets keep their `toid`, which after ingest is the reserved value or an identifier outside the table (I-5), and nothing crosses the K-1 boundary. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- The columns are `id`, `toid`, `upmain`, `downmain`, or `id`, `toid` on the warned `hy_node` route; `upmain` and `downmain` are never missing (I-8).
- `id` and `toid` have the type of the input `id` (always `str` in Python).
- The set of (`id`, `toid`) pairs equals the input's on the `hy_topo` and `hy_flownetwork` routes, and the pairs `add_toids(return_dendritic = FALSE)` returns on the `hy_node` route; each pair appears once.
- At most one row of each `id` has `downmain` TRUE; at most one row of each `toid` has `upmain` TRUE.
- On a row whose `toid` is an `id`, `downmain` is TRUE exactly when that flowline's `divergence` is not 2.
- On a row whose `toid` is not an `id`, `downmain` is TRUE exactly when no row of the same `id` whose `toid` is an `id` has `downmain` TRUE and no other row of that `id` has a `toid` that is not an `id`; an `id` with one row, whose `toid` is not an `id`, has `downmain` TRUE there.
- `upmain` is TRUE exactly when `toid` is an `id` and that flowline's `levelpath` equals the row's.
- On the `hy_topo` route the row count equals the input's; on the `hy_node` route it equals the connection count of `add_toids(return_dendritic = FALSE)`.
- Output rows follow input row order on the `hy_topo` and `hy_flownetwork` routes, and `add_toids(return_dendritic = FALSE)` order on the `hy_node` route.
- D-7: for a row-permuted input, the multiset of rows is unchanged; only their order follows the permutation.
- Zero-row input returns zero rows with every column typed (I-11).

Conformance compares every column of every case, including `to_flownetwork_new_hope`, since the output holds only the four columns.

## Complexity

O(n + m) time with hashing (O(m log m) with sorted joins) and O(n + m) space, for n flowlines and m connections; m = n on the `hy_topo` route.

## Edge cases

- One flowline: one row, `toid` the outlet value, `upmain` FALSE, `downmain` TRUE (`to_flownetwork_single_flowline`).
- No connections (every `toid` outside the table), with one row per flowline, as always on the `hy_topo` and `hy_node` routes: each row `upmain` FALSE and `downmain` TRUE.
- Two or more connections of one flowline leaving the table and none inside, on the `hy_flownetwork` route: each has `downmain` FALSE and `upmain` FALSE, and the function does not stop, since the table does not say which of them is the main path (`to_flownetwork_both_leave`).
- Zero rows: zero rows with `id` and `toid` typed as `id` and both flags typed, on the `hy_node` route as on the others (`to_flownetwork_zero_rows`, I-11).
- A dendritic `toid` (`hy_topo` or `hy_leveled`): the connections into minor paths are not in the table, so no `downmain` is FALSE except on a connection into a flowline coded 2 that `toid` kept; warns `toid_dendritic` and returns (`to_flownetwork_dendritic_toid`, `to_flownetwork_dendritic_toid_warns`). R's `warn_dendritic = FALSE` silences the warning only.
- A `hy_node` table without `divergence` or `levelpath`: warns `node_to_flownetwork_no_main` and returns `id` and `toid` with every connection kept (`to_flownetwork_node_no_main`, `to_flownetwork_node_no_main_warns` on `return_divergence.gpkg`). `capabilities` reports the function unavailable there, since the result carries no main path.
- A divergence whose minor branch leaves the table. In a node table the connection is not built, so the flowline above has one row, with `downmain` TRUE (`to_flownetwork_node_minor_absent`). In an edge list the connection leaving the table has `downmain` FALSE, since the connection into the main path is TRUE (`to_flownetwork_minor_leaves`).
- A divergence whose main branch leaves the table. In a node table the flowline above keeps only its connection into the minor path, with `downmain` FALSE, so that flowline has no row with `downmain` TRUE (`to_flownetwork_node_main_absent`); `navigate_network_dfs` walking `downmain` stops there. In an edge list the connection leaving the table is TRUE, since the one inside is coded 2 (`to_flownetwork_main_leaves`).
- A split where every downstream flowline in the table is coded 2: no row of the flowline above has `downmain` TRUE unless exactly one connection leaves the table; the function does not stop, since the main path may lie outside it.
- `divergence` missing on the downstream flowline of a connection inside the table: stops (`flownetwork_divergence_missing`, `to_flownetwork_divergence_missing`, naming flowline 3). A missing `divergence` on a flowline no row drains to is not read.
- `levelpath` missing at an end of a connection inside the table: stops (`levelpath_missing`, `to_flownetwork_levelpath_missing`, naming flowline 3).
- Two downstream flowlines coded other than 2 below one flowline: stops naming them (`downmain_divergence_conflict`, `to_flownetwork_two_main_paths`, flowlines 2 and 3).
- Two upstream flowlines carrying the downstream flowline's levelpath: stops naming them (`upmain_levelpath_conflict`, `to_flownetwork_two_upmain`, flowlines 4 and 5).
- An edge list whose rows for one flowline disagree in `levelpath` or `divergence`: stops (`flownetwork_attribute_inconsistent`, `to_flownetwork_attribute_inconsistent`, flowline 1).
- Duplicated row (a repeated `id`, `toid` pair): stops at ingest (`id_toid_pair_repeated`, S-6, D3-57).
- Input that is already a flownetwork with `upmain` and `downmain` and no `divergence`: stops (`flownetwork_divergence_required`); the flags are recomputed only from `divergence` and `levelpath`.
- Missing weight, zero-length line, empty name: not applicable; no such column is read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `levelpath`, `hy` or `hy_topo` | The function follows each flowline's levelpath, the identifier of the main river it lies on, and the network has no levelpath column. Where the network also has no toid or fromnode/tonode, it has no downstream connections; add_toids() builds them first. | all | add_levelpaths(), after add_toids() where the network has no toid, then call again. | `needs_leveled` |
| `levelpath` present, and `id` absent or repeated without `toid` | The function reads one row per id, and the network repeats id or has none. | all | Pass the table add_levelpaths() returns, one row per flowline, then call again. | `needs_one_row_per_id` |
| `levelpath` present, unique `id`, and no `toid` or `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has none and no fromnode/tonode to build one from. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| dendritic `toid` (warning) | to_flownetwork() was given a toid with one downstream flowline per flowline, so the connections into minor channels are absent and every downmain it can set is on a main channel. The result is correct for the connections present; the minor channels are missing from it. | all | Call to_flownetwork() on the network's fromnode/tonode, or on an id/toid table that keeps every downstream connection. | `toid_dendritic` |
| `hy_node` without `divergence` or `levelpath` (warning) | fromnode/tonode alone do not say which flowline is the main path at a divergence or confluence, so the converted network carries no upmain/downmain. | all | add_divergence(), given the coastal and inland outlets, then add_levelpaths(), before the conversion. | `node_to_flownetwork_no_main` |
| no `divergence` | downmain marks the main channel where a flowline splits into two or more downstream flowlines, read from the downstream flowlines' divergence, and the network has no divergence column. | all | add_divergence(), given the coastal and inland outlets, to compute divergence. | `flownetwork_divergence_required` |
| no `levelpath`, `hy_flownetwork` | upmain marks the upstream flowline that continues the main river where flowlines join, read from levelpath, and the network has no levelpath column. | all | add_levelpaths() to compute levelpath. | `flownetwork_levelpath_required` |
| `divergence` or `levelpath` differs across one flowline's rows | In an id/toid table that keeps every downstream connection, a flowline above a divergence has one row per downstream flowline. divergence and levelpath describe the flowline, not the connection, and its rows give it more than one value of one of them, so no one value can be read. | the flowlines whose rows disagree in the named column, by id | Give every row of each listed id the same value of the named column, divergence or levelpath, from the source data, then call again. | `flownetwork_attribute_inconsistent` |
| `levelpath` missing | levelpath is missing on one or more flowlines at an end of a connection inside the network, so whether the connection continues the main river cannot be told there (I-9). | the flowlines at either end of a connection whose levelpath is missing, by id | add_levelpaths() to compute levelpath. | `levelpath_missing` |
| `divergence` missing | divergence is missing on one or more flowlines that a connection inside the network drains to, so whether that connection is the main channel or a minor channel cannot be told there (I-9). | the downstream flowlines of a connection whose divergence is missing, by id | add_divergence(), given the coastal and inland outlets, to compute divergence; to keep the source coding instead, give the listed rows their value from the source data. | `flownetwork_divergence_missing` |
| more than one main path below a flowline | At one or more splits two or more downstream flowlines are coded other than 2, so the flowline above has more than one main downstream connection. | the downstream flowlines at each such split, by id | add_divergence(), given the coastal and inland outlets, to recompute divergence; to keep the source coding instead, give the listed rows their value from the source data. | `downmain_divergence_conflict` |
| more than one main river into a flowline | At one or more confluences two or more upstream flowlines carry the levelpath of the flowline they drain to, so that flowline has more than one main upstream connection. | the upstream flowlines at each such confluence, by id | add_levelpaths() to recompute levelpath. | `upmain_levelpath_conflict` |

Every key but `node_to_flownetwork_no_main` was drafted in M6a run 1 unit 4, and its text was read and accepted 2026-11-09 (RULES P-4).

## References

- R source: `R/to_flownetwork.R` (`to_flownetwork` and methods), `R/hy_classes.R` (`classify_hy`, `as_hy_node`, `new_hy_flownetwork`, `hy_classify_and_redispatch`, `hy_dispatch_error`, `hy_guidance_leveled`, `hy_requires`), `R/add_toids.R` (`add_toids`, `try_add_toids`), `R/hy.R` (`hy`).
- Tests: `tests/testthat/test_to_flownetwork.R`; `tests/testthat/test_hy_classes.R` ("to_flownetwork generic dispatch works", the `requires hy_leveled` dispatch errors); `tests/testthat/test_navigate_network_dfs.R` and `tests/testthat/test_make_index_ids.R` (callers).
- Descriptions: `algorithms/add_toids.md` (the `hy_node` conversion and its row order), `algorithms/navigate_network_dfs.md` (the main directions, which read `upmain` and `downmain`, and its conversion of a `hy_node` table), `algorithms/make_index_ids.md` (`main` from `downmain` and `upmain`), `algorithms/hy_capabilities.md` (the code-table row).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `Divergence` 0 none, 1 main path, 2 minor path; `LevelPathI`, the hydrologic sequence of a level path's outlet; `UpHydroSeq`, the hydrologic sequence of the main-path flowline immediately upstream (PlusFlowlineVAA, p. 53; Appendix A, p. 108); the PlusFlow table, whose flowing rows (Direction 709), one per connection between two flowlines, and network-end rows (713) are the shape of a flownetwork; its network-start and coastal rows have no flownetwork counterpart (p. 55).
- USGS, USGS hydrofabric data theme, Hydrofabric components (networks), https://water.usgs.gov/themes/hydrofabric/: upstream and downstream connections between flowlines with a main path through each.
- SPEC I-1, I-2, I-4, I-5, I-6, I-8, I-9, I-11, D-7, D-14, D-15, S-6, A-2, A-3, A-4, A-9, A-10, A-11, A-16; RULES B-1, B-2, B-3, B-5; AGENTS.md "Conversion routes" and the `hy_flownetwork` `upmain`/`downmain` invariants.

## Worked example

Fixture `fixtures/to_flownetwork_worked_example.gpkg`, aspatial, six rows, all columns INTEGER: the `add_toids` worked example with `levelpath`, each levelpath named for the most downstream flowline on it.

| id | fromnode | tonode | divergence | levelpath |
| --- | --- | --- | --- | --- |
| 1 | 10 | 20 | 0 | 6 |
| 2 | 20 | 30 | 1 | 6 |
| 3 | 20 | 40 | 2 | 5 |
| 4 | 30 | 50 | 0 | 6 |
| 5 | 40 | 50 | 0 | 5 |
| 6 | 50 | 60 | 0 | 6 |

Flowline 1 splits at node 20 into the main path 2 and the minor path 3; the main river 1, 2, 4, 6 is levelpath 6, and the minor path 3, 5 is levelpath 5 until it rejoins at node 50. `to_flownetwork(x)` returns seven rows:

| id | toid | upmain | downmain |
| --- | --- | --- | --- |
| 1 | 2 | TRUE | TRUE |
| 1 | 3 | FALSE | FALSE |
| 2 | 4 | TRUE | TRUE |
| 3 | 5 | TRUE | TRUE |
| 4 | 6 | TRUE | TRUE |
| 5 | 6 | FALSE | TRUE |
| 6 | 0 | FALSE | TRUE |

1 → 3 is the one connection into a minor path, so its `downmain` is FALSE; it is also the start of levelpath 5, so its `upmain` is FALSE. At node 50, 4 carries levelpath 6 into 6 and 5 does not. The outlet row 6 → 0 leaves the table: `downmain` TRUE, `upmain` FALSE. `to_flownetwork_edge_list.gpkg`, the same network as an id/toid edge list carrying `divergence` and `levelpath`, gives the same rows. With the input rows reordered 5, 3, 6, 1, 4, 2 (`to_flownetwork_worked_example_shuffled.gpkg`), the rows come back as (5, 6), (3, 5), (6, 0), (1, 3), (1, 2), (4, 6), (2, 4), with the same flags (D-7, D-14). The edge list with its rows reordered so the two rows of 1 are apart and 1 → 3 comes first (`to_flownetwork_edge_list_shuffled.gpkg`) returns its rows in that input order, (4, 6), (1, 3), (3, 5), (6, 0), (1, 2), (2, 4), (5, 6), with the same flags. `toid` is `integer` in R, with outlet `0L`; Python `str` with `""`.

## Changes

- 2026-11-05, suite 0.1.0, M6a run 1 unit 4: first description. R changes that land with it, each with a NEWS entry:
  - A-10, ROADMAP §4 "Error text from the per-function `remedies` table" (M6, per function): every condition the function raises or warns on takes its text from `remedies.json`, from keys drafted for the M6 read (RULES P-4): `needs_leveled`, `toid_dendritic`, `flownetwork_divergence_required`, `flownetwork_levelpath_required`, `downmain_divergence_conflict`, `upmain_levelpath_conflict`, and, for the stops below, `flownetwork_attribute_inconsistent`, `levelpath_missing`, and `flownetwork_divergence_missing`. The conflict stops name rows by `id` (RULES B-2), where R 1.3.0 stopped with "duplicated down mains?" and "duplicated up mains?". A `hy_topo` with `levelpath` and no `divergence` stops with `flownetwork_divergence_required` in place of the `hy_leveled` guidance that told the user to add the levelpath it has (B-2).
  - RULES B-3, decided case "an evaluation-depth error": a flownetwork input recursed without end in R 1.3.0. The `hy_flownetwork` method restores what hydroloom before the representation classes accepted, an id/toid table that keeps every downstream connection, with `divergence` and `levelpath`; `warn_dendritic` exists for that input. With it, a connection leaving the table is the main path only when no connection of the same flowline into the table is and no other connection of that flowline leaves the table (Definition, RULES B-1, hydro H-02). A clipped divergence whose minor branch leaves the table returns where it would have stopped as two main paths, and a flowline with two connections leaving the table and none inside returns both with `downmain` FALSE; on the `hy_topo` and `hy_node` routes a connection leaving the table is a flowline's only one, so nothing there changes. The input rows of one flowline must agree (`flownetwork_attribute_inconsistent`, B-1).
  - I-8, I-9, RULES B-1: a missing `levelpath` at an end of a connection inside the table gave a missing `upmain` in R 1.3.0; it stops (`levelpath_missing`).
  - I-9, RULES B-1, ROADMAP §4 row (M6), hydro H-01: a missing `divergence` on the downstream flowline of a connection inside the table read as not 2, the main path, in R 1.3.0; it stops naming the flowlines (`flownetwork_divergence_missing`).
  - A-4 (BACKLOG M6 code-table row, the `to_flownetwork` row): `requires` is the `hy_topo`, `hy_node`, and `hy_flownetwork` patterns with `divergence` and `levelpath`, where the R `hy_capabilities` code table held `hy_leveled` with `divergence`. `hy_capabilities()` reports the function available on a node or topo table carrying both columns, such as `new_hope` after `hy()`, which it ran on and was reported unavailable for.
  - Captured, not changed: R keeps `warn_dendritic`, which Python drops under RULES B-5.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 1, REVIEW_11052026 citations H-04 and H-05 (RULES P-1): the Definition `upmain` paragraph drops "as NHDPlus upstream-mainstem navigation does" and states that NHDPlus UpHydroSeq at the start of a minor path names the flowline above the divergence (in `new_hope` all 84 flowlines coded 2 carry a nonzero UpHydroSeq); the References PlusFlow bullet names the row kinds that match a flownetwork and those that do not, with the NHDPlusV2 User Guide pages. No binding section changes.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 2 fix round, style S-01 (RULES P-2): the roxygen sentence quoted in Definition says `levelpath` is an identifier, integer or, beyond 32 bits, character (SPEC I-1), where it said integer; `add_levelpaths()` now returns it through the identifier ingest. No binding section changes.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 close-out (REVIEW_11092026-M6c-run3 item 2; RULES B-2, P-2): a `hy` table with `levelpath`, unique `id`, and no `toid` or `fromnode`/`tonode` stops with `needs_topo`, where it stopped with `needs_one_row_per_id`; Preconditions, step 1, and Remedies say so.
