---
requires:
  pattern: [hy_node]
  columns: []
  via:
    hy_topo: make_node_topology
    hy_flownetwork: make_node_topology
---

# subset_network

## Signature

R: `subset_network(x, outlet, only_up = FALSE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `outlet` | identifier, or a vector of identifiers (Python a scalar or a sequence), values of `id` | required |
| `only_up` | flag: R `logical` length one, Python `bool` | `FALSE` / `False` |

Python (ROADMAP §2, phase 2; SPEC A-9): `subset_network(network, outlet, *, only_up=False)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9); `outlet` is positional, as `starts` is in `navigate_network_dfs`. SPEC A-16 has no row for the function, a phase-2 one. Every R argument has work to do in Python, so none is dropped (RULES B-5). `outlet` values are compared with `id` as identifiers (I-1): R compares them as text with `%in%`, so `"5"` and `5L` both name flowline 5; Python reads them as decimal strings, as `as_hy` reads `id`. An empty `outlet` is allowed.

Return: the input rows of the kept flowlines (Definition), every input column under its input name and type, no column added or removed except as follows.

| column | type | when |
| --- | --- | --- |
| every input column | its input name and type, values unchanged | always |
| `toid` | identifier, as it arrives after ingest (I-5) | only where the input has `toid`; it may name a flowline the result does not hold |
| geometry | the input geometry column (G-14), each row the line of its flowline's first input row | the input carries geometry |

On a node table, the result has one row per kept flowline and no `toid`, though the function builds one internally. On a `toid` table carrying `fromnode` and `tonode`, one row per kept flowline, `toid` included. On a flownetwork carrying them, every input row of each kept flowline. R places geometry last; column position is not contract (D-14). A table input returns with its input column names in both languages. In R an `hy` input returns an `hy` class; Python returns no class.

In R, `only_up = TRUE` sends a message naming the number of missed diversions (Definition) left out, those of every outlet that no outlet's subset keeps. Python prints nothing (A-12).

No named kernel (K-6). The walks are `navigate_network_dfs` (its `dfs_paths` kernel) over `make_index_ids(mode = "both")`, used only for the set each walk reaches; no CSR index is built beyond that one.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). What is raised, in check order:

- No `fromnode` and `tonode` columns, both present: stop (`needs_node_topology`), a representation error in both languages (R `hydroloom_representation_error`, Python `RepresentationError`). This covers `hy` (an identifier and no topology), `hy_topo` and `hy_leveled` without node columns, and `hy_flownetwork` without them.
- Node columns, no `toid`, and an `id` that repeats: the representation is `hy`, not `hy_node` (A-2); stop (`needs_node_topology`).
- An `outlet` value that is not an `id`, or is missing: stop naming each such value once, in the order given (`outlet_not_in_network`); R names a missing value `NA`. Python raises `HydroloomError`.
- A cycle in the connections the function walks (Definition): stop (`network_cycle`, D-8), from `make_index_ids`, which runs the cycle check on both the `hy_topo` and the `hy_flownetwork` route.

What runs: `hy_node` (`id` unique, `fromnode`, `tonode`, no `toid`); a `toid` table with unique `id` carrying `fromnode` and `tonode` (R classes it `hy_topo` and downcasts it to `hy_node`, D3-32); and a flownetwork (repeated `id` with `toid`, I-6) carrying `fromnode` and `tonode`. `divergence` is not read: a node table with or without it gives the same result. In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: subsets a network to features upstream of a given outlet. For non-dendritic networks, the function identifies flowpaths connected to the upstream basin via fromnode/tonode that are not reachable by upstream navigation alone. This is useful for networks where an upstream navigation returns a basin that contains a nested basin (closed or intersecting) connected through diversions. If a diversion leaves a basin entirely, the subset will include the entire basin upstream of where the diversion terminates.

The connections. Where the input has `toid`, a flowline drains to each flowline its rows name in `toid`, and nothing else; the nodes are not used for connections. Where it has no `toid`, a flowline drains to every flowline whose `fromnode` is its `tonode` (NHDPlus `FromNode`/`ToNode`; R builds them with `add_toids(return_dendritic = FALSE)`), so every path leaving a divergence is a connection. A missing `tonode` ends at no node and a missing `fromnode` starts at none. A terminal is a flowline with a connection to no flowline in the table: a row whose `toid` is not an `id`, whatever its value (I-4, I-5), or, without `toid`, a `tonode` that is no flowline's `fromnode`. Upstream of a flowline are the flowlines with a path of connections to it.

The kept flowlines of one outlet are the outlet and everything upstream of it, and then, unless `only_up` is true, the basins that missed diversions drain to. A missed diversion is a flowline not yet kept that starts at the node where a kept flowline ends (its `fromnode` is a kept flowline's `tonode`), other than the node where the outlet ends. It is a path leaving a divergence inside the subset, main or minor, that carries water out of it; usually it is the minor path, but `divergence` is not read, and where the outlet lies below the minor path the main path is the missed diversion (`subset_network_sink`). Upstream navigation from the outlet cannot reach it, since its water does not come back to the outlet. The function follows each missed diversion downstream to the terminals it reaches, a closed (endorheic) basin's sink, a coastal terminal, or the terminal of the river the diversion rejoins, and keeps every flowline upstream of those terminals. That is the nested basin the diversion feeds: a closed basin lying inside the basin's boundary, or, where the diversion rejoins below the outlet, the whole basin above the terminal of the river it rejoins, which can be most of the network (`subset_network_new_hope_intersecting`, 746 of 746 flowlines). Flowlines that start where the outlet ends are below it and are never its missed diversions. The passes repeat until no missed diversion is left.

With several outlets, the kept flowlines are those of each outlet taken alone, together. A flowline starting where one outlet ends is below that outlet and can still be a missed diversion of another outlet downstream of it (`subset_network_nested_outlets`).

Where a `toid` table carries nodes, its `toid` decides what is upstream and downstream, and its nodes decide which flowlines are missed diversions. A dendritic `toid`, as `add_toids()` builds it, leaves the minor path of each divergence a headwater, so the nodes are where the divergence shows.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then the input names are restored (R `hy_as_dataframe`; Python `_hy_reverse`). `hy`: re-classify and dispatch, or stop with `needs_node_topology`. `hy_topo`: downcast to `hy_node` where `fromnode` and `tonode` are present, else stop with `needs_node_topology`. `hy_flownetwork`: the `hy_node` body where `fromnode` and `tonode` are present, else stop with `needs_node_topology`. Python: `as_hy`, then a native body for `hy_node` and for `hy_topo` and `hy_flownetwork` carrying `fromnode` and `tonode`.
2. Stop with `outlet_not_in_network` where an `outlet` value is not an `id` (Preconditions). Set the geometry aside, one line per `id` from its first row, and drop it.
3. Where the input has no `toid`, build every node connection (Definition). Build the index of the connections in both directions (`make_index_ids(mode = "both")`), which stops with `network_cycle` on a cycle (D-8).
4. For each distinct outlet o, alone: K ← o and every flowline upstream of it.
5. Unless `only_up`: M ← the flowlines not in K whose `fromnode` is not missing, is the `tonode` of a flowline in K, and is not the `tonode` of o. While M is not empty: walk downstream from all of M at once; T ← the terminals the walk reaches, M's own included; K ← K and every flowline upstream of T; recompute M against the new K. The loop ends: each flowline in M is upstream of a terminal its own downstream walk reaches, so it joins K in that pass, and the table is finite. The kept set is the union of every outlet's K.
6. Return the input rows whose `id` is in the kept set, in input row order, with the input's columns: without `toid` where the input had none, and distinct rows (on a node table the internal `toid` gave a flowline one row per connection). Join the geometry back by `id`.

Binding: the kept set is the one steps 4 and 5 give, each outlet taken alone and M taken whole in each pass (Postconditions); the result rows follow input row order (D-14). No tie rule: every walk is used for the set it reaches, so the sibling order of D-5 and D-6 does not reach the output, and the result does not depend on input row order (D-7). No sentinel: a terminal is found by I-4, and nothing crosses the K-1 boundary but the index and the walks' own. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- With up(S) the flowlines in S and upstream of them, down(S) those in S and downstream of them, and T(S) the terminals in S, all through the connections of Definition, for one outlet o: K₀(o) = up({o}); for i ≥ 0, Mᵢ(o) = the flowlines not in Kᵢ(o) whose `fromnode` is not missing, is the `tonode` of a flowline in Kᵢ(o), and is not the `tonode` of o; Kᵢ₊₁(o) = Kᵢ(o) ∪ up(T(down(Mᵢ(o)))). K(o) is K₀(o) with `only_up` true and, otherwise, the first Kᵢ(o) whose Mᵢ(o) is empty. The kept set is the union of K(o) over the distinct outlets o, so the result for several outlets is the union of the results for each alone.
- The result is exactly the input rows whose `id` is in the kept set, values unchanged: one row per flowline on a node table or a `toid` table, every input row of a kept flowline on a flownetwork.
- Rows are in input row order (D-14).
- The columns are the input's, under the input's names and types; `toid` is a column exactly when the input has it, with its values as they arrive after ingest (I-5).
- Every outlet is kept, and every flowline upstream of a kept flowline is kept.
- Without `only_up`, no flowline left out has a `fromnode` that is the `tonode` of a kept flowline, other than an outlet's `tonode`.
- Geometry, where the input carries it, is on every row, each row the line of its flowline's first input row.
- D-7: for a row-permuted input, the result rows sorted by `id` (and `toid`, on a flownetwork) are equal.
- Zero-row input with no outlet returns zero rows with the input's columns typed (I-11); an empty `outlet` on any network returns zero rows.

Conformance compares every column except on the cases that list `columns:` in the manifest, which leave out a `toid` whose result rows include a terminal (R writes the filled value as `0L` and Python as `""`, I-5) and the pass-through columns of the real network.

## Complexity

O(n + m) for the connections, the index, and each pass's walks, for n rows and m connections; the number of passes is at most the number of missed diversions, so O(p(n + m)) for one outlet with p passes, p small on real networks, and O(q p (n + m)) for q outlets, each taken alone. O(n + m) space.

## Edge cases

- One flowline: the outlet alone (`subset_network_single_flowline`, S-6, a `toid` table carrying nodes).
- No connections (all terminals): the outlet alone (`subset_network_all_terminals`, S-6).
- A headwater outlet: that flowline alone; the flowlines starting where it ends are below it (`subset_network_headwater`).
- An outlet that is a closed basin's sink: the missed diversion is the main path leaving the divergence above it, so the basin above the terminal that main path drains to is added, the flowline below the subset's outlet included (`subset_network_sink`, 1 to 9 of the worked example).
- A minor path that rejoins below the outlet: the whole basin above the terminal the rejoined path reaches, so every flowline down to the network's terminal, flowlines below the outlet included (`subset_network_intersecting`, where 6 is both the rejoin point and the terminal; on the real network `subset_network_new_hope_intersecting`, 746 flowlines, and `subset_network_new_hope_intersecting_only_up`, 305).
- A missed diversion that only a later pass reaches: added on that pass (`subset_network_second_pass`, where 12 leaves 8, which the first pass added).
- Several outlets: the union of the subsets each returns alone; a flowline starting where an outlet ends stays out unless it is another outlet's missed diversion (`subset_network_two_outlets`; `subset_network_nested_outlets`, outlets 1 and 5, where 3 starts where 1 ends and is 5's missed diversion; `subset_network_nested_outlets_missed_basin`, outlets 5 and 7, 1 to 9).
- An empty `outlet`: zero rows (`subset_network_no_outlet`).
- No `divergence` column, or a coding `add_toids()` refuses: the same result, since `divergence` is not read (`subset_network_no_divergence`; `subset_network_divergence_not_read`, both paths at a divergence coded 2).
- A missing `tonode` or `fromnode`: a flowline with no `fromnode` is never taken to start where a flowline with no `tonode` ends (`subset_network_missing_node`).
- Terminals marked by a missing `toid` (filled at ingest), a foreign value such as -1, or an identifier outside the table: the same subset (`subset_network_toid_terminals`, I-4, I-5).
- A `toid` table carrying nodes: walked on its `toid`, `toid` returned unchanged, so a kept flowline's `toid` can name a flowline left out (`subset_network_toid`, `subset_network_toid_only_up`, where 5's `toid` names 6).
- A flownetwork carrying nodes: every row of each kept flowline (`subset_network_flownetwork`, `subset_network_flownetwork_only_up`, where the row 1 → 3 names a flowline left out); each row takes the line of its flowline's first row (`subset_network_flownetwork_geometry`).
- A network reached through the `via` of `requires`: `make_node_topology()` on a `toid` table gives nodes and keeps `toid` (`subset_network_via_make_node_topology`); `make_node_topology(add_div = TRUE)` on a flownetwork gives a node table (`subset_network_via_make_node_topology_add_div`).
- Duplicated row: in a flownetwork, a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, S-6, D3-57, `subset_network_duplicated_edge`); in a node table, a repeated `id` stops (`needs_node_topology` in R, `node_rows_repeated` in Python, which lists the repeated ids; `subset_network_repeated_row`).
- Missing weight: not applicable; a column such as `da_sqkm` with a missing value passes through (`subset_network_missing_weight`, S-6).
- Zero-length line: not read; the S-6 fixture carries no nodes and stops (`needs_node_topology`, `subset_network_zero_length`).
- Empty name: not read; the S-6 fixture has no topology and stops (`needs_node_topology`, `subset_network_no_topology`).
- Zero rows: with no outlet, zero rows typed (`subset_network_zero_rows`, I-11); with an outlet, `outlet_not_in_network` (`subset_network_zero_rows_outlet`).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `fromnode`/`tonode`, or, in R, a node table that repeats an `id` | The function walks the network through the junction points (nodes) where flowlines meet, given as fromnode and tonode, the node at each flowline's upstream and downstream end. The network has neither column, or has no toid and repeats an id, so a flowline has more than one pair of ends. | all | make_node_topology(), with add_div = TRUE where an id repeats, then call again; without toid, add fromnode and tonode from the source data; where a node table repeats a flowline's row, keep one row per id. | `needs_node_topology` |
| a node table that repeats an `id`, no `toid` (Python) | The function reads fromnode and tonode from one row per flowline, and the network has no toid and repeats an id; a node table that repeats an id usually repeats a flowline's row. | the rows sharing a repeated id, by `id` | Keep one row per id, then call again. | `node_rows_repeated` (Python; R raises `needs_node_topology` here) |
| an outlet that is not an `id`, or missing | An outlet passed to the function is not the id of any flowline in the network, so the function has no flowline to start from for it. | the outlets not found among id | Pass values of id as outlets. | `outlet_not_in_network` |
| cycle in the connections | Some flowlines drain back into themselves: following their downstream connections (toid, or tonode to fromnode on a node table) from one of them returns to it, so the network has no upstream-to-downstream order. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |

`needs_node_topology` was drafted in M6a run 2 unit 4, and its text was read and accepted 2026-11-09 (RULES P-4). `outlet_not_in_network` is shared with `sort_network` and `add_topo_sort`; `network_cycle` is `make_index_ids`'s, whose description owns its text. On a node table the cycle runs through `fromnode` and `tonode`; after the M6c run 3 read the `network_cycle` text speaks of them and of `check_hy_graph(to_flownetwork(x))`, which lists the cycle, since `check_hy_graph()` stops there for want of `toid`.

## References

- R source: `R/subset_network.R` (`subset_network` and methods, `stop_needs_node_topology`), `R/add_toids.R` (`add_toids`, the node connections), `R/make_index_ids.R`, `R/navigate_network_dfs.R`, `R/hy_classes.R` (`as_hy_node`, `classify_hy`, `hy_as_dataframe`, `hy_requires`), `R/utils.R` (`is_outlet`, `get_hyg`, `put_hyg`).
- Tests: `tests/testthat/test_subset_network.R`.
- Descriptions: `algorithms/add_toids.md` (the node connections), `algorithms/make_index_ids.md` and `algorithms/navigate_network_dfs.md` (the walks and the cycle stop), `algorithms/make_node_topology.md` (the `via` of `requires`), `algorithms/hy_capabilities.md` (the code-table row and the node downcast, D3-32).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromNode`, `ToNode`, and `Divergence` (PlusFlowlineVAA); flowlines that share a node are connected; `Divergence` 1 is the main path below a divergence and 2 a minor path, which this function does not read; a sink is a terminal flowline (`TerminalFl` 1, PlusFlow Direction 713) whose StreamLevel is 4, which it shares with terminals at the Canadian and Mexican borders; coastal terminals carry 1 (Appendix A, StreamLevel, p. 108; PlusFlow, p. 55), and build step 16 places a Sink point at the downstream end of each isolated network (p. 113). The fixtures' sink, a `tonode` no flowline starts from, is the 713 row.
- SPEC I-1, I-4, I-5, I-6, I-11, D-7, D-8, D-14, D-15, S-6, A-2, A-3, A-4, A-9, A-10, A-12, G-14; RULES B-1, B-3, B-5; AGENTS.md "Conversion routes".

## Worked example

Fixture `fixtures/subset_network_worked_example.gpkg`, aspatial, ten rows, INTEGER columns. 1 divides at node 20 into the main path 2 and the minor path 3; 2 and the tributary 4 join at node 30, the head of the outlet 5; 6 is below 5; the minor path runs 3 → 7 → 9, the sink of a closed basin that also receives the tributary 8; 10 is unconnected.

| id | fromnode | tonode | divergence |
| --- | --- | --- | --- |
| 1 | 10 | 20 | 0 |
| 2 | 20 | 30 | 1 |
| 3 | 20 | 40 | 2 |
| 4 | 25 | 30 | 0 |
| 5 | 30 | 50 | 0 |
| 6 | 50 | 60 | 0 |
| 7 | 40 | 70 | 0 |
| 8 | 45 | 70 | 0 |
| 9 | 70 | 80 | 0 |
| 10 | 90 | 95 | 0 |

`subset_network(x, "5")`: upstream of 5 are 2 and 4, and 1 above 2, so K₀ = {1, 2, 4, 5}. M₀ = {3}: 3 starts at node 20, where 1 ends; 6 starts at node 50, where the outlet 5 ends, and is left out. Downstream of 3 are 7 and 9; 9 is a terminal (node 80 is no flowline's `fromnode`); upstream of 9 are 7, 8, 3, and 1, so K₁ = {1, 2, 3, 4, 5, 7, 8, 9}. M₁ is empty. The result is the input rows of 1, 2, 3, 4, 5, 7, 8, 9, in that order, with all four columns. With `only_up = TRUE` it is 1, 2, 4, 5. With the rows reordered 7, 2, 10, 5, 1, 9, 3, 6, 8, 4 (`subset_network_worked_example_shuffled.gpkg`) the same eight flowlines return in the input order 7, 2, 5, 1, 9, 3, 8, 4 (D-7, D-14).

## Changes

- 2026-11-06, suite 0.1.0, M6a run 2 unit 4: first description. R changes that land with it, each with a NEWS entry:
  - RULES B-3, accidents. A node table without `divergence` stopped inside `make_index_ids()` with advice to call `add_toids()`; `divergence` was never read, and the node connections are built without it. A flownetwork stopped with "evaluation nested too deeply" (B-3 decided case "an evaluation-depth error"); one carrying `fromnode` and `tonode` runs on its own `toid`, as a `toid` table carrying them does (D3-32), and one without them stops. With more than one outlet, R 1.3.0 compared `fromnode` with the outlets' `tonode` by position in the second and later passes and could take a flowline below an outlet for a missed diversion (`subset_network_two_outlets`). A flowline with no `fromnode` was taken to start where a flowline with no `tonode` ends (R `NA %in% NA`), unlike `add_toids()` (`subset_network_missing_node`). The R `only_up` message counted rows, not flowlines.
  - A-10, ROADMAP §4 "Error text from the per-function `remedies` table" (M6, per function): an outlet that is not an `id` stops with `outlet_not_in_network`, where R 1.3.0 stopped inside `navigate_network_dfs()` with "all starts must be in x"; the representation stop takes `needs_node_topology`, drafted for the M6 read (RULES P-4), where R 1.3.0 gave the `hy_node` guidance text.
  - A-4: `requires` is the R code-table row as it stands (`hy_node`, `via` `make_node_topology` from `hy_topo` and `hy_flownetwork`); no row changes.
  - Captured, not changed: the passes that add the basins missed diversions feed (Definition), the roxygen's documented behavior, which can return flowlines below the outlet; `toid` returned as it arrives; on a flownetwork every row of a flowline taking the line of its first row.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 4 fix round (hydrology H-01 to H-07, style S-01 to S-04, S-08; RULES P-4): several outlets give the union of the subsets each returns alone (H-01; RULES B-1, B-3: R 1.3.0 documented one outlet and its several-outlet result already depended on row order, so no user could rely on an upstream outlet taking its end node's missed diversion from another outlet's subset; R fixed with NEWS, cases `subset_network_nested_outlets` and `subset_network_nested_outlets_missed_basin`); Signature, Algorithm, Postconditions, Complexity, and the Several outlets Edge case restated. Definition: a missed diversion is any path leaving a divergence, main or minor (H-02); the terminals named as a sink, a coastal terminal, or the terminal of the river a diversion rejoins, "outlet" kept for the argument (H-04). The rejoining Edge case and the sink Edge case name the basin above the terminal reached (H-03). `needs_node_topology` gains the fix for a repeated row (H-05); the `network_cycle` text on a node table goes to the BACKLOG M6 remedies row (H-06). Case `subset_network_divergence_not_read` (S-04). No existing expectation layer changes.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 1 (REVIEW_11062026, citations needed, RULES P-1): the References NHDPlus bullet states what an NHDPlus sink is, with the User Guide pages (Appendix A StreamLevel p. 108, PlusFlow p. 55, build step 16 p. 113), and that the fixtures' sink is the Direction 713 row. Outside the binding sections; no case or expectation layer changes.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change. Edge cases say Python raises `node_rows_repeated` on a node table that repeats an `id` (unit 3 spec SP-03); Preconditions keep `needs_node_topology`, the manifest key.
