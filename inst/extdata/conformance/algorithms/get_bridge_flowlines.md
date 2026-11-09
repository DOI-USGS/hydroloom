---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: to_flownetwork
---

# get_bridge_flowlines

## Signature

R: `get_bridge_flowlines(x, quiet = FALSE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `quiet` | flag, R only: R `logical` length one | `FALSE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `get_bridge_flowlines(network)`. `network` is R's `x` (A-9). `quiet` turns off R's progress bar, which R shows only on more than 10,000 junction points; Python shows no progress (A-12), so the argument has nothing to do and is not in the Python signature (RULES B-5). SPEC A-16 has no row for the function, a phase-2 one.

Return: the identifiers of the bridge flowlines (Definition), each once, in the order of each flowline's first row in the input. R returns an atomic vector in the type of `id` after `hy()` (I-1, I-2: `integer` or `character`), with no names; a network with no bridge, or no rows, returns a zero-length vector of that type. Python returns a pandas `Index` of `str` named `id` (I-1, RULES B-4), empty where there is no bridge. The return is not a table, so it carries no geometry, no other column, and no class. The expectation layer is a frame of one column, under `returns: frame`: the frame converter writes an unnamed id vector as a one-column `id` frame, stored as TEXT, after the precedent of D3-13 (a named vector as a `name`, `value` frame) and D3-53 (a bare `TRUE` as the scalar layer). RULES B-4 decides this shape (REVIEW_11062026), and SPEC S-4 and S-7 gain no `returns` kind:

| column | type |
| --- | --- |
| `id` | identifier, one row per bridge, in return order |

Named kernel (K-6, the bridge detection of DESIGN §4). Its signature binds both languages, R at extraction (K-10). The kernel will live in Python `_kernels/sequential.py` and R `R/kernel-sequential.R`, where the K-1 module table places bridge detection, with the same names and order in both:

`find_bridges(indptr, indices, edge_id, n_edges) -> bridges`

- `indptr` int64, length p + 1, and `indices` int64: the undirected junction graph in CSR (K-2), one dense position (0 to p − 1) per junction point. Each flowline e with ends at junctions a and b contributes two entries, b in a's range and a in b's range, so `indices` has length 2 × `n_edges`. A flowline that starts and ends at one junction (a == b) contributes both entries to that junction's range, each holding a. Neighbor order within a range does not bind.
- `edge_id` int64, aligned with `indices` (the K-3 edge-data idiom): the dense position of the flowline each entry belongs to, 0 to `n_edges` − 1. A flowline's position is its rank in the order of each flowline's first row in the input.
- `n_edges` int64 scalar: the number of flowlines, n.
- `bridges` int64: the dense positions of the bridge flowlines, each once, ascending.

Tie rules of the kernel, binding:

- Which flowlines are reported: the bridge set of the graph, which does not depend on the traversal. Roots may be taken in any order and neighbors in any order; the set, and so the output, is the same (Postconditions).
- Order: `bridges` ascending, so the caller's mapping from position to `id` gives the order of each flowline's first row in the input.
- Parallel connections: two or more flowlines between the same two junctions are entries with different `edge_id` values, and none of them is a bridge. The walk excludes the flowline it arrived by, by `edge_id`, not every flowline back to the junction it came from.
- Self-loops: a flowline whose two ends are one junction is never a bridge, and it does not change whether any other flowline is.

R passes `double` and the R kernel casts; positions are 0-based at the kernel boundary and 1-based inside the R kernel (K-10). The R body (`find_bridges(adj_matrix, lens, edge_id_matrix, n_edges, quiet)`) does the same walk on the padded matrix of `format_index_ids_internal`, with 0 as the padding and as the parent edge of a root (K-4); it takes this shape when the kernel is extracted (K-10).

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). What runs: `hy_topo` and `hy_leveled` (`id` unique with `toid`), and `hy_flownetwork` (`id` repeated with `toid`, I-6), on one body. A `hy_node` table (`fromnode`/`tonode`, no `toid`) is converted first with `to_flownetwork()` in both languages, which warns `node_to_flownetwork_no_main` where the table lacks `divergence` or `levelpath`; the result is then the flownetwork body's. The input's own `fromnode` and `tonode` are not read on any route (Definition). What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- A flowline whose upstream flowlines (those with a row whose `toid` is it) drain to different sets of flowlines in the table: stop naming those flowlines by `id`, in the order of each one's first row in the input (`bridge_junctions_unrepresentable`). No placement of junction points holds those connections (Algorithm step 2). Python raises `HydroloomError`.

No cycle check runs (D-8 is not applied): a cycle has a bridge set like any other network (Edge cases). In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: identifies bridge flowlines (cut edges) in the network. Bridge flowlines are those whose removal would disconnect the network. Flowlines are edges in the underlying node graph, so bridge detection correctly identifies the sole-path flowlines that separate parts of the network, including flowlines within diversion systems that do not rejoin.

A bridge flowline is the only connection between the part of the network above it and the part below it. Remove it, and no other path of flowlines, followed upstream or downstream in any mix, joins the point where it starts to the point where it ends. A flowline inside a loop is not a bridge: where a river divides and its paths rejoin, as a braid or a minor path returning to the main stem, water from above the divergence reaches the confluence below by more than one path, and each flowline of the loop has the others as a way around it. A braid that starts at a headwater, with no flowline above the split (two channels leaving a headwater lake), or ends at a terminal, with no flowline below the rejoin (two mouths reaching one point on the coast), is not a loop here: `toid` cannot say that its channels share that end, so each channel gets a junction of its own there and is a bridge. Every flowline of a network without divergences that rejoin is a bridge, headwaters and outlets included, and so is every flowline of a diversion that does not rejoin the river it left, ending at a terminal of its own (a closed basin's sink, or the coast).

The points are junction points (nodes), as in a node table: each flowline starts at one junction and ends at one. The function places them from `id` and `toid` alone, as `make_node_topology(add_div = TRUE)` does: flowlines that drain to the same set of flowlines in the table end at one junction, a flowline starts at the junction where the flowlines draining to it end, a flowline whose every connection leaves the table (an outlet or terminal, I-4) ends at a junction of its own, and a headwater starts at one of its own. A bridge is then a flowline whose removal splits the junctions it touches into two parts that no other flowline joins.

`accumulate_downstream(total = TRUE)` is the caller that needs this. A bridge carries everything upstream of it once. Where every flowline draining to a flowline is a bridge, the total at that flowline is its own value plus their totals. Where one of them is inside a loop, summing their totals would count the water above the divergence twice, once down each path, so the accumulation walks upstream from the flowline through the flowlines that are not bridges, adds each one's own value once, and adds the totals of the bridges where the walk stops. At the worked example's 5, the walk passes 4, 7, 2, and 6 and stops at the bridges 3 and 1, so the water above 1 is counted once. A braid from a headwater or into a terminal (above) changes no total: no water from above is summed twice at its split, and each channel of a headwater braid totals its own value. scipy has no bridge routine, so the kernel is hydroloom's own (DESIGN §4).

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, then dispatch; no names are restored, since the return holds identifiers only. `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_node`: `to_flownetwork()` (R `hy_node_to_flownetwork`), then the `hy_flownetwork` method. `hy_flownetwork`: the `hy_topo` body. Python: `as_hy`, then `_route` with one native body for `hy_topo` and `hy_flownetwork` and `convert` `to_flownetwork` for `hy_node`.
2. Junction points, from `id` and `toid` only, geometry and every other column dropped (R `make_nondendritic_topology`, the `make_node_topology(add_div = TRUE)` route, `algorithms/make_node_topology.md` Algorithm step 6). The flowlines are the distinct `id` values in order of each one's first row; that order is the dense flowline position. A flowline's downstream set is the `toid` values of its rows that are `id` values (I-4: a `toid` outside the table, missing, filled, or foreign, is no connection). Flowlines with the same non-empty downstream set end at one junction; a flowline with an empty set ends at its own. Each flowline in some downstream set starts at the junction where the flowlines whose sets hold it end; where those flowlines end at different junctions, stop with `bridge_junctions_unrepresentable` naming them in flowline position order. A headwater starts at a junction of its own. Junction numbers are not output and do not bind; R numbers them as `make_node_topology` does.
3. Zero flowlines: return the zero-length result in the type of `id` (I-11).
4. Build the undirected junction graph in CSR (K-2): for each flowline e at position e with start junction a and end junction b, the entries (a, b, e) and (b, a, e). R builds the padded form with `make_adj_dt` and `format_index_ids_internal`.
5. Kernel, below the boundary (K-1, K-5): `find_bridges` (Signature). Depth-first search over every junction not yet visited, with an explicit stack, so a long main stem does not exhaust the call stack. Each junction gets a discovery time `disc` and a low value `low`, the smallest discovery time reachable from its subtree by one entry that is not the flowline the walk arrived by. An entry to a visited junction, other than by the arrival flowline (compared by `edge_id`), lowers `low` to that junction's `disc`. On finishing a junction v reached from u by flowline e, `low[u]` takes `low[v]` where smaller, and e is a bridge when `low[v] > disc[u]`, strictly: some flowline below v leads back to u or above it exactly when it is not. Parallel flowlines and self-loops follow the Signature tie rules: the second of two parallel flowlines is an entry to a visited junction by a different `edge_id`, so it lowers `low` and neither is a bridge; a self-loop's entries lead to the junction itself and lower nothing.
6. Return `id` at the positions in `bridges`, ascending, so in order of each flowline's first row.

Binding: the bridge set (Postconditions) and the order of step 6. Junction placement binds only through the stop in step 2 and the set it gives (Definition); junction numbers, root order, and neighbor order do not reach the output. The result does not depend on input row order beyond its own order (D-7, D-14). Sentinel (K-4): CSR has none; the Python kernel marks a root's arrival flowline −1, R's padded matrix uses 0 for padding and for a root. Nothing depends on randomness or scheduling (D-15). In R, `quiet = FALSE` shows a progress bar over junctions when `pbapply` progress is on and the graph has more than 10,000 junctions; it changes nothing returned.

## Postconditions

- Every returned value is an `id` of the input, each at most once, in the type of `id` (R) or `str` (Python).
- With the junction graph of Definition (one undirected edge per flowline between its start and end junctions), a flowline is returned exactly when removing it from the graph leaves its two junctions in different connected parts; equivalently, exactly when it lies on no cycle of the undirected graph.
- The values are in the order of each flowline's first row in the input.
- A flowline whose start and end junctions differ, one of which no other flowline touches (a headwater at its start, an outlet or terminal at its end, a flowline on its own), is returned.
- Where `id` is unique and following `toid` downstream never returns to a flowline already passed, every flowline is returned.
- Of two or more flowlines with the same start junction and the same end junction, none is returned; a flowline whose start and end junction are one is never returned.
- D-7: for a row-permuted input, the returned set is equal; the returned order follows the permuted input's first rows.
- Zero-row input returns a zero-length result, typed (I-11).

## Complexity

O(n + m) time and space for n flowlines and m rows: the junction placement is a grouping of the m connections, the graph has 2n entries, and the kernel visits each junction and entry once.

## Edge cases

- One flowline: it is returned (`get_bridge_flowlines_single_flowline`, S-6).
- No connections (all terminals): every flowline is returned, each its own part (`get_bridge_flowlines_all_terminals`, S-6).
- A dendritic network: every flowline (`get_bridge_flowlines_dendritic`, `get_bridge_flowlines_character`; on the real network with a dendritic `toid`, 746 of 746, `get_bridge_flowlines_new_hope_dendritic`).
- A divergence whose paths rejoin: the flowlines of the loop are not bridges; the flowlines above and below it and the tributaries into it are (`get_bridge_flowlines_worked_example`, `get_bridge_flowlines_lines`; on the real network 492 of 746, `get_bridge_flowlines_new_hope` and `get_bridge_flowlines_new_hope_flownetwork`).
- Parallel flowlines, two paths from one junction to the next: neither is a bridge (`get_bridge_flowlines_parallel`, `get_bridge_flowlines_parallel_permuted`).
- Networks with no connection between them: the bridges of each (`get_bridge_flowlines_two_networks`).
- A divergence whose paths reach different terminals: every flowline, since each terminal ends at a junction of its own (`get_bridge_flowlines_terminals`). Two mouths that reach one point on the coast are this case in a `toid` table, which cannot say they share an end (Definition).
- Terminals marked by a missing `toid` (filled at ingest), a foreign value such as -1, or an identifier outside the table: the same result (`get_bridge_flowlines_outlet_na`, `_outlet_foreign`, `_outlet_unique_ids`; I-4, I-5).
- A flowline that drains to itself: not a bridge; the flowline it also drains to is (`get_bridge_flowlines_self_loop`).
- A cycle: no stop; the flowlines of the cycle are not bridges and the rest are judged as usual (`get_bridge_flowlines_cycle`, `three_cycle.gpkg`, 1, 5, 6). Functions that sort first, `accumulate_downstream` among them, stop on the cycle before this is reached (D-8).
- A node table: converted with `to_flownetwork()`, with its warning where `divergence` or `levelpath` is missing (`get_bridge_flowlines_nodes_warning`; result `get_bridge_flowlines_nodes`). The junctions are placed again from `toid`, not read from `fromnode`/`tonode`, so headwaters that share a start node in the input start at junctions of their own, and outlets that share an end node end at junctions of their own: such flowlines, the channels leaving a headwater lake or the mouths reaching one coastal node of Definition, are bridges here though the input's nodes make them parallel, and no `accumulate_downstream(total = TRUE)` total changes for it (`get_bridge_flowlines_nodes_shared_ends`, all four).
- Flowlines draining to one flowline that also drain to different others, as a hand-built table can hold (1 → 3, 2 → 3, 2 → 4): stop, `bridge_junctions_unrepresentable`, naming 3 (`get_bridge_flowlines_unrepresentable`).
- Geometry: not read; an `sf` or GeoDataFrame input gives the same result as its attributes, and the result carries none (`get_bridge_flowlines_lines`, `get_bridge_flowlines_zero_length`, `get_bridge_flowlines_new_hope_dendritic`).
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, S-6, D3-57, `get_bridge_flowlines_duplicated_edge`).
- Missing weight: not read; all three flowlines (`get_bridge_flowlines_missing_weight`, S-6).
- Zero-length line: not read; the one flowline (`get_bridge_flowlines_zero_length`, S-6).
- Empty name: not read; the S-6 fixture has no topology and stops (`needs_topo`, `get_bridge_flowlines_no_topology`).
- Zero rows: a zero-length result (`get_bridge_flowlines_zero_rows`, I-11).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has no toid. Where the network has fromnode/tonode, the identifiers of the points at each end of every flowline, the functions build toid themselves with add_toids(); where it has neither, it holds identifiers and no downstream connections. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| flowlines draining to one flowline drain to different other flowlines | get_bridge_flowlines() places a junction point (node) at each end of every flowline: flowlines that drain to the same flowlines end at one junction, and a flowline starts where the flowlines draining to it end. The flowlines draining to each listed flowline also drain to different other flowlines, so no junction can start it without dropping a connection or adding one. | the flowlines whose upstream flowlines drain to different sets of flowlines, by id | Where the canal leaves above the confluence, split the river flowline at the point the canal leaves it, so the canal and the lower piece both start where the upper piece ends. Where they meet at one point, give every flowline ending there a toid row to every flowline starting there, as to_flownetwork() builds them from fromnode and tonode. Then call again. | `bridge_junctions_unrepresentable` |
| node table without `divergence` or `levelpath` (warning) | fromnode/tonode alone do not say which flowline is the main path at a divergence or confluence, so the converted network carries no upmain/downmain. | all | add_divergence(), given the coastal and inland outlets, then add_levelpaths(), before the conversion. | `node_to_flownetwork_no_main` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |

`bridge_junctions_unrepresentable` was drafted in M6a run 2 unit 6, and its text was read and accepted 2026-11-09 (RULES P-4); it replaces `node_topology_unrepresentable` for this function, whose fix, keeping the id/toid table, does not apply to a function that takes one. `accumulate_downstream(total = TRUE)` reaches the same stop through its call to this function, lists the flowlines by `id`, and is in `raised_by` beside it; the text says what `get_bridge_flowlines()` finds, a call the user of `accumulate_downstream()` did not make. `needs_topo` is shared with `make_index_ids`, `node_to_flownetwork_no_main` belongs to `to_flownetwork`, and `id_toid_pair_repeated` to `hy`; their descriptions own the text. The `node_to_flownetwork_no_main` fix does not change the bridges: they do not read the main path.

## References

- Tarjan, R. E. (1972). Depth-first search and linear graph algorithms. SIAM Journal on Computing, 1(2), 146–160. https://doi.org/10.1137/0201010. The discovery-time and low-value walk of Algorithm step 5.
- Tarjan, R. E. (1974). A note on finding the bridges of a graph. Information Processing Letters, 2(6), 160–161. https://doi.org/10.1016/0020-0190(74)90003-9. Bridges found in time linear in the size of the graph.
- R source: `R/get_bridges.R` (`get_bridge_flowlines` and methods, `find_bridges`, `stop_bridge_junctions_unrepresentable`), `R/make_node_topology.R` (`make_nondendritic_topology`), `R/make_index_ids.R` (`make_adj_dt`, `format_index_ids_internal`), `R/hy_classes.R` (`hy_node_to_flownetwork`, `hy_classify_and_redispatch`, `hy_requires`), `R/accumulate_downstream.R` (the caller).
- Tests: `tests/testthat/test_get_bridges.R` (the `find_bridges` kernel tests on padded matrices).
- Descriptions: `algorithms/make_node_topology.md` (junction placement, Algorithm step 6), `algorithms/to_flownetwork.md` (the `hy_node` conversion), `algorithms/hy_capabilities.md` (the code-table row).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromNode` and `ToNode` (PlusFlowlineVAA), the junction points this function places again from `toid`.
- DESIGN §4 (bridge detection a compiled-kernel candidate; scipy has no bridges routine); SPEC I-1, I-2, I-4, I-5, I-6, I-11, K-1 to K-6, K-10, D-7, D-8, D-14, D-15, S-6, S-7, A-3, A-9, A-10, A-12; RULES B-3, B-5.

## Worked example

Fixture `fixtures/get_bridge_flowlines_worked_example.gpkg`, aspatial, INTEGER columns, a flownetwork (`id` 1 repeats), rows in this order:

| id | toid |
| --- | --- |
| 1 | 2 |
| 1 | 6 |
| 2 | 4 |
| 3 | 4 |
| 4 | 5 |
| 6 | 7 |
| 7 | 5 |
| 5 | 0 |

Flowline 1 divides into the main path 2 and the minor path 6. 2 and the tributary 3 join at the head of 4. The minor path runs 6 → 7 and rejoins at the head of the outlet 5, where 4 ends. Junctions: J1, where 1 starts; J2, where 1 ends and 2 and 6 start; J3, where 2 and 3 end and 4 starts; J4, where 4 and 7 end and 5 starts; J5, where 6 ends and 7 starts; J6, where 3 starts; J7, where 5 ends. The flowlines 2, 4, 7, 6 form the loop J2 → J3 → J4 → J5 → J2, so none of them is a bridge. 1 alone joins J1 to the rest, 3 alone joins J6, and 5 alone joins J7. `get_bridge_flowlines(x)` returns `c(1L, 3L, 5L)`, layer `id` = 1, 3, 5. With the rows reordered 8, 7, 4, 1, 5, 3, 6, 2 (`get_bridge_flowlines_worked_example_shuffled.gpkg`), the first rows of the flowlines come in the order 5, 7, 3, 1, 4, 2, 6, and the result is 5, 3, 1 (D-7, D-14).

## Changes

- 2026-11-06, suite 0.1.0, M6a run 2 unit 6: first description, with the bridge-detection kernel signature (K-6) before the Python port (ROADMAP §1 kernel gate). It states the behavior after the M6a run 2 unit 2 fix (`3e8ab10`, NEWS "`get_bridge_flowlines()` builds its node table from `id` and `toid` alone"): R 1.3.0 let `sf` geometry into the junction table and on `new_hope`'s dendritic `toid` reported 520 of 746 flowlines as bridges, where every one is (RULES B-3 decided case "geometry reaching a `distinct()`"). R changes that land with it, with NEWS:
  - A-10, ROADMAP §4 "Error text from the per-function `remedies` table" (M6, per function): the stop where no junction can start a flowline takes `bridge_junctions_unrepresentable`, drafted for the M6 read (RULES P-4), in place of the `node_topology_unrepresentable` text, whose fix does not apply here. The same inputs stop, naming the same flowlines.
  - A-4, BACKLOG M6 code-table row (D3-70): `hy_capabilities()` gains the `get_bridge_flowlines` row this front matter gives; R 1.3.0 had none.
  - Captured, not changed: the order of each flowline's first row; no cycle check; a node table converted through `to_flownetwork()`, with its warning, and its junctions placed again from `toid`.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 6 fix round (hydrology H-01 to H-04, style S-02, S-03, S-05, S-06): Definition says that a braid from a headwater or into a terminal is reported as bridges, since `toid` cannot say its channels share that end, and that no accumulated total changes for it (H-01; `get_bridge_flowlines_nodes_shared_ends` shows it, so no case is added); the accumulation sentence states what `accumulate_downstream(total = TRUE)` does, with the walk at the worked example's 5 (H-02); a diversion that does not rejoin ends at a terminal of its own (H-04, SPEC I-4). The `bridge_junctions_unrepresentable` draft gives a fix for its own example (H-03, RULES P-4), R stop text with it. Signature gains a sentence on how the id vector reaches its layer (S-03, D3-13 and D3-53 as precedent, no rule deciding it), which changes nothing the function returns. The Remedies note records that `accumulate_downstream` reaches the stop with text naming this function and ids by working position (S-05, BACKLOG M6 remedies row). No case or expectation layer changes.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 1 (REVIEW_11062026 item 3, RULES B-4, P-1): Signature names the Python `Index` `id` and states that RULES B-4 decides the one-column `id` layer under `returns: frame`, where it said no disposition did; the manifest comment says the same (RULES P-2). R still returns an atomic vector. No case or expectation layer changes; the Python return gains the name in the same unit.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
