---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via: {}
---

# make_node_topology

## Signature

R: `make_node_topology(x, add_div = NULL, add = TRUE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `add_div` | absent (R `NULL` or `FALSE`, Python `None` or `False`); `TRUE` / `True`; or a table of diverted connections | `NULL` / `None` |
| `add` | flag: R `logical` length one, Python `bool` | `TRUE` / `True` |

Python (ROADMAP §2, phase 2; SPEC A-9): `make_node_topology(network, *, add_div=None, add=True)`, returning a DataFrame, or a GeoDataFrame when the input is one and `add` is true. `network` is R's `x` (A-9). SPEC A-16 has no row for the function, a phase-2 one. Every R argument has work to do in Python, so none is dropped (RULES B-5).

An `add_div` table is read by position: its first column is the upstream flowline and its second the downstream flowline of each diverted connection, whatever the columns are named, and its other columns are not read. Its values are compared with `id` as identifiers (I-1): Python reads them as decimal strings, as `as_hy` reads `id`. In the manifest an `add_div` table is a fixture path (S-4).

Return, with `add` false: one row per flowline, these three columns in this order.

| column | type | when |
| --- | --- | --- |
| `id` | identifier, the type of `id` (I-1, I-2) | always |
| `fromnode` | identifier (I-10): R `integer`, Python `str` holding the decimal number | always |
| `tonode` | identifier, as `fromnode` | always |

Return, with `add` true (the default): the same three columns and the input's other columns, one row per flowline.

| column | type | when |
| --- | --- | --- |
| `toid` | identifier, the type of `id` | `id` unique and `add_div` not `TRUE` (the dendritic route) |
| `divergence` | code (I-9): R `integer`, Python `int32`; 0, 1, or 2 | `add_div` a table; replaces an input `divergence` |
| every other input column | its input name and type | always, except `upmain` and `downmain` on the `add_div = TRUE` route |
| geometry | the input geometry column, the first row's geometry for each `id` | the input carries geometry |

Node numbers are a device for connecting flowlines (I-10): they are whole numbers from 1, not stable across a change to the network, and they need not be contiguous (Algorithm). Each number is a point where flowlines meet: every flowline whose `tonode` is a number drains to every flowline whose `fromnode` is that number.

R places `id`, then `toid` where it is kept, then `fromnode` and `tonode`, then the other columns, geometry last; column position is not contract (D-14). A table input returns with its input column names in both languages; the added columns carry their hydroloom names. In R an `hy` input returns class `hy_node`, and the `add = FALSE` result is the three columns under the input's class on the dendritic route and `hy_node` on the `add_div = TRUE` route. Python returns no class; `representation(result)` (A-2) is `hy_topo` when `toid` is kept and `hy_node` otherwise.

No named kernel (K-6). The dendritic route calls `sort_network` (its unnamed kernel) and a join on `id`; the `add_div = TRUE` route is a grouping of connections, and no CSR index is built.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier checks). What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- `hy_node`, `fromnode`/`tonode` without `toid`: stop (`node_topology_present`), a representation error in both languages.
- `toid` with `fromnode` or `tonode`, either one: stop (`node_topology_present`), as above. The function builds both columns and replaces neither.
- `id` repeating with `toid` (`hy_flownetwork`, I-6) and `add_div` not `TRUE` (absent, or a table): stop (`add_div_true_required`). Python raises `HydroloomError`.
- Dendritic route (`id` unique, `add_div` absent or a table): the checks `sort_network` makes on `hy_topo` input (`algorithms/sort_network.md` Preconditions); a cycle stops with `network_cycle` (D-8).
- Dendritic route with an `add_div` table: a flowline in the table's second column whose upstream flowlines, through `toid` or `add_div`, end at different nodes, or for which a flowline that does not drain to it ends at the node it would start at: stop naming those flowlines by `id`, in output row order (`add_div_unrepresentable`). Only `add_div` rows whose two flowlines are both `id` values are read for this.
- `add_div = TRUE` route: a flowline whose upstream flowlines (those with a row whose `toid` is it) drain to different sets of flowlines in the table: stop naming those flowlines by `id`, in output row order (`node_topology_unrepresentable`). No node table holds those connections without adding one the input lacks.
- `add_div = TRUE` route with `add` true: a flowline whose rows disagree in a column other than `toid`, `upmain`, and `downmain`: stop naming those flowlines by `id` in output row order (`node_topology_rows_differ`). With `add` false no such column is carried and nothing is checked.

Every stop but `needs_topo` and `node_topology_present` is `HydroloomError` in Python. In both languages the text comes from `remedies.json` by key (A-10).

No cycle check runs on the `add_div = TRUE` route: a node table holds a cycle as well as it holds any other connection.

## Definition

Roxygen: creates a node topology table from an edge topology. `add_div`: a data.frame of diverted paths to add, or `TRUE` to read the network as a directed acyclic graph with downstream diversions included in the edge topology. With an `add_div` table, a `divergence` attribute is added where the provided diverted paths are assigned 2, existing main paths that emanate from a divergence 1, and all other paths 0.

A node table gives each flowline the point it starts at (`fromnode`) and the point it ends at (`tonode`). Two flowlines are connected when the `tonode` of the upstream one is the `fromnode` of the downstream one, so a point where several flowlines end and several start connects each of the first to each of the second. This is the NHDPlus `FromNode`/`ToNode` encoding, the one `add_toids` reads.

The returned node table holds exactly the connections the input gives, no more and no fewer: `add_toids(result, return_dendritic = FALSE)` returns the input's connections between flowlines in the table. On the dendritic route those are the `toid` connections and, with an `add_div` table, its rows whose two flowlines are in the table. On the `add_div = TRUE` route they are the rows whose `toid` is an `id`. A flowline whose `toid` is outside the table (an outlet or terminal, I-4) ends at a point no flowline in the table starts at, and a flowline nothing drains to (a headwater) starts at a point no flowline ends at.

`divergence`, with an `add_div` table, is 2 on each flowline named in the table's second column, 1 on each flowline that is the `toid` of a flowline named in its first column and not itself named in the second, and 0 on every other flowline. A table row that `toid` already holds, the same upstream and downstream flowline, is a main connection rather than a diverted one, and is left out of both: it codes no flowline 2 and makes no divergence. It follows the NHDPlus coding: 1 on the main path below a divergence, 2 on a minor path.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then the input names are restored (`hy_reverse` in R; `_hy_reverse` in Python). `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_node`: stop with `node_topology_present`. `hy_flownetwork`: the `hy_topo` body. Python: `as_hy`, then `_route` with native bodies for `hy_topo` and `hy_flownetwork`.
2. `add_div` `FALSE` is read as absent. Stop with `node_topology_present` where `fromnode` or `tonode` is a column. Set the geometry aside, one geometry per `id` from its first row (R `get_hyg`), when `add` is true.
3. If `id` repeats or `add_div` is `TRUE`, take the `add_div = TRUE` route (step 6), after stopping with `add_div_true_required` where `id` repeats and `add_div` is not `TRUE`. Otherwise take the dendritic route.
4. Dendritic route. Sort the rows with `sort_network` (D-4); that order is the output row order. The row at position i, counting from 1, gets `fromnode` i. A row whose `toid` is an `id` gets as `tonode` that flowline's `fromnode`. The outlets (rows whose `toid` is not an `id`, I-4) get `tonode` n + 1, n + 2, and so on, in row order, for n rows.
5. Dendritic route with an `add_div` table. For each table row whose upstream flowline u and downstream flowline d are both `id` values, d starts where u ends: d's `fromnode` becomes u's `tonode`. Before that, stop with `add_div_unrepresentable` naming each such d (in output row order) where either holds: its upstream flowlines (every such u, and every flowline whose `toid` is d) have different `tonode` values; or a flowline that is not one of them has the `tonode` d would start at, so the node would add a connection the input lacks. A table row whose upstream flowline is not an `id` changes no node; one whose downstream flowline is not an `id` is not read for nodes. Then set `divergence` (Definition) from the table rows that `toid` does not already hold, replacing an input `divergence`, and drop repeated rows. A replaced `fromnode` leaves its number unused, so the numbers have gaps.
6. `add_div = TRUE` route. The flowlines are the distinct `id` values in order of each one's first row; that is the output row order. For each flowline u, its downstream set is the `toid` values of its rows that are `id` values. Walk the flowlines in identifier byte order (D-1: the order of the decimal strings, so integer 10 precedes 9), numbering points from 1: a flowline whose downstream set is not empty gets as `tonode` the number already given to that set, or the next number when the set is new; a flowline whose downstream set is empty, every connection leaving the table, gets the next number, its own. Each flowline in some downstream set gets as `fromnode` the `tonode` of the flowlines whose sets hold it; where those differ, stop with `node_topology_unrepresentable` (output row order). The headwaters, in no downstream set, get `fromnode` numbers following the largest `tonode`, in identifier byte order. These numbers have no gaps.
7. With `add` false, return `id`, `fromnode`, `tonode`. With `add` true, the dendritic route returns every input column with the two node columns (and `divergence`) added. The `add_div = TRUE` route drops `toid`, `upmain`, and `downmain`, which describe a connection rather than a flowline, takes the distinct rows of the remaining columns, stops with `node_topology_rows_differ` where an `id` still has more than one row, and joins them to the node columns by `id`. The geometry is joined back by `id`.

Row order, binding (D-14): on the dendritic route the output rows are in `sort_network` order, whatever the input order; on the `add_div = TRUE` route they are the distinct `id` values in order of each one's first input row. Node numbering, binding: on the dendritic route, by `sort_network` position (step 4), the outlets after, in row order; on the `add_div = TRUE` route, by first appearance of each `tonode` in identifier byte order of its flowline, the headwaters after, in identifier byte order (step 6). Both are the only tie rules. Neither numbering depends on input row order (D-7): `sort_network`'s order does not (D-4), and identifier byte order does not. Named rows in each stop follow the output row order. No sentinel: outlets keep their `toid` on the dendritic route, which after ingest is the reserved value or an identifier outside the table (I-5), and nothing crosses the K-1 boundary. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- One row per distinct input `id`; `id`, `fromnode`, `tonode` are never missing.
- `fromnode` and `tonode` are whole numbers from 1 (R `integer`, Python `str` of the number); `id` has the type of the input `id` (always `str` in Python).
- With `add` false the columns are `id`, `fromnode`, `tonode`. With `add` true they are those, the input's other columns, `toid` only on the dendritic route, `divergence` where `add_div` is a table, and never `upmain` or `downmain` on the `add_div = TRUE` route.
- The connections the result encodes, the pairs (u, d) with u's `tonode` equal to d's `fromnode`, are exactly the input's connections between two flowlines in the table (Definition).
- No flowline's `fromnode` equals the `tonode` of an outlet (a flowline with no connection to a flowline in the table), and no two outlets share a `tonode`.
- On the dendritic route, rows are in `sort_network` order and `fromnode` on the row at position i is i where no `add_div` table moves it; the outlets' `tonode` values are n + 1 to n + k in row order.
- On the `add_div = TRUE` route, rows are in order of each `id`'s first input row, and the set of numbers used is 1 to the number of distinct `tonode` values plus the number of headwaters.
- With an `add_div` table, `divergence` is 2 exactly on the flowlines its second column names in rows `toid` does not already hold, 1 exactly on the other flowlines that are the `toid` of a flowline its first column names in such a row, and 0 elsewhere, whatever `divergence` the input carries.
- D-7: for a row-permuted input, the rows sorted by `id` are equal, node numbers included; on the dendritic route the row order is unchanged too.
- Zero-row input returns zero rows with `fromnode`, `tonode`, and, with an `add_div` table, `divergence` typed (I-11), on every route.

Conformance compares every column except on the cases that list `columns:` in the manifest, which leave out the input `toid` (R writes an outlet as `0L` and Python as `""`, I-5) and pass-through columns of the real network.

## Complexity

Dendritic route: `sort_network`'s cost, O(n log n), plus O(n) joins with hashing; with an `add_div` table of k rows, O(n + k). `add_div = TRUE` route: O(m log m) to order the m connections and O(n log n) for identifier byte order; O(n + m) space.

## Edge cases

- One flowline: dendritic route (1, 1, 2) as (`id`, `fromnode`, `tonode`); `add_div = TRUE` route (1, 2, 1), its `tonode` the first number and the headwater `fromnode` the next (`make_node_topology_single_flowline`, `make_node_topology_single_flowline_add_div_true`).
- No connections (every `toid` outside the table): each flowline starts at a point of its own and ends at a point of its own; no two share a number.
- Several outlets: each ends at its own number, past every `fromnode` on the dendritic route (`make_node_topology_two_outlets`). An outlet marked by a missing `toid` (filled on ingest, I-5), an identifier outside the table, a foreign reserved value such as -1, or an identifier unique to each outlet gives the same nodes (`make_node_topology_outlet_na`, `_outlet_implicit`, `_outlet_foreign`, `_outlet_unique_ids`).
- A flowline with connections both inside and leaving the table, on the `add_div = TRUE` route: only the connections inside count toward its downstream set; the one leaving is not encoded (`make_node_topology_shared_node`, where two flowlines drain to one flowline in the table and one outside it, and end at one point).
- Duplicated row (a repeated `id`, `toid` pair): stops at ingest (`id_toid_pair_repeated`, S-6, D3-57).
- A flownetwork carrying `upmain` and `downmain`, such as `to_flownetwork()` output, with `add_div = TRUE`: both are dropped with `toid`, and one row per flowline returns (`make_node_topology_new_hope_flownetwork`).
- An `add_div` table that repeats connections `toid` already holds: the nodes are those `toid` gives, and those rows are main connections, so they code no flowline 2 and the main path below each divergence keeps 1 (`make_node_topology_add_div_redundant`, where the table is every connection of the edge list and the result is that of the one-row table (1, 3)).
- An input `divergence` with an `add_div` table: replaced by the computed one (`make_node_topology_add_div_replaces_divergence`, input 0 everywhere, result 1 on 2 and 2 on 3).
- `add_div = FALSE`: read as absent (`make_node_topology_worked_example_add_div_false`).
- Geometry: on the dendritic route each flowline keeps its line (`make_node_topology_geometry`); on the `add_div = TRUE` route each flowline keeps the line of its first row, whatever its other rows carry (`make_node_topology_edge_list_geometry`, where the second row of 1 carries another line).
- An `add_div` table row whose upstream flowline is not in the table: the downstream flowline keeps its `fromnode` and still gets `divergence` 2. A row whose downstream flowline is not in the table: no node changes, and the upstream flowline's `toid` still gets `divergence` 1.
- A minor path that a flowline also drains to through `toid`, given in an `add_div` table: stops (`add_div_unrepresentable`, `make_node_topology_add_div_conflict`, naming 3).
- A divergence at a confluence, where 1 and 7 both end at the head of 2, with an `add_div` table that names 1 → 3 and not 7 → 3: stops, since starting 3 where 1 ends would also connect 7 to it (`add_div_unrepresentable`, `make_node_topology_add_div_confluence`, naming 3). The NHDPlus connections into minor paths, from `add_toids(return_dendritic = FALSE)`, name both.
- Two flowlines draining to one flowline where one of them also drains elsewhere: stops (`node_topology_unrepresentable`, `make_node_topology_unrepresentable`, naming 3). The network can be true of the river, as where a canal leaves 2 just above its confluence with 1; a node table cannot hold it.
- A cycle on the dendritic route: stops (`network_cycle`, `make_node_topology_cycle`).
- Missing weight, zero-length line, empty name: not applicable; no such column is read. A zero-length line is a flowline like any other (`make_node_topology_zero_length`).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no node columns | The function needs each flowline's downstream flowline (toid), and the network has no toid. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| `fromnode` or `tonode` present | The network already has fromnode and tonode, the identifiers of the junction points (nodes) at the upstream and downstream ends of every flowline; make_node_topology builds them from toid and does not replace columns the network carries. | all | None needed: use the network as it is. To rebuild the nodes from toid, drop fromnode and tonode first. | `node_topology_present` |
| repeated `id` without `add_div = TRUE` | An id repeats with toid, so the table lists every downstream connection of a flowline that splits; make_node_topology reads it only when add_div is TRUE. | all | Call make_node_topology() again with add_div = TRUE. | `add_div_true_required` |
| a flowline no node can start, `add_div` a table | Each diverted flowline starts at the junction point (node) where its upstream flowlines end; for each listed flowline its upstream flowlines, through toid or add_div, end at different nodes, or a flowline that does not drain to it ends at the node it would start at, as at a confluence where add_div names the connection from one upstream flowline and not the other. | the flowlines the add_div table diverts to that no fromnode can start, by id | Add the add_div rows that are missing, as to_flownetwork() gives the connections into minor channels from fromnode and tonode, or correct the toid or add_div rows into the listed flowlines. | `add_div_unrepresentable` |
| a flowline no node can start, `add_div = TRUE` | The flowlines draining to each listed flowline through toid also drain to different other flowlines, so any fromnode for it either drops one of its connections or adds one the network does not have. The network can be true of the river; a node table cannot hold it. | the flowlines whose upstream flowlines drain to different sets, by id | None in a node table: keep the network as an id/toid table for the functions that take one. | `node_topology_unrepresentable` |
| a flowline's rows disagree, `add_div = TRUE`, `add` true | The rows of each listed flowline disagree in a column that describes the flowline, and the node table has one row per flowline. | the flowlines whose rows disagree, by id | Give every row of each listed id the same value in each column other than toid, upmain, and downmain, or drop the column, or call with add = FALSE. | `node_topology_rows_differ` |
| cycle in the network, dendritic route | Some flowlines drain back into themselves, so the network has no upstream-to-downstream order to number the points by. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |

`node_topology_present`, `add_div_true_required`, `node_topology_unrepresentable`, `add_div_unrepresentable`, and `node_topology_rows_differ` were drafted in M6a run 2 unit 2, and all but `add_div_true_required` redrafted in its fix round (hydro H-02, H-03; style S-08); they wait for the M6 read of `remedies.json` (RULES P-4).

## References

- R source: `R/make_node_topology.R` (`make_node_topology` and methods, `make_nondendritic_topology`), `R/hy_classes.R` (`classify_hy`, `hy_classify_and_redispatch`, `hy_guidance_topo`, `hy_requires`), `R/sort_network.R` (`sort_network`, `id_byte_rank`), `R/hy.R` (`hy`, `get_hyg`).
- Tests: `tests/testthat/test_make_node_topology.R`.
- Descriptions: `algorithms/sort_network.md` (the dendritic row order and its checks), `algorithms/add_toids.md` (the inverse conversion, which reads `fromnode` and `tonode`), `algorithms/to_flownetwork.md` (a flownetwork with `upmain` and `downmain`), `algorithms/hy_capabilities.md` (the code-table row and the `hy_flownetwork` via of the node functions).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromNode`, `ToNode`, and `Divergence` (PlusFlowlineVAA, p. 53 to 54); `FromNode` and `ToNode` are the node identifiers at a flowline's upstream and downstream ends, shared by flowlines that meet there; `Divergence` 0 none, 1 main path, 2 minor path.
- SPEC I-1, I-2, I-4, I-5, I-6, I-9, I-10, I-11, D-1, D-4, D-7, D-8, D-14, D-15, S-4, S-6, A-2, A-3, A-4, A-9, A-10; RULES B-1, B-3, B-5; AGENTS.md "Conversion routes".

## Worked example

Fixture `fixtures/make_node_topology_worked_example.gpkg`, aspatial, six rows, both columns INTEGER: the `to_flownetwork` worked example's dendritic `toid`, in which 1 drains to the main path 2 and the minor path 3 is a headwater.

| id | toid |
| --- | --- |
| 1 | 2 |
| 2 | 4 |
| 3 | 5 |
| 4 | 6 |
| 5 | 6 |
| 6 | 0 |

`sort_network` orders the rows 1, 2, 4, 3, 5, 6. `make_node_topology(x)` numbers `fromnode` by that position and gives the outlet 6 the next number:

| id | toid | fromnode | tonode |
| --- | --- | --- | --- |
| 1 | 2 | 1 | 2 |
| 2 | 4 | 2 | 3 |
| 4 | 6 | 3 | 6 |
| 3 | 5 | 4 | 5 |
| 5 | 6 | 5 | 6 |
| 6 | 0 | 6 | 7 |

4 and 5 both end at 6, where 6 starts. With the input rows reordered 5, 3, 6, 1, 4, 2 (`make_node_topology_worked_example_shuffled.gpkg`) the result is the same, rows and order (D-7). With `add_div` the one-row table (1, 3) (`make_node_topology_add_div.gpkg`), 3 starts where 1 ends, at 2, so node 4 is no flowline's; `divergence` is 1 on 2, 2 on 3, and 0 elsewhere. 

The same network as an edge list that keeps 1 → 3 (`to_flownetwork_edge_list.gpkg`), with `add_div = TRUE`, is numbered in identifier byte order 1 to 6. 1 drains to {2, 3}, the first set, node 1; 2 to {4}, node 2; 3 to {5}, node 3; 4 and 5 to {6}, node 4; 6 leaves the table, node 5; the headwater 1 starts at 6:

| id | fromnode | tonode |
| --- | --- | --- |
| 1 | 6 | 1 |
| 2 | 1 | 2 |
| 3 | 1 | 3 |
| 4 | 2 | 4 |
| 5 | 3 | 4 |
| 6 | 4 | 5 |

With the edge list's rows reordered 5, 2, 4, 7, 1, 3, 6 (`to_flownetwork_edge_list_shuffled.gpkg`) the nodes are the same and the rows come back as 4, 1, 3, 6, 2, 5, the order of each `id`'s first row. `toid` is `integer` in R, with outlet `0L`; Python `str` with `""`; `fromnode` and `tonode` are R `integer` and Python `str`.

## Changes

- 2026-11-06, suite 0.1.0, M6a run 2 unit 2: first description. R changes that land with it, each with a NEWS entry:
  - A-10, ROADMAP §4 "Error text from the per-function `remedies` table" (M6, per function): every condition the function raises takes its text from `remedies.json`, from keys drafted for the M6 read (RULES P-4): `node_topology_present` (where R 1.3.0 stopped with "fromnode or tonode already in data" on a `toid` table and with the `hy_topo` guidance, which named `add_toids()`, on a node table), `add_div_true_required` (where it stopped with "duplicate identifiers found and 'add_div' is not TRUE"), and, for the stops below, `node_topology_unrepresentable` and `node_topology_rows_differ`. A node table gets `node_topology_present` from a new `hy_node` method, as `add_toids` gained one for a flownetwork (D3-38).
  - RULES B-3, decided case "an internal error on zero rows" (I-11): zero rows stopped inside R 1.3.0 on every route; they return typed. The same decided case covers `add_div = TRUE` with `add = FALSE`, which stopped on a missing column, and `add_div = FALSE`, which stopped on a subscript.
  - RULES B-3, decided case "neighbor and sibling order following input row order", D-7, and I-10: the `add_div = TRUE` route numbered nodes by first appearance in input row order; it numbers them in identifier byte order (Algorithm step 6). The node key no longer joins identifiers with "-", so two different sets of identifiers that hold "-", as GUIDs do, no longer share a key.
  - RULES B-1 and B-3, decided cases "a wrong edge count" and "a network cut": R 1.3.0 returned a flowline twice, with two `fromnode` values, where its upstream flowlines drain to different sets, and with an `add_div` table it dropped a `toid` connection into a diverted flowline; both stop (`node_topology_unrepresentable`). On the `add_div = TRUE` route with `add` true, a flowline whose rows differ returned more than one row; `upmain` and `downmain` are dropped with `toid`, and a column that still differs stops (`node_topology_rows_differ`); a `fromnode` or `tonode` column there gave `.x`/`.y` suffixes and now stops (`node_topology_present`).
  - I-9: `divergence` is `integer`, where R 1.3.0 returned `double`.
  - A-4 (BACKLOG M6 code-table row, the `make_node_topology` via key; D3-70, hy_capabilities H-10) and RULES P-1 (decided case: the `add_toids` `via: hy_topo: make_node_topology`): `requires` is the `hy_topo` and `hy_flownetwork` patterns with `via: {}`, where the R code table held `hy_topo` with `via: hy_node: add_toids`, a conversion whose result keeps `fromnode` and `tonode` and so stops with `node_topology_present`. The node functions' code-table rows gain `hy_flownetwork: make_node_topology`.
  - Captured, not changed: a flownetwork with `add_div` absent stops (`add_div_true_required`) rather than being read as `add_div = TRUE`; the `add_div` table is read by position.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 2 fix round (hydro H-01 to H-05; style S-01 to S-08, S-10):
  - H-01, RULES B-3 decided case "a mislabelled main path": an `add_div` table row that `toid` already holds coded the main path below a divergence 2, so the divergence had no main path; it is now a main connection and codes nothing (Definition, Algorithm step 5, Postconditions, Edge cases). Fixed in R with NEWS; `make_node_topology_add_div_redundant` regenerated.
  - H-02, H-03, S-08 (RULES P-4, drafts for the M6 read): the dendritic-route stop with an `add_div` table takes its own key, `add_div_unrepresentable`, whose fix names the missing `add_div` row; `node_topology_unrepresentable`, now raised only on the `add_div = TRUE` route and by `get_bridge_flowlines()`, says a node table cannot hold a network that may be true and names no `add_div`; nodes are glossed as junction points; `node_topology_present` gives its fix in R too; `node_topology_rows_differ` says "the result". Preconditions, Algorithm step 5, Edge cases, and Remedies name the keys.
  - H-04, S-06, S-07 (RULES P-3): cases `make_node_topology_add_div_replaces_divergence`, `_geometry`, `_edge_list_geometry`, and `_worked_example_add_div_false`. S-05: the ids each stop names are checked in testthat, since the harness matches them as a wildcard.
  - S-01 to S-04: `node_topology_rows_differ` names flowlines in output row order; the `add_div` pair keys join with a separator no identifier holds; R style.
  - H-05, S-10 (RULES P-2, one-line corrections): `FromNode` and `ToNode` are PlusFlowlineVAA fields; the "-" node-key clause names the collision.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 1 (REVIEW_11062026, citations needed, RULES P-1): the References NHDPlus bullet gives the User Guide page for the PlusFlowlineVAA fields, p. 53 to 54. Outside the binding sections; no case or expectation layer changes.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
