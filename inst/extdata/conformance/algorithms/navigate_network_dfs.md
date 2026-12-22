---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: add_toids
---

# navigate_network_dfs

## Signature

R: `navigate_network_dfs(x, starts, direction = "down", reset = FALSE)`; one function, no S3 methods.

| argument | type | default |
| --- | --- | --- |
| `x` | table (data.frame, tibble, or sf), or the list `make_index_ids()` returns (`mode = "to"` for downstream, `"from"` for upstream) | required |
| `starts` | identifier vector, values of `id` | required |
| `direction` | string: `"down"`, `"up"`, `"downmain"`, `"upmain"` | `"down"` |
| `reset` | flag: R `logical` length one, Python `bool` | `FALSE` / `False` |

Python (ROADMAP §2, SPEC A-16, A-17): `navigate_network_dfs(network, starts, *, direction="down", reset=False)`. `network` is R's `x` (A-9) and is a frame or an `IndexIds` (K-3); an `IndexIds` is taken by an `isinstance` branch before any name alignment. `direction` takes the four R values, as A-16 lists them (D3-47).

Return: a list with one element per unique start, in the order of first appearance in `starts`. Each element is a list of paths; each path holds identifiers in visit order. R paths are atomic vectors in the type of `id` (I-1) and carry names from a counter that runs across starts; the names are not contract. Python paths are pandas `Index` objects of `str` (I-1, I-2). An element with nothing left to visit is an empty list. Expectations use the S-7 traversal layer:

| column | type |
| --- | --- |
| `start` | identifier, the start of the element |
| `path` | integer, 0-based index of the path within its element |
| `order` | integer, 0-based visit position across the element's paths |
| `id` | identifier |

Named kernel (K-6, the many-start DFS of DESIGN §4). Its signature binds both languages, R at extraction (K-10, D3-44). The kernel will live in Python `_kernels/sequential.py` and R `R/kernel-sequential.R`, where the K-1 module table and K-10 place the many-start DFS (D3-157), with the same names and order in both:

`dfs_paths(indptr, indices, starts, main, reset) -> (visit, path, start_ptr)`

- `indptr` int64, length n + 1, and `indices` int64, length m: the CSR graph `make_index_ids` builds (K-2, K-3), `mode = "to"` for `down`/`downmain`, `"from"` for `up`/`upmain`, neighbor lists in identifier byte order (D-5). A `toid` outside the network contributes no edge, so a terminal has an empty neighbor range (I-4, K-4); frame input and `IndexIds` input give the same graph.
- `starts` int64: dense positions (0 to n − 1), unique, first-appearance order.
- `main` bool array of length m aligned with `indices`, or `None` (R `NULL`): when given, only edges with `main` true are followed.
- `reset` bool.
- `visit` int64: dense positions in visit order, all starts concatenated; `path` int64 aligned with `visit`, the 0-based path within its start; `start_ptr` int64, length k + 1, offsets into `visit` per start.

R passes `double` and the R kernel casts; positions are 0-based at the kernel boundary and 1-based inside the R kernel, with sentinel 0 there (K-4, K-10). The R body (`navigate_network_dfs_internal`) does the same walk on the padded matrix; it takes this shape when the kernel is extracted (K-10).

## Preconditions

A table input goes through `hy(x, clean = TRUE)` (R) or `as_hy` (Python) and must then be the `hy_topo` or `hy_flownetwork` pattern: `id` and `toid`, `id` unique or repeated. A `hy_node` table (`fromnode`/`tonode`, no `toid`) is converted first, with no message of its own: `add_toids(return_dendritic = FALSE)` for `down`/`up`, `to_flownetwork()` for `downmain`/`upmain`, in both languages (R `try_add_toids`), which warns as the last bullet below says. The main directions also need `upmain` (for `upmain`) or `downmain` (for `downmain`) columns after that step, as `to_flownetwork()` writes them. A list or `IndexIds` input must match the direction: a `"to"` graph for `down`/`downmain`, a `"from"` graph for `up`/`upmain`, and it must carry `main` for a main direction. Every start must be an `id`. What is raised, in check order:

- list input in the wrong direction: stop (`index_ids_direction_mismatch`).
- list input without `main` for a main direction: stop (`index_ids_missing_main`).
- input neither a data.frame nor a `make_index_ids()` list: stop (`network_not_frame_or_index_ids`).
- table not convertible to `hy_topo`/`hy_flownetwork`: stop from `make_index_ids()` with the representation guidance (`needs_topo`).
- table with a cycle, `hy_topo` or `hy_flownetwork`: stop from `make_index_ids()` (`network_cycle`), which runs the cycle check of `check_hy_graph()` (its steps 4 to 8) on both routes (D-8, D3-41). A list or `IndexIds` input is not checked again.
- main direction with no main-path columns or element after conversion: stop (`main_path_required`). A `hy_node` table lacking `divergence` or `levelpath` first warns from `to_flownetwork()` (`node_to_flownetwork_no_main`), then stops here.
- a start not among `id`, or missing: stop (`start_not_in_network`).

R matches `direction` by substring: a value containing `"up"` walks upstream, one containing `"main"` follows main connections, and any other value walks downstream without error. Python raises `ValueError` (`direction_invalid`) for a value outside the four.

## Definition

Roxygen: given a starting node, return all reachable paths. Once visited, a node is marked as visited and will not take part in a future path. `reset`: if TRUE, reset graph for each start such that later paths will have overlapping results.

As a property of the input: element k holds every flowline reachable from start k by following connections in the walk direction (downstream along `toid`, or upstream against it), only main connections for `downmain`/`upmain`, each once, in depth-first visit order; where the walk can go on to more than one flowline (a divergence downstream, a confluence upstream), it takes the one with the smallest identifier in byte order first (D-6). With `reset = FALSE` a flowline already returned for an earlier start is left out, and the walk does not pass through it. The element is split into paths, each a run of flowlines in which every flowline drains to the next (downstream) or receives the next (upstream). A path ends at a terminal, a flowline with no flowline below it (an outlet, downstream) or above it (a headwater, upstream), or at a flowline the walk leaves for one it has already visited; the next path begins at the flowline the walk turns to next. A `toid` outside the network connects to nothing: a flowline whose only `toid` is outside is an outlet, and an outside `toid` beside one in the network neither ends nor splits a path (D3-76, D3-156). The four directions walk the connections in the table; they are not the UT, UM, DM, and DD modes of `navigate_hydro_network`.

## Algorithm

1. Input route. A `make_index_ids()` list (R: names `to`, `lengths`, `to_list`, or `froms`, `lengths`, `froms_list`; Python: `IndexIds`, by `mode`) is checked against `direction` and used as is. Otherwise: `hy(x, clean = TRUE)`; `try_add_toids()` (Preconditions); `make_index_ids(mode = "from")` when `direction` contains `"up"`, else `mode = "to"`. On both routes `make_index_ids` runs the cycle check of `check_hy_graph` (its steps 4 to 8) first (D-8, D3-41), and on a `hy_topo` table `check_hy_outlets` as well.
2. A main direction needs the `main` element (R) or `main` array (Python); `make_index_ids` writes it from `downmain` in `"to"` mode and, in `"from"` mode, from the `upmain` of the row that defines each edge (D3-43).
3. Starts: every start must match an `id` (R `%in%`, which compares a numeric start with a character `id` as text). Map them to dense positions and keep the unique ones in first-appearance order (R `unique(match(starts, id))`). An empty `starts` returns an empty list, on a zero-row network as on any other (I-11, D3-46).
4. Walk, below the kernel boundary (K-1, K-5), per start s in order. Binding rules:
   - Edge state is per neighbor slot. A slot is unfollowed until its source flowline is expanded; expanding a flowline marks all its slots followed. A flowline is visited the first time it is popped. With `reset = TRUE`, both states are cleared before each start; with `reset = FALSE` they carry over.
   - The stack starts as [s], with an empty current path and the break flag clear. Pop an entry. A break entry sets the break flag. A flowline entry: if the break flag is set, close the current path when it is non-empty and clear the flag; if the flowline is unvisited, mark it and append it to the current path; then expand it, whether or not it was just visited.
   - Expanding flowline v with no slot, a terminal (an outlet downstream, a headwater upstream), pushes one break, on every arrival at v, the first included. Expanding any other v pushes, for each slot of v in reverse neighbor-list order, a break if the slot is followed, else the neighbor; then marks every slot followed. A `toid` outside the network has no slot (Signature) and adds no break of its own: a flowline whose only `toid` is outside is a terminal, and one with a `toid` in the network as well expands as if it had that one alone (D3-76, D3-156). With `main`, only unfollowed slots whose `main` is true are pushed, and no break, at a terminal or elsewhere.
   - Stop when the stack is empty; close the current path when non-empty. An element with no visited flowline is empty.
5. Sibling tie rule, binding. Neighbor lists are in identifier byte order as `make_index_ids` gives them (D-1, D-5), integer identifiers compared as their decimal strings, so `"10"` precedes `"9"`. The stack is last in, first out and the kernel pushes each list in reverse, so at a flowline with several neighbors the walk goes first to the smallest identifier and backtracks through the rest in byte order (D-6). Visit order and path split therefore depend on the network and not on input row order (D-7).
6. Sentinel (K-4). The Python kernel uses CSR with no sentinel: followed slots are a boolean array of length m, and −1 marks a break on the stack. R's padded matrix uses 0 for a followed slot, which pushes a break, and `make_to_dt` also records 0 (`toindid = 0`) for a `toid` outside the network. The R walk treats a flowline with no slot other than `toindid = 0` as a terminal and pushes one break on every arrival there; at any other flowline it skips a `toindid = 0` slot on first expansion and pushes nothing for it. On a later arrival every slot reads as followed and pushes a break, and an extra break from an outside slot changes nothing, since the break flag is already set. R's list input and Python's `IndexIds` then walk the same graph (Changes).
7. Output: identifiers from dense positions (`uniques`), split by path. R names paths with a counter that runs across starts and counts empty paths; the names are not contract.

D-15 holds: nothing depends on randomness or scheduling. The function sorts nothing and returns no frame.

## Postconditions

- The result has one element per unique start, in first-appearance order.
- No path is empty; an element is empty exactly when, with `reset = FALSE`, its start was returned for an earlier start.
- When an element is non-empty, its first identifier is its start.
- Within one element no identifier appears twice; with `reset = FALSE` no identifier appears twice in the whole result.
- With `reset = TRUE`, element k's identifier set equals the set reachable from start k in the walk direction (main connections only for a main direction), start included.
- With `reset = FALSE`, element k's identifier set equals the set reachable from start k without passing through an identifier in an earlier element.
- Every identifier in an element other than its first is a neighbor, in the walk direction, of an identifier earlier in the same element.
- Within a path, each identifier after the first is a neighbor, in the walk direction, of the identifier before it. A path ends at a terminal or at a flowline the walk leaves for one already visited.
- For `downmain` and `upmain`, every non-empty element is one path.
- For `down` and `up`, with `reset = TRUE` or for the first start, if every reachable flowline has at most one neighbor in the walk direction, the element is one path; an outlet (`down`) or a headwater (`up`) ends a path, and a later branch begins a new one.
- At a flowline with several unvisited neighbors, the neighbor with the smallest identifier in byte order is visited first (D-6).
- `order` runs 0 to (element size − 1) without gaps; `path` starts at 0 and steps by 0 or 1 along `order`.
- D-7: for a row-permuted input the whole result is unchanged, for every direction.

## Complexity

O(n + m) time and space per start with `reset = TRUE`, O(n + m) over all starts with `reset = FALSE`, plus building the index (O(n + m), see `make_index_ids`). R also copies the padded matrix once for `reset = TRUE`, O(n × the largest neighbor count).

## Edge cases

- One flowline: one element holding one path with that identifier, in either direction.
- No connections (all terminals): each start returns a one-identifier path; every start is its own element.
- Empty `starts`: returns an empty list.
- Zero-row network: with empty `starts`, returns an empty list, a zero-row traversal layer (I-11, D3-46); any start raises `start_not_in_network`.
- Duplicated row (the same `id`/`toid` pair twice): S-6 makes a repeated (`id`, `toid`) pair an error raised at ingest (D3-57); R `hy()` and Python `as_hy` raise `id_toid_pair_repeated` (ROADMAP §4 S-6 row), and case `navigate_network_dfs_duplicated_edge` asserts the error.
- Repeated start: kept once.
- A start already returned for an earlier start, with `reset = FALSE`: its element is an empty list.
- A cycle in a `hy_flownetwork`: raises `network_cycle` from `make_index_ids`, as in a `hy_topo` (D3-41). `loop2.gpkg`, which holds two three-flowline cycles, raises.
- A flowline with both a `toid` in the table and a `toid` outside it, common in a clipped extract where one branch of a divergence leaves the subset: the outside connection is not a terminal and does not break the path (D3-76, D3-156). On `sort_divergence_leaves.gpkg`, where 2 divides into 3 and into 9 outside the table, the walk from 1 returns `[[1, 2, 3]]` for either order of the two rows of 2 (`sort_divergence_leaves_permuted.gpkg`). `loop.gpkg` has one such flowline.
- A walk reaching an outlet (`down`) or a headwater (`up`) pushes a break there on every arrival, so the path ends and the next branch begins a new one (D3-156).
- Missing weight, zero-length line, empty name: not applicable.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| list input in the wrong direction | `index_ids_direction_mismatch` |
| list input without `main` for a main direction | `index_ids_missing_main` |
| input neither a table nor a `make_index_ids()` list | `network_not_frame_or_index_ids` |
| not convertible to `id`/`toid` | `needs_topo` |
| cycle in the network, `hy_topo` or `hy_flownetwork` | `network_cycle` |
| main direction without main-path columns | `main_path_required` |
| `hy_node` table without `divergence`/`levelpath`, main direction (warning, then the row above) | `node_to_flownetwork_no_main` |
| start not in the network, or missing | `start_not_in_network` |
| unknown `direction` (Python only) | `direction_invalid` |

`needs_topo` and `network_cycle` are raised by `make_index_ids` and shared with its description, whose keys govern if they differ. `node_to_flownetwork_no_main` belongs to `to_flownetwork`.

## References

- R source: `R/navigate_network_dfs.R` (`navigate_network_dfs`, `navigate_network_dfs_internal`), `R/add_toids.R` (`try_add_toids`), `R/make_index_ids.R` (`make_index_ids`, `make_to_dt`, `make_from`, `make_from_dt`, `format_index_ids_internal`), `R/to_flownetwork.R`, `R/hy.R`.
- Tests: `tests/testthat/test_navigate_network_dfs.R`; `tests/testthat/test-conformance-converters.R` (traversal layer).
- Callers that rely on `reset = FALSE`: `R/add_divergence.R`. `add_divergence` flattens each outlet's upstream element to a set; `add_return_divergence` reads the last flowline of each path and so relies on the split.
- Descriptions: `algorithms/make_index_ids.md`, `algorithms/add_toids.md`, `algorithms/check_hy_graph.md`.
- SPEC I-1, I-2, I-4, I-11, K-1 to K-6, K-10, D-1, D-5, D-6, D-7, D-8, D-15, S-6, S-7, A-9, A-10, A-16, A-17.

## Worked example

Fixture `fixtures/dfs_tie.gpkg`, aspatial, INTEGER columns, rows in this order:

| id | toid |
| --- | --- |
| 1 | 10 |
| 1 | 9 |
| 10 | 4 |
| 9 | 4 |
| 4 | 0 |

Flowline 1 divides into 10 and 9, which join at 4, the outlet. `navigate_network_dfs(x, 1)` returns `list(list(c(1, 10, 4), 9))`: 1 lists 10 before 9 in byte order and pushes them in reverse; 10 is popped first, then 4, an outlet, which pushes a break; the break ends the path, so 9 begins the second; 4, popped again from 9, is already visited and pushes a break again, which ends the walk. Traversal layer: (start, path, order, id) = (1, 0, 0, 1), (1, 0, 1, 10), (1, 0, 2, 4), (1, 1, 3, 9). `navigate_network_dfs(x, 4, direction = "up")` returns `list(list(c(4, 10, 1), 9))`: 1 is a headwater and pushes a break, so 9 begins a second path. With the rows of 1 swapped and the rows of 10 and 9 swapped (`fixtures/dfs_tie_permuted.gpkg`), both results are the same (D-7). R 1.3.0 gives `list(list(c(1, 9, 4), 10))` and `c(4, 9, 1, 10)` on the first row order and `list(list(c(1, 10, 4), 9))` and `c(4, 10, 1, 9)` on the second, from input-order siblings, a break at the outlet, and none at the headwater; the cases carry the R change (Changes).
