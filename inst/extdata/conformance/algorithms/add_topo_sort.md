---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: add_toids
---

# add_topo_sort

## Signature

R: `add_topo_sort(x, outlets = NULL)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` | table (data.frame, tibble, or sf) | required |
| `outlets` | identifier vector, compared to `id` by value; R `NULL` or a vector, Python `None` or a sequence | `NULL` / `None` |

Python (ROADMAP §2): `add_topo_sort(network, *, outlets=None)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9). Neither language has a `split` argument; SPEC A-16 agrees (D3-47).

Return: the rows of the sorted network (`sort_network(x, outlets = outlets)`), in its row order, with one column added.

| column | type | when |
| --- | --- | --- |
| `topo_sort` | count: R `integer`, Python `int32` (I-9, vocabulary type `count`) | always |
| every input column except an input `topo_sort` | its input name and type | always |

When the input already has a `topo_sort` column (NHDPlus `Hydroseq` and 3DHP `hydrosequence` are its aliases, add_topo_sort H-04), both languages replace it with the computed one, under the input's name on the `data.frame` route (D3-51, D3-73). The NHDPlus `DnHydroseq`, `UpHydroseq`, `DnMinorHyd`, and `TerminalPa` columns and the 3DHP `dnhydrosequence` and `uphydrosequence` columns pass through unchanged and are not recomputed (D3-184, D3-204). `DnHydroseq` and `dnhydrosequence` are `dn_topo_sort` aliases, `UpHydroseq` and `uphydrosequence` are `up_topo_sort` aliases, `DnMinorHyd` is a `dn_minor_topo_sort` alias, and `TerminalPa` is a `terminal_topo_sort` alias, so on the `hy` route they pass through under those names. See Changes.

Column position is not contract; expected outputs compare by name (D-14). R places `id` and `toid` first and `topo_sort` last (after the geometry column on sf input). A `data.frame` input returns with its input column names and no hydroloom class. An `hy` input returns class `hy_topo` from the `hy_topo` route and no hydroloom class from the `hy_flownetwork` route. Python returns no class and no attribute.

Conformance compares every returned column, except on the cases that carry a `columns:` list in the manifest (`new_hope.gpkg`, `new_hope_3dhp.gpkg`, `nhdplushr.gpkg`; D3-185), where it compares the identifier, `toid`, and the `topo_sort` column under its returned name (`Hydroseq`, `hydrosequence`); row order and row count are compared on every case.

No named kernel (K-6). The sort is a walk below the kernel boundary (K-1, K-5) over a CSR index built in both directions (K-2, K-3; `make_index_ids(mode = "both")`).

## Preconditions

The input, after `hy()` (R) or `as_hy` (Python), must be the `hy_topo` pattern (`id`, `toid`, unique `id`; `hy_leveled` satisfies it, A-3) or the `hy_flownetwork` pattern (`id`, `toid`, repeated `id`). What happens otherwise, in check order:

- the `hy_node` pattern (`fromnode`/`tonode`, no `toid`): converted with `add_toids()` (default `return_dendritic = TRUE`), then sorted as `hy_topo`. R prints a message first (no key; A-12: Python prints nothing). The conversion raises what `add_toids` raises: without a `divergence` column that is `divergence_required`; with `divergence` missing on some rows, `divergence_missing` (D3-56); with a divergence that has no main path or more than one, `divergence_coding_invalid` (D3-72). A flowline with a missing `tonode` becomes a terminal and stays the downstream flowline of those above it (D3-56). The conversion keeps main paths only, so a minor path below a divergence is sorted as a headwater (see Edge cases).
- none of the three patterns (no `toid` and no node columns): stop with the representation guidance (`needs_topo`).
- `id` and `toid` of different types, one `character`: R warns (`id_toid_type_mismatch`) and continues. `hy()` gives `id` and `toid` one type (I-2 with D3-06), so the warning cannot fire on input that came through `hy()`. Python identifiers are always `str`.
- a cycle in the `id`/`toid` graph, on either route (the node route included, after conversion): stop (`network_cycle`). The cycle check of `check_hy_graph` (its steps 4 to 8) finds every cycle through strongly connected components (D-8), and the `hy_flownetwork` route runs it as the `hy_topo` route does (D3-41). See Algorithm step 2.
- an `outlets` value that is not an `id`: stop (`outlet_not_in_network`, D3-51).

## Definition

Roxygen: calls `sort_network` without support for splitting the network and adds a `topo_sort` attribute numbered from the number of distinct `id` values down to 1. `outlets`: the same type as `id`. if specified, only the network emanating from these outlets will be considered and returned.

Vocabulary `topo_sort`: similar to hydrosequence in NHDPlus. Large `topo_sort` values are upstream of small `topo_sort` values. Note that there are many valid topological sort orders of a directed graph.

As a property of the input: the output holds the rows `sort_network` returns, upstream before downstream. Each distinct `id` gets one `topo_sort` value; with k distinct identifiers the values are k down to 1 in output row order, so the first flowline has k and the last outlet has 1. A flowline's value is larger than the value of every flowline in the output its `toid` names, except above a divergence with one branch leaving the table (Edge cases). The values number this table only: they are not NHDPlus `Hydroseq` or 3DHP `hydrosequence` values and cannot be compared with them. Which of the many valid orders is returned is fixed by the sibling rule (D-4, Algorithm step 5).

## Algorithm

1. `data.frame` method: run `hy()`; dispatch on the class; restore input names on return. Python: `_as_hy` then `_route` (A-3), then `_hy_reverse`.
2. Dispatch by representation (Preconditions). The `hy_node` route applies `add_toids()` and continues as `hy_topo`. Both routes call `check_hy_outlets(fix = FALSE)` (the type warning) and then the cycle check of `check_hy_graph` (its steps 4 to 8; R internal `check_cycles_internal()`), which is strongly connected components (D-8); the sort stops with `network_cycle` when any component is larger than one or any row has `toid == id`. The `hy_flownetwork` route runs the check as the `hy_topo` route does (D3-41).
3. Starts (I-4): with `outlets` missing, every distinct `id` whose `toid` is not an `id` in the table (`is_outlet`); the value of `toid` is not consulted. An `id` with any row whose `toid` is not an `id` is a start, even when its other rows name `id`s (D3-71). With `outlets` given, every distinct `id` equal to one of `outlets`; repeats and the order of `outlets` do not matter, and a start upstream of another start adds nothing. An `outlets` value that is not an `id` stops the sort with `outlet_not_in_network` before the walk (D3-51).
4. Build the CSR index in both directions (`make_index_ids_impl(mode = "both")`): each distinct `id` once; upstream neighbors of a flowline are the rows whose `toid` is that `id`.
5. Walk, the tie rule that binds. Set `ready` for each flowline to its number of distinct downstream flowlines, counting a `toid` that is not an `id` (D3-155). Take the starts one at a time; from each, depth-first with a stack: record the flowline as visited, then for each upstream neighbor decrement its `ready`, pushing it onto the stack when the decrement leaves it at zero (all its downstream flowlines are visited), and continue from the last pushed flowline. A flowline with two downstream flowlines (a divergence in the flownetwork pattern) is visited only after both. A start is visited when its turn comes; when a later start's walk reaches a start walked earlier, that start and its drainage are visited again and keep the later visit, so a start upstream of another start takes its place in the downstream start's walk (`sort_network.md` step 5). A walk visits its start and each flowline that drains to a flowline it visits once the walks so far, this one included, have visited that flowline's downstream flowlines as many times as it has downstream connections, a downstream flowline visited by two walks counting twice; `ready` carries this count from one walk to the next. Unless a walk visits another start, as with `outlets` naming one flowline upstream of another, no flowline is visited by two walks, so a flowline other than a start is visited only when every one of its downstream connections is visited by this walk or an earlier one, and a `toid` outside the table or a downstream flowline no walk reaches keeps it out (D3-155). When a walk does visit another start, it visits flowlines of that start's drainage a second time, and that second count can take in a flowline whose other downstream connection no walk visits (`sort_network.md` Edge cases, case `sort_network_branch_leaves_outer_basin`). Within one walk each flowline is visited once, after every one of its downstream flowlines that walk visits: both languages first find the walk's flowlines with `ready` as carried, then walk them with each count set to the flowline's downstream connections among them (`sort_network.md` step 5, case `sort_network_braids_nested_outlet`). The output order is the reverse of the visit order.
   - Siblings by identifier byte order and nothing else (D-4, D3-50). Upstream neighbors are pushed in ascending byte order and starts are taken in descending byte order, so in the output sibling subtrees appear in ascending byte order of the sibling's `id` and outlet networks in ascending byte order of the outlet's `id`. Byte order compares the identifier as its decimal string (I-1, D-1): `"10"` precedes `"9"`. Rows sharing an `id` (flownetwork pattern) are contiguous and ordered by `toid` byte order; rows equal in `id` and `toid` keep input order (D-3).
   - On a dendritic network the order is a post-order walk from each outlet, children in ascending byte order.
6. Rewrite the table in output order: keep rows whose `id` was visited; repeated-`id` rows travel together.
7. `topo_sort`: number the distinct `id` values of the output k down to 1 in output order, as integers; join back by `id`, so repeated-`id` rows share a value. An input `topo_sort` column is dropped before the join, so the computed column replaces it (D3-51).
8. R: `sort_network` drops geometry for the walk and joins it back by `id` (`get_hyg`, `put_hyg`); `classify_hy` re-stamps the `hy_topo` route.
9. Zero rows: with `outlets` missing, the result is zero rows with every input column and `topo_sort` typed (I-11, D3-46); no walk is run.

Sentinel (K-4): the dense per-node arrays (stack, visit order) use 0 for "none" in R's 1-based code and −1 in a Python kernel; CSR has none. Nothing depends on randomness or scheduling (D-15). D-7 holds in its un-sorted form: output order is contract.

## Postconditions

- Every output row is an input row with its input values; `topo_sort` is the only added column, and it replaces an input `topo_sort` (D3-51).
- `topo_sort` has no missing value and the vocabulary type `count`.
- With k distinct `id` values in the output, the `topo_sort` values are exactly the integers 1 to k, non-increasing in output row order, one value per `id`.
- For every output row whose `toid` is an `id` in the output, the row's `topo_sort` is greater than that flowline's, except above a divergence with one branch leaving the table (Edge cases).
- Rows sharing an `id` are contiguous.
- With `outlets` missing, the output holds every input row; a network with a cycle raises `network_cycle` on either route instead of returning part of the rows (D-8, D3-41).
- With `outlets` given, every value of `outlets` is an `id` (else `outlet_not_in_network`), every output `id` drains to one of `outlets` along `toid`, and a flowline is present only when every one of its downstream flowlines is present (the partial network the roxygen note describes), with two exceptions: a flowline given in `outlets` (in `sort_network.md` Edge cases, 9 diverging to 2 and 3 with `outlets` 9 and 1 returns 9 without 3), and, when one flowline given in `outlets` is upstream of another and the outer walk visits it again, a flowline above that one whose other downstream flowline no walk visits (`sort_network.md` step 5, case `sort_network_branch_leaves_outer_basin`).
- The last output row of a non-empty result is an outlet or one of `outlets` and has `topo_sort` 1.
- Zero-row input with `outlets` missing returns zero rows with `topo_sort` typed (I-11).
- D-4, D-7 un-sorted variant: for a row-permuted input the output is identical, row order included.
- D-4: sorting the output again returns the same row order and `topo_sort` values (idempotence).

## Complexity

The walk is O(n + m) time and space for n rows and m connections; building the index and rewriting the table in output order are O(n log n) with sorting (O(n + m) with hashing).

## Edge cases

- One flowline: returns the row with `topo_sort` 1.
- No connections (every row an outlet): returns every row with `topo_sort` k to 1, in ascending identifier byte order (S-6 all terminals).
- Zero rows: returns zero rows with every input column and `topo_sort` typed, R `integer` and Python `int32` (I-11, D3-46). R 1.3.0 stopped inside `sort_network` with an internal error. See Changes.
- `outlets` with a value that is no `id`: stops with `outlet_not_in_network`, in both languages and on zero-row input too (D3-51). R 1.3.0 stopped with an internal error when no value was an `id` and ignored the absent values otherwise.
- No outlet at all (every `toid` names an `id`): such a network has a cycle, so the cycle check stops first (`network_cycle`) on either route (D3-41). R 1.3.0 warned `no_outlet`; that warning is removed (D3-106).
- A cycle with an outlet beside it: stops (`network_cycle`) on either route (D-8, D3-41); case `add_topo_sort_loop2`. R 1.3.0 warned (`sort_missed_features`) and returned only the rows that drain to an outlet; on `loop2` as a flownetwork that was 50 of 839 rows. That warning is removed (D3-107).
- A divergence whose branches rejoin downstream (a braided reach, a loop in the channel pattern) is not a cycle: following `toid` downstream from any flowline never returns to it, so the check passes and the sort returns every row (D3-150). The diverging flowline sorts above both branches and the rejoining flowline below both. Case `add_topo_sort_loop` (`loop.gpkg` as a flownetwork, 97 of 98 divergences rejoining) returns 1425 rows.
- Divergence on node input: the conversion keeps main paths only, so a minor path below a divergence starts as a headwater and its `topo_sort` is not bound to be smaller than the value of the flowline above the divergence. Converting with `to_flownetwork()` first gives an order that holds across both branches of every divergence, as NHDPlus `Hydroseq` does.
- Tolerated with a warning, on the node route: a clipped network where the main path of a divergence lies outside the table and only the minor path (coded 2) is inside. `add_toids` connects the flowline above to the lone minor path and warns `divergence_minor_only_path`, naming those flowlines by `id` (D3-158; `algorithms/add_toids.md` Edge cases); the flowline above is then not an outlet, and the sort places it above the minor path. The conformance case `add_toids_divergence_minor_only` asserts the warning only.
- Tolerated with a warning, on the node route: at a split that passes the coding check, a main path coded 0 is read as the main path, and `add_toids` warns `divergence_zero_main_path`, naming it by `id` (D3-174). The conformance case `add_toids_divergence_zero_main` asserts the warning only.
- `outlets` with a divergence in a flownetwork: a flowline above a divergence is left out when one of its branches leaves the requested basin, even when its main path drains to the outlet (the roxygen note). In `return_divergence` as a flownetwork with `outlets = 3`, flowline 1's main path 1 → 2 → 3 reaches outlet 3, but its minor path 6 does not; ids 2 and 3 return and 1 is left out (case `add_topo_sort_flownetwork_partial`). A branch leaving the requested basin keeps the flowline out unless `outlets` also names a flowline between it and the outlet and the outlet's walk visits that flowline again (step 5; `sort_network.md` Edge cases, case `sort_network_branch_leaves_outer_basin`).
- A divergence with one branch leaving the table and one inside it: a distributary that reaches the coast or crosses a processing-unit boundary while its other branch stays in the basin, common on NHDPlusV2 coastal distributaries, processing-unit boundaries, and clipped extracts. The diverging flowline is a start (step 3), and the outside connection counts toward its `ready` count and is never visited, so the basin outlet's walk never pushes it (step 5, D3-155). Its block, with the drainage above it, then sorts below its in-network downstream flowline, with smaller `topo_sort`, when its `id` sorts after the `id` of the outlet whose walk reaches that downstream flowline in identifier byte order: starts are walked in descending byte order and the output reverses the walk. On `sort_divergence_leaves_relabelled.gpkg` (5 diverges to 3 inside and to 9 outside) the output is 3, 1, 4, 5, 5, and both rows of 5 get `topo_sort` 1 below 3; on `sort_divergence_leaves.gpkg` (the same network with 5 labelled 2) "2" sorts before "3" and the block of 2 lands above 3. This is captured behavior (D3-71, D3-155; `algorithms/sort_network.md` Edge cases); a downstream accumulation in output order can reach the in-network flowline before the drainage above is added.
- Duplicated row (one `id` with the same `toid` twice): S-6 lists this fixture as raising, and R and Python stop at ingest (`id_toid_pair_repeated`, D3-57, ROADMAP §4 S-6 row); case `add_topo_sort_duplicated_edge` asserts the error, beside `hy_duplicated_edge_pair_repeated` and `hy_sort_network_dups_pair_repeated` under `hy`. See Changes.
- Input already carrying `topo_sort` (NHDPlus `Hydroseq`, 3DHP `hydrosequence`): both languages replace the column with the computed one under the input's name (D3-51, D3-73, add_topo_sort H-04); cases `add_topo_sort_new_hope`, `add_topo_sort_nhdplushr`, `add_topo_sort_new_hope_3dhp`, `add_topo_sort_coastal`. The 3DHP `dnhydrosequence` column, a `dn_topo_sort` alias, passes through unchanged and is not recomputed (D3-184).
- Missing weight, zero-length line, empty name: not applicable; those columns pass through.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no `toid` and no `fromnode`/`tonode` | `needs_topo` |
| node conversion without `divergence` | `divergence_required` |
| node conversion with `divergence` missing on some rows (through `add_toids`) | `divergence_missing` |
| node conversion with a divergence coded without one main path (through `add_toids`) | `divergence_coding_invalid` |
| node conversion with a split whose main path is coded 0 (warning, through `add_toids`; key drafted, D3-180) | `divergence_zero_main_path` |
| node conversion with a lone downstream flowline coded 2 (warning, through `add_toids`; key drafted, D3-180) | `divergence_minor_only_path` |
| cycle, either route | `network_cycle` |
| outlet not an `id` | `outlet_not_in_network` |
| `id` and `toid` types differ (warning, R only) | `id_toid_type_mismatch` |
| sort runaway (guard; no probe reaches it) | `sort_runaway` |

`remedies.json` lists `add_topo_sort` in `raised_by` for `divergence_required`, `divergence_missing`, and `divergence_coding_invalid`, but not for `divergence_zero_main_path` and `divergence_minor_only_path`, which the node conversion also reaches here. `sort_missed_features` was removed at the M6c run 3 read; `no_outlet` still lists `add_topo_sort` in `raised_by`, though the sort no longer raises it (D3-106).

## References

- R source: `R/sort_network.R` (`add_topo_sort` and methods, `sort_network` methods, `sort_network_impl`), `R/make_index_ids.R` (`make_index_ids_impl`), `R/check_hy_graph.R` (`check_hy_graph`, `check_hy_outlets`), `R/hy_classes.R` (`hy_as_dataframe`, `hy_classify_and_redispatch`, `hy_node_to_topo`, `hy_dispatch_error`, `hy_guidance_topo`), `R/utils.R` (`is_outlet`, `get_hyg`, `put_hyg`).
- Tests: `tests/testthat/test_sort_network.R` ("get_sorted", "add_topo_sort deals with diversions"), `tests/testthat/test_hy_classes.R`.
- Descriptions: `algorithms/add_toids.md` (the node conversion), `algorithms/hy_capabilities.md` (the code-table row).
- Vocabulary: `inst/extdata/hy_vocab.json`, `topo_sort` aliases `hydroseq` (NHDPlus) and `hydrosequence` (3DHP); `dn_topo_sort` aliases `dnhydroseq` and `dnhydrosequence`; `up_topo_sort` aliases `uphydroseq` and `uphydrosequence`.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `Hydroseq`, the hydrologic sequence number, smaller downstream.
- Kahn, A.B., 1962, Topological sorting of large networks: Communications of the ACM, v. 5, no. 11, p. 558–562 (the `ready` count is the in-degree rule).
- SPEC I-1, I-2, I-4, I-5, I-9, I-11, D-1, D-3, D-4, D-7, D-8, D-14, D-15, K-1 to K-5, A-3, A-9, A-10, A-12, A-16, S-6, S-7.

## Worked example

Fixture `fixtures/add_topo_sort_worked_example.gpkg`, aspatial, six rows, `id` and `toid` INTEGER:

| id | toid |
| --- | --- |
| 10 | 2 |
| 9 | 2 |
| 2 | 3 |
| 3 | 0 |
| 5 | 3 |
| 7 | 0 |

Outlets 3 and 7; 10 and 9 flow to 2; 2 and 5 flow to 3. `add_topo_sort(x)` returns (`id`, `topo_sort`) = (10, 6), (9, 5), (2, 4), (5, 3), (3, 2), (7, 1) for this input and for any permutation of its rows (D-4): `"10"` precedes `"9"`, `"2"` precedes `"5"`, and outlet `"3"` precedes `"7"`. R 1.3.0 returned (7, 6), (10, 5), (9, 4), (2, 3), (5, 2), (3, 1): outlet 7, last in input, came first, and siblings kept input order. `add_topo_sort(x, outlets = 3)` returns (10, 5), (9, 4), (2, 3), (5, 2), (3, 1), as R 1.3.0 did; `add_topo_sort(x, outlets = 99)` stops with `outlet_not_in_network`.
