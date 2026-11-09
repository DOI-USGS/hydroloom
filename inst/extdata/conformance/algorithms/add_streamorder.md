---
requires:
  pattern: [hy_topo, hy_node, hy_flownetwork]
  columns: []
  via: {}
---

# add_streamorder

## Signature

R: `add_streamorder(x, status = TRUE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `status` | logical (R only) | `TRUE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_streamorder(network)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9). R's `status` prints nothing in the R body, so Python has no such argument (RULES B-5). SPEC A-16 has no row for the function, a phase-2 one.

Return: one row per input row, every input column carried, with these columns written:

| column | type | when |
| --- | --- | --- |
| `stream_order` | count (vocabulary type `count`): R `integer`, Python `int32`; never missing, at least 1 (I-9) | always |
| `stream_calculator` | count: R `integer`, Python `int32`; never missing, 0 on a minor path and the flowlines that take their order from it alone, otherwise equal to `stream_order` (I-9) | always |

Input `stream_order` and `stream_calculator` columns (NHDPlus `StreamOrde` and `StreamCalc`, 3DHP `streamorder` and `streamcalculator`) are replaced by the computed ones; their values are not read (RULES B-4). On the `data.frame` route both languages return the input's column names, so the computed order of `new_hope` is returned as `StreamOrde` and `StreamCalc`. Column position is not contract (D-14): R places the two columns last; Python keeps the input columns in input order, a replaced column in its place, and appends a column the input lacks. An `hy` input returns its `hy` class in R (`hy_topo`, `hy_node`, or `hy_flownetwork` as `classify_hy` stamps the result); a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order binds: both languages return the rows in input row order (D-14; cases compare under `order: exact`). A flownetwork input returns every one of its rows, each carrying the values of its flowline (`id`).

No kernel is named (K-6). The walk is a language-local kernel below the boundary (K-1); its shape is the author's.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). What runs, on one body:

- `hy_topo` and `hy_leveled` (`id` unique with `toid`): the connections are the `toid` of each row, unless the table carries `fromnode`/`tonode` (RULES B-1: a function that walks node columns reads them wherever the table carries them). A `hy_topo` or `hy_flownetwork` that carries `fromnode` and `tonode` is read through its nodes, as a `hy_node` is, and its `toid` is not read; it is returned unchanged.
- `hy_flownetwork` (`id` repeated with `toid`, I-6): the connections are every row's (`id`, `toid`) pair.
- `hy_node` (`fromnode`/`tonode`, no `toid`): the connections are every downstream connection the nodes give, the pairs `add_toids()` returns with `return_dendritic = FALSE` (in Python, the edge list `to_flownetwork` builds from the nodes): a flowline connects to every flowline whose `fromnode` is its `tonode`. Nothing is printed and no warning is given. The result is one row per input row, not per connection; the input's node columns come back unchanged and no `toid` is added.

A split is a flowline with two or more downstream connections; the flowlines in the table that those connections reach leave the split. `divergence` is read wherever the table carries it, on every representation: `divergence` 2 marks a minor path, and 0 and 1 mark a flowline that is not one. A missing value is read only on a flowline that leaves a split, where it stops; on any other flowline it is read as not a minor path (RULES B-1: the stop is raised only where the documented output cannot be formed). What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- A table read through its nodes whose rows give one `id` more than one (`fromnode`, `tonode`) pair (possible only where `id` repeats): stop with `node_id_repeated`, since a flowline has one pair of ends (RULES B-2). R raises it from its node class as `hydroloom_representation_error`; Python raises `RepresentationError`.
- Connections with a split and no `divergence` column: stop with `stream_order_divergence_required`. Python raises `HydroloomError`.
- A flowline whose rows give it more than one `divergence` value (possible only where `id` repeats): stop with `flownetwork_attribute_inconsistent`, listing the flowlines by `id`. A missing value counts as a value, so a flowline with 0 on one row and a missing value on another stops. Python raises `HydroloomError`.
- A `divergence` value that is not missing and not 0, 1, or 2, on any flowline: stop with `divergence_value_invalid`, listing the flowlines by `id`, each once, in the order of its first row in the input (RULES B-2: a coding with no physical reading is refused). Python raises `HydroloomError`.
- A missing value (R `NA` or `NaN`, Python `NaN` or `None`) in `divergence` on a flowline that leaves a split: stop with `stream_order_divergence_missing`, listing those flowlines by `id`, each once, in the order of its first row in the input. A missing value on a flowline that leaves no split, a headwater or any flowline of a dendritic table included, does not stop. Python raises `HydroloomError`.
- A split at which the flowlines in the table that leave it do not hold exactly one main path (`divergence` other than 2): stop with `divergence_coding_invalid`, listing the flowlines that leave each such split by `id`, each once, in connection order: on a flownetwork read through `toid`, the order of its rows; on a table read through its nodes, by the first input row of the flowline above, then by the input row of the flowline that leaves it (RULES B-1 and B-2, as `add_levelpaths` stops on a flownetwork). A connection leaves the table where its `toid` is not an `id` in the table, the outlet value and a missing `toid` included; it names no flowline in the table and is not listed (RULES B-2). Where no flowline inside the table is the main path and one or more connections leave the table, there is no stop: a single leaving connection is the main path, and of two or more the table cannot say which, so each is minor. One main path inside with any number of connections leaving is valid, the leaving ones minor (RULES B-1, a connection to a flowline outside the table). Python raises `HydroloomError`.
- A cycle: stop with `network_cycle`, from the sort (Algorithm step 3; `sort_network.md`).

A dendritic table (`id` unique with no node columns, or a node table with no split) needs no `divergence`. Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: adds a strahler stream order. If more than one upstream flowline has an order equal to the maximum upstream order then the downstream flowline is assigned the maximum upstream order plus one. Otherwise it is assigned the maximum upstream order. To match the NHDPlus algorithm, non-dendritic network connectivity must be included. All secondary paths will have the `stream_order` of upstream primary paths and a `stream_calculator` value of 0. Secondary paths have no affect on the order of downstream paths.

Stream order is the Strahler order (Strahler 1957) with a divergence clause, the rule Algorithm step 6 binds: a headwater, a flowline with nothing upstream, has order 1; where two or more main-path flowlines (stream calculator above 0) of the highest order among the main-path flowlines upstream meet, the order below is one more, whatever minor-path flowlines join at the same junction; otherwise the flowline takes the highest order upstream. A minor path, the flowline coded `divergence` 2 where a river splits, takes the order of the flowline above it, so a canal or braid leaving a fourth-order river is fourth order. Stream calculator (NHDPlus `StreamCalc`) is the order counted along the main network only: 0 on a minor path and carried down it, equal to `stream_order` elsewhere. Where flowlines meet and some of them have stream calculator 0, those contribute nothing: the flowline below takes the highest order among those with stream calculator above 0, and one more where two or more of them hold it (`add_streamorder_minor_tie`, where 8 is 3). So a minor path that returns to its river does not raise the order there, and a first-order tributary that joins a minor path gives the flowline below the junction order 1 and stream calculator 1, since the minor path does not count. Where every flowline above is on a minor path, the flowline below takes their highest order and stream calculator 0. This is the NHDPlus rule: a minor path's order cannot increase until it joins a flowline with `StreamCalc` above 0, and `StreamCalc` is the Strahler order of the major path (User Guide Appendix A step 10; E2NHDPlusV2; References).

These values are NHDPlus `StreamOrde` and `StreamCalc` only where the table holds every flowline upstream of each flowline, every connection at each split, and NHDPlus's `divergence`. On a subset clipped below a headwater, the clipped flowlines become headwaters of order 1 and every order below them can drop. On a node table, a flownetwork, or a dendritic table with no splits that meets those conditions they are; on `new_hope`, read as a node table, all 746 flowlines take NHDPlus `StreamOrde` and `StreamCalc`. A `toid` table built with `add_toids()`'s default and stripped of its node columns keeps only the main path at each split, so the minor path has no flowline above it in the table: it is a headwater of order 1, with stream calculator 0 when the table carries `divergence`, and on `new_hope` 171 of 746 orders then differ from NHDPlus. Where the table keeps `fromnode` and `tonode`, as `add_toids()` returns them, the nodes are read and the values are NHDPlus's (Preconditions). The order is a property of the table given.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names. `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_topo` and `hy_flownetwork`: the connections are the `id`/`toid` rows, or, where the table carries `fromnode` and `tonode`, the connections of its nodes as for `hy_node`, built from one row per distinct (`id`, `fromnode`, `tonode`); an `id` with more than one such row stops before the checks of step 2 (Preconditions). `hy_node`: the connections are every flowline pair whose upstream `tonode` equals the downstream `fromnode` (R `add_toids(x, return_dendritic = FALSE)` on the `id`, `fromnode`, and `tonode` columns; `divergence` is read from the input rows). Python: `as_hy`, then `_route` with one native body for `hy_topo` (a `hy_leveled` frame takes it, A-3), `hy_flownetwork`, and `hy_node`, and the `needs_topo` stop for `hy`.
2. Checks, on the connections (Preconditions): `stream_order_divergence_required`, then `flownetwork_attribute_inconsistent`, then `divergence_value_invalid`, then `stream_order_divergence_missing`, then `divergence_coding_invalid`. Each flowline's `divergence` is the one value its rows carry. Zero rows: return the input with both columns added, typed `integer` / `int32`, no rows (I-11).
3. Sort (D-4): put the flowlines in `sort_network()` order on the connections, so each flowline is visited after every flowline upstream of it. A missing `toid` is filled with the outlet value first (I-5). The sort stops on a cycle (`network_cycle`). Any order that visits a flowline after all its upstream flowlines gives the same values.
4. Upstream flowlines: the flowlines with a connection whose `toid` is this flowline. A `toid` that is not an `id` in the table is terminal (I-4): its flowline is an outlet, and the `toid` value is not read. There is no sentinel in the output.
5. Start every flowline at order 1 and stream calculator 1, and every flowline coded `divergence` 2 at stream calculator 0. A missing `divergence` that step 2 let through (on a flowline that leaves no split) is not 2.
6. For each flowline in sort order with at least one upstream flowline, read the upstream orders `o` and stream calculators `c`:
   - If some but not all `c` are 0, drop from `o` the orders whose `c` is 0. Let `m` be the largest remaining order.
   - If the flowline's own stream calculator is 0 (it is coded 2): order `m`, stream calculator stays 0.
   - Else, if not every `c` is 0 and two or more `o` equal `m`: order `m + 1`, stream calculator `m + 1`.
   - Else, if not every `c` is 0: order `m`, stream calculator `m`.
   - Else (every upstream flowline has stream calculator 0): order `m`, stream calculator 0.
7. Write `stream_order` and `stream_calculator` on each input row from its flowline (`id`), replacing input columns, and return the rows in input row order (D-14) with every input column.

Tie rules, binding: the equality in step 6 is exact integer comparison; ties need no identifier order, since every flowline that ties contributes the same value. An increment needs two or more of the orders left after the first branch equal to `m`, so the orders of upstream flowlines with stream calculator 0 never count toward it, and where a minor path meets two main paths of the top order the order rises (`add_streamorder_minor_tie`, where 8 is 3; Definition). Where every upstream stream calculator is 0 there is no increment. Binding: the four branches of step 6 and their order, the start values of step 5, the outlet rule of step 4, the connections of step 1 for each representation, and the row order of step 7. Step order otherwise does not bind beyond what the Preconditions state. Nothing depends on randomness or scheduling (D-15). No CSR index is required; R builds one with `make_index_ids(mode = "both")`.

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried. Rows with one `id` carry the same `stream_order` and `stream_calculator`.
- `stream_order` is at least 1 on every row; `stream_calculator` is 0 or equal to `stream_order` on every row.
- A flowline with no upstream flowline has `stream_order` 1, and `stream_calculator` 0 when it is coded `divergence` 2 and 1 otherwise.
- A flowline coded `divergence` 2 has `stream_calculator` 0.
- On a table with no `divergence` column, `stream_calculator` equals `stream_order` on every row, and the values are the Strahler order of the connections.
- Where at least one upstream flowline has `stream_calculator` above 0, `stream_order` of a flowline is at least the largest `stream_order` among the upstream flowlines with `stream_calculator` above 0 and at most one more than it, and an upstream flowline with `stream_calculator` 0 does not bound it (`new_hope` 8893794); where every upstream flowline has `stream_calculator` 0, it is the largest upstream `stream_order` and `stream_calculator` is 0.
- An input `stream_order` or `stream_calculator` column is replaced; its values are not read.
- D-7: for a row-permuted input, every flowline's `stream_order` and `stream_calculator` are equal.
- Zero-row input returns zero rows, with both columns present and typed `integer` / `int32` (I-11).

## Complexity

O(n + m) time and O(n + m) space for n flowlines and m connections beyond the sort, which is O(n + m) (`sort_network.md`); each flowline reads each of its upstream flowlines once.

## Edge cases

- One flowline: order 1, stream calculator 1 (`add_streamorder_single_flowline`, S-6). Its node columns are read; it has no split.
- No connections (every `toid` terminal): every flowline order 1 (`add_streamorder_all_terminals`, S-6).
- A dendritic network (`add_streamorder_worked_example`): 3 and 9 rise where equal orders meet, 5 does not where orders 2 and 1 meet. The same rows reversed give the same values in the reversed order (`add_streamorder_worked_example_shuffled`, D-7).
- A flowline whose `toid` names a flowline outside the table (999) is an outlet (`add_streamorder_terminal_outside`, I-4).
- A node table with splits (`add_streamorder_divergence`): minor 5 keeps order 2 with stream calculator 0, and where it rejoins main 4 at 6 the order stays 2; minor 8 keeps order 2, and 10, below 8 and headwater 9, is order 1. R 1.3.0 converted a node table with `add_toids()`, which kept only the main path, and returned order 1 on 5 and 8 (RULES B-3).
- The same network as a flownetwork (`add_streamorder_flownetwork`): the same values, on every row, two rows each for 3 and 6.
- The same network through `add_toids()`'s default with the node columns dropped (`add_streamorder_dendritic_minor`): minor 5 and 8 are headwaters, order 1 and stream calculator 0; 6 is order 2 and 10 order 1. The order is that of the table given (Definition).
- The same `toid` table with `fromnode` and `tonode` kept, as `add_toids()` returns it (`add_streamorder_topo_nodes`): a `hy_topo` read through its nodes, with the values of `add_streamorder_divergence` and the input `toid` returned unchanged (RULES B-1).
- A minor path meeting two main paths of the top order (`add_streamorder_minor_tie`): 4 and 9, both order 2, meet minor 5 (order 2, stream calculator 0) above 8, and 8 is order 3 with stream calculator 3: minor 5 contributes nothing and the two main paths tie (Definition). R 1.3.0 gave 2, since any upstream stream calculator 0 blocked the increment (RULES B-1).
- New Hope, a node table (`add_streamorder_new_hope`): `StreamOrde` and `StreamCalc` replaced, each equal to the NHDPlus value on all 746 flowlines. Flowline 8893794 lies below a fourth-order minor path and a first-order tributary and is order 1.
- An input `stream_order` or `stream_calculator` (`add_streamorder_existing_order`, every value 9): replaced by the computed values. R 1.3.0 stopped on `stream_order` and returned `stream_calculator.x` and `.y` (RULES B-4, B-3).
- A flownetwork without `divergence`: stop (`add_streamorder_flownetwork_no_divergence`, `stream_order_divergence_required`). R 1.3.0 returned orders that a returning minor path raised.
- Missing `divergence` on a flowline that leaves a split: stop (`add_streamorder_missing_divergence`: missing on 5 and on headwater 9, and only 5, which leaves the split at node 40, is named; `stream_order_divergence_missing`). R 1.3.0 read a missing value as not a minor path (RULES B-1). A missing value on a flowline that leaves no split is read as not a minor path, as R 1.3.0 read it.
- A flowline whose rows disagree in `divergence`: stop (`add_streamorder_divergence_inconsistent`: 3, `flownetwork_attribute_inconsistent`; RULES B-2).
- A `divergence` value other than 0, 1, 2, or missing: stop (`add_streamorder_divergence_value_invalid`: 3 on 8, `divergence_value_invalid`; RULES B-2). R 1.3.0 read it as not a minor path, without a warning.
- A split with no main path or more than one among the flowlines that leave it (`add_streamorder_divergence_coding_invalid`: 4 coded 1 and 5 coded 0 leave node 40): stop with `divergence_coding_invalid`, as `add_levelpaths` does on a flownetwork (RULES B-1, B-2). R 1.3.0, given the same network as a flownetwork, counted both as main paths, so the braid raised the order where it rejoined. Where every flowline that leaves a split inside the table is coded 2 and one or more connections leave the table, there is no stop (RULES B-1): one connection out is the main path (`add_streamorder_outside_main`, where minor 2 is order 1 with stream calculator 0), and two with none inside are each minor (`add_streamorder_outside_two`).
- A flownetwork carrying `fromnode` and `tonode` whose rows give one `id` two pairs of ends: stop (`add_streamorder_node_pairs_differ`: 3 with `tonode` 40 and 41, `node_id_repeated`; RULES B-2).
- A node table with a missing node (`add_streamorder_node_missing`): 2 has no `tonode` and reaches nothing, 3 has no `fromnode` and nothing reaches it; 1 and 3 reach 2, which is order 2.
- A cycle: stop with `network_cycle`, from the sort. No case of its own; `sort_network.md` holds them.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero rows: zero rows, typed (`add_streamorder_zero_rows`, I-11).
- Zero-length line, missing weight, empty name: not read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline, from toid or from fromnode/tonode, and the network has neither: it holds identifiers and no downstream connections. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| a flowline's rows give it more than one (`fromnode`, `tonode`) pair | A flowline has one pair of ends, and its rows give it two or more. | the flowlines whose rows give more than one pair of fromnode and tonode, by `id` | Give every row of each flowline the same fromnode and tonode, from the source data, then call again. | `node_id_repeated` |
| splits and no `divergence` column | Where a flowline splits, a minor channel keeps the order of the flowline above it and does not raise the order where it rejoins the main channel, so the function must know which downstream flowline is the minor channel. | all | Compute divergence with add_divergence(), given the coastal and inland outlets, then call again. | `stream_order_divergence_required` |
| a flowline's rows disagree in `divergence` | divergence describes the flowline, not the connection, and its rows give it more than one value. | the flowlines whose rows disagree in divergence, by `id` | Give every row of each listed id the same divergence, from the source data, then call again. | `flownetwork_attribute_inconsistent` |
| a `divergence` value other than 0, 1, 2 | No other value has a physical reading, and reading it as the main channel would let a mis-coded minor channel raise the stream order where it rejoins. | the flowlines with such a value, by `id` | Recompute divergence with add_divergence(), given the coastal and inland outlets, or, to keep the source coding, give the listed rows their value from the source data; then call again. | `divergence_value_invalid` |
| a missing `divergence` value on a flowline that leaves a split | The function cannot tell whether the flowline is the main channel or a minor channel. | the flowlines leaving a split with no `divergence` value, by `id` | Compute divergence with add_divergence(), given the coastal and inland outlets, then call again. | `stream_order_divergence_missing` |
| a split with no main channel or more than one | Exactly one flowline leaving a split is the main channel (divergence other than 2). | the flowlines leaving each such split, by `id` | add_divergence(), given the coastal and inland outlets, to recompute divergence; to keep the source coding instead, give the listed rows their value from the source data. | `divergence_coding_invalid` |
| cycle | Some flowlines drain back into themselves: following their downstream connections (toid, or tonode to fromnode on a node table) from one of them returns to it. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |

`stream_order_divergence_required`, `stream_order_divergence_missing`, `divergence_value_invalid`, and `node_id_repeated` were drafted for these stops (agent-drafted, their text read and accepted 2026-11-09; BACKLOG M6); `divergence_required` and `divergence_missing` are not reused, since their text speaks of keeping only the main path, and no key other functions raise covers a `divergence` value outside 0, 1, 2. `needs_topo`, `flownetwork_attribute_inconsistent`, and `divergence_coding_invalid` gain `add_streamorder` in `raised_by`; after the M6c run 3 read, the `flownetwork_attribute_inconsistent` text speaks of levelpath only for `to_flownetwork()`, and the `divergence_coding_invalid` text lists the downstream flowlines by `id`. The `needs_topo` text advises add_toids(), which a node table does not need here, since the function reads one. `network_cycle` is raised by the sort the function calls (`sort_network.md`).

## References

- Strahler, A.N., 1957, Quantitative analysis of watershed geomorphology: Transactions, American Geophysical Union, v. 38, no. 6, p. 913–920.
- NHDPlus Version 2 User Guide (McKay and others, 2012), by section and attribute name: PlusFlowlineVAA `StreamOrde` (modified Strahler stream order) and `StreamCalc` (stream calculator, 0 on minor paths of a divergence); Example 5, Stream Order; Appendix A step 10, StreamOrder/StreamCalc, where a minor path's order "cannot increase until the flowline is combined with another flowline having a StreamCalc value greater than 0" and a minor path rejoining the main path leaves the main path's order unchanged; EROM velocities, "Guidelines and Caveats for Using the Velocities and Computing Time-of-Travel", caveat 2, which takes the flowlines where `StreamOrde` equals `StreamCalc` as the dendritic part of the network ("use the dendrite part of the network by using flowlines where the VAA.StreamOrde = VAA.StreamCalc"). This is the source of the step 6 rule (Definition).
- E2NHDPlusV2 (Schwarz, G.E., 2019, E2NHDPlusV2_us: Database of ancillary hydrologic attributes and modified routing for NHDPlus Version 2.1 flowlines: U.S. Geological Survey data release, doi:10.5066/P986KZEM): `StreamCalc` defined as "Major path Strahler stream order, Coast = 0", so the main-path inflows at a junction are ordered by Strahler whatever minor paths join there.
- NHDPlus High Resolution User's Guide (Moore and others, 2019, USGS Open-File Report 2019–1096), cited in `vignettes/articles/advanced_network.Rmd` for the value-added attributes, by its `StreamOrde` and `StreamCalc` attribute entries.
- 3DHP flowline `streamorder` and `streamcalculator`, aliased in the vocabulary (ROADMAP §4, D3-205). Citation needed: the 3DHP specification page.
- R source: `R/add_streamorder-level.R` (`add_streamorder` and methods, `stream_order_values`), `R/add_toids.R` (the connections of a node table), `R/sort_network.R`, `R/make_index_ids.R`, `R/hy_classes.R` (`hy_classify_and_redispatch`, `hy_requires`).
- Tests: `tests/testthat/test_streamorder-level.R` (walker.gpkg, `network.rds`, and `new_hope` against NHDPlus `StreamOrde` and `StreamCalc`; COMID 8893794 below a fourth-order minor path).
- Descriptions: `algorithms/sort_network.md` (the order and the cycle stop), `algorithms/add_toids.md` (`return_dendritic`), `algorithms/to_flownetwork.md` (the edge list of a node table, `flownetwork_attribute_inconsistent`), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC I-4, I-5, I-6, I-9, I-11, K-1, K-6, D-4, D-7, D-14, D-15, S-6, A-3, A-4, A-9, A-10; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/add_streamorder_worked_example.gpkg`, aspatial, INTEGER `id` and `toid`, rows in this order, with the values returned:

| id | toid | stream_order | stream_calculator |
| --- | --- | --- | --- |
| 1 | 3 | 1 | 1 |
| 2 | 3 | 1 | 1 |
| 3 | 5 | 2 | 2 |
| 4 | 5 | 1 | 1 |
| 5 | 9 | 2 | 2 |
| 6 | 8 | 1 | 1 |
| 7 | 8 | 1 | 1 |
| 8 | 9 | 2 | 2 |
| 9 | 0 | 3 | 3 |

`add_streamorder(x)`. 1, 2, 4, 6, and 7 are headwaters: 1. 1 and 2 meet at 3, two of order 1: 2. 3 (2) and 4 (1) meet at 5: one flowline of the top order, so 2. 6 and 7 meet at 8: 2. 5 and 8, both 2, meet at 9: 3. With no `divergence`, stream calculator equals order.

Fixture `fixtures/add_streamorder_divergence.gpkg`, a node table: 1 and 2 meet above 3, which splits into main 4 (`divergence` 1) and minor 5 (2), rejoining above 6; 6 splits into main 7 and minor 8; headwater 9 joins 8 above 10; 7 and 10 meet above outlet 11. Order: 1, 1, 2, 2, 2, 2, 2, 2, 1, 1, 2; stream calculator: 1, 1, 2, 2, 0, 2, 2, 0, 1, 1, 2. At 6 only 4 counts (5 has stream calculator 0), so the order stays 2; at 10 only 9 counts, so the order is 1.

## Changes

- 2026-11-06, suite 0.1.0, M6b run 2 unit 4: first description. R changes that land with it, with NEWS:
  - RULES B-1 and B-3 (an accident: the roxygen and its `new_hope` example say non-dendritic connectivity must be included, and the body's `add_toids_internal()` built it, but the `hy_node` method converted with `add_toids()`'s dendritic default first): a node table is read with every downstream connection, so minor paths take the order above them; on `new_hope` 171 of 746 orders were wrong and none is now. No conversion message. The code-table row and `requires` take `hy_node` as a native pattern with no via (A-4, BACKLOG M6 code-table row, D3-70).
  - RULES B-4 ("a function that recomputes a term replaces the column"): input `stream_order` and `stream_calculator` are replaced, where R 1.3.0 stopped on `stream_order` and suffixed `stream_calculator`; the stop had no key and none is drafted.
  - RULES B-1 and B-3 (the body's check that a non-dendritic table carries `divergence` never ran, `if (!exists("net"))` after `net` was assigned): connections with a split and no `divergence` stop with `stream_order_divergence_required`, agent-drafted.
  - RULES B-1: a missing `divergence` value stops with `stream_order_divergence_missing`, agent-drafted, where it was read as not a minor path; RULES B-2: a flowline whose rows disagree in `divergence` stops with `flownetwork_attribute_inconsistent`, where the lookup misaligned the stream calculators.
  - SPEC I-9: both columns `integer`, where R 1.3.0 returned `double`.
  - ROADMAP §4 (D3-205): 3DHP `streamorder` and `streamcalculator` become `3dhp` aliases of `stream_order` and `stream_calculator`, since the function replaces those columns.
  - Captured, not changed: the step 6 rule that a minor path upstream blocks an increment even where two main paths of the top order meet (`add_streamorder_minor_tie`); rows in input order (D-14), which R already kept; R's `status` argument, which prints nothing.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 4 fix round (hydro H-01 to H-07, style S-01, S-03 to S-05):
  - H-01, RULES B-3: the step 6 rule is kept, and the Definition now states it; whether NHDPlus agrees is unconfirmed, with Pierson and others (2008) named (H-02). H-04: the NHDPlus equality is bounded to a table that holds every flowline upstream.
  - H-03, S-03, RULES B-1 (node columns are read wherever the table carries them): a `hy_topo` or `hy_flownetwork` carrying `fromnode`/`tonode` is read through its nodes (`add_streamorder_topo_nodes`).
  - S-05, RULES B-1: a missing `divergence` stops only on a flowline that leaves a split (`add_streamorder_missing_divergence` names 5, not 9).
  - H-06, RULES B-2: a `divergence` value outside 0, 1, 2 stops with `divergence_value_invalid`, agent-drafted (`add_streamorder_divergence_value_invalid`).
  - H-07, RULES B-1 and B-2, as `add_levelpaths`: a split with no main path or more than one stops with `divergence_coding_invalid` (`add_streamorder_divergence_coding_invalid`).
  - H-05, S-04, RULES B-3: the user-visible changes are named in ROADMAP §4 rows (M6).
- 2026-11-06, suite 0.1.0, M6b run 2 unit 5 follow-up (implementer findings 1 to 5, P-4), stating R's behavior with no R or expectation change: the Postcondition bound is over upstream flowlines with stream calculator above 0 (finding 1); a connection out of the table, outlet value and missing `toid` included, is never listed, and two or more with no main path inside do not stop (findings 2 and 3, RULES B-1, B-2); a missing `divergence` counts as a value in the consistency check (finding 4); a table read through its nodes that gives one `id` two pairs of ends stops, with no key yet (finding 5, RULES B-2).
- 2026-11-06, suite 0.1.0, M6b run 2 unit 5 fix round (spec SP-02, style ST-01, SPEC S-7; follow-up finding 5, A-10), no expectation layer changed: three cases pin values the Python tests held inline, `add_streamorder_outside_main` and `add_streamorder_outside_two` (a connection out of the table, RULES B-1) and `add_streamorder_node_missing` (a node table with a missing node); the stop on an `id` with two pairs of ends takes the agent-drafted key `node_id_repeated`, whose text is R's node-class text unchanged, with the raise case `add_streamorder_node_pairs_differ` (P-4, for the M6 read).
- 2026-11-07, suite 0.1.0, M6b run 3 unit 2 (REVIEW_11062026-M6b-run2 item 1, RULES B-1, P-1): two or more main-path flowlines of the top order meeting increment the order whatever flowlines with stream calculator 0 join beside them, in place of any upstream stream calculator 0 blocking the increment (binding: Algorithm step 6 third branch, "no `c` is 0" becomes "not every `c` is 0", and the tie rules). R changes with NEWS; `add_streamorder_minor_tie` regenerated, 8 at order 3 and stream calculator 3, no other layer changed. Definition and Edge cases state the increment and drop the unconfirmed sentences; References take the User Guide pages and the E2NHDPlusV2 `StreamCalc` definition and drop Pierson and others (2008), which the User Guide replaces as the source and a search could not confirm.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed): References cite the NHDPlusV2 User Guide by section and attribute name (PlusFlowlineVAA, Example 5, Appendix A step 10), with no page, and the NHDPlus HR User's Guide by its `StreamOrde` and `StreamCalc` attribute entries, in place of the citation needed. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 5 unit 1 (REVIEW_11072026-M6b-run4 Citations needed): References cite the EROM velocity section, "Guidelines and Caveats for Using the Velocities and Computing Time-of-Travel", caveat 2, for `StreamOrde` equal to `StreamCalc` as the dendritic part of the network, in place of the uncited check on main paths. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
