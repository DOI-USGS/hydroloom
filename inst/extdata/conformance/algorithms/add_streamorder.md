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

- `hy_topo` and `hy_leveled` (`id` unique with `toid`): the connections are the `toid` of each row. A table that carries `fromnode`/`tonode` beside `toid` is `hy_topo` and is read through `toid`; its node columns are not read.
- `hy_flownetwork` (`id` repeated with `toid`, I-6): the connections are every row's (`id`, `toid`) pair.
- `hy_node` (`fromnode`/`tonode`, no `toid`): the connections are every downstream connection the nodes give, the pairs `add_toids()` returns with `return_dendritic = FALSE` (in Python, the edge list `to_flownetwork` builds from the nodes): a flowline connects to every flowline whose `fromnode` is its `tonode`. Nothing is printed and no warning is given. The result is one row per input row, not per connection; the input's node columns come back unchanged and no `toid` is added.

`divergence` is read wherever the table carries it, on every representation; `divergence` 2 marks a minor path, and every other value, 0 and 1 included, marks a flowline that is not one. What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- Connections in which some flowline has more than one downstream flowline (a flownetwork, or a node table with a split) and no `divergence` column: stop with `stream_order_divergence_required`. Python raises `HydroloomError`.
- A flowline whose rows give it more than one `divergence` value (possible only where `id` repeats): stop with `flownetwork_attribute_inconsistent`, listing the flowlines by `id`. Python raises `HydroloomError`.
- A missing value (R `NA` or `NaN`, Python `NaN` or `None`) in `divergence` on any flowline: stop with `stream_order_divergence_missing`, listing the flowlines by `id`, each once, in the order of its first row in the input. The stop is raised whether or not the network splits (RULES B-1). Python raises `HydroloomError`.
- A cycle: stop with `network_cycle`, from the sort (Algorithm step 3; `sort_network.md`).

A dendritic table (`id` unique, or a node table with no split) needs no `divergence`. Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: adds a strahler stream order. If more than one upstream flowline has an order equal to the maximum upstream order then the downstream flowline is assigned the maximum upstream order plus one. Otherwise it is assigned the maximum upstream order. To match the NHDPlus algorithm, non-dendritic network connectivity must be included. All secondary paths will have the `stream_order` of upstream primary paths and a `stream_calculator` value of 0. Secondary paths have no affect on the order of downstream paths.

Stream order is the Strahler order (Strahler 1957) with the divergence clause NHDPlus uses for `StreamOrde`: a headwater, a flowline with nothing upstream, has order 1; where two or more flowlines of the highest order among those upstream meet, the order below is one more; otherwise the flowline takes the highest order upstream. A minor path, the flowline coded `divergence` 2 where a river splits, takes the order of the flowline above it, so a canal or braid leaving a fourth-order river is fourth order. Stream calculator (NHDPlus `StreamCalc`) is the order counted along the main network only: 0 on a minor path and carried down it, equal to `stream_order` elsewhere. Where flowlines meet, only those with a stream calculator above 0 count, so a minor path that returns to its river does not raise the order there, and a first-order tributary that joins a minor path gives the flowline below the junction order 1 and stream calculator 1, since the minor path does not count. Where every flowline above is on a minor path, the flowline below takes their highest order and stream calculator 0.

These values are NHDPlus `StreamOrde` and `StreamCalc` only where the table holds every connection at each split. On a node table, a flownetwork, or a dendritic table with no splits they are; on `new_hope`, read as a node table, all 746 flowlines take NHDPlus `StreamOrde` and `StreamCalc`. A `toid` table built with `add_toids()`'s default keeps only the main path at each split, so the minor path has no flowline above it in the table: it is a headwater of order 1, with stream calculator 0 when the table carries `divergence`, and on `new_hope` 171 of 746 orders then differ from NHDPlus. The order is a property of the table given; pass the node table or a table that keeps every connection to get NHDPlus values.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names. `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_topo` and `hy_flownetwork`: the connections are the `id`/`toid` rows. `hy_node`: the connections are every flowline pair whose upstream `tonode` equals the downstream `fromnode` (R `add_toids(x, return_dendritic = FALSE)` on the `id`, `fromnode`, `tonode`, and `divergence` columns). Python: `as_hy`, then `_route` with one native body for `hy_topo` (a `hy_leveled` frame takes it, A-3), `hy_flownetwork`, and `hy_node`, and the `needs_topo` stop for `hy`.
2. Checks, on the connections (Preconditions): `stream_order_divergence_required`, then `flownetwork_attribute_inconsistent`, then `stream_order_divergence_missing`. Each flowline's `divergence` is the one value its rows carry. Zero rows: return the input with both columns added, typed `integer` / `int32`, no rows (I-11).
3. Sort (D-4): put the flowlines in `sort_network()` order on the connections, so each flowline is visited after every flowline upstream of it. A missing `toid` is filled with the outlet value first (I-5). The sort stops on a cycle (`network_cycle`). Any order that visits a flowline after all its upstream flowlines gives the same values.
4. Upstream flowlines: the flowlines with a connection whose `toid` is this flowline. A `toid` that is not an `id` in the table is terminal (I-4): its flowline is an outlet, and the `toid` value is not read. There is no sentinel in the output.
5. Start every flowline at order 1 and stream calculator 1, and every flowline coded `divergence` 2 at stream calculator 0.
6. For each flowline in sort order with at least one upstream flowline, read the upstream orders `o` and stream calculators `c`:
   - If some but not all `c` are 0, drop from `o` the orders whose `c` is 0. Let `m` be the largest remaining order.
   - If the flowline's own stream calculator is 0 (it is coded 2): order `m`, stream calculator stays 0.
   - Else, if no `c` is 0 and two or more `o` equal `m`: order `m + 1`, stream calculator `m + 1`.
   - Else, if not every `c` is 0: order `m`, stream calculator `m`.
   - Else (every upstream flowline has stream calculator 0): order `m`, stream calculator 0.
7. Write `stream_order` and `stream_calculator` on each input row from its flowline (`id`), replacing input columns, and return the rows in input row order (D-14) with every input column.

Tie rules, binding: the equality in step 6 is exact integer comparison; ties need no identifier order, since every flowline that ties contributes the same value. An increment needs two or more upstream orders equal to `m` and no upstream stream calculator 0, so where a minor path meets two main paths of the top order the order does not rise (`add_streamorder_minor_tie`). Binding: the four branches of step 6 and their order, the start values of step 5, the outlet rule of step 4, the connections of step 1 for each representation, and the row order of step 7. Step order otherwise does not bind beyond what the Preconditions state. Nothing depends on randomness or scheduling (D-15). No CSR index is required; R builds one with `make_index_ids(mode = "both")`.

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried. Rows with one `id` carry the same `stream_order` and `stream_calculator`.
- `stream_order` is at least 1 on every row; `stream_calculator` is 0 or equal to `stream_order` on every row.
- A flowline with no upstream flowline has `stream_order` 1, and `stream_calculator` 0 when it is coded `divergence` 2 and 1 otherwise.
- A flowline coded `divergence` 2 has `stream_calculator` 0.
- On a table with no `divergence` column, `stream_calculator` equals `stream_order` on every row, and the values are the Strahler order of the connections.
- Where at least one upstream flowline has `stream_calculator` above 0, `stream_order` of a flowline is at least the largest `stream_order` among those upstream flowlines and at most one more than it; where every upstream flowline has `stream_calculator` 0, it is the largest upstream `stream_order` and `stream_calculator` is 0.
- An input `stream_order` or `stream_calculator` column is replaced; its values are not read.
- D-7: for a row-permuted input, every flowline's `stream_order` and `stream_calculator` are equal.
- Zero-row input returns zero rows, with both columns present and typed `integer` / `int32` (I-11).

## Complexity

O(n + m) time and O(n + m) space for n flowlines and m connections beyond the sort, which is O(n + m) (`sort_network.md`); each flowline reads each of its upstream flowlines once.

## Edge cases

- One flowline: order 1, stream calculator 1 (`add_streamorder_single_flowline`, S-6). Its node columns are not read, since it has `toid`.
- No connections (every `toid` terminal): every flowline order 1 (`add_streamorder_all_terminals`, S-6).
- A dendritic network (`add_streamorder_worked_example`): 3 and 9 rise where equal orders meet, 5 does not where orders 2 and 1 meet. The same rows reversed give the same values in the reversed order (`add_streamorder_worked_example_shuffled`, D-7).
- A flowline whose `toid` names a flowline outside the table (999) is an outlet (`add_streamorder_terminal_outside`, I-4).
- A node table with splits (`add_streamorder_divergence`): minor 5 keeps order 2 with stream calculator 0, and where it rejoins main 4 at 6 the order stays 2; minor 8 keeps order 2, and 10, below 8 and headwater 9, is order 1. R 1.3.0 converted a node table with `add_toids()`, which kept only the main path, and returned order 1 on 5 and 8 (RULES B-3).
- The same network as a flownetwork (`add_streamorder_flownetwork`): the same values, on every row, two rows each for 3 and 6.
- The same network through `add_toids()`'s default (`add_streamorder_dendritic_minor`): minor 5 and 8 are headwaters, order 1 and stream calculator 0; 6 is order 2 and 10 order 1. The order is that of the table given (Definition).
- A minor path meeting two main paths of the top order (`add_streamorder_minor_tie`): 4 and 9, both order 2, meet minor 5 (order 2, stream calculator 0) above 8, and 8 is order 2. Pure Strahler over the main paths would give 3; R gives 2, and the case pins R.
- New Hope, a node table (`add_streamorder_new_hope`): `StreamOrde` and `StreamCalc` replaced, each equal to the NHDPlus value on all 746 flowlines. Flowline 8893794 lies below a fourth-order minor path and a first-order tributary and is order 1.
- An input `stream_order` or `stream_calculator` (`add_streamorder_existing_order`, every value 9): replaced by the computed values. R 1.3.0 stopped on `stream_order` and returned `stream_calculator.x` and `.y` (RULES B-4, B-3).
- A flownetwork without `divergence`: stop (`add_streamorder_flownetwork_no_divergence`, `stream_order_divergence_required`). R 1.3.0 returned orders that a returning minor path raised.
- Missing `divergence` on a flowline: stop (`add_streamorder_missing_divergence`: 5 and 9, headwater 9 included, `stream_order_divergence_missing`). R 1.3.0 read a missing value as not a minor path (RULES B-1).
- A flowline whose rows disagree in `divergence`: stop (`add_streamorder_divergence_inconsistent`: 3, `flownetwork_attribute_inconsistent`; RULES B-2).
- A `divergence` value other than 0, 1, 2, or missing: read as not a minor path, without a warning. No case.
- A cycle: stop with `network_cycle`, from the sort. No case of its own; `sort_network.md` holds them.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero rows: zero rows, typed (`add_streamorder_zero_rows`, I-11).
- Zero-length line, missing weight, empty name: not read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline, from toid or from fromnode/tonode, and the network has neither; the representation is hy. | all | Add a toid column giving each flowline's downstream flowline, then call again. | `needs_topo` |
| splits and no `divergence` column | Where a flowline splits, a minor path keeps the order of the flowline above it and does not raise the order where it rejoins, so the function must know which downstream flowline is the minor path. | all | add_divergence(), given the coastal and inland outlets, to compute divergence. | `stream_order_divergence_required` |
| a flowline's rows disagree in `divergence` | divergence describes the flowline, not the connection, and its rows give it more than one value. | the flowlines whose rows disagree, by `id` | Give every row of each listed id the same divergence. | `flownetwork_attribute_inconsistent` |
| a missing `divergence` value | The function cannot tell whether the flowline is a minor path. | the flowlines with no `divergence` value, by `id` | add_divergence(), given the coastal and inland outlets, to compute divergence. | `stream_order_divergence_missing` |
| cycle | Some flowlines drain back into themselves. | the flowlines in the cycle | check_hy_graph() to list them, then correct their toid. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before as_hy(). | `id_toid_pair_repeated` |

`stream_order_divergence_required` and `stream_order_divergence_missing` are drafted for these stops (agent-drafted, for the M6 read of `remedies.json`; BACKLOG M6); `divergence_required` and `divergence_missing` are not reused, since their text speaks of keeping only the main path. `needs_topo` and `flownetwork_attribute_inconsistent` gain `add_streamorder` in `raised_by`; the `flownetwork_attribute_inconsistent` text names levelpath, which this function does not read, for the M6 read (P-4). The `needs_topo` text advises add_toids(), which a node table does not need here, since the function reads one. `network_cycle` is raised by the sort the function calls (`sort_network.md`).

## References

- Strahler, A.N., 1957, Quantitative analysis of watershed geomorphology: Transactions, American Geophysical Union, v. 38, no. 6, p. 913–920.
- NHDPlus Version 2 User Guide (McKay and others, 2012): PlusFlowlineVAA `StreamOrde` (modified Strahler stream order) and `StreamCalc` (stream calculator, 0 on minor paths of a divergence), and the stream-order rule. Citation needed: the PDF pages are not confirmed from the repository.
- NHDPlus High Resolution User's Guide (Moore and others, 2019, USGS Open-File Report 2019–1096), cited in `vignettes/articles/advanced_network.Rmd` for the value-added attributes. Citation needed: the `StreamOrde` and `StreamCalc` pages.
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
