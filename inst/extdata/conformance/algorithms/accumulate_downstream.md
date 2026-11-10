---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: add_toids
---

# accumulate_downstream

## Signature

R: `accumulate_downstream(x, var, total = FALSE, quiet = FALSE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `var` | text: the name of the column to accumulate, as the caller's table names it; R `character` length one, Python `str` | required |
| `total` | flag: total upstream routing when true, apportioned routing when false; R `logical` length one, Python `bool` | `FALSE` / `False` |
| `quiet` | flag, R only: R `logical` length one | `FALSE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `accumulate_downstream(network, var, *, total=False)`. `network` is R's `x` (A-9); `total` is keyword-only. `quiet` silences R's routing message and progress bar; Python prints neither (A-12), so the argument has nothing to do and is not in the Python signature (RULES B-5). SPEC A-16 has no row for the function, a phase-2 one.

Return: the accumulated value of `var`, one per input row, in input row order, a quantity in the unit of `var`: R a `double` vector of length `nrow(x)`, with no names; Python a `pd.Series` of `float64` with the input's index, named `var` as the caller passed it. A flownetwork or node-table row carries the value of its flowline, so the rows of one `id` carry one value. An integer `var` is accumulated as double (RULES B-4). No value is missing, since a missing value read stops the call (Preconditions). The input is not modified and no column is added.

The expectation layer holds one column, `value`, one row per input row in input row order (cases compare under `order: exact`). The harnesses write an unnamed R double vector, and a Python `pd.Series` of `float64`, that way; an unnamed R vector of identifiers stays the one-column `id` layer of `get_bridge_flowlines.md`.

Row order binds: the values follow input row order in both languages (D-14).

No kernel is named (K-6): accumulation is not among the DESIGN §4 compiled-kernel candidates. The accumulation is language-local below the boundary (K-1), in Python `_kernels/accumulate.py` (the K-9 module table), its shape the author's. Total routing reads the bridge flowlines that `get_bridge_flowlines()` returns; that function's named kernel, `find_bridges`, binds by the signature `get_bridge_flowlines.md` gives, and this description adds nothing to it.

In R, the function prints "Dendritic routing will be applied. Diversions are assumed to have 0 flow fraction." with `message()` when `total` is `FALSE`, the table has no `divergence_fraction` column, and `quiet` is `FALSE`, whether or not the network splits; and shows a progress bar on a network of more than 10,000 flowlines unless `quiet` is `TRUE` (no key; A-12). Python prints nothing.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). The function reads `id`, `toid`, the `var` column, and, on a network where flow splits (one `id` on more than one row) with `total` false, `divergence` and `divergence_fraction` where the table has it. With `total` true neither column is read or required. NHDPlus `Divergence` is an alias of `divergence`. What runs:

- `hy_topo` and `hy_leveled` (`id` unique with `toid`): the dendritic route. `divergence` and `divergence_fraction` are not read, whatever their values.
- `hy_flownetwork` (`id` repeated with `toid`, I-6): the non-dendritic route.
- `hy_node` (`fromnode`/`tonode`, no `toid`): converted with `add_toids(return_dendritic = FALSE)`, so every downstream connection at a split is kept, then the route its result takes: dendritic where no `id` repeats, non-dendritic otherwise. No `divergence` column is needed for the conversion, so a node table with a split and no `divergence` column runs with `total` true and, with `total` false, reaches the missing-`divergence` stop below. The conversion raises what `add_toids` raises with `return_dendritic = FALSE`. R prints no conversion message.

What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- `var` names no column of the table (compared as the caller's table names it, before name alignment): R stops with "<var> must be in x", a text that predates the catalog and has no key; Python raises `KeyError` carrying `var`, with no catalog key (RULES B-2, an argument that names a column the table lacks).
- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- The non-dendritic route with `total` false and no `divergence` column: R stops with "accumulate_downstream for a non-dendritic network requires id, toid, <var>, divergence hydroloom attributes.", a text that predates the catalog and has no key; Python raises `KeyError` carrying `divergence`, with no catalog key (RULES B-2, as `add_pathlength.md` does for `length_km`). With `total` true the column is not required, since total routing does not read it (RULES B-2, B-3).
- A missing value (R `NA` or `NaN`, Python `NaN` or `None`) in a column read: `var` on every route; `divergence`, and `divergence_fraction` where present, on the non-dendritic route with `total` false. Stop with `accumulate_value_missing`, naming the first of `var`, `divergence`, `divergence_fraction`, in that order, that has one, as the caller named it (the source name the vocabulary read, such as `AreaSqKM` or `Divergence`), and listing its flowlines with no value by `id`, each once, in the order of each one's first row in the input (RULES B-1, B-2; SPEC S-6). The stop is raised whether or not any flowline lies downstream of the one with no value. Python raises `HydroloomError`.
- The rows of one flowline that hold different values in a column read (on the non-dendritic route; the same columns as the missing-value stop): stop with `accumulate_value_inconsistent`, naming the first such column in the same order, as the caller named it, and listing the flowlines by `id`, each once, in the order of each one's first row in the input (RULES B-1). Python raises `HydroloomError`.
- A cycle: stop with `network_cycle`, from the sort (Algorithm step 4; `sort_network.md`).
- With `total` true, a flowline whose upstream flowlines (those with a row whose `toid` is it) also drain to different sets of other flowlines: stop with `bridge_junctions_unrepresentable`, naming those flowlines by `id` (`get_bridge_flowlines.md` Preconditions). Python raises `HydroloomError`.

A `divergence` value other than 2 is read as not a minor path; values other than 0, 1, and 2 are not checked. A `divergence_fraction` value is read as given, without a range check. Geometry is not read, so no CRS is checked (RULES B-3). In both languages the text of every stop comes from `remedies.json` by key (A-10), apart from the two R stops above that predate the catalog.

## Definition

Roxygen: given a variable, accumulate according to network topology. Three methods: divergence apportioned, where each downstream connection gets between 0 and 100 percent of the upstream value; dendritic apportionment, where upstream values are not passed to secondary paths at all; and no apportionment (total upstream), where each downstream connection gets the full upstream value and flow that splits and rejoins is not counted twice.

Write v(i) for the value of `var` on flowline i, and say u drains to i when a row of u has `toid` i; a `toid` that is not an `id` in the table is no connection (I-4), so its flowline is an outlet. The accumulated value T(i) is:

- Total routing (`total` true): the sum of v(j) over i and every flowline j upstream of it, each counted once, where j is upstream of i when following `toid` from j reaches i along some path. Flow that splits and rejoins reaches the flowline below the rejoin by two paths and is counted there once; a minor path carries the full value of the flowlines above its split. Where a minor path leaves to an outlet of its own and never rejoins, as a canal leaving the basin, the value above the split is counted at each outlet below it, so the outlet values add up to more than the sum of `var`. Dendritic apportionment, below, keeps that sum, since the minor path starts from its own value (`accumulate_downstream_split_outlet`). Divergence apportionment keeps it too where the split has two paths whose fractions sum to one and every other flowline has a fraction of one, since the value above the split is divided between the two paths (`accumulate_downstream_split_outlet_fraction`). On a complete NHDPlus basin with NHDPlus's own connections, as `new_hope`, this is NHDPlus `TotDASqKM` when `var` is the local drainage area `AreaSqKM`: on `new_hope` the two agree within 10⁻¹³ km² on every flowline (`accumulate_downstream_new_hope_total`). A flowline whose upstream flowlines are not in the table starts from its own value, so on a subset that leaves out flowlines upstream of i, T(i) falls short of `TotDASqKM`; a basin navigated upstream from an outlet holds every flowline upstream of each of its flowlines, so its totals match `TotDASqKM`. On another fabric it is that fabric's total.
- Apportioned routing (`total` false): T(i) = v(i) + f(i) · Σ T(u) over the flowlines u that drain to i. On the dendritic route f(i) = 1 on every flowline, so T(i) is the sum of v over i and every flowline upstream. On the non-dendritic route f(i) is the `divergence_fraction` of i where the table has that column (divergence apportioned); without it, f(i) is 0 where `divergence` is 2 and 1 otherwise (dendritic apportionment), so a minor path starts again from its own value, as a headwater does, and the flowline below a rejoin adds that minor path's total to the main path's. The fraction of i multiplies everything that drains to i, at a confluence as at a split. Neither form of apportioned routing is checked against an NHDPlus attribute here: the User Guide section in References says a divergence-routed value leaves out a minor path until it rejoins the main path, and no case compares a value with `DivDASqKM`.

On the dendritic route both routings give the sum over i and its upstream flowlines. A node table read through `add_toids(return_dendritic = FALSE)` and the flownetwork with the same connections give the same values per flowline (`accumulate_downstream_divergence`, `accumulate_downstream_flownetwork`).

## Algorithm

1. Route (A-3). `data.frame`: check that `var` is a column, then `hy(x)`, read `var` by its hydroloom name, and dispatch; nothing is renamed back, since the return is a vector. `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_topo` and `hy_flownetwork`: the body. `hy_node`: the body, which converts with `add_toids(return_dendritic = FALSE)` first. Python: `as_hy`, then `_route` with one native body for `hy_topo` (a `hy_leveled` frame takes it, A-3) and `hy_flownetwork`, `convert` `add_toids` with `return_dendritic=False` for `hy_node`, and the `needs_topo` stop for every other pattern.
2. Zero rows: return an empty double vector (R `numeric(0)`, Python an empty `float64` Series) (I-11).
3. Route choice: non-dendritic where an `id` repeats after conversion, dendritic otherwise. Checks, as Preconditions state: the `divergence` column on the non-dendritic route with `total` false, missing values in the columns read, then rows that disagree. One row per flowline is kept from here, holding `id`, the flowlines it drains to, v as `double`, and f.
4. Sort (D-4): put the flowlines in `sort_network()` order, upstream before downstream, so each flowline is visited after every flowline that drains to it. The sort stops on a cycle (`network_cycle`). Build the upstream index: for each flowline, the flowlines that drain to it (R `make_index_ids(mode = "from")`; Python CSR, K-2). A terminal `toid` adds no entry (I-4). No sentinel reaches the output; a padded R index marks an empty slot 0 (K-4), and CSR has none.
5. Apportioned routing (`total` false), in sort order: T(i) = v(i) + f(i) · Σ T(u) over the u that drain to i; a headwater keeps v(i). Each value is formed from values already final.
6. Total routing (`total` true): find the bridge flowlines with `get_bridge_flowlines()` on the `id`/`toid` rows (Tarjan's algorithm on the junction graph, `get_bridge_flowlines.md`), which raises `bridge_junctions_unrepresentable` on a table no junction points hold. A bridge is a flowline whose removal separates the network, so the flowlines upstream of a bridge reach the rest only through it. In sort order, for each flowline i with upstream flowlines:
   - every u that drains to i is a bridge: T(i) = v(i) + Σ T(u);
   - otherwise walk upstream from i through flowlines that are not bridges, collecting the set U they form with i, and stopping at each bridge reached, the set B; T(i) = Σ v(j) over j in U + Σ T(b) over b in B, each flowline once.

   A headwater keeps v(i). The walk counts each flowline above i once, since no flowline lies upstream of two bridges in B: two such paths would close a loop through both, and a flowline on a loop is not a bridge. The result is the Definition's sum; any method that gives it conforms.
7. Return T, joined to the input rows by `id`, in input row order (D-14).

Binding: the values of the Definition, the zero-row return of step 2, and the row order of step 7. The method of step 6 does not bind beyond the `bridge_junctions_unrepresentable` stop, which binds through Preconditions. There is no tie rule: a sum has none, and no identifier order enters a value. The order of the additions does not bind (D-12): R's `sum()` accumulates in extended precision and Python in float64, so values may differ in the last bits; cases on real networks compare under D-13 with `atol` 10⁻⁶, and synthetic cases, whose values are exact in binary, compare exactly. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- One value per input row, in input row order; the rows of one `id` carry one value; R `double` with no names, Python a `float64` `pd.Series` with the input's index.
- No value is missing.
- Total routing: the value of flowline i equals the sum of `var` over i and every flowline from which following `toid` reaches i, each once, to D-13.
- Apportioned routing on the dendritic route: the same sum, so total and apportioned routing agree there.
- Apportioned routing on the non-dendritic route: the value of i equals v(i) + f(i) times the sum of the values of the flowlines that drain to i, to D-13, with f as the Definition gives it.
- A flowline no flowline drains to has its own value of `var`.
- D-7: for a row-permuted input, every flowline's value is equal.
- Zero-row input returns zero values, typed double (I-11).

## Complexity

Apportioned routing: O(n + m) time and O(n + m) space for n flowlines and m connections, beyond the sort, which is O(n + m) (`sort_network.md`). Total routing: O(n + m) for the bridges, plus one walk per flowline below a split that has not rejoined, each bounded by the flowlines between that flowline and the bridges above it, so O(n · k) in the worst case for k the largest such set; on a dendritic network every flowline is a bridge and no walk runs.

## Edge cases

- One flowline: its own value (`accumulate_downstream_single_flowline`, S-6).
- No connections (every `toid` terminal): every flowline its own value (`accumulate_downstream_all_terminals`, S-6, with `total = TRUE`).
- A confluence and two chains, with a flowline draining to an `id` outside the table, which is an outlet (`accumulate_downstream_worked_example`, I-4); total routing gives the same values there (`_worked_example_total`); the rows reversed give the same values in the reversed order (`_worked_example_shuffled`, D-7).
- A split that rejoins, as a node table: dendritic apportionment, minor 3 carries only its own value (`accumulate_downstream_divergence`); total routing, 3 carries 1's value and 5 counts it once (`_divergence_total`); divergence apportioned, 0.75 and 0.25 (`_divergence_fraction`); total routing ignores the fractions (`_divergence_fraction_total`).
- The same split as a flownetwork, each row its flowline's value (`accumulate_downstream_flownetwork`, `_flownetwork_total`, and `_flownetwork_shuffled` for D-7).
- One flowline split three ways, two minor paths rejoining before the main path (`accumulate_downstream_three_way_split`, `_three_way_split_total`).
- A split whose minor path leaves to an outlet of its own and never rejoins, as a node table: 1 (`da_sqkm` 1) splits into main 2 (2) and minor 3 (4), which ends at an outlet; 2 continues to the outlet 4 (8). Dendritic apportionment: 1, 3, 4, 11, and the outlets 3 and 4 add up to 15, the sum of `da_sqkm` (`accumulate_downstream_split_outlet`); total routing: 1, 3, 5, 11, and the outlets add up to 16, since 1 is counted at both (`_split_outlet_total`); divergence apportioned, `divergence_fraction` 0.75 on 2 and 0.25 on 3 and 1 elsewhere: 1, 2.75, 4.25, 10.75, and the outlets add up to 15 (`_split_outlet_fraction`).
- A node table with no `divergence` and no split: converted, the dendritic route (`accumulate_downstream_node_no_divergence`). R 1.3.0 stopped asking for `toid`.
- A node table with a split and no `divergence`, the split of `accumulate_downstream_divergence`: with `total` false, the missing-`divergence` stop after conversion (`accumulate_downstream_node_split_no_divergence`; R its own text, Python `KeyError`), and `add_divergence()` is the call that fixes it; with `total` true, 1, 3, 5, 4, 16 (`_node_split_no_divergence_total`). R 1.3.0 stopped asking for `toid` with either value.
- An integer `var`: double values (`accumulate_downstream_integer_total`). R 1.3.0 returned integer with `total = TRUE` or on a network of headwaters.
- `divergence_fraction` on a network with one row per flowline: not read (`accumulate_downstream_dendritic_fraction`).
- Missing value in `var`: stop naming the flowline (`accumulate_downstream_missing_weight`, `accumulate_value_missing`, S-6); R 1.3.0 warned and returned missing values. A missing `divergence_fraction` read with `total` false (`_missing_fraction`) and a missing `divergence` on a flownetwork (`_missing_divergence`) stop the same way; with `total` true the missing `divergence` is not read and the totals are 1, 1, 3, 5, 4, 16 (`_missing_divergence_total`).
- The two rows of one flowline disagreeing in `var`: stop (`accumulate_downstream_inconsistent`, `accumulate_value_inconsistent`); R 1.3.0 returned more values than input rows.
- A table no junction points hold, with `total = TRUE`: stop naming 30 by `id` (`accumulate_downstream_unrepresentable`, `bridge_junctions_unrepresentable`); R 1.3.0 named its position in a sorted working table.
- No `toid` and no `fromnode`/`tonode`: stop (`accumulate_downstream_no_toid`, `needs_topo`).
- A cycle: stop (`accumulate_downstream_cycle`, `network_cycle`, D-8).
- A flownetwork with no `divergence` column: with `total` false, stop (`accumulate_downstream_flownetwork_no_divergence`; R its own text, Python `KeyError`); with `total` true, 1, 1, 3, 5, 4, 16 (`_flownetwork_no_divergence_total`).
- `var` naming no column: stop (`accumulate_downstream_no_var`; R its own text, Python `KeyError`).
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero-length line: geometry is not read.
- Zero rows: zero values (`accumulate_downstream_zero_rows`, I-11).
- A real network: New Hope as read, a node table in NHDPlus names, converted with `add_toids(return_dendritic = FALSE)`: dendritic apportionment of `AreaSqKM`, whose outlet value is the sum of every `AreaSqKM` (`accumulate_downstream_new_hope`); total routing, equal to NHDPlus `TotDASqKM` (`_new_hope_total`, and `_new_hope_shuffled_total` for D-7).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| `var` names no column | The function adds up the column `var` names, and the table has no such column. | all | Pass the name of a column of the table as var. | none: R stops with its own text; Python raises KeyError (RULES B-2) |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has no toid. Where the network has fromnode/tonode, the functions build toid themselves with add_toids(); where it has neither, it holds identifiers and no downstream connections. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| no `divergence` on a network where flow splits, with `total = FALSE` | The function reads `divergence` to know which flowline below a split is the main path; with `total = TRUE` the column is not read and not required. | all | add_divergence() on the node table, or add the divergence column from the source data (NHDPlus Divergence). | none: R stops with its own text; Python raises KeyError (RULES B-2) |
| a missing value in a column read | A flowline's value reaches every flowline downstream of it, so a flowline with no value leaves all of them without a total. | the flowlines with no value in the named column, by `id` | Give each listed flowline a value in the column, then call again. | `accumulate_value_missing` |
| rows of one flowline that disagree | The value describes the flowline, not the connection, so every row of one id holds one value. | the flowlines whose rows disagree in the named column, by `id` | Give every row of each listed id the same value in the column, from the source data, then call again. | `accumulate_value_inconsistent` |
| cycle | Some flowlines drain back into themselves: following their downstream connections (toid, or tonode to fromnode on a node table) from one of them returns to it. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |
| junction points cannot be placed, with `total = TRUE` | The flowlines draining to a listed flowline also drain to different other flowlines, as where a canal leaves a river just above a confluence, so toid does not say where they meet. | the flowlines whose upstream flowlines drain to different sets of flowlines, by `id` | Where the canal leaves above the confluence, split the river flowline at the point the canal leaves it, so the canal and the lower piece both start where the upper piece ends; where they meet at one point, give every flowline ending there a toid row to every flowline starting there. Then call again. | `bridge_junctions_unrepresentable` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |

`accumulate_value_missing` and `accumulate_value_inconsistent` were drafted for these stops (agent-drafted, their text read and accepted 2026-11-09; RULES P-4; BACKLOG M6), each with a `column` placeholder for the column as the caller named it; `weight_missing` is not reused, since its text speaks of the weight that decides a confluence, nor `flownetwork_attribute_inconsistent`, whose text names divergence or levelpath only. `needs_topo`, `network_cycle`, and `bridge_junctions_unrepresentable` gain `accumulate_downstream` in `raised_by`, their text reused; the `bridge_junctions_unrepresentable` text says what `get_bridge_flowlines()`, a call the user of `accumulate_downstream()` did not make, finds. The `hy_node` conversion's stops belong to `add_toids`.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), by section and attribute name: the section "Total Upstream Accumulation and Divergence-Routed Accumulation", which says a divergence-routed value leaves out a minor path until the divergence rejoins the main path, and that a total cannot be sent down both paths because the rejoined paths would repeat it; the `TotDASqKm` and `DivDASqKm` entries of the `CumulativeArea` table under NHDPlusAttributes; PlusFlowlineVAA `TotDASqKM`, total upstream catchment area, and `AreaSqKM`, the flowline's catchment area; NHDPlus `Divergence`, 0 for no divergence, 1 for the main path, 2 for a minor path.
- R source: `R/accumulate_downstream.R` (`accumulate_downstream` and methods, `dfs_upstream_nonbridge`, `check_accumulate_values`), `R/get_bridges.R` (`get_bridge_flowlines`, `find_bridges`), `R/utils.R` (`add_toids_internal`), `R/sort_network.R`, `R/make_index_ids.R`, `R/hy_classes.R` (`hy_classify_and_redispatch`, `hy_requires`).
- Tests: `tests/testthat/test_accumulate.R` (walker.gpkg against NHDPlus `TotDASqKM` under dendritic routing; New Hope subsets with divergence fractions and total routing; `diversions.csv` against NHDPlus less 184.3632 km²; the "part closed" networks).
- Article: `vignettes/articles/accumulate_downstream.Rmd`.
- Descriptions: `algorithms/get_bridge_flowlines.md` (the bridges, the junction graph, and the stop), `algorithms/sort_network.md` (the order and the cycle stop), `algorithms/add_toids.md` (the `hy_node` conversion), `algorithms/add_pathlength.md` (the missing-column precedent), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC I-4, I-6, I-11, K-1, K-2, K-4, K-6, K-9, D-4, D-7, D-8, D-12, D-13, D-14, D-15, S-6, A-3, A-4, A-9, A-10, A-12, A-13; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/accumulate_downstream_worked_example.gpkg`, aspatial, INTEGER `id` and `toid`, REAL `da_sqkm`, rows in this order, with the value returned by `accumulate_downstream(x, "da_sqkm")`:

| id | toid | da_sqkm | value |
| --- | --- | --- | --- |
| 1 | 2 | 1 | 1 |
| 2 | 3 | 2 | 3 |
| 3 | 4 | 3 | 6 |
| 4 | 0 | 4 | 20 |
| 6 | 7 | 1 | 1 |
| 7 | 8 | 2 | 3 |
| 8 | 9 | 3 | 6 |
| 9 | 4 | 4 | 10 |
| 10 | 999 | 5 | 5 |

1 and 6 are headwaters. 2 is 2 + 1 = 3, 3 is 3 + 3 = 6; 7 is 3, 8 is 6, 9 is 4 + 6 = 10. 4, the outlet, is 4 + 6 + 10 = 20. 10 drains to 999, which is not an `id` in the table, so it is an outlet with its own value. Every flowline has one row, so `total = TRUE` gives the same values.

The split of `fixtures/accumulate_downstream_divergence.gpkg`, a node table: 1 (`da_sqkm` 1) drains to node 2, where flow splits into main 2 (2) and minor 3 (4); 2 continues as 4 (1); 3 and 4 rejoin above the outlet 5 (8). Dendritic apportionment: 1, 3, 4, 4, 16, since 3 starts again from its own value. Total routing: 1, 3, 5, 4, 16, since 3 carries 1's value and 5 counts 1 once (8 + 1 + 2 + 4 + 1). With `divergence_fraction` 0.75 on 2 and 0.25 on 3: 1, 2.75, 4.25, 3.75, 16.

## Changes

- 2026-11-08, suite 0.1.0, M6c run 1 unit 2: first description. R changes that land with it, with NEWS:
  - SPEC S-6, RULES B-1, B-2, ROADMAP §4 ("Missing `weight_attribute` raises naming the row", closed): a missing value in `var`, and on the non-dendritic route with `total = FALSE` in `divergence` and `divergence_fraction`, stops with `accumulate_value_missing`, naming the column and the flowlines by `id`; R 1.3.0 warned "NA values found in accumulation variable" and returned missing values. `missing_weight.gpkg` is a raise case.
  - RULES B-1, B-3 (accident): rows of one flowline that disagree in a column read stop with `accumulate_value_inconsistent`; R 1.3.0 returned more values than input rows, misaligned.
  - RULES B-2, A-10 (BACKLOG M6 remedies row, M6a run 2 unit 6 style S-05): total routing calls `get_bridge_flowlines()` on ids, so `bridge_junctions_unrepresentable` lists ids, not positions in a sorted working table, and `raised_by` names `accumulate_downstream`; `divergence_fraction` is not carried into total routing, which never read it.
  - RULES B-3 (accident), B-4, SPEC I-11: the return is double, and an empty double vector on zero rows; R 1.3.0 returned integer for an integer `var` with `total = TRUE` or on headwaters, and `NULL` on zero rows.
  - RULES B-3 (the code table's `via: add_toids` converts in place of stopping): a node table with no `divergence` column converts with `add_toids(return_dendritic = FALSE)`; R 1.3.0 stopped asking for `toid`.
  - A-4, BACKLOG M6 code-table row (D3-70): the `hy_capabilities()` row reads `hy_topo` and `hy_flownetwork`, since R runs a flownetwork.
  - Captured, not changed: rows in input order (D-14); the two R stops with text that predates the catalog (no `var` column, no `divergence` on a network where flow splits); the requirement of a `divergence` column with `total = TRUE`, whose values are not read (fixed as an accident in M6c run 2 unit 3, below).
- 2026-11-08, suite 0.1.0, M6c run 2 unit 1 (RULES P-2, P-4; REVIEW_11082026-M6c-run1 citations): References cite the NHDPlusV2 User Guide section "Total Upstream Accumulation and Divergence-Routed Accumulation" and the `CumulativeArea` entries `TotDASqKm` and `DivDASqKm`, in place of the citation still needed. Only References and Changes changed. No binding change.
- 2026-11-08, suite 0.1.0, M6c run 2 unit 3: binding change to Preconditions (hydro H-04, H-05; RULES B-3 accident, B-2). With `total = TRUE` a `divergence` column is not required on any route, edge list, flownetwork, or node table with a split, since total routing does not read it; R is fixed with NEWS (commit `03f28fd`). The reading sentence, the missing-`divergence` stop, the `hy_node` bullet, Algorithm step 3, and the Remedies row say so, and the first Changes sub-bullet now says what Preconditions said: the missing-value stop on `divergence` and `divergence_fraction` applies with `total = FALSE` only. Definition gains the minor path that leaves to an outlet of its own (hydro H-02, P-3); Edge cases gain `_split_outlet`, `_split_outlet_total`, `_node_split_no_divergence` (H-03, P-3), `_node_split_no_divergence_total`, `_flownetwork_no_divergence_total`, and `_missing_divergence_total`. No existing case changes value.
- 2026-11-08, suite 0.1.0, M6c run 2 housekeeping (RULES P-2; unit 3 hydro H-01): the Definition total-routing bullet says only a subset that leaves out flowlines upstream of i falls short of `TotDASqKM`, and the apportioned-routing bullet points to the User Guide section that unit 1 cited in place of the citation still needed. Only Definition and Changes changed. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 5 (run 2 unit 3 hydro H-02; SPEC S-2; RULES P-3): the Definition sentence on a minor path that leaves to an outlet of its own gains the divergence-apportioned clause, with case `accumulate_downstream_split_outlet_fraction` on the new fixture `accumulate_downstream_split_outlet_fraction.gpkg` (1, 2.75, 4.25, 10.75; the outlets sum to 15). Only Definition and Changes changed. No binding change.
