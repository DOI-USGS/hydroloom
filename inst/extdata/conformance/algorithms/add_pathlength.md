---
requires:
  pattern: [hy_topo]
  columns: [length_km]
  via:
    hy_node: add_toids
---

# add_pathlength

## Signature

R: `add_pathlength(x)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_pathlength(network)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9). SPEC A-16 has no row for the function, a phase-2 one.

Return: one row per input row, every input column carried, with this column written:

| column | type | when |
| --- | --- | --- |
| `pathlength_km` | length in km (vocabulary type `length`, unit `km`): R `double`, Python `float64`; never missing, since a missing `length_km` stops the call (Preconditions) | always |

An input `pathlength_km` column (NHDPlus `Pathlength`) is replaced by the computed one (RULES B-4). On the `data.frame` route both languages return the input's column names, so the computed path length of `new_hope` is returned as `Pathlength`. Column position is not contract (D-14): R places `id` and the geometry first, then the other columns, then `pathlength_km` where the input lacks it; Python keeps the input columns in input order, a replaced column in its place, and appends `pathlength_km` where the input lacks it. An `hy` input returns its `hy` class in R (`hy_topo`); a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order binds: both languages return the rows in input row order (D-14; cases compare under `order: exact`).

No kernel is named (K-6). The accumulation is a language-local kernel below the boundary (K-1), in Python `_kernels/accumulate.py` (the K-9 module table); its shape is the author's.

In R, the `hy_topo` method prints the count of flowlines processed every 10,000 flowlines with `message()`, and the `hy_node` method prints a message before it converts (no key; A-12). Python prints nothing.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). What runs: `hy_topo` and `hy_leveled` (`id` unique with `toid`), on one body. A `hy_node` table (`fromnode`/`tonode`, no `toid`) is converted first with `add_toids()` in both languages (default `return_dendritic = TRUE`), so the path follows the main path at each divergence; R prints a message first (no key; A-12, Python prints nothing). The conversion raises what `add_toids` raises: without `divergence`, `divergence_required`; with `divergence` missing on some rows, `divergence_missing`; with a divergence that has no main path or more than one, `divergence_coding_invalid`. What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- `hy_flownetwork` (`id` repeated with `toid`, I-6): stop with the same guidance (`needs_one_toid`), naming `hy_flownetwork` as the current representation. R classes it `hydroloom_representation_error`; Python raises `RepresentationError`. A path length follows one downstream flowline from each flowline, and a flownetwork gives a flowline more than one.
- No `length_km` column (NHDPlus `LENGTHKM` is an alias): R stops with "add_pathlength requires id, toid, length_km hydroloom attributes.", a text that predates the catalog and has no key; Python raises `KeyError` carrying `length_km`, with no catalog key (RULES B-2, as for a column an argument names). On the `hy_node` route the conversion runs first.
- A missing value (R `NA` or `NaN`, Python `NaN` or `None`) in `length_km` on any flowline: stop with `length_missing`, naming the flowlines by `id` in input row order and the length column as the caller named it (`length_km`, or the source name the vocabulary read as it, such as `LENGTHKM`; RULES B-2). The stop is raised whether or not any flowline lies upstream of the one with no length (RULES B-1, SPEC S-6). Python raises `HydroloomError`.
- A cycle: stop with `network_cycle`, from the sort (Algorithm step 3; `sort_network.md`).

Geometry is not read, so no CRS is checked: the lengths come from `length_km`, in kilometers whatever the CRS. In both languages the text of every stop comes from `remedies.json` by key (A-10), apart from the R stop on no `length_km` column above.

## Definition

Roxygen: generates the main path length to a basin's terminal path.

The path length of a flowline is the distance along the river from its downstream end to the downstream end of the outlet of its network: the sum of `length_km` over every flowline downstream of it, following `toid`, not counting its own length. An outlet, a flowline whose `toid` is terminal (not an `id` in the table, I-4), has path length 0. The flowline just upstream of an outlet has the outlet's length. This is NHDPlus `Pathlength`, the distance to the terminal flowline, the sum of `LengthKM` downstream along the main path to the terminus of the network. On a dendritic network a flowline has one downstream flowline, so the path is the only one; on a node table, the main path at each divergence is the one `add_toids()` keeps (`divergence` 1), and a minor path continues along the `toid` that `add_toids()` gives it (`add_pathlength_divergence`).

The outlet is the outlet of the table, not of the river system. On a subset whose outlet drains to more river, every path length is short by the same amount, the true path length of the subset's outlet: on `new_hope`, whose outlet carries NHDPlus `Pathlength` 333.79, every computed value is the NHDPlus value less 333.79 km. On a network with several outlets, each flowline's path length is measured to its own outlet.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names (`hy_reverse`). `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_node`: `add_toids()` (R `hy_node_to_topo`), then the `hy_topo` method. `hy_flownetwork`: stop with `needs_one_toid`, listing the flowlines with more than one `toid`. Python: `as_hy`, then `_route` with one native body for `hy_topo` (a `hy_leveled` frame takes it, A-3), `convert` `add_toids` for `hy_node`, the `needs_one_toid` stop for `hy_flownetwork`, and the `needs_topo` stop for every other pattern.
2. Check that `length_km` is a column and that no value in it is missing (Preconditions). Zero rows: return the input with `pathlength_km` added, typed `double` / `float64`, no rows (I-11).
3. Sort (D-4): put the flowlines in `sort_network()` order and walk it in reverse, so each flowline is visited after the flowline it drains to. The sort stops on a cycle (`network_cycle`). Any order that visits a flowline after its downstream flowline gives the same values, since each value is formed by one addition from values already final.
4. Downstream flowline: the row whose `id` is the flowline's `toid`. Where `toid` is terminal (not an `id` in the table, I-4), the flowline is an outlet: the `toid` value is not read, so `0`, `""`, `-1`, and an identifier of a flowline outside the table are all terminal. There is no sentinel in the output; a per-flowline downstream-position array, if the body builds one, marks no downstream flowline −1 in Python and 0 in R (K-4).
5. Accumulate (D-12), in float64: an outlet gets 0.0; every other flowline gets `pathlength_km` of its downstream flowline plus `length_km` of its downstream flowline, in that order of operands, one addition per flowline. Its own `length_km` is not read for its own value. R `double` and Python `float64` make the same additions in the same order, so values agree to the last bit; D-13 is the comparison either way.
6. Write `pathlength_km` on each row, replacing an input column, and return the rows in input row order (D-14) with every input column.

Binding: the outlet rule of step 4, the value of step 5 (the downstream flowline's length, not the flowline's own), and the row order of step 6. Step order does not bind beyond what the Preconditions state. No CSR index is required; R matches `toid` to `id` with `match()`. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried.
- `pathlength_km` of an outlet, a flowline whose `toid` is terminal (not an `id` in the table), is 0.
- `pathlength_km` of every other flowline equals `pathlength_km` plus `length_km` of the flowline its `toid` names, to D-13 (1 m, 10⁻³ km).
- `pathlength_km` is the sum of `length_km` over the flowlines strictly downstream of the flowline on its `toid` path, to D-13, and is not negative where no `length_km` is negative.
- An input `pathlength_km` column is replaced; its values are not read.
- D-7: for a row-permuted input, every flowline's `pathlength_km` is equal.
- Zero-row input returns zero rows, with `pathlength_km` present and typed `double` / `float64` (I-11).

## Complexity

O(n + m) time and O(n) space for n flowlines beyond the sort, which is O(n + m) (`sort_network.md`); the accumulation visits each flowline once.

## Edge cases

- One flowline: an outlet; `pathlength_km` 0 (`add_pathlength_single_flowline`, S-6).
- No connections (every `toid` terminal): every flowline an outlet; `pathlength_km` 0 on all five (`add_pathlength_all_terminals`, S-6).
- A confluence and a chain of different lengths (`add_pathlength_worked_example`); the same rows reversed give the same values in the reversed order (`add_pathlength_worked_example_shuffled`, D-7).
- A flowline whose `toid` names a flowline outside the table (999) has a terminal `toid` and is an outlet, path length 0, as is one whose `toid` is 0 (`add_pathlength_terminal_outside`, I-4).
- Missing `length_km` on a flowline: stop with `length_missing`, which lists the flowline by `id` (`add_pathlength_missing_length`: 2, the length 1 above it would add, and headwater 4, whose length no path length reads; the stop lists 2 and 4). R 1.3.0 returned a missing path length for every flowline upstream of it with no warning; a missing value in a column added up along the network stops, as S-6 has the weight stop do (RULES B-1, REVIEW_11062026-M6b-run1 item 4).
- Zero-length flowline (`length_km` 0, a QA failure in NHDPlus, User Guide Check 21): adds 0, so the flowline above it has the same path length as it. Geometry is not read.
- A node table: converted with `add_toids()` (`add_pathlength_new_hope`, the real network; `Pathlength` replaced, each value the NHDPlus `Pathlength` less 333.79 km, the outlet's). At a divergence the main path takes the flowline above, and the minor path follows its own `toid` (`add_pathlength_divergence`: minor 3 is 11, through 5, and 1 above the split is 12, through main 2).
- A flownetwork: stop (`add_pathlength_flownetwork`, `needs_one_toid`).
- No `length_km` column: stop (`add_pathlength_no_length`; R its own text, Python `KeyError`).
- A cycle: stop (`add_pathlength_cycle`, `network_cycle`).
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero rows: zero rows, typed (`add_pathlength_zero_rows`, I-11).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has no toid. Where the network has fromnode/tonode, the functions build toid themselves with add_toids(); where it has neither, it holds identifiers and no downstream connections. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| a flownetwork (`id` repeated with `toid`) | The function follows one downstream flowline from each flowline, and the network is a flownetwork: it repeats id, one row per downstream connection below a divergence (a place where a river splits), so some flowlines have more than one toid. | the flowlines with more than one toid, by `id` | Keep each listed flowline's main path, its row with `downmain` TRUE, then call again. | `needs_one_toid` |
| cycle | Some flowlines drain back into themselves: following their downstream connections (toid, or tonode to fromnode on a node table) from one of them returns to it. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |
| no `length_km` column | The function sums flowline lengths, and the table has no length column. | all | Add length_km from the source data. The source column is lengthkm in the 3DHP flowline specification and ENHD v3 and LENGTHKM in NHDPlusV2 and E2NHDPlusV2, and the vocabulary reads either as length_km. | none: R stops with its own text; Python raises KeyError (RULES B-2) |
| a missing `length_km` value | The path length of a flowline adds up the length of every flowline downstream to the outlet, so a flowline with no length leaves every flowline upstream of it without a path length. | the flowlines with no `length_km` value, by `id` | Take each listed flowline's length in km from the source data (NHDPlus LENGTHKM, 3DHP lengthkm), then call again. | `length_missing` |

`lengthkm` (the 3DHP flowline specification, beside `pathlength` and `arbolatesum`; the ENHD v3 network attributes) and `LENGTHKM` (NHDPlusV2, E2NHDPlusV2) are names of `length_km`: the vocabulary carries the alias `lengthkm`, and name alignment compares names in lowercase in both languages (R `align_names`, Python `as_hy`), so either spelling is read as `length_km`.

`needs_topo` and `network_cycle` gain `add_pathlength` in `raised_by`. A flownetwork stops with `needs_one_toid`, added at the M6c run 3 read (H-01) in place of `needs_topo`, whose advice to build toid from fromnode/tonode did not fit it. `network_cycle` is raised by the sort `add_pathlength` calls (`sort_network.md`). `length_missing` was drafted for the stop on a missing `length_km` value (agent-drafted, its text read and accepted 2026-11-09; BACKLOG M6), with a `column` placeholder for the length column as the caller named it; `weight_missing` is not reused, since its text speaks of the weight that decides a confluence.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), by section and attribute name: PlusFlowlineVAA `PathLength`, distance to the terminal flowline downstream along the main path, and `LengthKm`, see NHDFlowline; Appendix A, `PathLength` as the sum of `NHDFlowline.LengthKM` downstream along the main path to the terminus of the network, with the Missouri-to-Mississippi example; NHDFlowline `LengthKM`, feature length in kilometers; QA Check 21, a flowline with `LengthKM` 0; "Example 3: Profile Plots", whose Figure 19, the elevation profile of the Potomac River mainstem, uses `PathLength` as the axis of a river profile.
- R source: `R/add_pathlength.R` (`add_pathlength` and methods), `R/sort_network.R`, `R/hy_classes.R` (`hy_node_to_topo`, `hy_dispatch_error`, `hy_classify_and_redispatch`, `hy_requires`).
- Tests: `tests/testthat/test_add_pathlength.R` (walker.gpkg against NHDPlus `Pathlength`, a whole basin to its terminus; character identifiers).
- Descriptions: `algorithms/sort_network.md` (the order and the cycle stop), `algorithms/add_toids.md` (the `hy_node` conversion), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC I-4, I-6, I-11, K-1, K-4, K-6, K-9, D-4, D-7, D-12, D-13, D-14, D-15, S-6, A-3, A-4, A-9, A-10, A-12; RULES B-1, B-2, B-3, B-4.

## Worked example

Fixture `fixtures/add_pathlength_worked_example.gpkg`, aspatial, INTEGER `id` and `toid`, REAL `length_km`, rows in this order, with `pathlength_km` returned:

| id | toid | length_km | pathlength_km |
| --- | --- | --- | --- |
| 1 | 2 | 1.5 | 9 |
| 2 | 4 | 2 | 7 |
| 3 | 4 | 0.5 | 7 |
| 4 | 5 | 3 | 4 |
| 6 | 3 | 1.25 | 7.5 |
| 5 | 0 | 4 | 0 |

`add_pathlength(x)`. 5 is the outlet: 0. 4 drains to 5: 0 + 4 = 4. 2 and 3 join at 4: each 4 + 3 = 7. 1 drains to 2: 7 + 2 = 9. 6 drains to 3: 7 + 0.5 = 7.5. Each value adds the downstream flowline's length, not the flowline's own. `add_pathlength_worked_example_shuffled` has the rows reversed and returns the same values in reversed order.

## Changes

- 2026-11-06, suite 0.1.0, M6b run 1 unit 5: first description. R changes that land with it, with NEWS:
  - SPEC I-4, RULES B-1 ("a coding detail never silently cuts the network") and B-3 (an accident, fixed in R): a flowline whose `toid` is not an `id` in the table is an outlet with path length 0, whatever the `toid` value. R 1.3.0 treated only the reserved value (`0` or `""`) as an outlet and returned `NA` for a flowline draining outside the table and every flowline above it.
  - RULES B-3 (accident: "an evaluation-depth error"): a flownetwork stops with `needs_topo`; R 1.3.0 recursed until "evaluation nested too deeply".
  - SPEC A-3 and A-5 (`_route` converts a node table on demand; R `hy_node_to_topo`), the `requires` `via`, and RULES B-3 (the R source marked the conversion as intended, "TODO: support hy_node auto-convert via add_toids()"): a node table is converted with `add_toids()`, where R 1.3.0 stopped with advice to call it.
  - A-4, BACKLOG M6 code-table row (D3-70): the `hy_capabilities()` row gains `length_km`, which the function reads.
  - Captured, not changed: rows in input order (D-14), which R already kept; a missing `length_km` returned as missing path length upstream of it (RULES B-1); the R `length_km` stop text, which predates the catalog.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 5 fix round: "terminal" for a `toid` outside the table and "outlet" for the flowline in Definition, Algorithm step 4, Postconditions, and Edge cases (RULES B-4; hydro H-04). The Remedies row for a flownetwork split from the no-`toid` row, with the `downmain` fix (SPEC S-8; hydro H-03, style S-02). The missing-`length_km` Edge case says that no warning is given and no row named, departing from the S-6 weight stop (hydro H-02). Case `add_pathlength_divergence` pins the minor-path value on a node table (hydro H-06). No binding change.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 1 (REVIEW_11062026-M6b-run1 Citations needed, unit 5 H-05 and the References pages): Remedies lists `lengthkm` (3DHP flowline specification, ENHD v3) and `LENGTHKM` (NHDPlusV2, E2NHDPlusV2) as names of `length_km`, both read through the vocabulary alias `lengthkm`; References correct four PDF pages (PlusFlowlineVAA `PathLength` and `LengthKm` p. 55, NHDFlowline `LengthKM` p. 160, QA Check 21 p. 105, the river profile p. 90). No binding change.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 2: a missing `length_km` value stops with `length_missing`, listing the flowlines by `id` in input row order, where the path length of every flowline upstream of it was returned missing (binding: Signature return type, Preconditions, Algorithm steps 2 and 5, Postconditions, Edge cases, Remedies). The description is frozen (RULES P-4) and changes here by disposition (RULES P-1): REVIEW_11062026-M6b-run1 item 4, RULES B-1, SPEC S-6, ROADMAP §4. R changes with NEWS; `add_pathlength_missing_length` becomes a raise case and its expectation layer is removed. Key `length_missing` is drafted.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 2 fix round: Preconditions state which values count as missing, R `NA` or `NaN` and Python `NaN` or `None`, as `add_levelpaths.md` does (hydro H-02). The `length_missing` fix says to take each length in km from the source data, NHDPlus `LENGTHKM` or 3DHP `lengthkm` (hydro H-03). `add_pathlength_missing_length` also lacks the length of headwater 4, whose length no path length reads, so the case stops on 2 and 4 (hydro H-01). The H-02 clause is in a binding bullet and states what R `is.na()` already read as missing; no other binding change.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed): References cite the NHDPlusV2 User Guide by section and attribute name (PlusFlowlineVAA, NHDFlowline, Appendix A heading, QA Check 21), with no page. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 5 unit 1 (REVIEW_11072026-M6b-run4 Citations needed): References cite "Example 3: Profile Plots" (Figure 19, the elevation profile of the Potomac River mainstem) for `PathLength` as the axis of a river profile, in place of the uncited locator. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (RULES P-1, P-2): Remedies aligned to `remedies.json` after the M6c run 3 read (D3-146; unit 3 spec SP-03). Binding-section key rename in Preconditions: a flownetwork stops with `needs_one_toid`, the key manifest case `add_pathlength_flownetwork` gives, in place of `needs_topo`. Algorithm step 1, Edge cases, and Remedies follow.
