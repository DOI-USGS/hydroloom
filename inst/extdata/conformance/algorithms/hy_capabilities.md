---
requires:
  pattern: [any]
  columns: []
  via: {}
---

# hy_capabilities

## Signature

R: `hy_capabilities(x, include_conversions = FALSE)`. Python: `capabilities(network)`
(ROADMAP §2; A-4 and A-16). Python takes no second argument, since `via` carries what
`include_conversions` reports: `available` is directly callable and `via` gives the one
conversion (D3-31, see Changes).

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | any object; a table in practice | none |
| `include_conversions` | logical; R only | `FALSE` |

Returns a frame with one row per function in the code table, in code-table order (A-4):

| column | type | meaning |
| --- | --- | --- |
| `function` | text (R `character`, Python `str`) | the function's shared name |
| `available` | flag (R `logical`, Python `bool`), never missing | callable on the input |
| `via` | text, never missing; `""` when empty | the one conversion call that makes the function callable |

R returns a `data.frame`; its expectation layer has the three columns above.

Roxygen gives the argument and return prose: "What operations are available for this
network?"; "Returns a data.frame indicating which hydroloom functions can operate on the
input object given its current class and columns."; `x` "object to query.";
`include_conversions` "If TRUE, also marks functions reachable via a single
representation conversion." The `@returns` text gives the three columns.

No kernel is involved (K-1, K-11).

## Preconditions

None. The function accepts any object and never raises; `requires` is `[any]`. No
representation check and no conversion is applied to the input.

In R the representation is read from the class `hy()` stamped (`hy_topo`, `hy_leveled`,
`hy_node`, `hy_flownetwork`); a table that has not been through `hy()` has none, whatever
its column names. In Python the representation is `representation(network)` computed
from the columns (A-2), since no class rides on a frame (I-14). `representation` raises
`no_id_column` on a table with no `id` column (D3-162); `capabilities` does not raise
there but treats the table as having no representation, so only rows whose pattern is
`any` can be available and every `via` is `""` (D3-167). On a raw table holding a
repeated (`id`, `toid`) pair, which `as_hy` raises on (`id_toid_pair_repeated`, D3-57),
`capabilities` does not raise either: the repeated `id` makes the table a flownetwork,
and it returns the `hy_flownetwork` answer (D3-196).

## Definition

Each row reports whether one hydroloom function can run on the input as it stands, and
if not, which single representation conversion would let it run. The answer comes from
a code table, one entry per function, holding that function's `requires` (pattern,
columns, via; S-8). Neither package reads the manifest at runtime; a testthat test (R,
`test-conformance-capabilities.R`) and `test_api.py` (Python) assert that each code-table entry whose function is listed in
the manifest equals the `requires` front matter of that function's description (A-4,
D3-33). Functions in the manifest with no code-table entry (`hy`, `hy_reverse`, and the
other name and class helpers) are not checked.

`available` tests the representation and the fixed columns in `columns`. It does not
test attributes a function reads through an argument (the name and weight of
`add_levelpaths`, the variable of `accumulate_downstream`), and it does not test the
data: a network with repeated edges or missing values is reported by its pattern alone.
A `TRUE` row says the function accepts the input's shape, not that the call succeeds:
a flownetwork with `levelpath` and neither `downmain` nor `dn_levelpath` reports
`add_streamlevel` available, and the call stops (`dn_levelpath_required`).
A `FALSE` row does not say the call fails: a `hy_topo` that keeps `fromnode`/`tonode`
reports `add_divergence`, `add_return_divergence`, and `subset_network` unavailable
though they run through the node downcast (D3-32), a `hy_flownetwork` that carries
`fromnode`/`tonode` reports `add_divergence`, `add_return_divergence`, and
`subset_network` unavailable though they run there natively,
while its `via`, `make_node_topology`, stops on that input (`node_topology_present`),
`add_streamlevel` runs on any table that carries `levelpath` and `dn_levelpath`, a
`hy` table or a node table included, while its row reports those two unavailable.

The code table, in row order; in R it is `hy_requires` in `R/hy_classes.R`. Each
phase-1 entry is its description's `requires` (D3-42); the other entries keep hydroloom
1.3.0's predicates until their descriptions land in M6 (D3-70):

| function | pattern | columns | via |
| --- | --- | --- | --- |
| `add_toids` | hy_node | | |
| `make_node_topology` | hy_topo, hy_flownetwork | | |
| `to_flownetwork` | hy_topo, hy_node, hy_flownetwork | `divergence`, `levelpath` | |
| `sort_network` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `add_topo_sort` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `add_levelpaths` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `add_pathlength` | hy_topo | `length_km` | hy_node: `add_toids` |
| `add_streamorder` | hy_topo, hy_node, hy_flownetwork | | |
| `accumulate_downstream` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `check_hy_graph` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `get_bridge_flowlines` | hy_topo, hy_flownetwork | | hy_node: `to_flownetwork` |
| `navigate_hydro_network` | hy_topo, hy_node, hy | `topo_sort`, `levelpath` | |
| `add_pfafstetter` | hy_topo | `topo_sort`, `levelpath`, `total_da_sqkm` | hy_node: `add_toids` |
| `add_streamlevel` | hy_topo, hy_flownetwork | `levelpath` | hy_node: `add_toids` |
| `add_divergence` | hy_node | | hy_topo, hy_flownetwork: `make_node_topology` |
| `add_return_divergence` | hy_node | `divergence` | hy_topo, hy_flownetwork: `make_node_topology` |
| `subset_network` | hy_node | | hy_topo, hy_flownetwork: `make_node_topology` |
| `navigate_network_dfs` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `make_index_ids` | hy_topo, hy_flownetwork | | hy_node: `add_toids` |
| `make_attribute_topology` | any | `geom` | |
| `index_points_to_lines` | any | `geom` | |
| `get_confluences` | hy_topo, hy_node | `aggregate_id`, `length_km` | |
| `add_hydro_location_distance` | hy_topo, hy_node | `aggregate_id`, `length_km` | |
| `index_hydro_location_distance` | hy_topo, hy_node | `aggregate_id`, `length_km` | |
| `get_subpath` | hy_topo, hy_node | `aggregate_id`, `length_km` | |

The last four rows are the aggregate-flowpath group, which reads `aggregate_id` and
`length_km`; the `get_confluences` row is `algorithms/get_confluences.md`'s `requires`. `geom` stands for a geometry column: R tests that
the input is an `sf` object; Python tests for a geometry column (G-14).

For a function `f` and input with representation `r`:

- `f` is directly callable when `r` satisfies `f`'s pattern and every column in `f`'s
  `columns` is present. `hy_leveled` satisfies `hy_topo` (A-3). A pattern of `any` is
  satisfied by every input, including one with no representation. A pattern of `hy` is
  satisfied by the plain `hy` representation, a table `hy()` names but cannot place in
  the other four. R's `inherits()` also matches `hy_topo`, `hy_leveled`, and `hy_node`,
  which inherit from `hy`, and Python's does not, so a pattern that lists `hy` lists
  `hy_topo` and `hy_node` too and both languages agree. No pattern of `hy` is satisfied
  by a `hy_flownetwork`.
- `via` is the entry of `f`'s via map for `r` (with the same subsumption) when `f` is not
  directly callable, and `""` otherwise or when the map has no entry for `r`. The via
  entry is reported without testing `f`'s columns.
- `available` is "directly callable" when `include_conversions` is `FALSE`, and
  "directly callable or `via` is not `""`" when it is `TRUE`. Python's `available` is
  always "directly callable", the R `FALSE` call.

## Algorithm

R and Python, for each code-table entry in order:

1. Test the pattern against the input's representation. R reads it by `inherits()` on
   the class `hy()` stamped (D3-32); Python computes `representation(network)` once, and
   a table with no `id` column has none (D3-167).
2. Test each column in `columns`; `geom` is the `sf` class in R and a geometry column in
   Python. The entry is directly callable when both tests pass.
3. Take `via` from the via map key the representation satisfies, `""` when no key does,
   and set it to `""` where the entry is directly callable. Each via map has at most one
   key.
4. In R, `available` is the direct result, or the direct result or `via != ""` when
   `include_conversions` is `TRUE`. In Python it is the direct result.

R returns `data.frame(function, available, via)`. The R code table is hand-written in
`R/hy_classes.R`; the Python one is the `@requires` registry the decorator fills (A-3).

Row order is the code-table order of A-4, never the input's row order, and the output
does not depend on input rows beyond the `id` uniqueness test inside `representation`
(D-7). Case `hy_capabilities_new_hope_node_shuffled` holds the D-7 pair of
`hy_capabilities_new_hope_node` and stores the same frame. No tie rule or sentinel
applies. No CSR index is built.

## Postconditions

- The output has one row per code-table entry; `function` is unique and in code-table
  order (A-4): in R the order of `hy_requires`, in Python ascending code-point order of
  the `function` value over the `@requires` registry (B-4).
- `available` and `via` are never missing.
- With `include_conversions = FALSE` in R, and always in Python, `via != ""` implies
  `available` is `FALSE`.
- With `include_conversions = TRUE` (R only), `available` is the `FALSE`-call
  `available` or `via != ""`, row by row; `via` is the same for both calls.
- Every non-empty `via` is `add_toids`, `make_node_topology`, or `to_flownetwork`.
- On an input with no representation, only rows whose pattern is `any` can be `TRUE`, and
  every `via` is `""`.
- On a `hy_flownetwork` input, `available` is `TRUE` for `sort_network`,
  `add_topo_sort`, `add_levelpaths`, `add_streamorder`, `accumulate_downstream`, `check_hy_graph`, `get_bridge_flowlines`, `navigate_network_dfs`,
  `make_index_ids`, and `make_node_topology`, for `to_flownetwork` when the input carries `divergence` and
  `levelpath`, and for `add_streamlevel` when it carries `levelpath`; `FALSE` for every other row not of pattern `any`; and `via` is
  `make_node_topology` on the `hy_node` rows and `""` on every other row (D3-42, D3-70).
- The output is unchanged by any permutation of the input rows (D-7).
- The input is not modified (A-8).

## Complexity

O(f) time and space in the number of code-table entries, plus the cost of reading the
representation: O(1) in R (class test), O(n) in Python (`id` uniqueness).

## Edge cases

Row counts and named rows below refer to R's code table (`hy_requires`); Python reports
only the rows its `@requires` registry holds (B-4).

- One flowline: after `hy()` on `single_flowline.gpkg` (which has `toid` and node
  columns) the input is `hy_topo`, so the hy_topo rows are available and the node rows
  are not, though the table carries `fromnode`/`tonode`. When a table has both `toid`
  and node columns, `classify_hy` stamps `hy_topo`.
- No connections (all terminals): the representation alone decides; `toid` values are
  not read.
- Zero rows: after `hy()`, `hy_topo`; the same output as any `hy_topo` without node
  columns. The output's row count is the code table's, not the input's. Case
  `hy_capabilities_empty_network_no_conversions` is the call Python can run;
  `hy_capabilities_empty_network` passes `include_conversions = TRUE` and is R only.
- Duplicated row (the 1 → 2 row of `duplicated_edge.gpkg` repeated): the repeated
  (`id`, `toid`) pair is a data error that raises at ingest in `hy()` and `as_hy` under
  D3-57, in both languages (ROADMAP §4 S-6 row), so an R call on `hy()` output never
  sees it. Python `capabilities` on the table as read returns the flownetwork answer and
  does not raise (D3-196). No R case: the two cases that ran `hy()` in `prepare` on this
  fixture were dropped when `hy()` began to raise.
- Divergence (repeated `id` with distinct `toid`, `loop2.gpkg`, `hy_duplicated_id.gpkg`):
  `hy_flownetwork`; the call returns with the ten flownetwork rows available, `via`
  `make_node_topology` on the three `hy_node` rows and `""` elsewhere; the table has no
  `divergence` or `levelpath`, so `to_flownetwork` and `add_streamlevel` are not
  available. Cases `hy_capabilities_duplicated_id` and
  `hy_capabilities_duplicated_id_python` on `hy_duplicated_id.gpkg`.
- Real NextGen table (`sort_network_dups_distinct.gpkg`, which is
  `sort_network_dups.gpkg` with its three repeated (`id`, `toid`) pairs removed): every
  `id` is unique, so `hy()` stamps `hy_topo`. Ten rows are available, and
  `add_divergence`, `add_return_divergence`, and `subset_network` have
  `via = "make_node_topology"`; with `include_conversions = TRUE` (R only) thirteen are
  available. `add_toids` has `via = ""`, since the table has `toid`, and `add_pathlength`
  is not available, since it has no `length_km`, nor `navigate_hydro_network`, since it
  has no `levelpath`, nor `get_confluences`, since it has no `aggregate_id`. Cases
  `hy_capabilities_sort_network_dups` and
  `hy_capabilities_sort_network_dups_conversions` (D3-57, D3-210).
- Node table without a `divergence` column (`divergence_no_attribute.gpkg`):
  `add_divergence` is available and `add_return_divergence` is not, by its `columns`
  gate; with `include_conversions = TRUE` (R only) it stays unavailable, since its via
  map has no `hy_node` entry.
- Not passed through `hy()` (R): no representation; only `make_attribute_topology` and
  `index_points_to_lines` can be `TRUE`, and only on an `sf` input.
- Missing weight, zero-length line, empty name: not read.

## Remedies

none. Python `capabilities` does not raise `no_id_column` on a table with no `id`
column (D3-167), nor `id_toid_pair_repeated` on a repeated (`id`, `toid`) pair (D3-196).

## References

- `R/hy_classes.R`: `hy_capabilities()`, `classify_hy()`, `as_hy_node()`, and the
  `hy_topo`, `hy_leveled`, `hy_node`, `hy_flownetwork` documentation pages.
- `tests/testthat/test_hy_classes.R`: "hy_capabilities reports aggregate flowpath
  functions on node input"; `tests/testthat/test-conformance-capabilities.R`:
  "hy_capabilities code table equals the manifest requires".
- SPEC A-2, A-3, A-4, A-8, A-9, A-16, D-7, G-14, I-14, K-1, K-11, S-4, S-7, S-8;
  ROADMAP §2 and §4; milestone decisions D3-01 to D3-03, D3-13, D3-14, D3-31, D3-32,
  D3-33, D3-42, D3-46, D3-57, D3-70, D3-89, D3-162, D3-167, D3-177, D3-196, and D3-210.

## Worked example

Fixture `fixtures/capabilities_leveled.gpkg`, aspatial, run after `hy()` (case
`prepare`), which stamps `hy_leveled`:

| id | toid | topo_sort | levelpath | levelpath_outlet_id | divergence |
| --- | --- | --- | --- | --- | --- |
| 1 | 2 | 3 | 1 | 3 | 0 |
| 2 | 3 | 2 | 1 | 3 | 0 |
| 3 | 0 | 1 | 1 | 3 | 0 |

With `include_conversions = FALSE`, thirteen rows are available: `make_node_topology`,
`to_flownetwork`, `sort_network`, `add_topo_sort`, `add_levelpaths`,
`add_streamorder`, `accumulate_downstream`, `check_hy_graph`, `get_bridge_flowlines`,
`navigate_hydro_network`, `add_streamlevel`, `navigate_network_dfs`,
`make_index_ids`. The other twelve are not. Of those twelve, `add_divergence`,
`add_return_divergence`, and `subset_network` have `via = "make_node_topology"`; `add_toids`,
`add_pathlength` (the table has no `length_km`), `add_pfafstetter` (it has no
`total_da_sqkm`), the geometry rows, and the four aggregate-flowpath rows (it has no
`aggregate_id`) have `via = ""`. The thirteen are rows of
R's code table; Python reports only the rows its `@requires` registry holds (B-4). With
`include_conversions = TRUE` (R only) those three become available too, sixteen in all.
