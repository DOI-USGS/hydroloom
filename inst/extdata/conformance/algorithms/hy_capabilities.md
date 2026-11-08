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
| `get_confluences` | hy_topo, hy_node | | |
| `add_hydro_location_distance` | hy_topo, hy_node | `aggregate_id`, `length_km` | |
| `index_hydro_location_distance` | hy_topo, hy_node | `aggregate_id`, `length_km` | |
| `get_subpath` | hy_topo, hy_node | `aggregate_id`, `length_km` | |

The last three rows are the aggregate-flowpath group, which reads `aggregate_id` and
`length_km`. `geom` stands for a geometry column: R tests that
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
  `id` is unique, so `hy()` stamps `hy_topo`. Eleven rows are available, and
  `add_divergence`, `add_return_divergence`, and `subset_network` have
  `via = "make_node_topology"`; with `include_conversions = TRUE` (R only) fourteen are
  available. `add_toids` has `via = ""`, since the table has `toid`, and `add_pathlength`
  is not available, since it has no `length_km`, nor `navigate_hydro_network`, since it
  has no `levelpath`. Cases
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

With `include_conversions = FALSE`, fourteen rows are available: `make_node_topology`,
`to_flownetwork`, `sort_network`, `add_topo_sort`, `add_levelpaths`,
`add_streamorder`, `accumulate_downstream`, `check_hy_graph`, `get_bridge_flowlines`,
`navigate_hydro_network`, `add_streamlevel`, `navigate_network_dfs`,
`make_index_ids`, `get_confluences`. The other eleven are not. Of those eleven, `add_divergence`,
`add_return_divergence`, and `subset_network` have `via = "make_node_topology"`; `add_toids`,
`add_pathlength` (the table has no `length_km`), `add_pfafstetter` (it has no
`total_da_sqkm`), and the geometry and aggregate-flowpath rows
have `via = ""`. The fourteen are rows of
R's code table; Python reports only the rows its `@requires` registry holds (B-4). With
`include_conversions = TRUE` (R only) those three become available too, seventeen in all.

## Changes

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior (a
  named logical vector) and stating the ROADMAP §4 change A-4: `hy_capabilities()`
  returns the (`function`, `available`, `via`) frame from a hand-written code table,
  with a testthat test asserting each entry for a manifest function equals that
  function's `requires`. Each case's manifest comment names `changes_with: A-4`; the
  annotation itself is stripped under D3-14, and the A-4 step regenerates the layers in
  the frame shape. Gap with SPEC A-4 and A-16, which
  give `hy_capabilities(x)` and `capabilities(network)`: R has `include_conversions =
  FALSE`, which A-9 keeps on both sides.
- 2026-10-26, suite 0.1.0: review round. The code table takes the phase-1 entries from
  their descriptions, so `sort_network`, `add_topo_sort`, and `check_hy_graph` accept
  `hy_flownetwork` after A-4 (D3-42); Definition states that `available` tests shape,
  not data or argument-named attributes; edge cases for a divergence and for a node
  table without `divergence`.
- 2026-10-26, suite 0.1.0: A-4 landed (`c215e3a`). Hydroloom 1.3.0 returned a named
  logical vector with the same names in the same order (expectation layer `name`,
  `value`, D3-13), built from class and column flags, and with `include_conversions =
  TRUE` set the rows with a `hy_node` via entry on a node input and those with a
  `hy_topo` via entry on a topo input. It reported `sort_network`, `add_topo_sort`, and
  `check_hy_graph` unavailable on a flownetwork. R now walks the `hy_requires` code
  table and returns the frame; all layers were regenerated in the frame shape.
- 2026-10-28, suite 0.1.0: per D3-31 and D3-89, Python `capabilities(network)` takes no
  `include_conversions` argument, as SPEC A-4 and A-16 give it; R keeps the argument.
  The cases that pass `include_conversions = TRUE` stay R only. This closes the A-4 and
  A-16 gap the first entry recorded; the argument now differs between the languages,
  which A-9 does not exempt (D3-31).
- 2026-10-28, suite 0.1.0: M3 close unit 2, H2-01 to H2-03. Python `capabilities` never
  raises; a table with no `id` column has no representation (D3-167). The A-9 gap is
  named in the entry above; the `include_conversions = TRUE` statements in the worked
  example and edge cases are marked R only.
- 2026-10-28, suite 0.1.0: M3 close-out sweep (D3-159, D3-172). Signature, Definition,
  Algorithm, and Postconditions state the A-4 frame in present tense; the 1.3.0 vector
  and steps move to the A-4 entry above. Roxygen quotations follow the current
  `@description`. D-14 is no longer cited, since row order is the code table's (A-4),
  not the input's (decision 7a, D3-177). Algorithm names the D-7 case
  `hy_capabilities_new_hope_node_shuffled`; Edge cases name the zero-row cases
  (H2-04) and the D3-57 ingest raise on a repeated pair. References drop the removed
  testthat name and add `test-conformance-capabilities.R`. No R change in this run
  touches the function.
- 2026-10-29, suite 0.1.0, M3 close run 3, D3-196: on a raw table with a repeated
  (`id`, `toid`) pair, Python `capabilities` returns the `hy_flownetwork` answer and does
  not raise (Preconditions, Edge cases, Remedies).
- 2026-10-29 (M3 close run 3, reader round D3-201): H-02, H-05, H-06, H-07.
- 2026-10-30, suite 0.1.0, M3 close run 4, D3-215: the two `sort_network_dups` cases
  read `sort_network_dups_distinct.gpkg`, which has unique `id` and is `hy_topo`; the
  Divergence edge case keeps `loop2.gpkg` only, and a new edge case states the
  `hy_topo` answer on the distinct NextGen table.
- 2026-11-03, suite 0.1.0, M5 run 4 unit 2 (REVIEW_11032026-run3 item 2, RULES P-1): the
  `add_toids` code-table entry drops its `hy_topo: make_node_topology` via, since
  `add_toids` stops a table that has `toid` (`toid_already_present`). Definition, the
  NextGen edge case and the worked example now give three node rows with
  `via = "make_node_topology"` on a topo input; the regenerated layers are named in the
  M5 Log entry for the unit. No binding section changes.
- 2026-11-04, suite 0.1.0, M5 run 5 unit 1 (REVIEW_11042026 item 2, RULES B-4, P-1):
  the Postcondition on row order states each language's order, R's `hy_requires` order
  and Python's function-name order. The 14 shared cases carry
  `r_only: hy_capabilities.md §Algorithm`, and each has a `generator: [python]` case on
  the same fixture and `args`, id ending `_python`.
- 2026-11-04, suite 0.1.0, M5 run 5 unit 2 (SP-01, SP-02, RULES P-2): the worked
  example's fifteen are stated as R's code table, and Edge cases open with a sentence
  that their row counts and named rows refer to `hy_requires`, with Python reporting
  only its `@requires` registry rows (B-4). No binding section changes.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 2, ROADMAP §4 S-6 row (D3-57, D3-209, RULES B-1): R `hy()` raises `id_toid_pair_repeated` at ingest, as Python does. Cases `hy_capabilities_duplicated_edge` and `hy_capabilities_duplicated_edge_conversions`, whose `prepare: hy` now raises in both harnesses, are dropped and their layers deleted; the duplicated-row and divergence Edge cases are restated. No binding change.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 4 (A-4, BACKLOG M6 code-table row, the `to_flownetwork` row only; RULES P-2): the `to_flownetwork` row of the code table is `algorithms/to_flownetwork.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy_flownetwork` patterns with `divergence` and `levelpath`, in place of 1.3.0's `hy_leveled` with `divergence`. The `to_flownetwork` row of the `new_hope` node and topo cases becomes available; no binding section changes.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 5 (A-4, BACKLOG M6 code-table row, the `to_flownetwork` row; RULES P-2): the `hy_flownetwork` Postcondition, made false by the unit 4 code-table row, names `to_flownetwork` as available on a flownetwork carrying `divergence` and `levelpath`; the `loop2.gpkg` Edge case says why it is not available there. No case or layer changes: no case runs `hy_capabilities` on a flownetwork with those columns.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 1 (BACKLOG M6 row from M6a run 1 unit 2; S-6, RULES B-4, P-1): cases `hy_capabilities_duplicated_id` (`r_only: hy_capabilities.md §Algorithm`) and `hy_capabilities_duplicated_id_python` (`generator: [python]`) run `hy_capabilities` on a valid flownetwork read through `hy()`, `hy_duplicated_id.gpkg`, in place of the dropped `hy_capabilities_duplicated_edge`; the divergence Edge case lists them. Fifteen shared cases now carry `r_only: hy_capabilities.md §Algorithm`. No binding section changes.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 2 (A-4, BACKLOG M6 code-table row, the flownetwork `make_node_topology` via key, D3-70, H-10; RULES P-1, P-2): the `make_node_topology` row is `algorithms/make_node_topology.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with no via, in place of `hy_topo` with `hy_node: add_toids`, a conversion whose result keeps `fromnode` and `tonode` and so stops with `node_topology_present`. The `add_divergence`, `add_return_divergence`, and `subset_network` rows gain `hy_flownetwork: make_node_topology`. The `hy_flownetwork` Postcondition and the Divergence Edge case are restated to match. R layers regenerated: `make_node_topology` loses `via` `add_toids` on `hy_capabilities_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, `_node_bare`, and also `available` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`; on `hy_capabilities_duplicated_id`, `make_node_topology` becomes available and the three `hy_node` rows take `via` `make_node_topology`. No Python layer changes: Python's registry has no `make_node_topology` row yet.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 4 fix round (style S-08; RULES P-2): the Definition sentence on `FALSE` rows names a flownetwork carrying `fromnode` and `tonode`, on which `subset_network` runs natively while its row reports it unavailable. No binding section, case, or layer changes.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the code table gains a `get_bridge_flowlines` row, `algorithms/get_bridge_flowlines.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: to_flownetwork`; R 1.3.0 had no row. The Postcondition on `via` admits `to_flownetwork`; the `hy_flownetwork` Postcondition lists `get_bridge_flowlines`; the worked example's counts become sixteen and nineteen, the Divergence Edge case's seven, the NextGen Edge case's thirteen and sixteen. Every R layer gains the row; Python layers do not change until Python registers the function.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 2 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_levelpaths` row is `algorithms/add_levelpaths.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: add_toids`, since R runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (eight rows) are restated to match, and the Definition no longer lists `add_levelpaths` among the 1.3.0 entries. R layer regenerated: `hy_capabilities_duplicated_id` gains `add_levelpaths` available. No Python layer changes: Python's registry has no `add_levelpaths` row yet.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 5 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_pathlength` row is `algorithms/add_pathlength.md`'s `requires`, the `hy_topo` pattern with `length_km` and `hy_node: add_toids`; R 1.3.0 did not read the column. The worked example's counts become fifteen and eighteen and the NextGen Edge case's twelve and fifteen. R layers regenerated: `add_pathlength` becomes unavailable on `hy_capabilities_leveled`, `_leveled_conversions`, `_empty_network`, `_empty_network_no_conversions`, `_missing_weight`, `_sort_network_dups`, and `_sort_network_dups_conversions`, whose fixtures have no `length_km`. No Python layer changes: Python's registry has no `add_pathlength` row yet.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 4 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_streamorder` row is `algorithms/add_streamorder.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy_flownetwork` patterns with no via, since R reads a node table with every connection and runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (nine rows) are restated to match, and the Definition no longer lists `add_streamorder` among the 1.3.0 entries. R layers regenerated: `add_streamorder` becomes available, with `via` `""` in place of `add_toids`, on `hy_capabilities_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, and `_node_bare`; its `via` becomes `""` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`; it becomes available on `_duplicated_id`. No Python layer changes: Python's registry has no `add_streamorder` row yet.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_streamlevel` row is `algorithms/add_streamlevel.md`'s `requires`, the `hy_topo` pattern with `levelpath` and `hy_node: add_toids`, in place of 1.3.0's `hy_leveled`, since R takes `dn_levelpath` from `toid` and converts a node table that carries `levelpath` alone. The Definition sentence on `FALSE` rows names the tables that carry both `levelpath` and `dn_levelpath`, on which the function runs whatever the row says. R layers regenerated: `add_streamlevel` becomes available on `hy_capabilities_new_hope_topo`, which carries `LevelPathI`; it takes `via` `add_toids` on `_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, and `_node_bare`, and becomes available with that `via` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`. No Python layer changes: Python's registry has no `add_streamlevel` row yet.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 6 fix round (hydro H-08; RULES B-1, P-2): the Definition sentence on `FALSE` rows also names a flownetwork carrying `levelpath` and `downmain`, from which `add_streamlevel` now takes `dn_levelpath`. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 7 fix round (style ST-01; A-3, A-4, D3-70; RULES P-2): the `add_streamlevel` row is `algorithms/add_streamlevel.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `levelpath` and `hy_node: add_toids`, since R and Python run a flownetwork carrying `levelpath` and `downmain` or `dn_levelpath`. The Definition sentence on `FALSE` rows drops the flownetwork and names the `hy` and node tables that carry both columns; the sentence on `TRUE` rows names a flownetwork with `levelpath` alone, which stops (`dn_levelpath_required`). The `hy_flownetwork` Postcondition and the Divergence Edge case name `add_streamlevel` as available only with `levelpath`. No layer changes: no case runs `hy_capabilities` on a flownetwork carrying `levelpath`, and Python's registry row follows in the implementer's fix round.
- 2026-11-07, suite 0.1.0, M6b run 3 unit 8 (A-4, BACKLOG M6 code-table row, D3-70; RULES B-1, P-2): the `add_divergence` row is `algorithms/add_divergence.md`'s `requires`, unchanged (`hy_node`, via `hy_topo, hy_flownetwork: make_node_topology`). The Definition sentence on `FALSE` rows names `add_divergence` beside `subset_network` on a flownetwork carrying `fromnode`/`tonode`, which it now reads natively. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES B-1, P-2): the `add_return_divergence` row is `algorithms/add_return_divergence.md`'s `requires`, unchanged (`hy_node` with `divergence`, via `hy_topo, hy_flownetwork: make_node_topology`). The Definition sentence on `FALSE` rows names `add_return_divergence` beside `add_divergence` and `subset_network` on a flownetwork carrying `fromnode`/`tonode`, which it now reads natively. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 5 unit 4 (A-4, BACKLOG M6 code-table row, D3-33, D3-70, hy_capabilities H-08; RULES P-2): the `add_pfafstetter` row is `algorithms/add_pfafstetter.md`'s `requires`, the `hy_topo` pattern with `topo_sort`, `levelpath`, and `total_da_sqkm` and `hy_node: add_toids`, in place of 1.3.0's `hy_leveled` with no columns. The Worked example's table has no `total_da_sqkm`, so fourteen rows are available, and seventeen with `include_conversions = TRUE`. Eleven R layers change in the `add_pfafstetter` row only: `available` on the leveled, `new_hope` topo, and three conversions cases, `via` on the node-table cases. No binding section changes.
- 2026-11-08, suite 0.1.0, M6c run 1 unit 2 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `accumulate_downstream` row is `algorithms/accumulate_downstream.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: add_toids`, since R runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (ten rows) are restated to match, and the Definition no longer lists the 1.3.0 entry among the `FALSE` rows that run. One R layer changes, `hy_capabilities_duplicated_id`, in the `accumulate_downstream` row only.
- 2026-11-08, suite 0.1.0, M6c run 1 unit 4 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `navigate_hydro_network` row is `algorithms/navigate_hydro_network.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy` patterns with `topo_sort` and `levelpath` and no via, in place of 1.3.0's `hy_topo` with no columns and `hy_node: add_toids`, since the walk reads attributes, not `toid`, and runs on a node table or a plain `hy` table that carries them. Definition states the `hy` pattern; the NextGen Edge case's counts become eleven and fourteen. R layers regenerated: the 19 `hy_capabilities` cases whose input is `hy_topo` without `levelpath`, or a node table (`navigate_hydro_network` now available on New Hope as read and `via` `""` elsewhere). The Python-generated layers move when Python registers the function (unit 5).
