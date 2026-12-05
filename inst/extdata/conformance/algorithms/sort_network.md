---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: add_toids
---

# sort_network

## Signature

R: `sort_network(x, split = FALSE, outlets = NULL)`, with methods for `data.frame`, `hy`, `hy_node`, `hy_topo`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` | table (data.frame, tibble, or sf) | required |
| `split` | flag: R `logical` length one, Python `bool` | `FALSE` / `False` |
| `outlets` | identifiers, the type of `id`; any length | `NULL` / `None` |

Python (ROADMAP §2, SPEC A-16): `sort_network(network, *, split=False, outlets=None)`, returning a DataFrame, or a GeoDataFrame when the input is one (A-8). `network` is R's `x` (A-9). No A-9 gap: A-16 matches R.

Return: the input rows, reordered, with one column added when `split = TRUE`. With `outlets = NULL` every row is returned; with `outlets`, only the rows of the networks above those outlets (Postconditions).

| column | type | when |
| --- | --- | --- |
| every input column | its input name and type | always |
| `toid` | identifier, the type of `id` | always; added by `add_toids` on the node route |
| `terminal_id` | identifier, the type of `id` (I-1, I-2; R converts with `as(<names>, class(id))`, so `integer` or `character` as `id` is) | `split = TRUE` |

Row order is the output (D-4, S-4 `order: exact`). R places `id`, `toid` first and `terminal_id` after the other attributes, geometry last; column position is not contract (D-14). A `data.frame` input returns with its input column names and no hydroloom class. An `hy` input returns `hy_topo` for `hy_topo` input and `hy_flownetwork` for flownetwork input. Python returns no class; `representation(network)` gives the pattern (A-2).

Conformance compares every returned column on every case except those that list `columns:` in the manifest (the `new_hope*.gpkg`, `nhdplushr.gpkg`, and `network.gpkg` cases, D3-185, D3-189), which compare the identifier, `toid`, and with `split = TRUE` `terminal_id`; row order and row count are compared on every case.

No named kernel (K-6, K-11). The walk is an unnamed, language-local kernel below the K-1 boundary.

## Preconditions

The input, after `hy()` (R) or `as_hy` (Python), must be one of:

- `hy_topo` (unique `id` with `toid`; `hy_leveled` satisfies it, A-3). Checks, in order: the `id`/`toid` type check (warning `id_toid_type_mismatch` when one is character and the other is not; `hy()` gives `id` and `toid` one type, I-2 with D3-06, so the warning cannot fire on input that came through `hy()`), then the cycle check (D-8): the cycle check of `check_hy_graph` (its Algorithm steps 4 to 8; R internal `check_cycles_internal()`) runs strongly connected components over the `id`/`toid` graph, and any component larger than one, or any self-loop, stops `sort_network` with `network_cycle` before any sorting. The problem rows carry `component`, and a size-two component also `reciprocal`, in `check_hy_graph`'s return.
- `hy_flownetwork` (repeated `id` with `toid`, I-6). The same type check and the same cycle check (D-8, D3-41): any cycle stops `sort_network` with `network_cycle` before any sorting.
- `hy_node` (no `toid`, `fromnode`/`tonode`): converted by `add_toids(x)` (default `return_dendritic = TRUE`, so `divergence` is then required, `divergence_required`), with an R `message()`; Python converts through `_route` silently (A-3, A-12). The conversion also stops where `divergence` is missing on some rows (`divergence_missing`) or a divergence has no main path or more than one (`divergence_coding_invalid`) (D3-56, D3-72). Two codings it tolerates with a warning are under Edge cases. The result is `hy_topo` or, where `add_toids` keeps two downstream rows, `hy_flownetwork`.
- Anything else (no `toid` and no node columns): stop with the representation guidance (`needs_topo`).

An `outlets` value that is not an `id` stops with `outlet_not_in_network`, one absent value among present ones included (D-4 row of ROADMAP §4, D3-51, D3-154).

## Definition

Roxygen: given a network with an id and toid, returns a sorted and potentially split set of output. Sort is from top to bottom so traversing the response from top to bottom will go from upstream to downstream. Can also be used as a very fast implementation of upstream with tributaries navigation. The full network from each outlet is returned in sorted order. If a network includes diversions, all flowlines downstream of the diversion are visited prior to continuing upstream. `split`: if TRUE, the result will be split into independent networks identified by the id of their outlet; the outlet id of each independent network is added as a "terminal_id" attribute. `outlets`: if specified, only the network emanating from these outlets will be considered and returned; if outlets does not include all outlets from a given network containing diversions, a partial network may be returned.

As a property (D-4), for a network without repeated `id`: the output is the concatenation, over outlets in ascending identifier byte order, of each outlet's block, where the block of flowline f is the blocks of the flowlines whose `toid` is f, in ascending identifier byte order of those flowlines, followed by f. Every flowline therefore follows everything upstream of it, and the flowlines upstream of f together with f are contiguous. Here and throughout, "upstream of f" means reachable from f by following `toid` backward, not physically upstream: on the `hy_node` route `add_toids` keeps only the main path at each divergence, so a minor path begins as a headwater of its own run, and the flowline above the divergence is not guaranteed to precede it (the `divergence_attribute` order in Worked example shows this). Identifier byte order is the order of the decimal strings (I-1, D-1): integer `id` 100 precedes 2. `sort_network` reads `id` and `toid` only. A flownetwork follows the procedure in Algorithm, which reduces to this property where no `id` repeats.

The order is the one NHDPlus encodes in hydrologic sequence (`Hydroseq`, a number that decreases downstream; NHDPlus `hydroseq` and 3DHP `hydrosequence` are `topo_sort` aliases, D3-51, add_topo_sort H-04): sorting a dendritic NHDPlus table by descending `Hydroseq` also puts every flowline after everything upstream of it. The two orders share that partial order and break ties differently, so they need not agree row for row. With `outlets = NULL` on a network without repeated `id`, `terminal_id` plays the part of NHDPlus `TerminalPa`, which identifies each flowline's terminal flowline by the terminal flowline's `Hydroseq`; here it is the terminal flowline's `id`.

## Algorithm

1. Route (Preconditions): `data.frame` method runs `hy()`, dispatches, and restores input names (`hy_as_dataframe`); `hy` re-dispatches on the class; `hy_node` converts with `add_toids`. Python `_as_hy`, `_route`, `_hy_reverse` (A-3, A-17). Geometry is set aside and joined back by `id` after the sort (R `get_hyg`/`put_hyg`).
2. Checks (Preconditions): `check_hy_outlets(x, fix = FALSE)`, then the cycle check of `check_hy_graph` (its steps 4 to 8; R internal `check_cycles_internal()`) on both patterns (D-8, D3-41).
3. Outlets check: with `outlets`, stop with `outlet_not_in_network` if any value is not an `id`, before the index is built (D3-154). Build the index in both directions over distinct (`id`, `toid`) pairs: `make_index_ids(mode = "both")`, a CSR pair in Python (K-2, K-3), R's padded `make_index_ids_impl` list. Dense position follows first appearance of each `id`; it is not contract. A downstream connection to a `toid` outside the network counts toward a flowline's downstream count. `make_index_ids` leaves such connections out of its index (D3-76), so the sort counts them itself (D3-155); R's index keeps the outside slot, and its count includes it.
4. Starts. With `outlets = NULL`: every `id` with at least one row whose `toid` is not an `id` (I-4; the value is not consulted, so `0`, `""`, `-1`, `NA`, or an unmatched identifier all mark an outlet). A network with no outlet holds a cycle, which step 2 stops first (D3-106). With `outlets`: the `id` values in `outlets`.
5. Walk, below the K-1 boundary on dense positions. Each flowline holds a countdown initialized to its number of distinct downstream connections. For each start in the start order, push it and walk depth-first with a LIFO stack: pop a flowline, give it the next visit number, then for each upstream flowline u, in the upstream order: if u's countdown is 1, push u; otherwise decrement it. A flowline is thus pushed only from the visit of its last downstream connection, so on a flownetwork every downstream path is visited before continuing upstream. A start is visited when its turn comes whether or not its countdown is spent; with `outlets` naming two flowlines of one network, the inner one is visited twice and keeps its later visit number where the outer one's walk spends its countdown, and once otherwise (Edge cases). A walk visits its start and each flowline that drains to a flowline it visits once the walks so far, this one included, have visited that flowline's downstream flowlines as many times as it has downstream connections, a downstream flowline visited by two walks counting twice; the countdown carries this count from one walk to the next. Unless a walk visits another start, as with `outlets` naming one flowline upstream of another, no flowline is visited by two walks, so a flowline other than a start is visited only when every one of its downstream connections is visited by this walk or an earlier one, and a `toid` outside the table or a downstream flowline no walk reaches keeps it out (D3-155). When a walk does visit another start, it visits flowlines of that start's drainage a second time, and that second count can take in a flowline whose other downstream connection no walk visits (Edge cases, case `sort_network_branch_leaves_outer_basin`). Within one walk each flowline is visited once, after every one of its downstream flowlines that walk visits: both languages first find the walk's flowlines with the countdowns as carried, then walk them with each countdown set to the flowline's downstream connections among them (case `sort_network_braids_nested_outlet`). R stops with `sort_runaway` if the loop runs more than 2n steps (a guard).
6. Tie rules, binding (D-4): starts are taken in descending identifier byte order and the upstream order is ascending identifier byte order, so the reversed visit order of step 7 puts outlets and siblings in ascending order (Definition). The order of the `outlets` argument is not read (D3-50). The upstream order is the sort's own and equals the D-5 adjacency order of the `from` index (D3-40); in R `sort_froms_by_rank` orders the padded upstream matrix by the identifier as character (D-1), ranked by `id_byte_rank` in C locale.
7. Output: keep rows whose `id` was visited, in descending visit number (the reverse of the visit order: upstream first). Rows sharing one `id` stay contiguous and are ordered by `toid` in identifier byte order. Rows equal in both `id` and `toid` keep input order (D-3, stable sorts).
8. With `outlets = NULL` every `id` is visited: only a cycle leaves a flowline unvisited, and step 2 stops on it first, so no warning is raised (D3-107). With `outlets`, flowlines outside the named outlets' networks are left out, with no warning.
9. With `split = TRUE`: `terminal_id` is the start from whose walk the flowline was visited, joined by `id`. If any flowline was visited twice (step 5), stop with `split_outlets_overlap`.
10. R re-classifies the result (`classify_hy`) on the `hy_topo` route.

Sentinel (K-4): the stack and the dense upstream view use −1 in Python; R's body uses 0 in its stack and `NA` in the padded matrix, and the D-4 ranking adds no sentinel. D rules relied on: D-1, D-3, D-4, D-5 (D3-40), D-7, D-8 (both patterns), D-14. Nothing depends on randomness or scheduling (D-15).

## Postconditions

- Every output row is an input row with its values unchanged; `terminal_id` is the only added column.
- The set of output `id` values is the set reached from the starts; with `outlets = NULL` it is every input `id`, and the output row count equals the input row count.
- On a network without repeated `id`, every flowline's row comes after the rows of every flowline upstream of it; on a flownetwork, every flowline comes after every flowline upstream of it, except that the block of a flowline with a downstream connection outside the table can land below its in-network downstream flowline (Edge cases), and with `outlets` so can the block of a named flowline with a downstream connection the walks do not reach.
- Rows sharing an `id` are contiguous.
- No repeated `id` (D-4): for siblings a and b (same `toid`) with a before b in identifier byte order, every row of a's block precedes every row of b's block; outlet blocks appear in ascending identifier byte order of the outlets.
- Rows sharing an `id` are in identifier byte order of `toid` (D-4).
- Idempotent, `sort_network(sort_network(x))` equals `sort_network(x)`; permutation-invariant without re-sorting, a row-permuted input gives the same output in the same order, except that rows equal in `id` and `toid` but different elsewhere keep their relative input order (D-4, D-7).
- `hy_topo` or `hy_flownetwork` input: no output exists for a network with a cycle; the call stops (D-8, D3-41).
- No output exists when an `outlets` value is not an `id`; the call stops (D3-51, D3-154).
- Zero-row input gives zero-row output with every input column and, with `split = TRUE`, `terminal_id`, each typed (I-11, D3-46; cases `sort_network_empty_network` and `sort_network_empty_network_split`).
- With `split = TRUE`, `terminal_id` is constant over each block and equals the `id` of a start; with `outlets = NULL` it is an outlet's `id`.
- `terminal_id` has the type of `id` and no missing value.

## Complexity

The walk is O(n + m) time and O(n + m) space for n distinct `id` values and m distinct (`id`, `toid`) pairs. The D-4 ordering adds O(m log m) for the adjacency sort; the final reorder is O(r log r) for r rows.

## Edge cases

- One flowline: returns its row; with `split = TRUE`, `terminal_id` is its `id`.
- No connections (every row an outlet): the rows in ascending identifier byte order (S-6: `all_terminals` gives 100, 2, 30, 4, 7).
- A flowline with no connections inside a larger network: it is its own outlet block, placed by its identifier among the outlets.
- A duplicated row (repeated `id` and `toid`) stops at ingest in R and Python (`id_toid_pair_repeated`, S-6, D3-57, ROADMAP §4 S-6 row): case `sort_network_duplicated_edge` asserts the error on `duplicated_edge.gpkg`. `sort_network_dups` carries one NextGen flowpath on several rows with the same `id` and `toid` and different `divide_id` or `poi_id`; a flowpath has one catchment, so D3-57 treats those rows as a defect in the fixture, and case `sort_network_sort_network_dups` asserts the same error (with `hy_duplicated_edge_pair_repeated` and `hy_sort_network_dups_pair_repeated` under `hy`). Its distinct rows are sorted by `sort_network_sort_network_dups_distinct`.
- Zero rows: zero rows with every column typed, in both languages (I-11, D3-46).
- No outlet (every flowline in a cycle): stops with `network_cycle` on both patterns (D-8, D3-41).
- `outlets` naming a value that is not an `id`: stops with `outlet_not_in_network`, also when other values are `id`s (D3-154).
- A divergence with one branch leaving the table and one inside it: a distributary that reaches the coast or crosses a processing-unit boundary while its other branch stays in the basin. The diverging flowline is a start (step 4), and the basin outlet's walk never pushes it: the outside connection counts toward its countdown and is never visited, so that walk leaves the countdown at 1 (step 3, D3-155). Two consequences: with `split = TRUE` the diverging flowline and the whole drainage above it get the diverging flowline's `id` as `terminal_id`, not the basin outlet's; and that block can land below its in-network downstream flowline, so a downstream accumulation in output order can reach that flowline before the drainage above is added. That happens where the diverging flowline's `id` sorts after, in identifier byte order, the `id` of the outlet whose walk reaches its in-network downstream flowline: starts are walked in descending byte order (step 6) and the output reverses the walk, so the later-sorting start's block comes last. Fixture `sort_divergence_leaves.gpkg` (2 diverges to 3 inside and to 9 outside) returns 1, 4, 2, 2, 3, with `terminal_id` 3 on id 3 and 2 elsewhere: "2" sorts before "3", so the block of 2 lands above 3 (cases `sort_network_divergence_leaves`, `_split`). Fixture `sort_divergence_leaves_relabelled.gpkg` (the same network with 2 relabelled 5) returns 3, 1, 4, 5, 5, with `terminal_id` 3 on id 3 and 5 elsewhere: "5" sorts after "3", so the block of 5 lands below 3 (cases `sort_network_divergence_leaves_relabelled`, `_relabelled_split`). This is captured behavior (D3-71, D3-155). `navigate_network_dfs` binds the same reading of the outside branch (D3-59).
- `outlets` naming a diverging flowline and the outlet below only one of its branches: the named flowline is a start (step 4), and the walk from the other outlet never pushes it, because its connection to the branch not walked leaves its countdown at 1. Its block then lands wherever its start falls in the start order, which can be below its in-network downstream flowline. With 9 diverging to 2 (which flows to the outlet 1) and to 3 (which flows to the outlet 4), and `outlets` naming 9 and 1, the output is 2, 1, 9, 9: "9" sorts after "1", so 9's walk comes first (step 6) and its block comes last, below 2. Flowlines 3 and 4 are left out. With `split = TRUE`, 9 gets `terminal_id` 9 and 1 and 2 get 1; 9 is visited once, so `split_outlets_overlap` does not stop the call. This is captured behavior (D3-216).
- `outlets` naming 1 and 9, where 9 drains through 2 to the outlet 1 and 5, above 9, diverges to 9 and to 3, with 6 draining to 5. When 3 bypasses 9 and rejoins at 2 (fixture `sort_bypass_nested_outlet.gpkg`), the output is 6, 5, 5, 3, 9, 2, 1, the order `outlets` 1 alone or none returns (case `sort_network_bypass_nested_outlet`). When 3 instead leaves the basin of 1 for the outlet 7 (fixture `sort_branch_leaves_outer_basin.gpkg`), the output is 6, 5, 5, 9, 2, 1: 9's walk comes first and spends one of 5's two downstream connections, then 1's walk visits 9 again and takes in 5 and 6, though 3 and 7 are left out (step 5; case `sort_network_branch_leaves_outer_basin`). With `outlets` 1 alone the same network returns 9, 2, 1. Naming an inner outlet can therefore add flowlines above it whose other branch leaves the outer outlet's basin. Both languages return this; it is captured behavior (D3-155).
- A coastal terminal beside an inland one below one divergence: each is an outlet (I-4) and its own `terminal_id` (case `sort_network_coastal_inland_split`: `terminal_id` 5, 6, and 8 for a separate network ending inland). Drainage above the divergence takes the `terminal_id` of the terminal whose `id` sorts first in identifier byte order, whichever branch is the main path: 1 and 2 take 5.
- Tolerated with a warning, on the node route: a clipped network where the main path of a divergence lies outside the table and only the minor path (coded 2) is inside. `add_toids` connects the flowline above to the lone minor path and warns `divergence_minor_only_path`, naming those flowlines by `id` (D3-158; `algorithms/add_toids.md` Edge cases); the flowline above is then not an outlet, and the sort places it above the minor path as for any other flowline. The conformance case `add_toids_divergence_minor_only` asserts the warning only.
- Tolerated with a warning, on the node route: at a split that passes the coding check, a main path coded 0 is read as the main path, and `add_toids` warns `divergence_zero_main_path`, naming it by `id` (D3-174). The conformance case `add_toids_divergence_zero_main` asserts the warning only.
- Missing weight, zero-length line, empty name: not applicable; those columns pass through.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no `toid` and no node columns | `needs_topo` |
| node table with no `divergence` column | `divergence_required` |
| node table with `divergence` missing on some rows (through `add_toids`) | `divergence_missing` |
| node table with a divergence coded without one main channel (through `add_toids`) | `divergence_coding_invalid` |
| node table with a split whose main channel is coded 0 (warning, through `add_toids`; key drafted, D3-180) | `divergence_zero_main_path` |
| node table with a lone downstream flowline coded 2 (warning, through `add_toids`; key drafted, D3-180) | `divergence_minor_only_path` |
| cycle in the network | `network_cycle` |
| `id` and `toid` of different types (warning) | `id_toid_type_mismatch` |
| `split = TRUE` with nested outlets | `split_outlets_overlap` |
| an `outlets` value that is not an `id` | `outlet_not_in_network` |
| walk did not end (guard) | `sort_runaway` |

`sort_missed_features` was removed at the M6c run 3 read; `no_outlet` still lists `sort_network` in `raised_by`, though the function no longer raises it (D3-106).

## References

- R source: `R/sort_network.R` (`sort_network` and methods, `sort_network_impl`, `id_byte_rank`, `sort_froms_by_rank`), `R/check_hy_graph.R` (`check_hy_graph`, `check_hy_outlets`), `R/make_index_ids.R` (`make_index_ids_impl`, `make_to_dt`, `make_from_dt`), `R/hy_classes.R` (`hy_as_dataframe`, `hy_classify_and_redispatch`, `hy_node_to_topo`, `hy_dispatch_error`, `hy_guidance_topo`), `R/utils.R` (`is_outlet`, `get_hyg`, `put_hyg`).
- Tests: `tests/testthat/test_sort_network.R`, `tests/testthat/test_outlet_conventions.R`, `tests/testthat/test_hy_classes.R`.
- Descriptions: `algorithms/add_toids.md` (node route), `algorithms/hy_capabilities.md` (code table row).
- NHDPlus hydrologic sequence (`Hydroseq`): McKay, L., and others, 2012, NHDPlus Version 2: User Guide, U.S. Environmental Protection Agency (Value Added Attributes).
- DESIGN "Sibling order in `sort_network` by identifier alone"; SPEC I-1, I-2, I-4, I-6, I-11, D-1, D-3, D-4, D-5, D-7, D-8, D-14, D-15, K-1 to K-4, S-6, A-3, A-9, A-10, A-12, A-16.

## Worked example

Fixture `fixtures/sort_siblings.gpkg`, aspatial, INTEGER columns:

| id | toid |
| --- | --- |
| 30 | 4 |
| 2 | 4 |
| 10 | 4 |
| 4 | 5 |
| 5 | 0 |

Three siblings (30, 2, 10) flow to 4, which flows to the outlet 5. `sort_network(x)` returns `id` 10, 2, 30, 4, 5: siblings in identifier byte order ("10" < "2" < "30"), then 4, then 5 (D-4). Any row permutation of the input returns the same order (`sort_siblings_permuted.gpkg`). With `split = TRUE` every `terminal_id` is 5.

A second check on `divergence_attribute.gpkg` (node route, outlets 12 and 13): 4, 1, 2, 3, 5, 6, 7, 8, 10, 11, 9, 12, 13 ("11" precedes "9").
