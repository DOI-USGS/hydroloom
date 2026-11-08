---
requires:
  pattern: [hy_node]
  columns: [divergence]
  via:
    hy_topo: make_node_topology
    hy_flownetwork: make_node_topology
---

# add_return_divergence

## Signature

R: `add_return_divergence(x, status = TRUE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `status` | logical; R only | `TRUE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_return_divergence(network)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9). `status` is not in the Python signature (RULES B-5): R accepts it and reads it nowhere, so it prints nothing, and Python prints nothing (A-12). SPEC A-16 has no row for the function, a phase-2 one.

Return: one row per input row, every input column carried, with this column written:

| column | type | when |
| --- | --- | --- |
| `return_divergence` | flag: R `logical`, Python `bool`; never missing (I-9) | always |

`return_divergence` says yes or no, so it is a flag (RULES B-4: a type is the meaning, a flag is boolean), as `start_flag` and `terminal_flag` are for the NHDPlus 0/1 attributes `StartFlag` and `TerminalFl`. NHDPlus codes `RtnDiv` 0 and 1, and 9 on Coastline flowlines; that coding belongs on the alias when `RtnDiv` becomes one (BACKLOG Any time row), not on the term.

An input `return_divergence` column is replaced by the computed one; its values are not read (RULES B-4). NHDPlus `RtnDiv` is not a vocabulary alias of `return_divergence`, so a table that carries it, as `new_hope` does, returns it unchanged beside the computed column. On the `data.frame` route both languages return the input's column names. A `toid` on a table with one row per flowline (`hy_topo`) is not read and is returned unchanged (RULES B-2), and a flownetwork keeps its `toid`, one row per connection. Column position is not contract (D-14): R places `return_divergence` last; Python keeps the input columns in input order, a replaced column in its place, and appends a column the input lacks. An `hy` input returns `hy_node` in R, `hy_topo` where the input carried `toid`, or `hy_flownetwork` for a flownetwork; a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order binds: both languages return the rows in input row order (D-14; every case compares under `order: exact`). A flownetwork input returns every one of its rows, each carrying the value of its flowline (`id`).

No kernel is named (K-6). The walks below each split and the order that settles the most upstream return are language-local code below the boundary (K-1); their shape is the author's.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks; Python `no_id_column` on a table with no `id`, where R warns and continues, RULES B-5). The function walks `fromnode` and `tonode` and reads them wherever the table carries them (RULES B-1). What runs:

- `hy_node` (`id` unique, `fromnode`, `tonode`, no `toid`): the body.
- `hy_topo` and `hy_leveled` (`id` unique with `toid`) carrying `fromnode` and `tonode`: read through the nodes as a `hy_node` (R downcasts it, D3-32); `toid` is not read and is returned unchanged.
- `hy_flownetwork` (`id` repeated with `toid`, I-6) carrying `fromnode` and `tonode`: read through the nodes, one flowline per distinct `id`; `toid` is not read and is returned unchanged.

What is raised, in check order:

- `fromnode` or `tonode` absent: stop with `needs_node_topology`, a representation error in both languages (R `hydroloom_representation_error`, Python `RepresentationError`). This covers `hy` (an identifier and no topology), `hy_topo` and `hy_leveled` without node columns, `hy_flownetwork` without them, and a node table whose `id` repeats with no `toid`, which is `hy` (A-2).
- `divergence` absent: R stops with "add_return_divergence requires id, fromnode, tonode, divergence hydroloom attributes.", a text with no key; Python raises `KeyError` carrying `divergence`, with no catalog key (RULES B-2, as for a missing `length_km` in `add_pathlength`).
- A flownetwork whose rows give one `id` more than one (`fromnode`, `tonode`) pair: stop with `node_id_repeated`, since a flowline has one pair of ends (RULES B-2). R raises it from its node class as `hydroloom_representation_error`; Python raises `RepresentationError`.
- A flownetwork whose rows give one `id` more than one `divergence` value: stop with `flownetwork_attribute_inconsistent`, listing those flowlines by `id`, each once, in the order of each one's first row in the input (RULES B-2). A missing value counts as a value. Python raises `HydroloomError`.
- A flowline that leaves a split (Definition) whose `divergence` is missing or is not 0, 1, or 2: stop with `divergence_split_unreadable`, listing those flowlines by `id` in input row order (RULES B-1: a value the function reads at a split has to say main or minor; RULES B-2: a value with no reading is refused). Python raises `HydroloomError`.
- A split at which the flowlines that leave it do not hold exactly one main path (`divergence` other than 2), so that every one is coded 2 or two or more are not: stop with `divergence_coding_invalid`, listing the flowlines that leave each such split by `id` in input row order (RULES B-1: a broken divergence coding raises). Python raises `HydroloomError`.
- A cycle in the connections the nodes give: stop with `network_cycle` (D-8). R finds it by sorting every connection (`add_toids(return_dendritic = FALSE)`, then `add_topo_sort()`).

Tolerated, with a warning: a split whose one flowline not coded 2 is coded 0 is read with that flowline as the main path, and the function warns `divergence_zero_main_path` once per call, listing those flowlines by `id` in input row order (RULES B-2, as `add_toids` reads it). R warns after every stop above has been checked; Python raises `HydroloomWarning`.

A `divergence` value on a flowline that leaves no split is not read, whatever it is, a missing value or 9 included (RULES B-2). Zero rows return after the column checks (I-11). A missing `fromnode` is no node and a missing `tonode` makes a terminal; neither stops. Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10), apart from the column stop.

## Definition

Roxygen: adds a return divergence attribute to the provided network. The method implemented matches that of the NHDPlus except in the rare case that a diversion includes more than one secondary path. All network connections with more than one downstream feature are considered. A walk downstream finds all features emanating from the primary (`divergence == 1`) outlet of the diversion in question and from the secondary (`divergence == 2`) outlet or outlets, starting with the primary outlet, so that the secondary diversion paths terminate where they combine with a previously visited feature. If the diverted paths result in only one outlet, the feature it flows to is marked as a return divergence. If the diverted paths result in more than one outlet, the one that flows to the most upstream feature in the set of features downstream of the primary outlet of the diversion is marked as the return divergence.

A return divergence is where a minor channel, having left the main channel at a divergence (a split), flows back into the main channel's network. A split is a node (a junction point given in `fromnode` and `tonode`) that two or more flowlines leave; `divergence` codes the one main path that leaves it 1 and every minor path 2 (`add_divergence()`). Below each split the function follows the main path to every flowline it reaches, then follows the minor paths until they reach one of those flowlines. The junction where they reach it is the return, and every flowline that leaves that junction is marked `TRUE`. Where the minor paths reach the main path's flowlines at two or more junctions, only the most upstream is the return. Where those junctions lie on separate branches below a later split, neither upstream of the other, "most upstream" has no meaning on the river: the one marked is the one `add_topo_sort()` places first, which identifier byte order decides among siblings, not position on the river. Every other flowline is `FALSE`, so each split marks at most one junction. A minor path that ends at a terminal without reaching the main path's flowlines returns nowhere.

`return_divergence` follows NHDPlus PlusFlowlineVAA `RtnDiv` with one departure. NHDPlus marks every junction where diverted water rejoins, including the junction where two minor paths of one split meet each other before they reach the main path; this function marks one return per split, as R 1.3.0 did and as the roxygen says ("except in the rare case that a diversion includes more than one secondary path"). The article [non-dendritic networks](https://doi-usgs.github.io/hydroloom/articles/non-dendritic.html), § return divergence, defines the attribute as marking a feature one or more of whose upstream features originates from a divergence, which covers the meeting of two minor paths. On the two NHDPlusV2 networks in the suite the result equals NHDPlus `RtnDiv` on all but one flowline: on `new_hope`, 745 of 746 values (661 coded 0 and 85 coded 1 in NHDPlus; 662 `FALSE` and 84 `TRUE` here), and on `coastal_example` without its Coastline flowlines, all 535 (6 coded 1). The New Hope flowline that differs, 8893640, is where two minor paths that left one split meet each other before they reach the main path: NHDPlus has 1 there and this function `FALSE`, marking only the junction where the joined minor path returns. With the 37 Coastline flowlines kept, 535 of 572 agree: NHDPlus codes them 9, and they are `FALSE` here. The values are a property of the table given. A subset cut below a split can lose the junction where its minor path returns, and a minor path that leaves the table is a terminal.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names. `hy`: re-classify and dispatch, or stop with `needs_node_topology` where the representation is `hy`. `hy_topo`: downcast to `hy_node` where `fromnode` and `tonode` are present, otherwise stop with `needs_node_topology`. `hy_node`: the body. `hy_flownetwork`: stop with `needs_node_topology` without node columns; otherwise reduce to one row per distinct (`id`, `fromnode`, `tonode`, `divergence`), stopping with `node_id_repeated` and then `flownetwork_attribute_inconsistent` where an `id` keeps two rows, run the body on that node table, and write each flowline's value on every one of its rows. Python: `as_hy`, then the `needs_node_topology` stop where the representation is `hy` or `fromnode` or `tonode` is absent; `_route` with the native body for `hy_node`; and a `hy_topo`, `hy_leveled`, or `hy_flownetwork` frame carrying node columns read through them by calling the body outside `_route`, since the front matter registers `hy_node` only (A-4).
2. Splits: every non-missing `fromnode` value that two or more flowlines carry; those flowlines leave the split. Check `divergence` on the flowlines that leave a split (Preconditions): `divergence_split_unreadable`, then `divergence_coding_invalid`. At each split the main flowline is the one not coded 2 and the minor flowlines are those coded 2. Zero rows: return the input with `return_divergence` added, typed `logical` / `bool`, no rows (I-11).
3. Connections: from each flowline to every flowline whose `fromnode` is its `tonode`, every connection kept (R `add_toids(return_dendritic = FALSE)`). A missing `tonode` connects to nothing below and a missing `fromnode` to nothing above. Order the flowlines by `topo_sort` as `add_topo_sort()` gives it on these connections, larger upstream; this is where a cycle stops (`network_cycle`). Then warn `divergence_zero_main_path` where a main flowline is coded 0.
4. At each split, independently of every other split:
   1. The main set M: the main flowline and every flowline a chain of connections reaches from it.
   2. The diverted set D: the minor flowlines and every flowline a chain of connections reaches from them, less the flowlines in M.
   3. The candidates: the flowlines of M that a connection from a flowline of D reaches.
   4. No candidate: the split has no return. Otherwise the return junction is the `fromnode` of the candidate with the largest `topo_sort`, and every flowline whose `fromnode` is that junction is marked. Every one of them is in M, since a flowline of M ends there.
5. Write `return_divergence`: `TRUE` on every flowline some split marks, `FALSE` elsewhere, on each input row from its flowline, replacing an input column; return the rows in input row order (D-14) with every input column.

R walks step 4 with `navigate_network_dfs` and `reset = FALSE`, from the main flowline first and then the minor flowlines, and reads the last flowline of each path of the minor walks. The flowlines that end a path and connect into M are the flowlines of D with a connection into M, because every flowline that leaves a junction a flowline of M reaches is itself in M; with one such path R marks every flowline below its last flowline, and with more R keeps the one whose downstream flowline in M has the largest `topo_sort`. Both read as step 4 does.

Tie rules, binding: the candidate with the largest `topo_sort` is unique, since `topo_sort` gives each flowline its own position. That position is the one `add_topo_sort()` gives on every connection, siblings in identifier byte order (D-4, D-1), so among candidates neither of which is upstream of the other, as on two branches below a later split, the sort's order decides, and so identifier byte order does (`add_return_divergence_return_branches_byte_order`, where "10" sorts before "9"). Two candidates that leave one junction give the same return. M, D, and the candidates are sets: neither row order nor the order of the minor flowlines at a split changes them (D-7). Sentinels, binding: a missing `fromnode` (no node, so no split there), a missing `tonode` (a terminal), and a `divergence` on a flowline that leaves no split, which is not read. Binding: the splits and the main and minor reading of step 2, the connections and the order of step 3, the four steps of step 4, and the codes and row order of step 5. Step order otherwise does not bind beyond the check order of Preconditions. No CSR index is required.

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried unchanged apart from an input `return_divergence`, which is replaced. A `toid` is carried unchanged. Rows with one `id` carry the same `return_divergence`.
- `return_divergence` is a flag, `TRUE` or `FALSE`, never missing (I-9).
- At each split, the flowlines marked are every flowline that leaves the return junction step 4 selects, or none where no flowline reached from a minor path connects into the main set.
- A flowline is `TRUE` only where some split marks it, and `FALSE` elsewhere.
- The values do not read an input `return_divergence`, or `divergence` on a flowline that leaves no split.
- D-7: for a row-permuted input, every flowline's `return_divergence` is equal.
- Zero-row input returns zero rows, with `return_divergence` present and typed `logical` / `bool` (I-11).

## Complexity

O(s · (n + m)) time and O(n + m) space for n flowlines, m connections, and s splits: each split walks downstream from its main and minor flowlines, each walk visiting each connection at most once, and the sort of every connection is O(n + m). R and Python share the bound; the walks below one split are independent of those below another.

## Edge cases

- The worked example (`add_return_divergence_worked_example`, on `return_divergence.gpkg`): two splits, the second on the minor path of the first. At node 102, minor 6 reaches the main set at node 104 (7 into 4) and at node 105 (9 into 5), and 4 is the more upstream, so 4 is marked. At node 106, minor 8 returns at node 105, so 5 is marked. The same rows reversed give the same values in the reversed order (`add_return_divergence_worked_example_shuffled`, D-7).
- A return at a junction that is itself a split (`add_return_divergence_return_split`): minor 3 returns at node 5, which main 5 and minor 6 leave, and both are marked; NHDPlus marks both flowlines on `new_hope` where this happens (8893406 and 8893400, 8893518 and 8893530).
- A minor path that ends at a terminal (`add_return_divergence_minor_terminal`): no return; every flowline `FALSE`.
- Two minor paths at one split (`add_return_divergence_minor_paths`). Where they rejoin the main set at two junctions, only 16, below the more upstream, is marked, and 17 is not. Where they meet each other first, 25, below that meeting, is not marked, and 27, below the return to the main set, is. NHDPlus marks the flowline below such a meeting on `new_hope` (8893640, the one value that differs there).
- Candidates on two branches below a later split (`add_return_divergence_return_branches`): minor 3 rejoins the main path's flowlines at node 5 (6 into 8) and node 6 (7 into 9), and neither is upstream of the other; 8 has the larger `topo_sort` (5 to 2), so 8 is marked (D-4). The splits at nodes 3 and 4 each return at node 7, so 10 is marked too. The same network with 8 relabeled 10 and 10 relabeled 11 (`add_return_divergence_return_branches_byte_order`, D-1): the candidates are 10 and 9, siblings above 11; "10" sorts before "9" by bytes, so 10 has the larger `topo_sort` and is marked, where number order would mark 9.
- A split no flowline reaches (`add_return_divergence_headwater_split`): still a split (RULES B-1); minor 2 returns at node 4, and 5 is marked.
- A missing `fromnode` on two flowlines (`add_return_divergence_fromnode_missing`): no node, so no split; every flowline `FALSE`. R 1.3.0 grouped the missing values as one split and marked 5 (RULES B-3).
- A missing `tonode` on 9 in the worked example (`add_return_divergence_tonode_missing`): 9 is a terminal and no longer joins 5, so the split at node 106 has no return; node 102 still returns at node 104, and only 4 is marked.
- `divergence` missing (1, 6) or 9 (4) on flowlines that leave no split (`add_return_divergence_divergence_off_split`): not read; 6 is marked.
- One flowline, a terminal (`add_return_divergence_single_flowline`, S-6): `FALSE`.
- Zero rows: zero rows, typed `logical` / `bool` (`add_return_divergence_zero_rows`, I-11), as R 1.3.0 typed the column.
- An input `return_divergence` (`add_return_divergence_input_replaced`, 1 on every row): replaced (RULES B-4), as R 1.3.0 did.
- A flownetwork carrying `fromnode` and `tonode` (`add_return_divergence_flownetwork`): the values of the worked example on every row, `toid` kept. R 1.3.0 recursed until "evaluation nested too deeply" (RULES B-3). Without node columns (`add_return_divergence_flownetwork_no_nodes`): `needs_node_topology`. Rows of one flowline giving two pairs of nodes (`add_return_divergence_flownetwork_nodes_differ`): `node_id_repeated`. Rows of one flowline disagreeing in `divergence` (`add_return_divergence_flownetwork_divergence_differs`): `flownetwork_attribute_inconsistent`.
- A `toid` table carrying `fromnode` and `tonode` (`add_return_divergence_topo_nodes`): read through the nodes, the values of the worked example, `toid` kept. Without node columns (`add_return_divergence_topo_no_nodes`): `needs_node_topology`. An identifier and no topology (`add_return_divergence_no_topology`): `needs_node_topology`. R 1.3.0 stopped on these two with its representation guidance, without a key.
- No `divergence` column (`add_return_divergence_divergence_absent`, on `divergence_no_attribute.gpkg`): stop, no key (RULES B-2).
- `divergence` missing on a flowline that leaves a split (`add_return_divergence_divergence_missing`): `divergence_split_unreadable`. R 1.3.0 stopped with an internal error. A value other than 0, 1, or 2 there (`add_return_divergence_divergence_value_invalid`, 9 on 8): `divergence_split_unreadable`. R 1.3.0 read it as neither main nor minor.
- A split with two main paths and one with none (`add_return_divergence_coding_invalid`): `divergence_coding_invalid`, listing 2, 3, 12, and 13. R 1.3.0 returned values without a stop, following the second main path as a minor one, or the first minor path as the main one (RULES B-1).
- A split whose main path is coded 0 (`add_return_divergence_zero_main`): read as the main path, with the warning `divergence_zero_main_path` listing 2 (RULES B-2); the case asserts the warning, not the values. R 1.3.0 read no main path there and returned no return for the split.
- A cycle (`add_return_divergence_cycle`): `network_cycle`. Its text speaks of `toid`, where the cycle here runs through the nodes, for the M6 read, as for `add_divergence`.
- New Hope, a node table with NHDPlus `Divergence` and `RtnDiv` (`add_return_divergence_new_hope`): 745 of 746 values equal NHDPlus `RtnDiv` (`TRUE` read as 1); `RtnDiv` comes back unchanged.
- `coastal_example` (`add_return_divergence_coastal_example`, its Coastline flowlines removed, with NHDPlus `Divergence` and `rtndiv`): all 535 values equal NHDPlus `rtndiv`.
- `coastal_example` with its 37 Coastline flowlines kept, as an NHDPlusV2 extract gives it (`add_return_divergence_coastal_example_coastline`, with `FTYPE`): NHDPlus codes the Coastline flowlines 9 in both `Divergence` and `rtndiv`. None of them leaves a split, so their `divergence` is not read and the function writes `FALSE` on all 37; the other 535 values equal those of the case above, 6 `TRUE`. 535 of 572 equal NHDPlus `rtndiv`.
- A minor path that splits again into two terminals: no return, without a warning. R 1.3.0 warned "no non-missing arguments to max" (RULES B-3). No case of its own.
- A table with no `id` column: R warns (`no_id_column`) and continues; Python raises `no_id_column` at ingest (RULES B-5). No case.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57). No case of its own.
- Zero-length line, missing weight: not read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `fromnode` and `tonode`, or `id` repeated with no `toid` | The function follows the junction points (nodes) at the ends of each flowline, and the network has no fromnode and tonode, or gives a flowline more than one row without toid. | all | make_node_topology(), with add_div = TRUE where an id repeats, then call again; without toid, add fromnode and tonode from the source data. | `needs_node_topology` |
| a flownetwork whose rows give one `id` two pairs of nodes | A flowline has one pair of ends, and its rows give it two or more. | the rows sharing such an `id` | Give every row of each flowline the same fromnode and tonode, from the source data, then call again. | `node_id_repeated` |
| a flownetwork whose rows give one `id` two `divergence` values | divergence describes the flowline, not the connection, and its rows give it more than one value. | the flowlines whose rows disagree, by `id` | Give every row of each listed id the same divergence. | `flownetwork_attribute_inconsistent` |
| `divergence` missing or not 0, 1, 2 on a flowline that leaves a split | The function reads divergence on each flowline leaving a split to tell the main path (divergence other than 2) from the minor paths (divergence 2), and the value has no reading. | the flowlines leaving a split with such a value, by `id` | add_divergence(), given the coastal and inland outlets, to compute divergence. | `divergence_split_unreadable` |
| a split with no main path or more than one | Exactly one flowline leaving a split is the main path (divergence other than 2). | the flowlines leaving each such split, by `id` | add_divergence(), given the coastal and inland outlets, to recompute divergence. | `divergence_coding_invalid` |
| a split whose main path is coded 0 (warning) | The main path is coded 1; a 0 there was read as the main path. | the flowlines coded 0 at a split, by `id` | add_divergence(), given the coastal and inland outlets, to recompute divergence. | `divergence_zero_main_path` |
| cycle | Some flowlines drain back into themselves. | the flowlines in the cycle | check_hy_graph() to list them, then correct their nodes. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before as_hy(). | `id_toid_pair_repeated` |
| `divergence` not a column | The function reads divergence and the table lacks it. | all | add_divergence(), given the coastal and inland outlets. | none: R stops with its own text; Python raises KeyError (RULES B-2) |

`divergence_split_unreadable` is drafted for this stop (agent-drafted, for the M6 read of `remedies.json`; BACKLOG M6). `divergence_value_invalid` and `stream_order_divergence_missing` are not reused, since each text names `add_streamorder()`, and `divergence_missing` is not reused, since its text is about keeping only the main path. `needs_node_topology`, `node_id_repeated`, `flownetwork_attribute_inconsistent`, `divergence_coding_invalid`, `divergence_zero_main_path`, and `network_cycle` gain `add_return_divergence` in `raised_by`, their text reused. For the M6 read: the `flownetwork_attribute_inconsistent` text speaks of divergence or levelpath, where this function reads only divergence; the `divergence_coding_invalid` and `divergence_zero_main_path` conditions speak only of `add_toids()` keeping the main path, where this function reads the coding at every split; the `network_cycle` text speaks of `toid`, as the `add_divergence` note on that key says.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), Data Model Version 2.1, by section and attribute name: PlusFlowlineVAA `RtnDiv`, the return-divergence attribute this function follows, beside `Divergence`, `FromNode`, and `ToNode`. The guide's wording for `RtnDiv` was not read in this unit (citation needed: the guide's definition of the 0 and 1 values, the 9 on Coastline flowlines, and whether it marks the junction where two minor paths meet, as `new_hope` 8893640 shows).
- Article [non-dendritic networks](https://doi-usgs.github.io/hydroloom/articles/non-dendritic.html) (`vignettes/articles/non-dendritic.Rmd`), § return divergence and § summary: the definition of `return divergence` in the package's own words, and the `new_hope` comparison to NHDPlus `RtnDiv`.
- Vocabulary: `inst/extdata/hy_vocab.json` term `divergence` (type `code`, values 0 none, 1 main, 2 minor), and terms `start_flag` and `terminal_flag` (type `flag`, NHDPlus 0/1 attributes read as `TRUE`/`FALSE`). `return_divergence` is not a vocabulary term and `RtnDiv` is not an alias (BACKLOG Any time). No 3DHP alias is added: the function reads no 3DHP field that BACKLOG M6 lists (ROADMAP §4, D3-205).
- R source: `R/add_divergence.R` (`add_return_divergence` and methods, `check_return_divergence_coding`), `R/navigate_network_dfs.R` (`navigate_network_dfs_internal`), `R/add_toids.R` (the connections of a node table), `R/sort_network.R` (`add_topo_sort`, the cycle stop), `R/subset_network.R` (`stop_needs_node_topology`), `R/hy_classes.R` (`as_hy_node`, `new_hy_node`, `hy_requires`).
- Tests: `tests/testthat/test_add_divergence.R` (`add_return_diversion`, `new_hope.gpkg` against NHDPlus `RtnDiv`), `tests/testthat/test_hy_classes.R` (the bare `hy` stop).
- Descriptions: `algorithms/add_divergence.md` (the divergence this function reads, the node route, and `needs_node_topology`), `algorithms/add_toids.md` (the reading of a 0 at a split), `algorithms/add_topo_sort.md` and `algorithms/sort_network.md` (the order of step 3 and the cycle stop), `algorithms/navigate_network_dfs.md` (the walk R uses), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC D-1, D-4, D-7, D-8, D-14, I-6, I-9, I-11, K-1, K-6, A-2, A-3, A-4, A-9, A-10, A-12; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/return_divergence.gpkg`, aspatial, INTEGER `id`, `fromnode`, `tonode`, `divergence`, REAL `length_km` (not read), rows in this order, with the values returned:

| id | fromnode | tonode | divergence | return_divergence |
| --- | --- | --- | --- | --- |
| 1 | 101 | 102 | 0 | FALSE |
| 2 | 102 | 103 | 1 | FALSE |
| 3 | 103 | 104 | 0 | FALSE |
| 4 | 104 | 105 | 0 | TRUE |
| 5 | 105 | 109 | 0 | TRUE |
| 6 | 102 | 106 | 2 | FALSE |
| 7 | 106 | 104 | 1 | FALSE |
| 8 | 106 | 108 | 2 | FALSE |
| 9 | 108 | 105 | 0 | FALSE |
| 10 | 109 | 110 | 0 | FALSE |

The splits are nodes 102 (left by 2, coded 1, and 6, coded 2) and 106 (left by 7, coded 1, and 8, coded 2). The `topo_sort` of every connection, larger upstream, is 10 for 1, 9 for 2, 8 for 3, 7 for 6, 6 for 7, 5 for 4, 4 for 8, 3 for 9, 2 for 5, and 1 for 10. At node 102, M is 2, 3, 4, 5, and 10, and D is 6, 7, 8, and 9. The connections from D into M are 7 to 4 and 9 to 5, so the candidates are 4 (5) and 5 (2); 4 is the larger, its `fromnode` 104 is the return junction, and 4, the one flowline leaving it, is marked. At node 106, M is 7, 4, 5, and 10, and D is 8 and 9; the one connection into M is 9 to 5, so node 105 is the return junction and 5 is marked. Every other flowline is `FALSE`.

## Changes

- 2026-11-07, suite 0.1.0, M6b run 4 unit 6: first description. R changes that land with it, with NEWS:
  - RULES B-1 (a function that walks node columns reads them wherever the table carries them) and RULES B-3: a flownetwork carrying `fromnode` and `tonode` is read through its nodes, stopping with `node_id_repeated` or `flownetwork_attribute_inconsistent` where its rows disagree, where R 1.3.0 recursed until "evaluation nested too deeply" with or without node columns.
  - SPEC A-10 and M6b B-11: a table with no node columns stops with `needs_node_topology`, as `add_divergence` does, in place of the representation guidance.
  - RULES B-1 and B-2: `divergence` on a flowline that leaves a split is read as main (not 2) or minor (2). A missing value or one other than 0, 1, or 2 stops with `divergence_split_unreadable`, agent-drafted; a split with no main path or more than one stops with `divergence_coding_invalid`; a main path coded 0 is read with the warning `divergence_zero_main_path`. R 1.3.0 read only 1 as the main path, returned values for every one of these codings, and stopped with an internal error on a missing value.
  - RULES B-3, accidents: two or more flowlines with a missing `fromnode` were read as one split; a minor path that split into terminals warned from `max()`.
  - SPEC I-9, I-11 and RULES B-4: `return_divergence` is a flag, `logical`, where R 1.3.0 returned `double` 0 and 1, and `logical` on zero rows (fix round, hydro H-02).
  - Captured, not changed: one return per split, the most upstream by `topo_sort`, with every flowline leaving the return junction marked, as R 1.3.0 did, a stated departure from NHDPlus `RtnDiv` where two minor paths meet (Definition; fix round, hydro H-01); `toid` passed through; an input `return_divergence` replaced; rows in input order (D-14), which R already kept; `status` accepted and not read; the `hy_capabilities()` row, `hy_node` with `divergence`, via `hy_topo, hy_flownetwork: make_node_topology` (A-4, BACKLOG M6 code-table row).
- 2026-11-07, suite 0.1.0, M6b run 4 housekeeping (unit 7 spec SP-01 and SP-03, RULES P-2, P-3): Algorithm step 1's Python sentence says what the code does: `_route` for `hy_node` only, as the front matter registers it, and a `hy_topo`, `hy_leveled`, or `hy_flownetwork` frame carrying node columns read through them outside `_route`. Edge cases and the manifest gain `add_return_divergence_tonode_missing`, the case the binding missing-`tonode` sentinel lacked, with its R-generated layer. No binding change.
