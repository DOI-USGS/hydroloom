---
requires:
  pattern: [hy_node]
  columns: []
  via:
    hy_topo: make_node_topology
    hy_flownetwork: make_node_topology
---

# add_divergence

## Signature

R: `add_divergence(x, coastal_outlet_ids, inland_outlet_ids, name_attr, type_attr, major_types)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`. No argument has a default.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `coastal_outlet_ids` | identifier vector, values of `id`: the terminals that reach the coast; may be empty (R `c()`) | required |
| `inland_outlet_ids` | identifier vector, values of `id`: the terminals that end inland; may be empty | required |
| `name_attr` | column name, text: the column holding each flowline's name or name identifier (NHDPlus `GNIS_ID`) | required |
| `type_attr` | column name, text: the column holding each flowline's feature type (NHDPlus `FTYPE`) | required |
| `major_types` | vector of values of the `type_attr` column read as major, for example rivers over canals | required |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_divergence(network, *, coastal_outlet_ids, inland_outlet_ids, name_attr, type_attr, major_types)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9); the other five are keyword-only and required. RULES B-5 drops nothing: every R argument is read. `coastal_outlet_ids`, `inland_outlet_ids`, and `major_types` are sequences; the outlet identifiers are compared with `id` as text (R `%in%` compares a number with a text `id` as text; Python has one identifier type, `str`, I-1 and B-5). SPEC A-16 has no row for the function, a phase-2 one. Both languages align `name_attr` and `type_attr` to a hydroloom name as they align the table (R `align_name_char`, Python the `as_hy` alias map), so `FTYPE` reads the column `as_hy` renames to `feature_type` (RULES B-4, every function aligns names before it reads them).

Return: one row per input row, every input column carried, with this column written:

| column | type | when |
| --- | --- | --- |
| `divergence` | code (vocabulary type `code`, values 0, 1, 2): R `integer`, Python `int32`; never missing (I-9) | always |

An input `divergence` column (NHDPlus `Divergence`) is replaced by the computed one; its values are not read (RULES B-4). On the `data.frame` route both languages return the input's column names, so the computed divergence of `new_hope` is returned as `Divergence`. The `name_attr` and `type_attr` columns come back unchanged (RULES B-2). A table with one row per flowline that carries `toid` beside `fromnode` and `tonode` (`hy_topo`) is returned without `toid`, which holds one downstream flowline per split, the main path the function recomputes; call `add_toids()` on the result to rebuild `toid` from the computed divergence. A flownetwork keeps its `toid`, one row per connection. Column position is not contract (D-14): R places `divergence` last; Python keeps the input columns in input order, a replaced column in its place, and appends a column the input lacks. An `hy` input returns `hy_node` in R, with `attr(x, "dendritic")` `FALSE`, or `hy_flownetwork` for a flownetwork; a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order binds: both languages return the rows in input row order (D-14; every case compares under `order: exact`). A flownetwork input returns every one of its rows, each carrying the value of its flowline (`id`).

No kernel is named (K-6). The walk that marks coastal flowlines and the per-split rules are language-local code below the boundary (K-1); their shape is the author's.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks; Python `no_id_column` on a table with no `id`, where R warns and continues, RULES B-5). The function walks `fromnode` and `tonode` and reads them wherever the table carries them (RULES B-1). What runs:

- `hy_node` (`id` unique, `fromnode`, `tonode`, no `toid`): the body.
- `hy_topo` and `hy_leveled` (`id` unique with `toid`) carrying `fromnode` and `tonode`: read through the nodes as a `hy_node` (R downcasts it, D3-32); `toid` is not read and is not returned.
- `hy_flownetwork` (`id` repeated with `toid`, I-6) carrying `fromnode` and `tonode`: read through the nodes, one flowline per distinct `id`; `toid` is not read and is returned unchanged.

What is raised, in check order:

- `fromnode` or `tonode` absent: stop with `needs_node_topology`, a representation error in both languages (R `hydroloom_representation_error`, Python `RepresentationError`). This covers `hy` (an identifier and no topology), `hy_topo` and `hy_leveled` without node columns, `hy_flownetwork` without them, and a node table whose `id` repeats with no `toid`, which is `hy` (A-2).
- `name_attr`, then `type_attr`, naming a column the table lacks after alignment: R stops with "name_attr column <name> must be in x" (or "type_attr column ..."), a text with no key; Python raises `KeyError` carrying the column name, with no catalog key (RULES B-2, A-10).
- A flownetwork whose rows give one `id` more than one (`fromnode`, `tonode`) pair: stop with `node_id_repeated`, since a flowline has one pair of ends (RULES B-2). R raises it from its node class as `hydroloom_representation_error`; Python raises `RepresentationError`.
- A flownetwork whose rows give one `id` more than one value in the `name_attr` or `type_attr` column: stop with `divergence_attribute_inconsistent`, listing those flowlines by `id`, each once, in the order of each one's first row in the input (RULES B-2: a coding with several readings is refused). A missing value counts as a value. Python raises `HydroloomError`.
- A terminal in neither `coastal_outlet_ids` nor `inland_outlet_ids`: stop with `divergence_outlets_unlisted`, listing those terminals by `id` in input row order. A terminal is a flowline whose `tonode` is missing or is the `fromnode` of no flowline in the table. Python raises `HydroloomError`.
- A terminal in both arguments: stop with `divergence_outlets_overlap`, listing those terminals by `id` in input row order (RULES B-2: a terminal reaches the coast or ends inland, not both). Python raises `HydroloomError`.
- A cycle in the connections the nodes give: stop with `network_cycle` (D-8). R finds it by sorting every connection (`add_toids(return_dendritic = FALSE)`, then `sort_network()`).

An identifier in either outlet argument that is not a terminal is not read. Zero rows return after the column checks (I-11). A missing `fromnode` is no node and a missing `tonode` makes a terminal; neither stops. Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10), apart from the two column stops.

## Definition

Roxygen: given a non-dendritic flow network and required attributes, adds a divergence attribute according to NHDPlus data model methods. When considering downstream connections with diversions, three factors decide which is primary: 1a) same name, 1b) is named, 2) feature type (`type_attr` controls this), 3) flows to coast (a coastal connection is preferred). The order of precedence for tests is 1: 1a, 2, 3; 2: 1a, 2; 3: the NHDPlus uses diverted fraction, not used here; 4: 1b, 2, 3; 5: 2, 3; 6: 1b, 3; 7: 3; 8: 1b, 2; 9: 2; 10: 1b. If no test settles it, the connection first in identifier byte order is chosen. Where two or more upstream connections meet, the upstream name to use is chosen 1) if only one upstream flowline has a name, 2) if one named upstream flowline matches the downstream line, 3) if one upstream flowline is of a major type and others are not, 4) if two or more are named, the one whose name the most flowlines in the network carry, and 5) otherwise the first in identifier byte order.

Divergence marks where a river splits. A split is a node (a junction point given in `fromnode` and `tonode`) that two or more flowlines leave. One flowline leaving each split is the main path, coded 1, and every other is a minor path, coded 2; a flowline that leaves no split is coded 0. This is NHDPlus PlusFlowlineVAA `Divergence` (NHDPlusV2 User Guide, PlusFlowlineVAA, beside `FromNode` and `ToNode`), whose coding the vocabulary's `divergence` term gives: 0 none, 1 main, 2 minor. Functions that need one downstream flowline per split read the column: `add_toids()` keeps the main path, and `add_levelpaths()` and `add_streamorder()` follow it.

The main path is chosen by the name continuing from upstream, then by whether a flowline reaches the coast, read with its name and type, and then by name and type alone. The name continuing from upstream decides first: a downstream flowline carrying the upstream river's name is the main path, preferred where it is also a major type and reaches the coast. Without that, a named flowline is preferred over an unnamed one, a major type (`major_types`) over the others, and a flowline that reaches a terminal listed in `coastal_outlet_ids`, through any chain of downstream connections, over one that does not. Algorithm step 5 gives the nine tests in their order. The first test any downstream flowline passes settles the split, and where two or more pass it the main path is the first of those in identifier byte order (D-9); identifier byte order over all the downstream flowlines settles a split no test does. Where two or more flowlines end at the split, step 4 first picks the one whose name the downstream tests read. A name that is missing or holds only white space is no name.

The tests are the main-path rules of the NHDPlusV2 User Guide, Appendix A, "Main path at a flow split" (Data Model Version 2.1), in the guide's order and with its numbers. The guide's third rule, the diverted fraction, is not run, since the function reads no fraction of flow. The guide's fifth rule repeats its ninth word for word; it is read as an unnamed flowline of a major type that reaches the coast, between the guide's fourth and sixth, which also read the coast. As in the guide, the first rule a downstream flowline matches decides, and among the flowlines that match it the first in identifier byte order is taken, where the guide takes the lowest ComID (SPEC D-9). On the two NHDPlusV2 networks in the suite the result equals NHDPlus `Divergence`: on `new_hope`, with its outlet listed coastal, all 746 values, and on `coastal_example` (535 flowlines, 29 coastal terminals) all 535. The divergence is a property of the table given and the outlets listed. A terminal where the table is cut but the river continues to the sea is listed coastal, as New Hope's outlet is; `inland_outlet_ids` holds rivers that end inland, such as one draining to a closed basin.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names. `hy`: re-classify and dispatch, or stop with `needs_node_topology` where the representation is `hy`. `hy_topo`: downcast to `hy_node` where `fromnode` and `tonode` are present, otherwise stop with `needs_node_topology`. `hy_node`: drop `toid` if present, then the body. `hy_flownetwork`: stop with `needs_node_topology` without node columns; otherwise reduce to one row per distinct (`id`, `fromnode`, `tonode`, name, type), stopping with `node_id_repeated` and then `divergence_attribute_inconsistent` where an `id` keeps two rows, run the body on that node table, and write each flowline's value on every one of its rows. Python: `as_hy`, then the `needs_node_topology` stop where the representation is `hy` or `fromnode` or `tonode` is absent; `_route` with the native body for `hy_node`; and a `hy_topo`, `hy_leveled`, or `hy_flownetwork` frame carrying node columns read through them by calling the body outside `_route`, since the front matter registers `hy_node` only (A-4).
2. Read, per flowline: the name (the `name_attr` value, where a missing value or a text of white space only is no name; values compared for equality, R as text), the type (the `type_attr` value), and major (the type is one of `major_types`; a missing type is not major). The input columns are not rewritten. Check the outlets (Preconditions). Zero rows: return the input with `divergence` added, typed `integer` / `int32`, no rows (I-11).
3. Coastal: a flowline is coastal where it is a terminal listed in `coastal_outlet_ids` or a downstream connection leads from it to a coastal flowline, a connection running from a flowline to every flowline whose `fromnode` is its `tonode`. One walk upstream from every coastal terminal at once gives the set, so it does not depend on row order (D-7). A missing `fromnode` connects to nothing above, and a missing `tonode` to nothing below.
4. Splits: every non-missing `fromnode` value that two or more flowlines carry. At each split, its downstream flowlines leave it and its upstream flowlines are those whose `tonode` is the split. The upstream name is read from one upstream flowline:
   - None: no upstream name.
   - One: its name.
   - Two or more: apply in order, each only while two or more remain: (a) where exactly one is named, keep it; (b) where exactly one is named with a name some downstream flowline at the split carries, keep it (a missing name matches nothing); (c) where exactly one is of major type, keep it; (d) where two or more remaining are named, count for each name they carry the flowlines in the table that carry it, and where exactly one name has the largest count keep those that carry it; (e) keep the first in identifier byte order (D-9, D-1). The upstream name is the kept flowline's name, which may be none.
5. Main path: over the downstream flowlines at the split, apply the tests in order, numbered as the NHDPlusV2 User Guide numbers its rules (Appendix A, "Main path at a flow split"). The first test that one or more downstream flowlines pass settles the split: the main path is the first of the flowlines passing it in identifier byte order (D-9, in place of the guide's lowest ComID). A test no flowline passes settles nothing, and the next test runs.
   1. With an upstream name: name equal to it, major, and coastal.
   2. With an upstream name: name equal to it and major.
   3. Not run: the guide's diverted-fraction rule.
   4. Named, major, and coastal.
   5. Unnamed, major, and coastal.
   6. Named and coastal.
   7. Coastal.
   8. Named and major.
   9. Major.
   10. Named.
   11. Fallthrough, where no test is passed: the first of all the downstream flowlines in identifier byte order (D-9).
6. Write `divergence`: 1 on each main path, 2 on every other flowline that leaves a split, 0 elsewhere, on each input row from its flowline, replacing an input column; return the rows in input row order (D-14) with every input column but a dropped `toid`.

Tie rules, binding: every "exactly one" in step 4 is a count of upstream flowlines passing the step; two or more passing is a tie, and the next step runs. In step 5 the first test passed decides, and two or more flowlines passing it is settled among those flowlines by identifier byte order, not by a later test. Identifier byte order settles every tie, in step 4 (e), among the flowlines passing a test of step 5, and in step 5 test 11: the identifiers compared as text in code-point order (D-1), an integer `id` as its decimal string, so `10` comes before `9` and `B` before `b` (D-9; R 1.3.0 took the numeric or locale minimum, ROADMAP §4). Name equality is exact; a missing name equals nothing; the name count in step 4 (d) counts flowlines over the whole table (one row per flowline). Sentinels, binding: a missing name, a name of white space only, a missing type (not major), a missing `fromnode` (no node), a missing `tonode` (a terminal). Binding: the reading of step 2, the coastal set of step 3, the split and upstream definitions and the five steps of step 4 with their order, the tests of step 5 with their order, and the codes and row order of step 6. Step order otherwise does not bind beyond the check order of Preconditions. Nothing depends on randomness or scheduling (D-15). No CSR index is required.

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried unchanged apart from an input `divergence`, which is replaced, and a `toid` on a table with one row per flowline, which is dropped. The `name_attr` and `type_attr` columns are unchanged. Rows with one `id` carry the same `divergence`.
- `divergence` is an integer in {0, 1, 2}, never missing (I-9).
- A flowline that leaves no split has `divergence` 0. At each split exactly one of the flowlines that leave it has 1 and every other has 2.
- At each split, the flowline with 1 is the one steps 4 and 5 select: the first in identifier byte order of the flowlines passing the first test of step 5 that any passes, or of all the downstream flowlines where none passes one (D-9).
- The values do not read an input `divergence`.
- D-7: for a row-permuted input, every flowline's `divergence` is equal.
- Zero-row input returns zero rows, with `divergence` present and typed `integer` / `int32` (I-11).

## Complexity

O(n + m + s·k) time and O(n + m) space for n flowlines, m connections, s splits, and k flowlines at the largest split: the coastal walk visits each connection once, and each split reads its upstream and downstream flowlines. R's cycle check sorts every connection, O(n + m). The name count is one pass over the table.

## Edge cases

- One flowline, a terminal (`add_divergence_single_flowline`, S-6): 0.
- No connections (`add_divergence_all_terminals`, S-6): five terminals, each 0.
- The worked example (`add_divergence_worked_example`): two splits, one settled by the upstream name (test 1), one by the coast (test 7). The same rows reversed give the same values in the reversed order (`add_divergence_worked_example_shuffled`, D-7).
- One split per test of step 5 (`add_divergence_main_rules`). A same-name canal that ends inland (32) loses to a named river that reaches the coast (33), by test 4, since test 3 is not run. An unnamed coastal river (63) wins over a named coastal canal (62) by test 5; test 6 settles a split where a named coastal canal (133) is beside an unnamed one (132). Test 8 settles nothing between the named canal 82 and the unnamed river 83, and test 9 makes 83 the main path; test 8 settles a split where one named flowline is of a major type (124, over the unnamed river 123 and the named canal 122). Two named coastal rivers, 142 and 143, both pass test 4, and 142, the first of the two in byte order, is the main path, though 1410, an unnamed inland canal that passes no test, is first of all three. The fallthrough gives 1100 over 199 by byte order. R 1.3.0 took the smaller number, 199 (RULES B-3, ROADMAP §4); it read the name alone in tests 3 and 8, ran test 5 only where no downstream flowline was named, and passed a tie on to the next test, making 32, 62, 82, and 1410 the main paths (REVIEW_11072026-M6b-run3 item 3).
- One split per step of step 4 (`add_divergence_upstream_rules`), among them a missing upstream name beside an unnamed downstream flowline: the missing name matches nothing, so B6 is read and 64 is the main path. R 1.3.0 counted a missing name equal to a missing name, read A6, and made 65 the main path (RULES B-3; the roxygen reads "with a name").
- Text identifiers tied on every test (`add_divergence_tie_text`): `B` before `b` in byte order. R 1.3.0 took the locale minimum, `b`.
- A split no flowline reaches (`add_divergence_headwater_split`): no upstream name; the tests run on the downstream flowlines, and byte order makes 1 the main path. This is what a subset cut just above a divergence gives; tests 1 and 2 need the upstream name, so the main channel can differ from the full network's. R 1.3.0 stopped with an internal error ("arguments imply differing number of rows").
- A missing `fromnode` on two flowlines (`add_divergence_fromnode_missing`): no node, so no split; every flowline 0.
- A missing `tonode` (`add_divergence_tonode_missing`): a terminal, which must be listed; 0. R 1.3.0 stopped with an internal error.
- Names of white space only (`add_divergence_name_blank`): no name, so the coastal river 3 is the main path (test 5); the name column comes back as given. R 1.3.0 returned those names as missing values (RULES B-2).
- More than 64 terminals (`add_divergence_many_terminals`): 30 reaches coastal 400 through 40 and is the main path at node 2. R 1.3.0 walked the terminals in groups of neighbouring rows and visited a flowline from the first terminal of its group only, so where inland 500 came first 30 was read as inland and 20, the smaller identifier, became the main path (D-7, RULES B-3).
- A flownetwork carrying `fromnode` and `tonode` (`add_divergence_flownetwork`): the values of the worked example on every row, `toid` kept. R 1.3.0 recursed until "evaluation nested too deeply" (RULES B-3). Without node columns (`add_divergence_flownetwork_no_nodes`): `needs_node_topology`. Rows of one flowline giving two pairs of nodes (`add_divergence_flownetwork_nodes_differ`): `node_id_repeated`. Rows of one flowline disagreeing in type (`add_divergence_flownetwork_type_differs`): `divergence_attribute_inconsistent`.
- A `toid` table carrying `fromnode` and `tonode` (`add_divergence_topo_nodes`): read through the nodes, the values of the worked example, `toid` dropped. Without node columns (`add_divergence_topo_no_nodes`): `needs_node_topology`. An identifier and no topology (`add_divergence_no_topology`): `needs_node_topology`. R 1.3.0 stopped on these two with its representation guidance, without a key, and recursed on a flownetwork without node columns.
- New Hope, a node table with NHDPlus `Divergence` (`add_divergence_new_hope`, outlet 8897784 listed coastal because the table is cut there and the river continues to the sea, `name_attr = "GNIS_ID"`, `type_attr = "FTYPE"`, major `StreamRiver`, `ArtificialPath`, `Connector`): `Divergence` replaced; all 746 values equal NHDPlus `Divergence` (579 coded 0, 83 coded 1, 84 coded 2).
- `coastal_example` (`add_divergence_coastal_example`, its Coastline flowlines removed, 29 terminals listed coastal, `name_attr = "gnis_id"`): all 535 values equal NHDPlus `Divergence`. The case removes the 37 Coastline flowlines because NHDPlus codes them `Divergence` 9, outside the 0, 1, 2 coding, so they have no value to compare. A caller need not remove them. Kept, they join the 29 river mouths into one chain along the shore with one terminal; with that terminal listed coastal, the other 535 values are unchanged and the Coastline flowlines are coded 0 (`fix_probe_coastline.txt`, M6b run 3 unit 8).
- An input `divergence` (`add_divergence_new_hope`, `Divergence`): replaced (RULES B-4), as R 1.3.0 did.
- `name_attr` or `type_attr` naming no column (`add_divergence_name_attr_absent`, `add_divergence_type_attr_absent`): stop, no key (RULES B-2). R 1.3.0 stopped with an internal error.
- A terminal in neither outlet argument (`add_divergence_outlets_unlisted`, 6): `divergence_outlets_unlisted`. R 1.3.0 stopped with a text that listed none. A terminal in both (`add_divergence_outlets_overlap`, 5): `divergence_outlets_overlap`. R 1.3.0 read it as coastal.
- A cycle (`add_divergence_cycle`): `network_cycle`. Its text speaks of the `tonode` and `fromnode` that join a cycle on a node table.
- A table with no `id` column: R warns (`no_id_column`) and continues; Python raises `no_id_column` at ingest (RULES B-5). No case.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57). No case of its own.
- Zero rows: zero rows, typed (`add_divergence_zero_rows`, I-11). R 1.3.0 stopped with an internal error.
- R 1.3.0 also wrote a file, `divergence_checks.txt`, into the working directory whenever step 4 (d) decided; nothing is written (RULES B-3).
- Zero-length line, missing weight: not read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `fromnode` and `tonode`, or, in R, `id` repeated with no `toid` | The function follows the junction points (nodes) at the ends of each flowline, and the network has no fromnode and tonode, or gives a flowline more than one row without toid. | all | make_node_topology(), with add_div = TRUE where an id repeats, then call again; without toid, add fromnode and tonode from the source data; where a node table repeats a flowline's row, keep one row per id. | `needs_node_topology` |
| a node table that repeats an `id`, no `toid` (Python) | The function reads fromnode and tonode from one row per flowline, and the network has no toid and repeats an id; a node table that repeats an id usually repeats a flowline's row. | the rows sharing a repeated id, by `id` | Keep one row per id, then call again. | `node_rows_repeated` (Python; R raises `needs_node_topology` here) |
| a flownetwork whose rows give one `id` two pairs of nodes | A flowline has one pair of ends, and its rows give it two or more. | the flowlines whose rows give more than one pair of fromnode and tonode, by `id` | Give every row of each flowline the same fromnode and tonode, from the source data, then call again. | `node_id_repeated` |
| a flownetwork whose rows give one `id` two names or types | The name and type describe a flowline, and its rows give it more than one. | the flowlines whose rows disagree, by `id` | Give every row of each listed id the same name and type, then call again. | `divergence_attribute_inconsistent` |
| a terminal in neither outlet argument | Whether a downstream flowline reaches the coast decides some splits, so every terminal is listed as coastal or inland. | the terminals in neither argument, by `id` | Add each listed id to coastal_outlet_ids or inland_outlet_ids, then call again. | `divergence_outlets_unlisted` |
| a terminal in both outlet arguments | A terminal reaches the coast or ends inland, not both. | the terminals in both arguments, by `id` | Remove each listed id from coastal_outlet_ids or inland_outlet_ids, then call again. | `divergence_outlets_overlap` |
| cycle | Some flowlines drain back into themselves: following their downstream connections (toid, or tonode to fromnode on a node table) from one of them returns to it. | the flowlines on each cycle, by id | Correct the connection that leads back, toid or the tonode and fromnode that join them, then call again; check_hy_graph() lists each cycle, through to_flownetwork() on a node table. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |
| `name_attr` or `type_attr` not a column | The argument names a column the table lacks. | all | Pass the name of the name or type column. | none: R stops with its own text; Python raises KeyError (RULES B-2) |

`divergence_outlets_unlisted`, `divergence_outlets_overlap`, and `divergence_attribute_inconsistent` were drafted for these stops (agent-drafted, their text read and accepted 2026-11-09; BACKLOG M6). `flownetwork_attribute_inconsistent` is not reused, since its text names divergence and levelpath. `needs_node_topology`, `node_id_repeated`, and `network_cycle` gain `add_divergence` in `raised_by`, their text reused. The M6c run 3 read settled the two texts this note held for it: `network_cycle` speaks of the `tonode` and `fromnode` that join a cycle on a node table and of `check_hy_graph(to_flownetwork(x))`, which lists it, and `node_id_repeated` lists the flowlines. Python raises `node_rows_repeated`, listing the ids, on a node table that repeats an `id` without `toid`, where R raises `needs_node_topology`.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), Data Model Version 2.1, by section and attribute name: PlusFlowlineVAA `Divergence`, `FromNode`, and `ToNode` (confirmed in `REVIEW_11062026.md`); the PlusFlowlineVAA table gives the values of `Divergence` ("0 – feature is not part of a divergence, 1 – main path, 2 – minor path"); Appendix A, "Main path at a flow split", is the source of the main-path rule sequence, the rules by which the main path is selected from the flowlines leaving a split, with the lowest ComID taken where more than one matches; step 5 runs its rules in its order and with its numbers, the third (the diverted fraction) not run (REVIEW_11072026-M6b-run3 item 3). Resolved (REVIEW_11072026-M6b-run3 Citations needed).
- NHDPlus High Resolution User's Guide (Moore and others, 2019, USGS Open-File Report 2019–1096), cited in `vignettes/articles/advanced_network.Rmd` for the value-added attributes, by its `Divergence` attribute entry.
- Vocabulary: `inst/extdata/hy_vocab.json` term `divergence` (type `code`, values 0 none, 1 main, 2 minor) and `feature_type` (alias `ftype`). No 3DHP alias is added: the function writes `divergence` and reads no 3DHP field that BACKLOG M6 lists (ROADMAP §4, D3-205).
- R source: `R/add_divergence.R` (`add_divergence` and methods, `divergence_values`, `divergence_coastal`, `winnow_upstream`, `down_level`, `check_divergence_columns`, `check_divergence_outlets`, `check_divergence_flowline_rows`), `R/sort_network.R` (`id_byte_rank`, the cycle stop), `R/add_toids.R` (the connections of a node table), `R/subset_network.R` (`stop_needs_node_topology`), `R/hy_classes.R` (`as_hy_node`, `new_hy_node`, `hy_requires`).
- Tests: `tests/testthat/test_add_divergence.R` (the `complex split` networks, `coastal_example.gpkg` against NHDPlus `Divergence`, and `down_level` and `winnow_upstream` on single splits from NHDPlus HR and 3DHP data).
- Descriptions: `algorithms/add_toids.md` (the main path a dendritic table keeps), `algorithms/subset_network.md` (the node route and `needs_node_topology`), `algorithms/sort_network.md` (the cycle stop), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC D-1, D-7, D-8, D-9, D-14, D-15, I-1, I-6, I-9, I-11, K-1, K-6, A-2, A-3, A-4, A-9, A-10; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/add_divergence_worked_example.gpkg`, aspatial, INTEGER `id`, `fromnode`, `tonode`, TEXT `name` and `type`, rows in this order, with the values returned for `coastal_outlet_ids = "5"`, `inland_outlet_ids = "6"`, `major_types = "river"`:

| id | fromnode | tonode | name | type | divergence |
| --- | --- | --- | --- | --- | --- |
| 1 | 1 | 2 | Main | river | 0 |
| 2 | 3 | 2 | Trib | river | 0 |
| 3 | 2 | 4 | Main | river | 1 |
| 4 | 2 | 5 | | canal | 2 |
| 5 | 4 | 6 | Main | river | 0 |
| 6 | 5 | 7 | | canal | 2 |
| 7 | 5 | 4 | | canal | 1 |

The terminals are 5 and 6, whose `tonode` no flowline leaves. Coastal: 5, then 3 and 7, which drain to node 4 above it, then 4, which drains to node 5 above 7, then 1 and 2. 6 is not. Node 2 is a split, left by 3 and 4, reached by 1 and 2. Both are named, and only Main is carried by a downstream flowline (3), so the upstream name is Main (step 4 b). Test 1: 3 is named Main, a river, and coastal, and 4 is unnamed, so 3 is 1 and 4 is 2. Node 5 is a split, left by 6 and 7, reached by 4, which has no name. Neither downstream flowline is named or of a major type, so no flowline passes tests 4 to 6; test 7: only 7 is coastal, so 7 is 1 and 6 is 2. Every other flowline leaves no split and is 0.

## Changes

- 2026-11-07, suite 0.1.0, M6b run 3 unit 8: first description. R changes that land with it, with NEWS:
  - SPEC D-9 and the ROADMAP §4 row "Divergence and level-path ties fall through to identifier byte order": both fallthroughs, step 4 (e) and step 5 test 11, take the first identifier in byte order, where R 1.3.0 took the numeric or locale minimum.
  - RULES B-3, accidents: a split no flowline reaches, a missing `tonode` on a listed terminal, zero rows, and a `name_attr` or `type_attr` naming no column stopped with internal errors; a flownetwork recursed; a missing upstream name matched a missing downstream name in step 4 (b), against the roxygen's "with a name"; whether a flowline reaches the coast depended on the order of the terminals once there were more than 64 (D-7); a file was written to the working directory.
  - RULES B-1 (a function that walks node columns reads them wherever the table carries them): a flownetwork carrying `fromnode` and `tonode` is read through its nodes, stopping with `node_id_repeated` or `divergence_attribute_inconsistent`, agent-drafted, where its rows disagree.
  - RULES B-2: the name column comes back as given, where R 1.3.0 returned names of white space only as missing values and a number as text; a terminal listed in neither outlet argument stops with `divergence_outlets_unlisted`, agent-drafted, naming the terminals, and one listed in both with `divergence_outlets_overlap`, agent-drafted, where R 1.3.0 read it as coastal.
  - SPEC A-10 and the ROADMAP §4 row "Error text from the per-function remedies table": a table with no node columns stops with `needs_node_topology`, as `subset_network` does, in place of the representation guidance.
  - SPEC I-9: `divergence` is `integer`, where R 1.3.0 returned `double`.
  - The ROADMAP §4 row added with this unit names the user-visible changes among these: the stop on a terminal listed in both outlet arguments, the name column returned as given, and the `integer` type.
  - Captured, not changed: the ten tests of step 5 with their guards and the five steps of step 4, as the R body runs them (D-9), the third, fifth, and eighth where they differ from the roxygen list; `toid` dropped from a `hy_topo`; an input `divergence` replaced; rows in input order (D-14), which R already kept; the `hy_capabilities()` row, `hy_node` with `hy_topo, hy_flownetwork: make_node_topology` (A-4, BACKLOG M6 code-table row).
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed): Definition and References cite the NHDPlusV2 User Guide by section and attribute name, with no page; References cite `Divergence` 0, 1, 2 to the PlusFlowlineVAA table and the main-path rule sequence to Appendix A, "Main path at a flow split" (Data Model Version 2.1), mark that item resolved, and cite the NHDPlus HR User's Guide by its `Divergence` attribute entry. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 2 (REVIEW_11072026-M6b-run3 item 3, RULES B-1): step 5 follows the NHDPlusV2 User Guide, Appendix A, "Main path at a flow split", in its order and numbering. Test 3, same name alone, is dropped, so the guide's third rule, the diverted fraction, is not run; test 8 reads named and major, where it read the name alone. In the fix round (hydro H-01, H-02, H-03): test 5 reads an unnamed flowline of a major type that reaches the coast, in place of a guard on the whole split; the first test a flowline passes decides, and among the flowlines passing it the first in identifier byte order is the main path, in place of passing a tie to the next test, so the guards of step 5 are dropped as redundant. Definition loses the sentences on where the roxygen list and the body differed and the unconfirmed-agreement sentence, cites the guide, and states the guide's sequence as coded. R changes with NEWS and the ROADMAP §4 row "`add_divergence` follows the User Guide main-path rules". `add_divergence_main_rules` gains a split test 8 settles (124), one test 6 settles (133), and a tie on test 4 beside a flowline that passes no test (142), and its expectation moves: 33 main where 32 was, 63 where 62 was, 83 where 82 was. `add_divergence_upstream_rules` and `add_divergence_name_blank` make their same-name downstream flowlines rivers, so test 2 does the work test 3 did and the alternatives each fixture rules out still differ; their expectations do not change. `new_hope` 746 of 746 and `coastal_example` 535 of 535 still equal NHDPlus `Divergence`.
- 2026-11-07, suite 0.1.0, M6b run 4 housekeeping (unit 7 spec SP-01, RULES P-2): Algorithm step 1's Python sentence says what the code does: `_route` for `hy_node` only, as the front matter registers it, and a `hy_topo`, `hy_leveled`, or `hy_flownetwork` frame carrying node columns read through them outside `_route`. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
