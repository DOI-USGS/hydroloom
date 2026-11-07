---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: [levelpath]
  via:
    hy_node: add_toids
---

# add_streamlevel

## Signature

R: `add_streamlevel(x, coastal = NULL)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_leveled`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `coastal` | column name, text: the column holding a flag that is true where a terminal level path reaches the coast and false where it ends inland; R `NULL` or character length one, Python `None` or `str` | `NULL` / `None` |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_streamlevel(network, *, coastal=None)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9); `coastal` is keyword-only. SPEC A-16 has no row for the function, a phase-2 one. Both languages align `coastal` to a hydroloom name as they align the table (R `align_name_char`, Python the `as_hy` alias map), so a `coastal` that names a source alias reads the renamed column (RULES B-4, every function aligns names before it reads them).

Return: one row per input row, every input column carried, with this column written:

| column | type | when |
| --- | --- | --- |
| `stream_level` | count (vocabulary type `count`): R `integer`, Python `int32`; never missing (I-9); at least 1, since every terminal level path starts at 1 or 4 (NHDPlusV2 User Guide, Appendix A, `StreamLevel`; R 1.3.0 and now) and every other is one more than another | always |

An input `stream_level` column (NHDPlus `StreamLeve`, 3DHP `streamlevel`) is replaced by the computed one; its values are not read (RULES B-4). On the `data.frame` route both languages return the input's column names, so the computed stream level of `new_hope` is returned as `StreamLeve`. Every other input column comes back unchanged, `dn_levelpath` included, and no `dn_levelpath` or `toid` column is added (RULES B-2). Column position is not contract (D-14): R places `stream_level` last; Python keeps the input columns in input order, a replaced column in its place, and appends a column the input lacks. An `hy` input returns its `hy` class in R, as `classify_hy` stamps the result; a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order binds: both languages return the rows in input row order (D-14; cases compare under `order: exact` except `add_streamlevel_from_levelpaths`, whose `prepare` step orders the rows differently in R and Python). A flownetwork input returns every one of its rows, each carrying the value of its level path.

No kernel is named (K-6). The walk over level paths is a language-local kernel below the boundary (K-1); its shape is the author's.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks; Python `no_id_column` on a table with no `id`, where R warns and continues, RULES B-5). The function reads `levelpath` and `dn_levelpath`, and reads them wherever the table carries them. What runs:

- Any table carrying both `levelpath` and `dn_levelpath`, whatever its representation (`hy`, `hy_topo`, `hy_leveled`, `hy_node`, `hy_flownetwork`): read as it stands; nothing is converted, and `toid` and the node columns are not read.
- `hy_topo` and `hy_leveled` with `levelpath` and no `dn_levelpath`: each flowline's `dn_levelpath` is the `levelpath` of the flowline its `toid` names; a `toid` that is not an `id` in the table is terminal (I-4). This is the table `add_levelpaths()` returns (RULES B-3).
- `hy_node` with `levelpath` and no `dn_levelpath`: converted with `add_toids()` (default `return_dendritic = TRUE`), then read as a `hy_topo` (RULES B-3, the code table gives `via: add_toids`). R prints the `hy_node_to_topo()` message first (no key; A-12, Python prints nothing). The conversion raises what `add_toids` raises: without `divergence`, `divergence_required`; with `divergence` missing on some rows, `divergence_missing`; with a divergence that has no main path or more than one, `divergence_coding_invalid`.
- `hy_flownetwork` with `levelpath`, `downmain`, and no `dn_levelpath`: each row's `dn_levelpath` is the `levelpath` of the `toid` on its flowline's `downmain` TRUE row; a flowline with no such row, or whose `downmain` `toid` is not an `id` in the table, is terminal (I-4). `upmain` is not read (RULES B-1: the output can be formed).
- `hy_flownetwork` with `levelpath` and neither `dn_levelpath` nor `downmain`: stops (below).

`coastal`, when given, must name a column of the input. It is a flag (RULES B-4): 0/1 or TRUE/FALSE, read as true and false. Where it is not given, every terminal level path is read as coastal. What is raised, in check order:

- No `levelpath` column, on any representation, or a `hy` table (no `toid`, no `fromnode`/`tonode`) with `levelpath` and no `dn_levelpath`: stop with the representation guidance (`needs_leveled`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- `hy_flownetwork` with `levelpath` and neither `dn_levelpath` nor `downmain`: stop with `dn_levelpath_required`, since a flowline with two `toid` and no `downmain` gives no one downstream level path (RULES B-1). Python raises `HydroloomError`.
- `coastal` names a column the table lacks: R stops with "coastal attribute <name> must be in x", a text with no key; Python raises `KeyError` carrying the column name, with no catalog key (RULES B-2, A-10).
- A value in the `coastal` column that is missing or not 0, 1, TRUE, or FALSE, on any row, read or not: stop with `flag_value_not_binary`, naming the column as the caller gave it and the flowlines by `id`, each once, in the order of each one's first row in the input (RULES B-1, a flag column; SPEC I-9). A column of any other type stops on every row. Python raises `HydroloomError`.
- A missing value (R `NA`, Python `NaN` or `None`) in `levelpath`: stop with `stream_level_levelpath_missing`, listing those flowlines by `id`, each once, in the order of each one's first row in the input (RULES B-1). Python raises `HydroloomError`.
- A level path given more than one downstream level path (Algorithm step 2): stop with `dn_levelpath_inconsistent`, listing by `id` the flowlines of each such level path whose `dn_levelpath` is not their own `levelpath`, each once, in the order of each one's first row in the input (RULES B-2: a coding with several readings is refused). Python raises `HydroloomError`.
- With `coastal`, a terminal level path whose flag is true on some and false on others of the rows Algorithm step 3 reads for it: stop with `coastal_flag_inconsistent`, naming the column as the caller gave it and those level paths by `levelpath` value, each once, in the order of each one's first row in the input (RULES B-2: a flag read for a level path comes from the rows that reach its terminal; where those rows disagree the call stops, naming the level path). Python raises `HydroloomError`.
- A cycle among level paths, one draining back into itself through others: stop with `network_cycle`, from the sort (Algorithm step 4; `sort_network.md`).

A missing `dn_levelpath` value is not an error: it reads as terminal, as a missing `toid` does (I-5). Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10), apart from the `coastal` column stop.

## Definition

Roxygen: applies a topological sort and calculates stream level. Terminal level paths are assigned level 1. Paths that terminate at a level 1 are assigned level 2. This pattern is repeated until no paths remain. If a TRUE/FALSE coastal attribute is included, coastal terminal paths begin at 1 and internal terminal paths begin at 4 as is implemented by the NHD stream leveling rules. `coastal`: character attribute name containing a logical flag indicating if a given terminal catchment flows to the coast or is an inland sink. If no coastal flag is included, all terminal paths are assumed to be coastal.

Stream level counts the steps from a river's terminal up through the tributaries that join it. A level path is a main river path, from a headwater down to where it joins a larger river or ends (`add_levelpaths.md`). A level path that ends at a terminal, a `dn_levelpath` that names no level path in the table, has stream level 1 where it reaches the coast and 4 where it ends inland; a level path that joins another has one more than the level path it joins. Every flowline takes the stream level of its level path. So a tributary of a coastal river is 2, a tributary of that tributary 3, and a tributary of an inland river 5. NHDPlus `StreamLeve` carries this value (NHDPlusV2 User Guide, Appendix A, `StreamLevel`), and the start values 1 for a terminal that reaches the coast and 4 for one that ends inland are that rule's; the vocabulary's `stream_level` definition agrees (M1 H-25). A minor channel below a divergence (a place where a river splits) starts a level path of its own, since level-path assignment stops at Divergence 2 (NHDPlusV2 User Guide, Appendix A, `StreamLevel`), and its stream level is one more than that of the level path it drains to.

`dn_levelpath` is NHDPlus PlusFlowlineVAA `DnLevelPat`, the level path of each flowline's main downstream flowline: the flowline's own `levelpath` except on the outlet flowline of a level path, where it is the level path that one joins. The function reads it, or takes it from `toid` on a table with one `toid` per flowline, or from the `downmain` `toid` on a flownetwork (Preconditions), and reads each level path's downstream level path from the rows whose `dn_levelpath` is not their own. A level path whose rows give only itself is terminal: it leaves the table partway along its length, as `new_hope` does, whose outlet flowline's `DnLevelPat` is its own `LevelPathI` (RULES B-1).

These values are NHDPlus `StreamLeve` only where the table holds every flowline downstream to each terminal, NHDPlus's `LevelPathI` and `DnLevelPat`, and a `coastal` flag that marks NHDPlus's coastal terminals. On a table that ends upstream of its terminal, each level path that leaves the table is a terminal of level 1, and each value in its basin is NHDPlus `StreamLeve` less a drop: the NHDPlus `StreamLeve` at the table's outlet flowline less 1. On `new_hope` the outlet flowline (COMID 8897784) has `StreamLeve` 2, so the drop is 1 and every value is NHDPlus `StreamLeve` less 1: level path 250009005 continues below the table at level 2 (`DnLevel` 2) and is 1 here. With `coastal`, a terminal made by clipping is read by the flag like any other terminal, so it starts at 4 unless the caller sets the flag TRUE on the rows step 3 reads; a flag that is TRUE only on NHDPlus's coastal terminal flowlines (`TerminalFl` 1) is FALSE on every row of a clipped basin, which then starts at 4 (`add_streamlevel_clipped_coastal`). The stream level is a property of the table given.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names (`hy_reverse`). `hy`: where the table carries `levelpath` and `dn_levelpath`, the body; otherwise re-classify and dispatch, or stop with `needs_leveled`. `hy_topo` and `hy_leveled`: the body, taking `dn_levelpath` from `toid` where the table lacks it. `hy_node`: the body where the table carries both columns; with `levelpath` alone, `add_toids()` (R `hy_node_to_topo`), then the `hy_topo` method. `hy_flownetwork`: the `hy_topo` method where the table carries `dn_levelpath` or `downmain`; otherwise stop. Python: `as_hy`, then the body on any frame carrying both columns, and otherwise `_route` with native bodies for `hy_topo` (a `hy_leveled` frame takes it, A-3), which takes `dn_levelpath` from `toid`, and for `hy_flownetwork`, which takes it from `downmain` or stops with `dn_levelpath_required`; `convert` `add_toids` for `hy_node`; and the `needs_leveled` stop for `hy`.
2. Checks (Preconditions), then downstream level paths. Write `dn` for each row's `dn_levelpath`. A row leaves its level path where `dn` is missing, names no level path in the table, or names a level path other than its own; a missing `dn` and one that names no level path in the table are both terminal and are one value. A level path's downstream level path is the one value its leaving rows give. Where it has no leaving rows it is terminal. Where its leaving rows give two or more values, among them terminal, it stops (`dn_levelpath_inconsistent`). Zero rows: return the input with `stream_level` added, typed `integer` / `int32`, no rows (I-11).
3. Start values. A terminal level path starts at 1. With `coastal`, the flag is read for each terminal level path on its terminal rows (rows whose `dn` is terminal), or, where it has none, on every one of its rows; no row of a level path that is not terminal is read. A level path has no terminal row only on a table that carries `dn_levelpath`, since one taken from `toid` or `downmain` is terminal on the outlet flowline; on such a table `toid` is not read and may be absent (a `hy` or `hy_node` table), so the outlet flowline cannot be told from the other rows, and every row is read. Where the rows read are all true the level path starts at 1, and where they are all false it starts at 4. Where they disagree the call stops (`coastal_flag_inconsistent`, RULES B-2), naming every such level path. Without `coastal`, every terminal level path starts at 1.
4. Sort (D-4): put the level paths in `sort_network()` order on (`levelpath`, downstream level path), terminal written as the outlet value, so each level path is visited after the one it drains to when the order is reversed. The sort stops on a cycle (`network_cycle`). Any order that visits a level path after the level path it drains to gives the same values.
5. Walk downstream first: each level path that is not terminal takes the stream level of its downstream level path plus 1.
6. Write `stream_level` on each input row from its `levelpath`, replacing an input column, and return the rows in input row order (D-14) with every input column unchanged.

Tie rules, binding: none can arise, since each level path has one downstream level path (step 2) and its stream level is that one's plus 1. Sentinels, binding: a `dn_levelpath` that is missing, the outlet value (`0`, `""`), or any value that is not a `levelpath` in the table is terminal (I-4, I-5); a level path whose rows name only itself is terminal; the start values 1 and 4. Binding: the leaving-row rule of step 2, the start values of step 3, the rows they read, and the stop where those rows disagree, the plus 1 of step 5, the derivation of `dn_levelpath` from `toid` and from `downmain` in Preconditions, and the row order of step 6. Step order otherwise does not bind beyond the check order of Preconditions. Nothing depends on randomness or scheduling (D-15). No CSR index is required.

## Postconditions

- Every input row is returned, once, in input row order; every input column is carried unchanged apart from an input `stream_level`, which is replaced. Rows with one `levelpath` carry the same `stream_level`.
- `stream_level` is an integer, never missing (I-9), and at least 1 on every row (the start values of Algorithm step 3, NHDPlusV2 User Guide, Appendix A, `StreamLevel`).
- A terminal level path has `stream_level` 1 without `coastal`; with `coastal`, 1 where the flag is true on the rows step 3 reads and 4 where it is false on them (where they disagree the call stops).
- A level path whose downstream level path is in the table has `stream_level` one more than that level path's.
- On a table with no `coastal` argument, every terminal level path is 1. Given `coastal`, every flowline whose level path drains to an inland terminal is at least 4.
- D-7: for a row-permuted input, every flowline's `stream_level` is equal.
- Zero-row input returns zero rows, with `stream_level` present and typed `integer` / `int32` (I-11).

## Complexity

O(n + p log p) time and O(n) space for n rows and p level paths: one pass over the rows finds each level path's downstream level path, the sort is linear in p (`sort_network.md`), and the walk visits each level path once; the distinct-value step is a sort or a hash over the rows.

## Edge cases

- One terminal level path (`add_streamlevel_one_path`): every row 1.
- Nested tributaries (`add_streamlevel_worked_example`): 1, 2, 3, and 4 up the levels. The same rows reversed give the same values in the reversed order (`add_streamlevel_worked_example_shuffled`, D-7).
- A coastal terminal beside an inland one (`add_streamlevel_coastal`, `coastal` TRUE on the coastal terminal flowline only): the coastal basin is 1 and 2, the inland basin 4, 5, and 6. With no `coastal` argument (`add_streamlevel_no_coastal`), both start at 1.
- `coastal` with a missing value (`add_streamlevel_coastal_missing`, missing on 5, a flowline whose flag step 3 does not read): stop with `flag_value_not_binary` (RULES B-1). R 1.3.0 read a missing flag on a terminal flowline as coastal and did not read the others.
- `coastal` naming no column (`add_streamlevel_coastal_absent`): stop, no key (RULES B-2). R 1.3.0 read every terminal as coastal (RULES B-3, a silent no-op).
- A clipped network (`add_streamlevel_clipped`): a `dn_levelpath` naming level path 999, outside the table, is terminal (I-4), and a level path that names itself on every row is terminal (RULES B-1); both are 1, their tributaries 2. R 1.3.0 dropped the second level path, returning no stream level on its rows, and made each of its tributaries a terminal.
- The clipped network with `coastal` (`add_streamlevel_clipped_coastal`, TRUE on 4 and 5, the rows of level path 300): level path 100 is FALSE on its terminal row 1 and starts at 4 (4, 4, 5); level path 300 has no terminal row, so step 3 reads every row, and TRUE on both starts it at 1 (1, 1, 2). The fixture was TRUE on 5 alone until REVIEW_11062026-M6b-run2 item 3, and the any-row rule read that as coastal; it now stops (RULES B-2; `add_streamlevel_clipped_coastal_disagree`), so 4 is TRUE too and the layer is unchanged.
- The flag read for one terminal level path disagrees (`add_streamlevel_coastal_disagree`, `add_streamlevel_coastal` with `dn_levelpath` missing on 2): 1 and 2 both reach the terminal of level path 100 (I-5), TRUE on 1 and FALSE on 2, so stop with `coastal_flag_inconsistent`, naming level path 100 (RULES B-2). A self-only level path whose rows disagree stops the same way (`add_streamlevel_clipped_coastal_disagree`, the clipped network with TRUE on 5 alone and FALSE on 4): stop with `coastal_flag_inconsistent`, naming level path 300. Every row of 300 is read because the table carries `dn_levelpath`, so `toid` is not read, and a `hy` or `hy_node` table carrying `dn_levelpath` may have no `toid`; nothing in the columns read tells the outlet flowline from the others. Rows step 3 does not read do not stop: a level path that is not terminal, or a row partway along a terminal level path that has a terminal row (FALSE on 2 in `add_streamlevel_coastal`). Until REVIEW_11062026-M6b-run2 item 3 the level path was coastal where any row read was TRUE; R 1.3.0 read the one row that leaves the level path.
- Walker (`tests/testthat/test_streamorder-level.R`, walker.gpkg): the outlet flowline (COMID 5329303, level path 10022949) has `DnLevelPat` 10000002, which is not a `LevelPathI` in the table, so its level path is terminal (I-4) and 1, matching NHDPlus `StreamLeve` 1; the test writes 0 over that value, which reads the same. Where level path 10000002 lies in NHDPlusV2 VPU 16, and why NHDPlus gives 1 to a level path that names another, is not confirmed from the repository (References). No rule is broken: the function reads the table given.
- New Hope, a node table carrying `LevelPathI` and `DnLevelPat` (`add_streamlevel_new_hope`): `StreamLeve` replaced; each value is NHDPlus `StreamLeve` less 1, on all 746 flowlines, the `StreamLeve` at the table's outlet flowline (2) less 1 (Definition). R 1.3.0 returned no stream level on the 75 flowlines of level path 250009005, and each of the others was 1 less than here.
- A table from `add_levelpaths()` (`add_streamlevel_from_levelpaths`): no `dn_levelpath`, which `toid` gives; 6, 3, and 1 are 1, 4, 7, and 2 are 2, and 5 is 3. R 1.3.0 stopped (RULES B-3).
- A node table with `levelpath` and no `dn_levelpath` (`add_streamlevel_node`): converted with `add_toids()`, the levels of the worked example (RULES B-3). At node 40, 5 splits into 4 (divergence 1) and 9 (divergence 2); `add_toids()` keeps 5 to 4, and 9, a minor channel on level path 60 draining to 1, is 2.
- A flownetwork carrying `dn_levelpath` (`add_streamlevel_flownetwork`): every row of 5, split into 4 and 9, is 2; 9, the minor channel, is its own level path, 2. R 1.3.0 recursed until "evaluation nested too deeply" (RULES B-3). With `downmain` in place of `dn_levelpath` (`add_streamlevel_flownetwork_downmain`, FALSE on 5 to 9): `dn_levelpath` is the `levelpath` of each flowline's `downmain` `toid`, and the values are the same (RULES B-1). With neither (`add_streamlevel_flownetwork_no_dn`): stop with `dn_levelpath_required`.
- No `levelpath` column (`add_streamlevel_no_levelpath`): stop with `needs_leveled`.
- A missing `levelpath` (`add_streamlevel_levelpath_missing`, on 6): stop with `stream_level_levelpath_missing` (RULES B-1). R 1.3.0 returned no stream level on that row.
- A level path given two downstream level paths (`add_streamlevel_dn_inconsistent`, 20 into 10 on 4 and into 50 on 5): stop with `dn_levelpath_inconsistent` (RULES B-2). R 1.3.0 returned the rows of that level path twice. A missing `dn_levelpath` on a flowline partway along a level path that joins another is a second reading, terminal beside the level path joined, and stops the same way.
- An input `stream_level` (`add_streamlevel_new_hope`, `StreamLeve`): replaced (RULES B-4). R 1.3.0 returned `stream_level.x` and `stream_level.y`.
- A table with no `id` column: R warns (`no_id_column`), computes, and names rows by position in its stops; Python raises `no_id_column` at ingest (RULES B-5). No case.
- A cycle among level paths: stop with `network_cycle`, from the sort. No case of its own; `sort_network.md` holds them. The key's text speaks of flowlines and `toid`, for the M6 read.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero rows: zero rows, typed (`add_streamlevel_zero_rows`, I-11).
- Zero-length line, missing weight, empty name: not read.

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `levelpath` column, or a `hy` table with no `toid` and no `dn_levelpath` | The function follows each flowline's levelpath, the identifier of the main river it lies on, and the network has none, or has no toid to read the downstream levelpath from. | all | add_levelpaths(), after add_toids() where the network has no toid, then call again. | `needs_leveled` |
| a flownetwork with neither `dn_levelpath` nor `downmain` | Some flowlines have more than one toid at a divergence, and nothing says which is the main channel. | all | Call add_streamlevel() on the network before to_flownetwork(), then call again. | `dn_levelpath_required` |
| a `coastal` value missing or not 0, 1, TRUE, FALSE | A flag is true or false on every row. | the flowlines with such a value, by `id` | Recode the values to 0 or 1, or TRUE or FALSE, with no missing value, then call again. | `flag_value_not_binary` |
| a missing `levelpath` value | Each flowline takes the stream level of the levelpath it lies on. | the flowlines with no `levelpath`, by `id` | Compute levelpath with add_levelpaths(), then call again. | `stream_level_levelpath_missing` |
| a level path given two or more downstream level paths | A levelpath drains to one levelpath or ends at a terminal (a dn_levelpath that is missing or names no levelpath in the table). | the flowlines of each such level path whose `dn_levelpath` is not their own `levelpath`, by `id` | Recompute levelpath with add_levelpaths() on the network without its dn_levelpath column, then call again. | `dn_levelpath_inconsistent` |
| a terminal level path whose `coastal` flag is true on some and false on others of the rows step 3 reads | A terminal levelpath starts at 1 where it reaches the coast and 4 where it ends inland, so the flowlines read for it carry one value. | the terminal level paths, by `levelpath` value | Set the coastal flag to one value on the flowlines read for each listed levelpath, or, where a missing or wrong dn_levelpath makes a flowline partway along it read as terminal, correct that dn_levelpath; then call again. | `coastal_flag_inconsistent` |
| a cycle among level paths | Some level paths drain back into themselves. | the level paths in the cycle | check_hy_graph() to list them, then correct their dn_levelpath. | `network_cycle` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before as_hy(). | `id_toid_pair_repeated` |
| `coastal` not a column | The argument names a column the table lacks. | all | Pass the name of the coastal flag column. | none: R stops with its own text; Python raises KeyError (RULES B-2) |

`dn_levelpath_required`, `stream_level_levelpath_missing`, and `dn_levelpath_inconsistent` are drafted for these stops (agent-drafted, for the M6 read of `remedies.json`; BACKLOG M6). `levelpath_missing` is not reused, since its text speaks of `upmain`. `coastal_flag_inconsistent` is drafted for the coastal stop in M6b run 3 unit 4 (agent-drafted, for the same read); it names level paths by value, as RULES B-2 has the stop name the level path, where the other keys name flowlines by `id`. `needs_leveled`, `flag_value_not_binary`, and `network_cycle` gain `add_streamlevel` in `raised_by`, their text reused. For the M6 read: the `flag_value_not_binary` fix says "before hy()", where `coastal` is read by this function and not at ingest; the `network_cycle` text speaks of flowlines and `toid`, where the cycle here is among level paths; the `needs_leveled` R text says "requires hy_leveled", where a `hy_topo` with `levelpath` runs. The `hy_node` conversion's stops belong to `add_toids`.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), by section and attribute name: PlusFlowlineVAA `StreamLeve`, `LevelPathI`, and `DnLevelPat`, the level path of the main downstream flowline; Appendix A, `StreamLevel`, the stream-leveling rule, its start values 1 for a terminal that reaches the coast and 4 for one that ends inland, and the stop of level-path assignment at Divergence 2, and `LevelPathID`. Citation needed: what level path 10000002 is in NHDPlusV2 VPU 16, and why NHDPlus gives `StreamLeve` 1 to the `walker` outlet flowline (COMID 5329303), whose `DnLevelPat` names it (Edge cases).
- NHDPlus High Resolution User's Guide (Moore and others, 2019, USGS Open-File Report 2019–1096), cited in `vignettes/articles/advanced_network.Rmd` for the value-added attributes, by its `StreamLeve` and `DnLevelPat` attribute entries.
- 3DHP flowline `streamlevel` and `dnlevelpath`, aliased in the vocabulary (ROADMAP §4, D3-205). Both are field names in the 3DHP flowline specification: `streamlevel` "should be constant for a mainstemid", and `dnlevelpath` is the "Levelpath identifier of the feature on the main path immediately downstream", typed Double there. Source: U.S. Geological Survey, "3D Hydrography Program 3DHP_all: Flowline", the Flowline data dictionary of the 3D Hydrography Program Products: 3DHP_all 2023 Service Specification (National Geospatial Program standards and specifications; the specification's download is dated October 2, 2023), https://www.usgs.gov/ngp-standards-and-specifications/3d-hydrography-program-3dhpall-flowline.
- M1 H-25 (`dev/milestones/M1.md`): the vocabulary's `stream_level` definition states 1 and 4, agreeing with Appendix A.
- R source: `R/add_streamorder-level.R` (`add_streamlevel` and methods, `stream_level_values`, `check_coastal_flag`, `check_coastal_agree`, `check_stream_level_levelpath`), `R/sort_network.R`, `R/add_toids.R` (the `hy_node` conversion), `R/hy_classes.R` (`hy_classify_and_redispatch`, `hy_node_to_topo`, `hy_requires`).
- Tests: `tests/testthat/test_streamorder-level.R` (walker.gpkg against NHDPlus `StreamLeve`, with and without `coastal`, and a table with only `LevelPathI` and `DnLevelPat`).
- Descriptions: `algorithms/add_levelpaths.md` (`levelpath` and the stream-leveling rule), `algorithms/sort_network.md` (the order and the cycle stop), `algorithms/add_toids.md` (the `hy_node` conversion), `algorithms/hy_capabilities.md` (the code-table row).
- SPEC I-4, I-5, I-6, I-9, I-11, K-1, K-6, D-4, D-7, D-14, D-15, A-3, A-4, A-9, A-10, A-12; RULES B-1, B-2, B-3, B-4, B-5. SPEC I-9 gives the start value of 1 ("stream level at 1", `7de4f15`) beside "never missing".

## Worked example

Fixture `fixtures/add_streamlevel_worked_example.gpkg`, aspatial, INTEGER columns, rows in this order, with the values returned:

| id | toid | levelpath | dn_levelpath | stream_level |
| --- | --- | --- | --- | --- |
| 1 | 0 | 10 | 0 | 1 |
| 2 | 1 | 10 | 10 | 1 |
| 3 | 2 | 10 | 10 | 1 |
| 4 | 2 | 20 | 10 | 2 |
| 5 | 4 | 20 | 20 | 2 |
| 6 | 5 | 30 | 20 | 3 |
| 7 | 6 | 40 | 30 | 4 |
| 8 | 3 | 50 | 10 | 2 |

`add_streamlevel(x)`. Level path 10 leaves on 1 to 0, no level path in the table: terminal, 1. 20 leaves on 4 into 10: 2. 50 leaves on 8 into 10: 2. 30 leaves on 6 into 20: 3. 40 leaves on 7 into 30: 4. Rows 2, 3, and 5 name their own level path and are not read for the downstream level path.

Fixture `fixtures/add_streamlevel_coastal.gpkg`: basin A, level path 100 (1, 2) with tributary 200 (3), drains to the coast, and `coastal` is TRUE on 1; basin B, level path 300 (4, 5) with tributary 400 (6) and its tributary 500 (7), ends inland, and `coastal` is FALSE throughout. With `coastal = "coastal"`: 1, 1, 2, 4, 4, 5, 6. Without: 1, 1, 2, 1, 1, 2, 3.

## Changes

- 2026-11-06, suite 0.1.0, M6b run 2 unit 6: first description. R changes that land with it, with NEWS:
  - RULES B-4 ("a function that recomputes a term replaces the column"): an input `stream_level` is replaced, where R 1.3.0 returned `stream_level.x` and `stream_level.y`; SPEC I-9: the column is `integer`, where R 1.3.0 returned `double`.
  - RULES B-1 and B-3: a level path whose rows name only itself in `dn_levelpath` is terminal, where R 1.3.0 dropped it, returning no stream level on its rows and making its tributaries terminals; on `new_hope` 75 values were missing and every other was 1 less than here.
  - RULES B-3 (the code table, the `hy_leveled` documentation, and the stop's guidance all give `add_levelpaths()` output as accepted, and no hydroloom function adds `dn_levelpath`): on a table with one `toid` per flowline and no `dn_levelpath`, `dn_levelpath` is the `levelpath` of each flowline's `toid`; a node table with `levelpath` alone is converted with `add_toids()`, where R 1.3.0 stopped.
  - RULES B-3 (an evaluation-depth error): a flownetwork carrying `dn_levelpath` is read as it stands; without `dn_levelpath` it stops with `dn_levelpath_required`, agent-drafted.
  - RULES B-1 and B-4 (a flag column): a `coastal` value missing or not 0, 1, TRUE, FALSE stops with `flag_value_not_binary`, where R 1.3.0 read a missing value on a terminal flowline as coastal and stopped with "invalid argument type" on text. RULES B-2 and B-3 (a silent no-op): a `coastal` naming no column stops, where R 1.3.0 read every terminal as coastal.
  - RULES B-1: a missing `levelpath` stops with `stream_level_levelpath_missing`, agent-drafted, where R 1.3.0 returned no stream level on that row; RULES B-2: a level path given two downstream level paths stops with `dn_levelpath_inconsistent`, agent-drafted, where R 1.3.0 returned its rows twice.
  - RULES B-2: `dn_levelpath` is returned unchanged, where R 1.3.0 returned missing values as 0.
  - A-4, BACKLOG M6 code-table row (D3-70): the `hy_capabilities()` row is `hy_topo` with `levelpath` and `hy_node: add_toids`, in place of 1.3.0's `hy_leveled`.
  - ROADMAP §4 (D3-205): 3DHP `streamlevel` and `dnlevelpath` become `3dhp` aliases of `stream_level` and `dn_levelpath`, since the function replaces the one and reads the other.
  - Captured, not changed: a missing `dn_levelpath` reads as terminal, as R 1.3.0 filled it with 0; a terminal level path is coastal where the flag is true on the rows that reach the terminal; rows in input order (D-14), which R already kept; any table carrying both columns read as it stands, as R 1.3.0 read every `hy` class but the flownetwork.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 6 fix round (hydro H-01 to H-09, H-14, H-15; style S-01 to S-06, S-10, S-11):
  - H-08, RULES B-1 (raise only where the output cannot be formed): a flownetwork carrying `downmain` and no `dn_levelpath` takes each flowline's `dn_levelpath` from the `levelpath` of its `downmain` `toid`; `dn_levelpath_required` stops only where both are absent. New case `add_streamlevel_flownetwork_downmain`.
  - H-07, H-09, S-01, S-02 (prose Error messages, RULES B-4 "terminal"): `dn_levelpath_required` and `dn_levelpath_inconsistent` redrafted, one remedy each, "terminal" glossed, "at a divergence". `stream_level_levelpath_missing` unchanged.
  - H-03: new case `add_streamlevel_clipped_coastal` fixes step 3's fallback; behavior unchanged.
  - H-15: `add_streamlevel_node` gains minor channel 9 below a divergence at node 40; its layer gains row 9.
  - H-01, H-02, H-04, H-05, H-06: Definition, Signature, Postconditions, Edge cases, and References reworded; no behavior change. "At least 1" cites the Appendix A start values, not I-9.
  - S-03, RULES B-4 (every function aligns names before it reads them): the `coastal` alignment gets a NEWS line and a ROADMAP §4 row.
  - S-06, H-14, RULES P-2: the roxygen "Required attributes" line, "(see note 1)", and "coast of is" corrected, and the Definition quote with them.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 7 fix round (style ST-01; SPEC A-3, A-4; RULES P-2): `requires` lists `hy_flownetwork` beside `hy_topo`, with `levelpath`, since both languages run a flownetwork carrying `levelpath` and `downmain` or `dn_levelpath` (H-08), and `hy_capabilities()` reported it unavailable. The columns are one list for every pattern (A-4), so the row reports a flownetwork with `levelpath` available though one with neither `downmain` nor `dn_levelpath` stops (`dn_levelpath_required`). Algorithm step 1 names the Python `hy_flownetwork` body, which reads `downmain`, beside the `hy_topo` body, which reads `toid` (spec SP-02). The `hy_capabilities.md` code-table row matches. No Preconditions, Postconditions, case, or layer changes.
- 2026-11-07, suite 0.1.0, M6b run 3 unit 4 (REVIEW_11062026-M6b-run2 item 3; RULES B-2, a flag read for a level path comes from the rows that reach its terminal, and where those rows disagree the call stops, naming the level path): with `coastal`, a terminal level path whose rows read in step 3 disagree stops with `coastal_flag_inconsistent`, agent-drafted, where any TRUE row made it coastal (Preconditions, Algorithm step 3, Postconditions, Edge cases, Remedies). New raise case `add_streamlevel_coastal_disagree`; `add_streamlevel_clipped_coastal` flags both rows of level path 300, its layer unchanged, and its former fixture is the raise case `add_streamlevel_clipped_coastal_disagree`. References cite the 3DHP flowline specification for `streamlevel` and `dnlevelpath` and SPEC I-9 for the start value of 1.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed): the NHDPlusV2 User Guide is cited by section and attribute name, with no page, in Signature, Definition, Postconditions, and References; the Signature and Postconditions change only in citation form. References cite the NHDPlus HR User's Guide by its `StreamLeve` and `DnLevelPat` attribute entries and the 3DHP Flowline page by title with no revision date, and keep the `walker` question (level path 10000002, COMID 5329303) as citation needed. No binding change.
