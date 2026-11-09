---
requires:
  pattern: [hy_topo, hy_flownetwork]
  columns: []
  via:
    hy_node: add_toids
---

# add_levelpaths

## Signature

R: `add_levelpaths(x, name_attribute, weight_attribute, override_factor = NULL, status = FALSE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `name_attribute` | column name, text: the column holding each flowline's name identifier (NHDPlus `GNIS_ID` or `GNIS_NAME`) | required |
| `weight_attribute` | column name, text: the column holding each flowline's weight, a number (NHDPlus `ArbolateSu`) | required |
| `override_factor` | number, R `NULL` or numeric length one, Python `None` or float | `NULL` / `None` |
| `status` | flag, R only: R `logical` length one | `FALSE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_levelpaths(network, name_attribute, weight_attribute, *, override_factor=None)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9). `status` turns on R's text progress bar; Python shows no progress (A-12), so the argument has nothing to do and is not in the Python signature (RULES B-5). SPEC A-16 has no row for the function, a phase-2 one. Both languages align `name_attribute` and `weight_attribute` to hydroloom names as they align the table (R `align_name_char`, Python the `as_hy` alias map), so `"ArbolateSu"` reads the `arbolate_sum` column.

Return: one row per flowline of the dendritic network the function walks (Definition), every input column carried, with these columns written:

| column | type | when |
| --- | --- | --- |
| `levelpath_outlet_id` | identifier: R the type of `id` (I-1, I-2), Python `str` | always |
| `topo_sort` | count: the input's column when it has one (NHDPlus `Hydroseq`, 3DHP `hydrosequence` are aliases), unchanged; otherwise computed by `add_topo_sort()`, R `integer`, Python `int32` (I-9) | always |
| `levelpath` | identifier (vocabulary type `id`): the `topo_sort` value of the level path's outlet; R `integer`, or `character` beyond 32 bits, as `hy()` ingests an identifier (I-1, I-2), Python `str`, the decimal string of the integer value (I-1; `250010365`, never `250010365.0`) | always |

An input `levelpath` or `levelpath_outlet_id` column (NHDPlus `LevelPathI`) is replaced by the computed one. On the `data.frame` route both languages return the input's column names, so the computed level path of `new_hope` is returned as `LevelPathI` and the supplied `topo_sort` as `Hydroseq`. Column position is not contract (D-14): R places `id`, `toid`, `levelpath_outlet_id`, `topo_sort`, `levelpath` first, then the geometry, then the other columns; Python keeps the input columns in input order, a replaced column in its place, and appends `levelpath_outlet_id`, `topo_sort`, `levelpath`, in that order, where the input lacks them. An `hy` input returns class `hy_leveled` in R; a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute.

Row order does not bind (Postconditions; cases compare under `order: ignore`). R returns the rows in ascending `topo_sort`, downstream first; Python keeps the input row order of the rows it returns (D-14). See Changes.

Named kernel (K-6, level path assignment, DESIGN §4). Its signature binds both languages, R at extraction (K-10). It lives in Python `_kernels/sequential.py` and will live in R `R/kernel-sequential.R` (the K-9 module table), with the same names and order in both:

`level_paths(indptr, indices, priority, weight, id_rank) -> outlet`

- `indptr` `NDArray[np.int64]`, length n + 1, and `indices` `NDArray[np.int64]`, length m: the upstream graph of the dendritic network in CSR (K-2), one dense position (0 to n − 1) per flowline. The range of position i holds the positions of the flowlines whose `toid` is i (I-4: a `toid` outside the table is no connection). Order within a range does not bind.
- `priority` `NDArray[np.int64]`, length n: the name tier of each flowline against the flowline it drains to, 1 where its name matches that flowline's name, 2 where it has a name that does not, 3 where it has no name (Algorithm step 5). With `override_factor`, every value is 1.
- `weight` `NDArray[np.float64]`, length n: each flowline's `weight_attribute` value, multiplied by `override_factor` on the rows of priority 1 before `priority` is set to 1 throughout when `override_factor` is given. No value is missing (Preconditions).
- `id_rank` `NDArray[np.int64]`, length n: the 0-based rank of each flowline's `id` in ascending identifier byte order (D-1), all distinct.
- `outlet` `NDArray[np.int64]`, length n: for each position, the position of the most downstream flowline on its level path.

Tie rules of the kernel, binding:

- The main upstream flowline of position i is the j in i's range with the smallest `priority[j]`; among those, the largest `weight[j]`; among those, the smallest `id_rank[j]`. Weights are compared exactly, with no tolerance. The third key makes the choice unique, so it does not depend on range order or input row order (D-7, D-11).
- Every position is on exactly one level path. A level path starts at a position that is no position's main upstream flowline: an outlet, or a flowline that is not chosen where it joins. It continues upstream through main upstream flowlines until a position with an empty range.
- Walk order does not reach the output. R walks in waves from the outlets; any order that gives each position the start of its path gives the same `outlet`.

Sentinel (K-4): CSR has none; a headwater has an empty range. A per-position main-upstream array, if the kernel builds one, marks no main upstream flowline −1 in Python and 0 in R. `outlet` has no sentinel: every position gets a value. R passes `double` and the R kernel casts; positions are 0-based at the kernel boundary and 1-based inside the R kernel (K-10). The R body today ranks the rows of each `toid` group by the three keys with `data.table::setorderv`, gives the first the group size and the last 1, and walks with `get_path_vec`, following the largest rank (`which.max`); it takes the kernel's shape when the kernel is extracted (K-10).

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks). `name_attribute` and `weight_attribute` must name columns of the input: R stops with "name and weight attribute must be in x" before `hy()`, a text that predates the catalog and has no key; Python raises `KeyError` carrying the column name, with no catalog key (RULES B-2). What runs: `hy_topo` and `hy_leveled` (`id` unique with `toid`), and `hy_flownetwork` (`id` repeated with `toid`, I-6), on one body. A `hy_node` table (`fromnode`/`tonode`, no `toid`) is converted first with `add_toids()` in both languages (default `return_dendritic = TRUE`); R prints a message first (no key; A-12, Python prints nothing). The conversion raises what `add_toids` raises: without `divergence`, `divergence_required`; with `divergence` missing on some rows, `divergence_missing`; with a divergence that has no main path or more than one, `divergence_coding_invalid`. What is raised, in check order:

- `hy`, an identifier and neither `toid` nor `fromnode`/`tonode`: stop with the representation guidance (`needs_topo`). R classes it `hydroloom_representation_error`; Python raises `RepresentationError`.
- `hy_flownetwork` without a `divergence` column: stop (`divergence_required`). The function keeps only the main path where a flowline splits, and `divergence` says which downstream flowline that is. Python raises `HydroloomError`.
- `hy_flownetwork` with a flowline whose two or more rows hold no main connection, or more than one (Algorithm step 5): stop (`divergence_coding_invalid`), naming the downstream flowlines of those rows by `id`. Python raises `HydroloomError`. A flowline whose only row leads to a flowline coded 2 is kept with the warning `divergence_minor_only_path` (Python `HydroloomWarning`), once per call.
- A missing value (R `NA` or `NaN`, Python `NaN` or `None`) in the `weight_attribute` column on any row: stop naming the flowlines by `id`, each once, in the order of each one's first row in the input, and the column as the caller named it (`weight_missing`; SPEC S-6). The stop is raised whether or not the weight would decide a confluence. Python raises `HydroloomError`. In R, the `data.frame` route checks right after `hy()`, before the representation is checked, and the typed methods check after it; which of `needs_topo` and `weight_missing` comes first on an input that has both problems does not bind.

No cycle check runs before the walk, and a supplied `topo_sort` is not checked (Edge cases). A missing name is not an error: it is read as no name (Algorithm step 4). In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: assigns level paths using the stream-leveling approach of NHD and NHDPlus. If arbolate sum is provided in the weight column, this will match the behavior of NHDPlus. Any numeric value can be included in this column and the largest value will be followed when no nameid is available. The levelpath algorithm defines upstream mainstem paths through a network. At a given junction with two or more upstream flowlines, the main path is either 1) the path with the same name, 2) the path with any name, 3) or the path with the larger weight. If the `weight_attribute` is `override_factor` times larger on a path, it will be followed regardless of the name_attribute indication.

A level path is the path of main upstream flowlines from its outlet, the flowline at its bottom: at each confluence, the one upstream flowline that continues the river, until a headwater. Every flowline is on exactly one level path. A level path whose outlet is a terminal outlet, or a confluence with a larger river, is the mainstem of the drainage basin above that outlet in the sense of OGC 25-045 (§7.5, §9.1) and the ref_rivers reference mainstems: the predominant flowpath of the basin, nested basins giving nested mainstems (Blodgett et al. 2021). A level path that starts at the top of a minor channel, below a divergence, is the main path of that channel and the mainstem of no basin. Where flowlines join, the one that continues the river is the one that carries the name of the flowline below; failing that, one that carries a name over one that carries none; failing that, the heavier. The first and last of these tiers are the NHDPlus stream-leveling rule, which has two: at a confluence, the flowline immediately upstream with the same name is the main path, and where none upstream has that name, the one with the largest ArbolateSum is (User Guide, Appendix A). The middle tier, a name over no name, is hydroloom's own and appears in no NHDPlus source. NHDPlus uses arbolate sum, the total length of flowline upstream of a flowline's outlet, as the weight, so the longest river wins where the names do not decide; drainage area is the other common weight, and the function reads the one weight the caller passes (D-11). Where two flowlines tie on name and weight, the one whose identifier comes first in byte order continues the river (D-11). With `override_factor`, a flowline that carries the downstream name has its weight multiplied by the factor, and the heavier path wins whatever the names, so a much larger unnamed or differently named river can take the main stem from a small one that happens to share the name below.

Each level path is identified by `levelpath`, the `topo_sort` of its outlet flowline, the most downstream one, as an identifier (Signature), and by that flowline's `id` (`levelpath_outlet_id`). With NHDPlus `Hydroseq` as `topo_sort`, `levelpath` is the NHDPlus `LevelPathI` convention: the hydrologic sequence of the level path's outlet. `levelpath` values are local to the table: they derive from its `topo_sort`, change when the table changes, and are not persistent mainstem identifiers; a persistent mainstem identifier, where the data carry one, is `aggregate_id` (mainstemid).

The walk is over a dendritic network, one downstream flowline per flowline. On a `hy_flownetwork`, where a flowline divides, the connections into the minor paths (downstream flowlines coded `divergence` 2) are dropped, so each minor path starts a level path of its own at its upper end, as NHDPlus stream-level assignment stops at a flowline coded `Divergence` 2 (User Guide, Appendix A), and the result has one row per flowline, the row of its main downstream connection. A flowline whose only connection leads to a minor path keeps it, as where a clip removes the main channel below a divergence and leaves the minor channel in the table.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, align `name_attribute` and `weight_attribute`, check the weights (step 3), dispatch, then restore the input names (`hy_reverse`). `hy`: re-classify and dispatch, or stop with `needs_topo`. `hy_node`: `add_toids()` (R `hy_node_to_topo`), then the `hy_topo` method. `hy_flownetwork`: the `hy_topo` body. Python: `as_hy`, then `_route` with one native body for `hy_topo` and `hy_flownetwork` and `convert` `add_toids` for `hy_node`.
2. Zero rows: return the input with `levelpath_outlet_id` (the type of `id`), `topo_sort`, and `levelpath` added, typed, no rows (I-11).
3. Weights: stop with `weight_missing` where `weight_attribute` is missing on any row (Preconditions). On a `hy_flownetwork` without `divergence`, stop with `divergence_required` first.
4. Names: a missing name, the empty string `""`, a single space `" "`, and the value `-1` (as text or number) are no name. Every other value is a name; names are compared by value, case and spacing included.
5. Topological order and the dendritic network. Where the input has no `topo_sort`, compute it with `add_topo_sort()` on the input as given, a flownetwork included. Where `id` repeats, keep each flowline's main downstream connection: a connection is minor where its `toid` is a flowline coded `divergence` greater than 1 (a missing `divergence` is not minor). A flowline with two or more rows must have exactly one that is not minor; otherwise stop (`divergence_coding_invalid`, naming the downstream flowlines of its rows, each once, in row order). Its minor rows are dropped. A flowline with one row keeps it, minor or not; where it is minor, warn once (`divergence_minor_only_path`, naming the downstream flowlines coded 2, each once, in row order), so the flowline is not cut off (RULES B-1, B-2). On a network without repeated `id`, `divergence` is not read. Each remaining flowline has one row. Its downstream flowline is its `toid` where that is an `id` (I-4). Its priority (Signature) compares its name to the name of that downstream flowline: 1 where both are names and equal, 2 where it has a name and the match fails, 3 where it has none. An outlet has no downstream flowline and its priority is 3 or 2, which no choice reads.
6. `override_factor`: when given, multiply the weight of each priority-1 flowline by it, then set every priority to 1, so the weight alone decides, with identifier byte order behind it.
7. Build the upstream CSR over the remaining rows (K-2; R `make_index_ids(mode = "both")`) and the byte-order rank of each `id` (D-1; R the decimal string of an `integer` `id`, so `"10"` precedes `"9"`).
8. Kernel, below the boundary (K-1, K-5): `level_paths` (Signature), with the tie rules there.
9. Above the boundary: `levelpath` of each flowline is the `topo_sort` of its `outlet` position; `levelpath_outlet_id` is the `id` of that position. R computes the second as the `id` of the flowline with the smallest `topo_sort` among those sharing a `levelpath`, the same flowline wherever `topo_sort` decreases downstream (Edge cases).
10. Join the other input columns back by `id`, replacing an input `levelpath` or `levelpath_outlet_id`.

Binding: the tie rules of step 5 and the kernel (name tier, then weight, then identifier byte order; D-11), the empty-name values of step 4, the minor-connection drop of step 5, and the values of step 9. Step order does not bind beyond what the Preconditions state. Nothing depends on randomness or scheduling (D-15). In R, `status = TRUE` shows a text progress bar over flowlines; it changes nothing returned.

## Postconditions

- Each returned row is a row of the input; every `id` of the input appears exactly once; on a network without repeated `id` every input row is returned.
- On a `hy_flownetwork`, the row returned for a flowline is its one row whose `toid` is not a flowline coded `divergence` 2 (or greater), or its only row.
- Every flowline is on exactly one level path; following `toid` downstream from a flowline along its level path reaches its `levelpath_outlet_id`, and every flowline passed has the same `levelpath`.
- `levelpath_outlet_id` of a flowline is a flowline of the same level path whose `toid` is not an `id` in the table, or whose downstream flowline has a different `levelpath`.
- `levelpath` is the identifier form of the `topo_sort` of the flowline `levelpath_outlet_id` names: in R the same value as an `integer`, or its decimal string where it passes 32 bits; in Python its decimal string.
- Where `topo_sort` is computed, distinct level paths have distinct `levelpath` values.
- At each flowline with two or more upstream flowlines, exactly one of them has the flowline's `levelpath`, and it is first among them by (priority ascending, weight descending, `id` byte order ascending), with the weights and priorities of steps 5 and 6.
- A headwater (no upstream flowline) is the top of its level path; an outlet is its bottom, and `levelpath_outlet_id` is its own `id`.
- D-7: for a row-permuted input, every computed value of every flowline is equal.
- Python returns the rows in input row order (D-14); R in ascending `topo_sort`.
- Zero-row input returns zero rows, with the three columns present and typed (I-11).

## Complexity

O(n log n + m) time and O(n + m) space for n flowlines and m rows: the byte-order rank and the per-confluence ordering are sorts, `add_topo_sort` is linear, and the kernel visits each flowline and connection once.

## Edge cases

- One flowline: a level path of one; `topo_sort` 1, `levelpath` 1, `levelpath_outlet_id` its own `id` (`add_levelpaths_single_flowline`, S-6).
- No connections (all terminals): five singleton level paths, each `levelpath` the flowline's `topo_sort`, 1 to 5 in `add_topo_sort` order (`add_levelpaths_all_terminals`, S-6).
- Name match beats weight; a name beats no name; weight decides within a tier (`add_levelpaths_worked_example`, `add_levelpaths_weight`).
- Full tie, equal names and equal weights: the `id` first in byte order continues the river, `10` over `9`, whatever the row order and whatever `topo_sort` the input supplies (`add_levelpaths_tie`, `add_levelpaths_tie_shuffled`; D-11, D-7).
- `override_factor`: the weight decides, the name only through the factor (`add_levelpaths_override_factor`).
- Empty names: `""`, missing, `" "`, and `-1` are no name, so two unnamed flowlines never match by name (`add_levelpaths_empty_names`).
- Missing weight: stop naming the row (`add_levelpaths_missing_weight`, `weight_missing`, S-6). A missing name is read as no name.
- A flownetwork: the minor connections dropped, one row per flowline (`add_levelpaths_flownetwork`); without `divergence`, stop (`add_levelpaths_flownetwork_no_divergence`, `divergence_required`).
- A node table: converted with `add_toids()` (`add_levelpaths_new_hope`, the real network with NHDPlus names, `GNIS_ID` and `ArbolateSu`, and its own `Hydroseq` as `topo_sort`; 228 level paths, as in its `LevelPathI`).
- A supplied `topo_sort` is trusted. Where its values repeat or do not decrease downstream, R groups flowlines by `levelpath` value and names the flowline with the smallest `topo_sort` in each group; the result there is not bound and no case covers it.
- A flowline whose main channel below a divergence is outside the table, as a clip can leave it, has one row, into its minor channel coded 2. That row is kept, with the `divergence_minor_only_path` warning, as `add_toids` connects such a flowline, so the flowline above is not cut off (`add_levelpaths_flownetwork_lone_minor`, `_lone_minor_warning`: 5 into 6, naming 6). A flowline with two or more rows of which none, or more than one, leads to a flowline not coded 2 stops (`add_levelpaths_flownetwork_two_main`, `divergence_coding_invalid`); a missing `divergence` counts as not coded 2.
- A cycle: not checked before the walk; the computed `topo_sort` (`add_topo_sort`) stops with `network_cycle`. A supplied `topo_sort` with a cycle is not bound.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero-length line: geometry is not read; carried through.
- Zero rows: zero rows, typed (`add_levelpaths_zero_rows`, I-11).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `toid` and no `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has no toid. Where the network has fromnode/tonode, the functions build toid themselves with add_toids(); where it has neither, it holds identifiers and no downstream connections. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| `hy_flownetwork` without `divergence` | Keeping only the main channel where a flowline splits needs the divergence column, which marks the main channel 1 and minor channels 2. | all | add_divergence(), given the coastal and inland outlets, to compute divergence. | `divergence_required` |
| a split with no main channel or more than one, `hy_flownetwork` | At one or more splits every downstream flowline is coded 2, or two or more are not, so the flowline above has no one main downstream connection. | the downstream flowlines at each such split, by id | add_divergence(), given the coastal and inland outlets, to recompute divergence; to keep the source coding instead, give the listed rows their value from the source data. | `divergence_coding_invalid` |
| lone connection into a flowline coded 2, `hy_flownetwork` (warning) | A flowline coded 2, a minor channel, is the only flowline downstream of the flowline above it; it was connected to as the main channel so the flowline above is not cut off. | the lone downstream flowlines coded 2, by id | add_divergence(), given the coastal and inland outlets, to recompute divergence on the network as clipped; to keep the source coding instead, give the listed rows their value from the source data. | `divergence_minor_only_path` |
| missing value in `weight_attribute` | The weight column has no value on one or more flowlines. Where flowlines join and their names do not decide, the function follows the one with the larger weight, so every flowline needs a weight. | the flowlines with no weight value, by id | Give each listed flowline a value in the weight column, then call again. | `weight_missing` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |
| `name_attribute` or `weight_attribute` not a column | The argument names a column the table lacks. | all | Pass the names of the name and weight columns. | none: R stops with its own text; Python raises KeyError (RULES B-2) |

`weight_missing` was drafted in M6b run 1 unit 2, and its text was read and accepted 2026-11-09 (RULES P-4); `raised_by` lists only `add_levelpaths`. SPEC S-6 also has `accumulate_downstream` raise on a missing weight; R `accumulate_downstream` warns and returns missing totals, and that half is a BACKLOG M6 row. `needs_topo`, `divergence_required`, `divergence_coding_invalid`, and `divergence_minor_only_path` gain `add_levelpaths` in `raised_by`; their descriptions own the text. The `hy_node` conversion's stops belong to `add_toids`.

## References

- NHDPlus Version 2 User Guide (McKay and others, 2012), by section and attribute name: PlusFlowlineVAA `LevelPathI`, the hydrologic sequence of a level path's outlet, `HydroSeq`, and `ArbolateSu`, the arbolate sum; Appendix A, `ArbolateSum`, `StreamLevel`, `HydroSeq`, and `LevelPathID`; `Divergence` 0 none, 1 main path, 2 minor path. The stream-leveling rule (Appendix A, `StreamLevel`) has two tiers: at a confluence, the flowline immediately upstream with the same name is the main path, and where none upstream has that name, the one with the largest ArbolateSum is; stream-level assignment stops at a flowline coded `Divergence` 2. The middle tier of Definition, a name over no name, is hydroloom's own and appears in no NHDPlus source; R behaves this way and the walker test passes with it.
- Blodgett et al. 2021, Environmental Modelling & Software 135, doi:10.1016/j.envsoft.2020.104927: a mainstem as the predominant flowpath of a drainage basin, nested basins giving nested mainstems.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on HY_Features concepts, https://docs.ogc.org/per/25-045.html: §7.5 Mainstems and Drainage Basins; §9.1 Three Classes of HY_Flowpath (flowline, flowpath, mainstem; only mainstems carry persistent identifiers).
- ref_rivers README, https://github.com/internetofwater/ref_rivers: reference mainstems and their persistent `https://geoconnex.us/ref/mainstems/{id}` identifiers, which a table-local `levelpath` is not.
- R source: `R/add_levelpaths.R` (`add_levelpaths` and methods, `get_path_vec`, `add_levelpath_outlet_ids`, `stop_weight_missing`), `R/add_topo_sort.R`, `R/make_index_ids.R`, `R/hy_classes.R` (`hy_node_to_topo`, `hy_classify_and_redispatch`, `hy_requires`).
- Tests: `tests/testthat/test_add_levelpaths.R` (walker.gpkg against NHDPlus `LevelPathI`; `override_factor`; the non-dendritic route).
- Descriptions: `algorithms/add_topo_sort.md` (the computed `topo_sort`), `algorithms/add_toids.md` (the `hy_node` conversion), `algorithms/to_flownetwork.md` (which reads `levelpath` to set `upmain`), `algorithms/hy_capabilities.md` (the code-table row).
- DESIGN §4 (level path a compiled-kernel candidate); SPEC I-1, I-2, I-4, I-9, I-11, K-1 to K-6, K-9, K-10, D-1, D-7, D-11, D-14, D-15, S-6, A-3, A-4, A-9, A-10, A-12; RULES B-2, B-3, B-5.

## Worked example

Fixture `fixtures/add_levelpaths_worked_example.gpkg`, aspatial, INTEGER `id` and `toid`, TEXT `name`, REAL `weight`, rows in this order:

| id | toid | name | weight |
| --- | --- | --- | --- |
| 1 | 3 | A | 1 |
| 2 | 3 | " " | 4 |
| 3 | 6 | A | 6 |
| 4 | 6 | B | 3 |
| 5 | 4 | " " | 2 |
| 7 | 4 | C | 1 |
| 6 | 0 | A | 10 |

`add_levelpaths(x, "name", "weight")`. At 6 (A), 3 carries A and 4 carries B: 3 continues by name. At 3 (A), 1 carries A and the heavier 2 has no name: 1 continues by name. At 4 (B), 7 carries C and the heavier 5 has none: 7 continues, a name over no name. `add_topo_sort` gives `topo_sort` 6: 1, 4: 2, 7: 3, 5: 4, 3: 5, 2: 6, 1: 7. Level paths: 6, 3, 1 with `levelpath` 1 and outlet 6; 4, 7 with `levelpath` 2 and outlet 4; 5 alone, `levelpath` 4; 2 alone, `levelpath` 6. With `override_factor = 2` (`add_levelpaths_override_factor`), 1 weighs 2 against 2's 4, so 2 continues at 3, and at 4 the heavier 5 continues: 6, 3, 2 are `levelpath` 1; 4, 5 are 2; 7 is 3; 1 is 7.

## Changes

- 2026-11-06, suite 0.1.0, M6b run 1 unit 2: first description, with the level-path kernel signature (K-6) before the Python port (ROADMAP §1 kernel gate). R changes that land with it, with NEWS:
  - ROADMAP §4 "Divergence and level-path ties fall through to identifier byte order" (D-11 half): where flowlines tie on name tier and weight, the `id` first in byte order continues the river. R 1.3.0 took the first in its working row order, which followed `add_topo_sort` order (byte order of siblings) where it computed `topo_sort` and the input row order where the input supplied one, so the result could change with row order (D-7).
  - ROADMAP §4 "Missing `weight_attribute` raises naming the row" (S-6, `add_levelpaths` half): stop `weight_missing`, drafted for the M6 read (RULES P-4). R 1.3.0 accepted the missing value and ranked it last.
  - RULES B-3 accident: `""` is no name, as a missing name, `" "`, and `-1` already were; R 1.3.0 matched two `""` names as one river.
  - SPEC I-11: on zero rows `levelpath_outlet_id` takes the type of `id`; R 1.3.0 typed it `character` on integer identifiers.
  - SPEC I-1: `levelpath` is an identifier, `integer` or `character` beyond 32 bits; R 1.3.0 gave it the type of `topo_sort`, `double` where the input supplied NHDPlus `Hydroseq`.
  - A-10, ROADMAP §4 "Error text from the per-function `remedies` table": the flownetwork stop without `divergence` takes the `divergence_required` text.
  - RULES B-1, B-2 (decided cases "a lone downstream flowline coded 2 is connected to with a warning", "a broken divergence coding raises"): on a flownetwork, a flowline whose only row leads to a minor path keeps it with `divergence_minor_only_path`, where R 1.3.0 dropped the row and the flowline with it; a flowline with two or more rows and no main connection, or more than one, stops with `divergence_coding_invalid`, where R 1.3.0 returned the flowline on more than one row or none.
  - A-4, BACKLOG M6 code-table row (D3-70): the `hy_capabilities()` row gains `hy_flownetwork`, which R runs.
  - Captured, not changed: rows returned in ascending `topo_sort` in R, where D-14 gives input order and Python keeps it, so cases compare rows under `order: ignore`; a supplied `topo_sort` used as given; a flownetwork's minor connections dropped. D-11 lists drainage area and then arbolate sum as two keys; R has one `weight_attribute`, which is either, so the tie order is name tier, weight, identifier byte order.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 2 fix round (hydro H-02 to H-06): Definition says a level path is the path of main upstream flowlines from its outlet, a mainstem in the OGC 25-045 sense where its outlet is a terminal outlet or a confluence and no basin's mainstem where it starts at a minor channel, and that `levelpath` values are table-local, not persistent identifiers (H-02); References add Blodgett et al. 2021, OGC 25-045 §7.5 and §9.1, and the ref_rivers README (H-03); `add_levelpaths_flownetwork_lone_minor` rebuilt so 5's main channel is outside the table and its only row goes to the minor channel 6, with the Edge case, manifest comments, and expectations to match (H-04); `weight_missing` text says the column has no value on the named flowlines and that the weight decides where names do not, in `remedies.json`, the R stop, and Remedies (H-05, for the M6 read, RULES P-4); Postconditions bullet 5 states `levelpath` as the identifier form of the outlet's `topo_sort` in each language (H-06, binding).
- 2026-11-06: Python Signature: `override_factor` keyword-only (SPEC A-9, A-16; unit 3 spec S-03, style S-01).
- 2026-11-06, suite 0.1.0, M6b run 2 unit 1 (REVIEW_11062026-M6b-run1 Citations needed, unit 2 H-07 and H-08; disposition 1): Definition and References give the User Guide two-tier stream-leveling rule (Appendix A, PDF p. 108), with stream-level assignment stopping at `Divergence` 2, and state the middle name tier as hydroloom's own, in place of the citation needed; References correct the PDF pages; Definition says the function reads the one weight the caller passes, as SPEC D-11 now reads; the unit 2 entry's sentence that D-11 lists drainage area and arbolate sum as two keys describes D-11 before this change. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed): References cite the NHDPlusV2 User Guide by section and attribute name (PlusFlowlineVAA, Appendix A heading), with no page. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
