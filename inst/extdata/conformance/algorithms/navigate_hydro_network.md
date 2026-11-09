---
requires:
  pattern: [hy_topo, hy_node, hy]
  columns: [topo_sort, levelpath]
  via: {}
---

# navigate_hydro_network

## Signature

R: `navigate_hydro_network(x, start, mode, distance = NULL)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_leveled`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `start` | identifier: one value of `id`; R `character` or numeric length one, Python `str` | required |
| `mode` | string: `"UT"`, `"UM"`, `"DM"`, `"DD"`, or the long names `"up"`, `"upmain"`, `"downmain"`, `"down"` for the same four | required |
| `distance` | length in km (vocabulary type `length`): one number of 0 or more, or a value with units; R `numeric` length one or a `units` object, Python a number or an object with `.to()` and `.magnitude`; absent for no limit | `NULL` / `None` |

Python (ROADMAP §2, phase 2; SPEC A-9): `navigate_hydro_network(network, start, *, mode, distance=None)`. `network` is R's `x` (A-9); `start` is positional, as `starts` is in `navigate_network_dfs`; `mode` and `distance` are keyword-only (A-9: data first, then keyword-only; `mode` is required, with no default, as in R). SPEC A-16 has no row for the function, a phase-2 one. Both languages take the eight `mode` values (A-9): the long names are the same four modes, not the graph walks of `navigate_network_dfs` (RULES B-4).

Return: the identifiers of the flowlines the walk reaches, the start included, each once, in input row order (D-14), in the type of `id` (I-1): R an atomic vector, `integer` or `character`; Python a pandas `Index` of `str` named `id` (RULES B-4). The result is never empty. The expectation layer is one TEXT `id` column, one row per identifier in that order, under `returns: frame` (the `get_bridge_flowlines` shape); cases compare under `order: exact`.

Named kernel (K-6, the attribute-guided `navigate_hydro_network` modes of DESIGN §4). Its signature binds both languages, R at extraction (K-10). It will live in Python `_kernels/sequential.py` and R `R/kernel-sequential.R` (the K-9 module table), with the same names and order in both:

`navigate_hydro(levelpath, topo_sort, dn, dn_levelpath, dn_minor, pathlength, length, start, mode, distance) -> visit`

- n is the number of rows; each flowline is one dense position, 0 to n − 1, in input row order (I-12: the row index is not read; position k is the k-th row).
- `levelpath` `NDArray[np.int64]`, length n: the dense code of each flowline's `levelpath` value, 0 to L − 1 for L distinct values, in any coding that gives equal values equal codes.
- `topo_sort` `NDArray[np.float64]`, length n: each flowline's `topo_sort`. Only the comparisons ≤ and ≥ are read.
- `dn` `NDArray[np.int64]`, length n: the position of the flowline whose `topo_sort` equals the row's `dn_topo_sort`, or −1 where none does (an outlet's 0, or a flowline outside the table). Unread for `UM`.
- `dn_levelpath` `NDArray[np.int64]`, length n: the code, in `levelpath`'s coding, of the row's `dn_levelpath`, or −1 where it is no `levelpath` value of the table. Read for `DM` and `DD` only.
- `dn_minor` `NDArray[np.int64]`, length n: the position of the flowline whose `topo_sort` equals the row's `dn_minor_topo_sort`, or −1 where none does (0, or a flowline outside the table, or no `dn_minor_topo_sort` column in R's `UT`). Read for `UT` and `DD` only.
- `pathlength`, `length` `NDArray[np.float64]`, length n: each flowline's `pathlength_km` and `length_km`. Read only with a distance.
- `start` `int`: the start's position.
- `mode` `str`: `"UT"`, `"UM"`, `"DM"`, or `"DD"`, the long names resolved above the boundary.
- `distance` `float`: the distance in km, or NaN for none (the sentinel, K-4: no distance is NaN, never 0 or −1, since 0 is a distance).
- `visit` `NDArray[np.int64]`: the positions the walk reaches, each once, ascending, which is input row order.

An array the mode does not read may hold anything of length n; above the boundary fills it with −1 or NaN. Tie rules of the kernel, binding (Algorithm steps 4 to 9 state each walk in full):

- No step chooses among equals, so no `id_rank` is passed (K-10). A comparison of `topo_sort` is ≥ upstream and ≤ downstream, so equal values are on the walk.
- A distance boundary is inclusive: a flowline whose measure equals the stop is on the walk (Definition).
- The positions in `visit` are ascending, so the result follows input row order and not the walk (D-14); the set does not depend on row order (D-7).

Sentinel (K-4): −1 in `dn`, `dn_levelpath`, and `dn_minor` for no flowline; NaN in `distance` for no distance. The R kernel takes 1-based positions with 0 for none, R `double` cast inside (K-10). The R body today walks level paths with `dplyr::filter()` over the attribute columns (`get_UT`, `private_get_UT`, `get_UM`, `get_DM`, `private_get_DM`, `get_DD`, `private_get_DD`) and maps the identifiers it collects back to input row order; it takes the kernel's shape when the kernel is extracted (K-10).

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks; Python `no_id_column` on a table with no `id`, where R warns and continues, RULES B-5). The walk reads attributes and never `toid`, `fromnode`, or `tonode`, so it runs on any table with one row per `id` that carries `topo_sort` and `levelpath`: a `hy_topo` or `hy_leveled`, a `hy_node`, or a plain `hy` table with neither `toid` nor `fromnode`/`tonode`, each read as it stands, with no conversion (A-4: the patterns `hy_topo`, `hy_node`, `hy`, no `via`). NHDPlus `Hydroseq`, `LevelPathI`, `DnHydroseq`, `DnLevelPat`, `DnMinorHyd`, `Pathlength`, and `LENGTHKM` are aliases of the columns read. No hydroloom function writes `dn_topo_sort`, `dn_levelpath`, or `dn_minor_topo_sort`; they are read as the source gives them. The columns must agree as NHDPlus defines them: `topo_sort` identifies a flowline and increases upstream, `levelpath` is the `topo_sort` of its level path's outlet, `dn_topo_sort` and `dn_levelpath` name the main downstream flowline, `dn_minor_topo_sort` the minor one at a divergence, and `pathlength_km` is the distance from a flowline's downstream end to its network's outlet along main connections. None of that is checked (Edge cases).

Columns read beyond `id`, by mode, in the order the missing-value check takes them:

| mode | columns |
| --- | --- |
| `UM` | `levelpath`, `topo_sort` |
| `UT` | `levelpath`, `topo_sort`, `dn_topo_sort`, `dn_minor_topo_sort` |
| `DM` | `levelpath`, `dn_levelpath`, `topo_sort`, `dn_topo_sort` |
| `DD` | `levelpath`, `dn_levelpath`, `topo_sort`, `dn_topo_sort`, `dn_minor_topo_sort` |

With a distance, every mode also reads `pathlength_km` and `length_km`, after the others.

What is raised, each in both languages unless it says otherwise; which comes first on an input with two of these problems does not bind:

- `mode` missing, of length other than one, or not one of the eight values: stop with `navigation_mode_invalid`. Python raises `HydroloomError`.
- `start` of length other than one: stop with `start_not_single`. A missing `start` (R `NA`, Python `None` or NaN), or a `start` that is no `id` of the network: stop with `start_not_in_network`. A zero-row network holds no start, so every call on one stops here (I-11, RULES B-1). Python raises `HydroloomError`.
- `distance` that is not one number of 0 or more after any conversion (missing, negative, not a number, of length other than one): stop with `distance_invalid`. A value with units in a dimension other than length raises the unit library's own error, with no catalog key (G-3).
- No `topo_sort` or no `levelpath` column, on any representation: stop with the representation guidance (`needs_leveled`). A `hy_flownetwork` (`id` repeated with `toid`, I-6), or a `hy` table whose `id` repeats with no `toid`, that carries both columns: stop with the representation guidance (`needs_one_row_per_id`). The walk reads one row per flowline, and `add_levelpaths()` returns the dendritic part of a flownetwork. R classes both `hydroloom_representation_error`; Python raises `RepresentationError`.
- A column the mode reads absent beyond those two: stop with `navigation_columns_required`, listing the mode's columns and the absent ones by hydroloom name. Python raises `HydroloomError`. R's `UT` without `dn_minor_topo_sort` is the exception: R warns `ut_dn_minor_topo_sort_missing` and walks main connections only; Python raises `navigation_columns_required` (RULES B-5, where R warns for a release because it has users).
- A missing value (R `NA`, Python `NaN` or `None`) in a column the mode reads, on any row: stop with `navigation_value_missing`, naming the first of those columns, in the table's order, that has one, as the caller gave it, and listing its flowlines with no value by `id`, each once, in input row order (RULES B-1, B-2; SPEC S-6). The stop is raised whether or not the walk would reach those flowlines. Python raises `HydroloomError`.

`distance` (SPEC G-3) is compared against `pathlength_km` and `length_km`, which are in km. A bare number is taken as km with a warning, `distance_units_assumed` (R class `hydroloom_units_assumed_warning`, Python `UnitsAssumedWarning`), once per call; a value with units (R `units`, Python duck-typed `.to("km").magnitude`) is converted to km with no warning. Neither package imports a unit library for this. Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10).

In R, a call with `mode` and no `x` stops listing the columns the mode reads (`check_names()`, its own text, no key); Python requires `network` and `start`.

## Definition

Roxygen: navigates a network of connected catchments using NHDPlus style network attributes. `start`: the starting catchment is included. `mode`: UM / upmain: upstream mainstem; DM / downmain: downstream mainstem; UT / up: upstream with tributaries; DD / down: downstream with diversions. `distance`: distance in km to limit navigation; the first catchment that exceeds the provided distance is included. Note: for "Upstream with tributaries" navigation, if a tributary emanates from a diversion and is the minor path downstream of that diversion, it will be included; to strictly follow the dendritic network, set `dn_minor_topo_sort` to all 0.

The four modes are the navigation modes of the Network Linked Data Index (NLDI), walked on the attributes NHDPlus carries rather than on `toid`. A level path is the main river from a headwater to where it ends at a larger river or an outlet, the flowlines that share a `levelpath`; `topo_sort` orders flowlines so that every flowline sits upstream of the ones it drains to. NHDPlus `LevelPathI`, which `levelpath` aliases, is the dataset's own main-river identifier, the one from which mainstem identifiers are derived (Blodgett et al. 2021; ref_rivers README), so "mainstem" in `UM` and `DM` is the level path the table carries, not a registered mainstem with a persistent identifier. Each mode returns the start and the flowlines it reaches:

- `UM`, upstream main: the start's level path from the start up to its headwater, the flowlines that share the start's `levelpath` with `topo_sort` at or above the start's.
- `UT`, upstream with tributaries: `UM`, and every level path whose outlet drains through its main connection (`dn_topo_sort`) into a flowline already reached, whole, repeated until none is added. It then adds every flowline not yet reached whose minor connection (`dn_minor_topo_sort`) enters a flowline reached, with its own `UM` and their tributaries, repeated until none is added: water that leaves a river at a divergence and flows to the start is upstream of it, though the river it leaves drains elsewhere. The result is every flowline from which a walk down main and minor connections reaches the start.
- `DM`, downstream main: the start's level path from the start down to where it ends, the flowlines that share its `levelpath` with `topo_sort` at or below the start's; then, from each of those whose `dn_levelpath` is not its own `levelpath`, the level path of its main downstream flowline from that flowline down, repeated until a walk reaches an outlet or a flowline outside the table.
- `DD`, downstream with diversions: `DM`, and at each flowline reached whose minor connection names a flowline in the table, the walk also goes down that minor path the same way, its own level path from the flowline entered down and on, repeated. Every flowline that leaves its level path is followed, so a walk that reaches one level path at two places continues below each.

A distance limits the walk along `pathlength_km`, measured as the NLDI measures it (`nldi-py` `src/nldi/db/navigation.py`, References): upstream from the start's downstream end, downstream from its upstream end, so that in every mode the first flowline the distance ends in is reached, as the roxygen sentence says.

- Upstream (`UM`, `UT`): the stop is the start's `pathlength_km` plus `distance`. A flowline is reached when its downstream end, its `pathlength_km`, is at or below the stop and, for `UT`, the flowline it drains to through its main or its minor connection is reached; the walk goes up from the start and never past a flowline beyond the stop. A flowline whose downstream end lies at the distance is reached. Where `distance` is less than the start's `length_km`, the result is the start alone.
- Downstream (`DM`, `DD`): a flowline is reached when its upstream end, `pathlength_km` plus `length_km`, is at or below `distance` from the start's upstream end, the start's `pathlength_km` plus `length_km`; the walk goes on below a flowline only where its downstream end, its `pathlength_km`, is too. The first flowline the distance ends in is therefore reached and nothing below it, and a flowline whose upstream end lies at the distance is reached. Where `distance` is less than the start's `length_km`, the result is the start alone.

`pathlength_km` is read as given on every flowline, as the NLDI reads it, and is not measured again from the start (Dziemiela, NHDPlus_Navigation_PG, NLDI notes). Across a minor connection the flowlines below measure to the outlet along their own main connections, so on a braid the distance may cut the minor path short or carry the walk past the distance, and across a minor connection into another network it is measured to that network's outlet; the distance compares the two as if they were one measure (Edge cases). R 1.3.0 (nhdplusTools before it) subtracted the start's `length_km` from the upstream stop and, for `UT` with a distance, added no flowline through a minor connection except main-walk flowlines beyond the distance, from which it measured the distance again; both are accidents against the roxygen sentence (Changes).

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, then dispatch. `hy`: the body when the table has `id`, `levelpath`, and `topo_sort` and `id` does not repeat; otherwise re-classify and dispatch, or stop with `needs_leveled`, or `needs_one_row_per_id` where the table has both columns. `hy_topo`, `hy_leveled`, `hy_node`: the body when the table has `levelpath` and `topo_sort`, else `needs_leveled`. `hy_flownetwork`: `needs_one_row_per_id` where it carries `levelpath` and `topo_sort`, else `needs_leveled`. Python: `as_hy`, then `_route` with one native body for `hy_topo`, `hy_node`, and `hy`, and no conversion. The result carries only identifiers, so no name is restored.
2. Checks (Preconditions): `mode` and `start` before the table is read; then, in the body, `distance` (with the G-3 warning), the columns of the mode, the missing values in the mode's column order, and the start among `id`.
3. Above the boundary: dense positions in input row order; `levelpath` codes; `dn`, `dn_minor` by matching `dn_topo_sort` and `dn_minor_topo_sort` to `topo_sort` (no match −1; a `topo_sort` that repeats is not checked, Edge cases); `dn_levelpath` codes; `pathlength_km`, `length_km`; the start's position; `distance` in km or NaN.
4. Kernel, below the boundary (K-1, K-5): `navigate_hydro` (Signature). Write lp, ts, and so on for the arrays, s for `start`, d for `distance`, and the level-path range below e, B(e), for the positions p with lp[p] = lp[e] and ts[p] ≤ ts[e]; above e, A(e), with ts[p] ≥ ts[e].
5. `UM`: U = A(s).
6. `UT` without a distance: U = A(s). Repeat until U does not grow: add every position p with lp[p] = lp[g] for some g not in U with dn[g] in U and lp[g] ≠ lp[dn[g]] (a tributary level path, whole); also add A(g) for every g not in U with dn_minor[g] in U. `UT` with a distance: U = {s}. Repeat until U does not grow: add every position p not in U with pathlength[p] ≤ stop (step 8) and dn[p] in U or dn_minor[p] in U.
7. `DM` and `DD`: D = {}, and a frontier F = B(s). Repeat while F holds a position not in D: let N be those positions; add N to D; for each p in N that goes on (every p without a distance; with one, those with pathlength[p] ≥ stop, step 9), take its exits, dn[p] where dn_levelpath[p] ≠ lp[p] and dn[p] ≠ −1, and for `DD` also dn_minor[p] where it is not −1; F is the union of B(e) over the exits e. U = D.
8. Upstream distance (`UM`, `UT`): stop = pathlength[s] + d. If d < length[s], U = {s}; else, for `UM`, keep the positions of U with pathlength ≤ stop (`UT` applied the stop in step 6).
9. Downstream distance (`DM`, `DD`): stop = pathlength[s] + length[s] − d. If d < length[s], U = {s}; else keep the positions of U with pathlength + length ≥ stop.
10. `visit` is U, ascending. Above the boundary, the identifiers are `id` at those positions: R the vector in `id`'s type, Python a pandas `Index` of `str` named `id`.

Binding: the sets of steps 5 to 9, the inclusive comparisons, the exits of step 7 per flowline, the go-on rule of step 7 with a distance, the `UT` walk of step 6 with a distance over main and minor connections, never past a flowline beyond the stop, the start-only rule, and the order of step 10 (D-6: level-path walks are canonical because `levelpath` is; D-7; D-14). Step order does not bind: a walk may expand level paths in any order, as R recurses over them, since the result is a set returned in row order. No CSR index is built; the walk reads level-path ranges, which an implementation may index by sorting on (`levelpath`, `topo_sort`). Nothing depends on randomness or scheduling.

## Postconditions

- The result holds identifiers of the input, each once, in input row order (D-14), the start among them; it is never empty.
- `UM`: every flowline in the result has the start's `levelpath` and a `topo_sort` at or above the start's.
- The `UM` result is a subset of the `UT` result, and the `DM` result of the `DD` result, for the same start and distance.
- `DM`: the result is the start's level path at and below the start, and, from each flowline of the result whose `dn_levelpath` differs from its `levelpath` and whose `dn_topo_sort` is a `topo_sort` of the table, the flowline with that `topo_sort` (without a distance).
- `UT` without a distance: every flowline whose `dn_topo_sort` or `dn_minor_topo_sort` is the `topo_sort` of a flowline in the result is in the result.
- With a distance, the result is a subset of the result without it; with a distance less than the start's `length_km`, the result is the start alone.
- `UT` with a distance at least the start's `length_km`: every flowline whose `pathlength_km` is at most the start's `pathlength_km` plus `distance` and whose `dn_topo_sort` or `dn_minor_topo_sort` is the `topo_sort` of a flowline in the result is in the result, and every flowline of the result but the start is such a flowline. `UM` with such a distance: the `UM` result without it, less the flowlines whose `pathlength_km` is above that stop.
- D-7: for a row-permuted input, the result holds the same identifiers, in the permuted input's row order.
- In Python, the result is a pandas `Index` of `str` named `id`.

## Complexity

O(n log n) time and O(n) space for the kernel, with the level-path ranges sorted once on (`levelpath`, `topo_sort`): each position joins the result once and its exits are followed once. R's body filters the whole table at each level path it enters, O(n · L) for L level paths entered, and `DD` may enter one level path at several places.

## Edge cases

Case ids drop the `navigate_hydro_network` prefix after the first.

- One flowline: every mode returns it (`navigate_hydro_network_single_flowline_ut`, `_dd`; S-6).
- A headwater start in `UM`: the start alone (`navigate_hydro_network_um_headwater`).
- A divergence on the walk: `DM` from 15 follows the main path 12 → 13 and leaves the minor path 14 (`navigate_hydro_network_dm_divergence`); `DD` from 5 goes down both 4 and the minor path 9 → 10, which rejoins at 1 (`_dd`), and from 15 down the minor path 14 into the other network (`_dd_minor`).
- A minor connection into the walk upstream: `UT` from 2 adds 12 and 15, whose minor path 14 joins 2, though they drain to 13 (`_ut_minor`); from 1 likewise, and not 13 (`_ut_outlet`).
- A distance landing inside a flowline: `DM` from 5 with 2.5 km reaches 4, whose upstream end lies within 2.5 km of 5's, and not 3 (`_dm_distance_inside`); landing inside the start, the start alone (`_dm_distance_start`, 1 km on a 2 km start); 0, the start alone (`_dm_distance_zero`); upstream, `UM` from 3 with 3.5 km reaches 4 and 5, whose downstream end lies 2.5 km above 3's (`_um_distance`), and with 1.5 km reaches 4, whose downstream end lies at the distance, and not 5 (`_um_distance_boundary`); `UT` from 3 with 2 km adds the tributary 8 and not 5 or 7 (`_ut_distance`).
- A distance landing at a flowline's end: `DD` and `DM` from 8 with 1 km reach 3, whose upstream end lies 1 km below 8's (`_dd_distance_boundary`, `_dm_distance_boundary`).
- `UT` with a distance and a minor connection: from 1 with 100 km, 12 and 15 through the minor connection of 12 into 14 (`_ut_distance_minor`); with 2 km, 2, 10, and 9, and not 3 or 14, beyond the stop at 3, nor 12 and 15 above 14, though their own `pathlength_km` lies within it (`_ut_distance_short`). On a braid, `UT` from 10 with 100 km reaches 5 through the minor connection of 5 into 9 (`_ut_distance_braid`): a distance does not cut the network above a minor channel.
- A distance down a minor path: the measure is that path's own `pathlength_km`, read as given, so it can cut the path short or carry the walk past the distance. `DD` from 5 with 3 km leaves out 9, which starts at 5's downstream end, 2 km below 5's upstream end, because 9's `pathlength_km` puts its upstream end at 3, below the stop 4.5 (`_dd_distance`). The NLDI reads `pathlength_km` the same way (Definition).
- A distance across a minor connection into another network: `DD` from 15 with 2 km reaches 14, 2, and 1, whose `pathlength_km` is measured to 1, not 13 (`_dd_distance_other_network`). The result is not a river distance; it is the rule as the NLDI and R apply it.
- `distance` with units: bare 3.218688, the same in km, and 2 miles give one result (`navigate_hydro_network_units_bare`, `_units_km`, `_units_miles`); only the bare call warns (`_units_bare_warns`; testthat asserts the units calls do not); a mass is the unit library's error (`_units_mismatch`; G-3).
- Long mode names: `"downmain"` is `DM`, `"upmain"` `UM`, `"up"` `UT`, and `"down"` `DD` (`_long_mode`, `_long_mode_upmain`, `_long_mode_up`, `_long_mode_down`).
- Representations: a node table (`_node_ut`, `_node_dd`) and a plain `hy` table with no `toid` (`_attributes_only`) return what the edge list returns; a flownetwork stops (`_flownetwork`, `needs_one_row_per_id`); no `levelpath`, stop (`_no_levelpath`).
- No `dn_minor_topo_sort`: R `UT` warns and walks main connections (`_no_minor_ut`, `_no_minor_ut_warns`, R only by design); Python raises (`_no_minor_ut_python`); `DD` stops in both (`_no_minor_dd`).
- Missing value: `dn_topo_sort` missing on 9 stops `DM` from 5, which does not reach 9 (`_missing_dn_topo_sort`); `pathlength_km` missing on 15 stops only with a distance (`_missing_pathlength`; without one, `_missing_pathlength_not_read` returns).
- Zero rows: no start is in the network; stop (`_zero_rows`, `start_not_in_network`, I-11).
- A start not in the network, a missing start, two starts, an unknown mode, a negative distance: stop (`_start_not_in_network`, `_start_missing`, `_two_starts`, `_mode_invalid`, `_distance_negative`).
- Row order: the worked example reversed returns the same identifiers in reversed order (`_worked_example_shuffled`; D-7, D-14); so does New Hope permuted (`_new_hope_shuffled_dd`).
- Attributes that disagree (a `topo_sort` that repeats, a level path whose `topo_sort` does not increase upstream, a `dn_levelpath` that is not the `levelpath` of the `dn_topo_sort` flowline, `pathlength_km` that does not add up): not checked; the result there is not bound and no case covers it.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57); a repeated `id` with distinct `toid` is a flownetwork and stops.
- Zero-length line: a `length_km` of 0 is read as given; with a distance of 0, a start of length 0 is not the start-only case, and the rules of Definition apply as written.
- Empty name: names are not read.
- A real network: New Hope as read, a node table in NHDPlus names, from 8894356 upstream and 8891126 downstream, the starts of the roxygen example, each mode, and `UT`, `UM`, `DM`, `DD` with 10 km (`navigate_hydro_network_new_hope_ut` and so on).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| `mode` not one of the eight values | mode is missing, holds more than one value, or is not one of the four navigation modes or their long names. | none | Pass one of 'UT', 'UM', 'DM', 'DD', or 'up', 'upmain', 'downmain', 'down'. | `navigation_mode_invalid` |
| `start` not one value | start holds no value or more than one; the walk starts from one flowline. | none | Pass one value of id as start, calling once for each start. | `start_not_single` |
| `start` missing or not an `id` | A start is missing or is not an id in the network. | the starts not found | Pass values of id as starts. | `start_not_in_network` |
| `distance` not one number of 0 or more | distance is missing, negative, not a number, or more than one value, after any unit conversion to km. | none | Pass one distance, or none for no limit, then call again. | `distance_invalid` |
| bare `distance` (warning) | distance is compared against pathlength_km and length_km, in km; a bare number is taken as km. | none | Give distance with units, then call again. | `distance_units_assumed` |
| no `topo_sort` or `levelpath` | The function reads topo_sort, the upstream-to-downstream order, and levelpath, the identifier of the main river each flowline lies on, and the network lacks one or both. Where it also has no toid or fromnode/tonode, it has no downstream connections, and add_toids() builds them first. | all | add_levelpaths(), after add_toids() where the network has no toid, then call again. | `needs_leveled` |
| `topo_sort` and `levelpath` present, and a flownetwork or a table whose `id` is absent or repeats without `toid` | The function reads one row per id, and the network repeats id or has none. | all | Pass the table add_levelpaths() returns, one row per flowline, then call again. | `needs_one_row_per_id` |
| another column the mode reads absent | The network has topo_sort and levelpath but lacks another column the mode reads: dn_topo_sort for UT, DM, and DD, dn_levelpath for DM and DD, dn_minor_topo_sort for DD (and, in Python, UT), and pathlength_km and length_km with a distance. hydroloom does not compute the dn_ columns; they come from the source data. | all | Add the missing columns, then call again. | `navigation_columns_required` |
| `UT` without `dn_minor_topo_sort` (R warning) | UT follows main connections only and adds no flowline whose minor channel enters the walk. | all | Add dn_minor_topo_sort, all 0 to follow main connections only, then call again. | `ut_dn_minor_topo_sort_missing` |
| missing value in a column the mode reads | The named column has no value on the flowlines listed by id. The stop is raised whether or not the walk would reach them. | the flowlines with no value in the named column, by id | Give each listed flowline a value in the column, then call again. | `navigation_value_missing` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |

`start_not_single`, `navigation_mode_invalid` (its R text the stop R already raised), `distance_invalid`, `distance_units_assumed`, `navigation_columns_required`, `navigation_value_missing`, and `ut_dn_minor_topo_sort_missing` (R only, its text the warning R already raised) were drafted in M6c run 1 unit 4, and their text was read and accepted 2026-11-09 (RULES P-4). `start_not_in_network` and `needs_leveled` gain `navigate_hydro_network` in `raised_by`, their text reused; `start_not_in_network` gains the R text R raised for a missing start. A dimension mismatch in `distance` is the unit library's error and has no key (G-3).

## References

- Network Linked Data Index, Navigation Modes, U.S. Geological Survey, <https://api.water.usgs.gov/docs/nldi/navigation/>: the four modes UM, UT, DM, DD and the `distance` parameter in km.
- `nldi-py`, the NLDI's navigation queries, `src/nldi/db/navigation.py` at commit `7db8afb`, <https://github.com/internetofwater/nldi-py>: the distance rules of Definition. `UM` and `UT` stop at the start's `Pathlength` plus `distance` and reach a flowline whose `Pathlength` is at or below it; `UT` walks up through `DnHydroseq` and a non-zero `DnMinorHyd` and goes on only from flowlines it reached; `DM` and `DD` stop at the start's `Pathlength` plus `LengthKM` less `distance` and reach a flowline whose `Pathlength` plus `LengthKM` is at or above it. The NLDI publishes no statement of its distance rule, so this code is the source.
- Dziemiela, P., NHDPlus_Navigation_PG, `doc/nldi.md`, <https://github.com/pauldzy/NHDPlus_Navigation_PG>: NLDI navigation goes from and to whole flowlines, and `DD` does not recalculate path length from the start for its distance stop.
- Blodgett et al. 2021, Environmental Modelling & Software 135, doi:10.1016/j.envsoft.2020.104927, and the ref_rivers README, <https://github.com/internetofwater/ref_rivers>: mainstems as the predominant flowpaths of drainage basins, with reference mainstem identifiers derived from NHDPlus `LevelPathI`, which a table-local `levelpath` is not.
- Moore, R.B., McKay, L.D., Rea, A.H., Bondelid, T.R., Price, C.V., Dewald, T.G., and Johnston, C.M., 2019, User's guide for the National Hydrography Dataset Plus (NHDPlus) High Resolution: U.S. Geological Survey Open-File Report 2019–1096, doi:10.3133/ofr20191096, and McKay, L., and others, 2012, NHDPlus Version 2: User Guide, U.S. Environmental Protection Agency, <https://www.epa.gov/system/files/documents/2023-04/NHDPlusV2_User_Guide.pdf>: the value-added attributes `Hydroseq` (`topo_sort`), `LevelPathI` (`levelpath`), `DnHydroseq` (`dn_topo_sort`), `DnLevelPat` (`dn_levelpath`), `DnMinorHyd` (`dn_minor_topo_sort`), `Pathlength` (`pathlength_km`), and `LengthKM` (`length_km`). `UpLevelPat` and `UpHydroseq` are not read: the upstream walks follow `levelpath` and `topo_sort`. In the NHDPlusV2 User Guide, `Hydroseq`, `LevelPathI`, `DnHydroseq`, `DnLevelPat`, `DnMinorHyd`, and `Pathlength` are attribute entries of the `PlusFlowlineVAA` table under NHDPlusAttributes, and Appendix A Steps 6 and 10 say how they are built.
- R source: `R/navigation_network.R` (`navigate_hydro_network` and methods, `required_atts_navigate`, `resolve_nav_mode`, `navigation_distance`, the checks, `get_UT`, `private_get_UT`, `get_UM`, `get_DM`, `private_get_DM`, `get_DD`, `private_get_DD`), `R/hy_classes.R` (`hy_classify_and_redispatch`, `hy_dispatch_error`, `hy_requires`), `R/00_hydroloom.R` (`check_names`).
- Tests: `tests/testthat/test_navigate_hydro_network.R` (`tests/testthat/data/network.rds`, an NHDPlusV2 subset).
- Descriptions: `algorithms/navigate_network_dfs.md` (the graph walks, not these modes), `algorithms/add_levelpaths.md` (`topo_sort`, `levelpath`), `algorithms/add_pathlength.md` (`pathlength_km`), `algorithms/hy_capabilities.md` (the code-table row).
- DESIGN §4 (the attribute-guided modes a compiled-kernel candidate) and §7 (units); SPEC I-1, I-6, I-11, I-12, K-1 to K-6, K-9, K-10, D-6, D-7, D-14, G-3, S-4, S-6, A-3, A-4, A-9, A-10, A-12, A-13; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/navigate_hydro_network_worked_example.gpkg`, aspatial, INTEGER `id`, `toid`, `topo_sort`, `levelpath`, `dn_topo_sort`, `dn_levelpath`, `dn_minor_topo_sort`, REAL `length_km`, `pathlength_km`, rows in this order:

| id | toid | topo_sort | levelpath | dn_topo_sort | dn_levelpath | dn_minor_topo_sort | length_km | pathlength_km |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 5 | 4 | 7 | 1 | 4 | 1 | 6 | 2 | 5.5 |
| 4 | 3 | 4 | 1 | 3 | 1 | 0 | 1 | 4.5 |
| 3 | 2 | 3 | 1 | 2 | 1 | 0 | 1.5 | 3 |
| 2 | 1 | 2 | 1 | 1 | 1 | 0 | 2 | 1 |
| 1 | 0 | 1 | 1 | 0 | 0 | 0 | 1 | 0 |
| 7 | 8 | 9 | 8 | 8 | 8 | 0 | 1 | 5.5 |
| 8 | 3 | 8 | 8 | 3 | 1 | 0 | 1 | 4.5 |
| 9 | 10 | 6 | 5 | 5 | 5 | 0 | 1 | 2 |
| 10 | 1 | 5 | 5 | 1 | 1 | 0 | 1 | 1 |
| 14 | 2 | 10 | 10 | 2 | 1 | 0 | 1 | 3 |
| 15 | 12 | 13 | 11 | 12 | 11 | 0 | 1 | 2 |
| 12 | 13 | 12 | 11 | 11 | 11 | 10 | 1 | 1 |
| 13 | 0 | 11 | 11 | 0 | 0 | 0 | 1 | 0 |

The main river 5 → 4 → 3 → 2 → 1 is level path 1. Flowline 5 divides: 4 is its main path and 9 its minor path (`dn_minor_topo_sort` 6, the `topo_sort` of 9), and 9 → 10 rejoins at 1. The tributary 7 → 8 joins at 3; 14 joins at 2. A second network, 15 → 12 → 13, drains to the outlet 13; 12 divides, 13 its main path and 14 its minor path (`dn_minor_topo_sort` 10), so 12 and 15 reach the first network only through 14. Results, each in input row order:

| call | result |
| --- | --- |
| `UM` from 3 | 5, 4, 3 |
| `UT` from 3 | 5, 4, 3, 7, 8 |
| `UT` from 2 | 5, 4, 3, 2, 7, 8, 14, 15, 12 |
| `DM` from 7 | 3, 2, 1, 7, 8 |
| `DD` from 5 | 5, 4, 3, 2, 1, 9, 10 |
| `DD` from 15 | 2, 1, 14, 15, 12, 13 |
| `UM` from 3, 3.5 km | 5, 4, 3 |
| `UT` from 10, 100 km | 5, 9, 10 |
| `DM` from 5, 2.5 km | 5, 4 |
| `DD` from 8, 1 km | 3, 8 |

`UT` from 2 reaches 14, whose `dn_topo_sort` 2 is 2's `topo_sort`, then 12, whose minor connection names 14, and 15 above it, but not 13, below 12. `DM` from 7 walks level path 8 down to 8, whose `dn_levelpath` 1 is not its own, then level path 1 from 3, its `dn_topo_sort`, down. `DD` from 5 also goes down 5's minor path, level path 5 from 9, then 10's exit to 1. `UM` from 3 with 3.5 km keeps `pathlength_km` ≤ 3 + 3.5 = 6.5: 4 at 4.5 and 5 at 5.5, the flowline the distance ends in. `UT` from 10 with 100 km reaches 9, which drains to 10, and 5, whose minor connection enters 9. `DM` from 5 with 2.5 km keeps upstream ends at or above 5.5 + 2 − 2.5 = 5: 4's at 5.5, not 3's at 4.5. `DD` from 8 with 1 km: the stop is 4.5 + 1 − 1 = 4.5, 8's downstream end, so the walk goes on to 3, whose upstream end is 4.5.

## Changes

- 2026-11-08, suite 0.1.0, M6c run 1 unit 4: first description, with the `navigate_hydro` kernel signature (K-6) before the Python port (ROADMAP §1 kernel gate); flagged for the second review (ROADMAP M6 Record). ROADMAP §4 row "`navigate_hydro_network` returns each identifier once, in input row order" (G-3, D-14) and the R changes that land with it, with NEWS:
  - The result is each identifier once, in input row order and the type of `id`, where R 1.3.0 returned walk order and a start shorter than the distance as the caller passed it (D-14, I-1; RULES B-3, B-4; the §4 row).
  - A start that is no `id` of the network stops (`start_not_in_network`), where R 1.3.0 returned an empty vector; a missing value in a column the mode reads stops (`navigation_value_missing`; RULES B-1, S-6), where R 1.3.0 dropped the flowline from comparisons; a `distance` that is not one number of 0 or more stops (`distance_invalid`); a bare `distance` warns (`distance_units_assumed`) and a units value is converted (G-3). All under the §4 row.
  - Accidents, B-3, NEWS only: two starts or two modes raised an internal error (`start_not_single`, `navigation_mode_invalid`); a flownetwork recursed until R stopped (`needs_leveled`, the `add_pfafstetter` precedent); a missing mode column gave the `add_levelpaths()` guidance, which writes none of them (`navigation_columns_required`); `mode` alone stopped on the start check before listing the columns.
  - B-1, B-3 accident: `DD` takes every flowline that leaves its level path as an exit. R 1.3.0 took only those whose `dn_levelpath` was outside every level path in the batch it was walking, so a walk that reached one level path at two places missed the flowlines between them: 33 of 746 New Hope starts and 421 of 707 `network.rds` starts without a distance.
  - Bin 3 (the unit's builder.md; superseded in the fix round below): with a distance, `UT` adds no flowline through a minor connection. R 1.3.0 re-added flowlines of the main-connection walk beyond the distance whose minor path entered the near set, and measured the distance again from each: 13 of 746 New Hope starts at 0.5 km.
  - Bin 3 (the unit's builder.md): with a distance, `DM` and `DD` go on below a flowline only where its downstream end lies within the distance. R 1.3.0's `DD` stopped below a whole level-path batch when every flowline in it lay past the stop, which dropped flowlines `DM` keeps at an exact boundary (`_dd_distance_boundary`) and flowlines through minor paths whose `pathlength_km` is longer (20 of 746 New Hope starts at 0.5 km). `DM` takes the same rule, which changes nothing where `pathlength_km` adds up along main connections.
  - A-4 (`46c8e5e`): the code-table row is this file's `requires`.
  - Captured, not changed: the upstream distance rule (Definition; RULES B-3, 2026-11-07, agreement with the NLDI unconfirmed; superseded in the fix round below); `pathlength_km` read as given across a minor connection into another network; R's `UT` warning without `dn_minor_topo_sort` (Python raises, RULES B-5).
- 2026-11-08, suite 0.1.0, M6c run 1 unit 4 fix round (hydro and style reads of `d50907f`):
  - Upstream distance (hydro H-03; RULES B-3, the roxygen sentence "the first catchment that exceeds the provided distance is included" as the intent; the NLDI rule in `nldi-py`): the stop is the start's `pathlength_km` plus `distance`, where R 1.3.0 subtracted the start's `length_km`. An accident, NEWS only. `_um_distance` regenerated (5, 4, 3); `_um_distance_boundary` added; `_ut_distance` takes 2 km so the stop still cuts.
  - `UT` with a distance (hydro H-01; RULES B-1, B-3; the NLDI rule): the walk goes up main and minor connections from the start and never past a flowline beyond the stop, so a distance no longer cuts the network above a minor channel. R 1.3.0 added through a minor connection only main-walk flowlines beyond the distance, and measured the distance again from each. An accident against the roxygen note that such tributaries are included, NEWS only. `_ut_distance_no_minor` becomes `_ut_distance_minor`; `_ut_distance_short` and `_new_hope_ut_distance` regenerated; `_ut_distance_braid` added. On New Hope and `network.rds`, `UT` with 10⁶ km equals `UT` without a distance from every start.
  - Edge cases state that down a minor path the measure is that path's own `pathlength_km`, as the NLDI reads it (hydro H-04); R unchanged, `_dd_distance` the case.
  - Definition: one sentence on level path and mainstem (hydro H-10). References: the NHDPlusV2 User Guide in full (H-09), `nldi-py`, Dziemiela's NLDI notes, Blodgett et al. 2021, ref_rivers. `distance_invalid` text "the distance in km, along pathlength_km" (H-08; draft for the M6 read).
  - Python Signature: `mode` keyword-only, `navigate_hydro_network(network, start, *, mode, distance=None)` (style S-05; SPEC A-9). Cases `_long_mode_upmain`, `_long_mode_up`, `_long_mode_down` so every bound `mode` value has one (style S-06; RULES P-3).
- 2026-11-08, suite 0.1.0, M6c run 2 unit 1 (RULES P-2, P-4; REVIEW_11082026-M6c-run1 citations): References cite the six attributes as `PlusFlowlineVAA` entries under NHDPlusAttributes, with Appendix A Steps 6 and 10, in place of the section numbers still needed, and say the NLDI publishes no statement of its distance rule, so the `nldi-py` citation stands. Only References and Changes changed. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (RULES P-1, P-2): Remedies aligned to `remedies.json` after the M6c run 3 read (D3-146; unit 3 spec SP-03). Binding change in Preconditions: the one representation stop splits into two keys by case, `needs_leveled` where `topo_sort` or `levelpath` is absent, and `needs_one_row_per_id` for a `hy_flownetwork`, or a `hy` table whose `id` repeats with no `toid`, that carries both, as the two keys' conditions in `remedies.json` and manifest case `navigate_hydro_network_flownetwork` give. Algorithm step 1, Edge cases, and Remedies follow.
