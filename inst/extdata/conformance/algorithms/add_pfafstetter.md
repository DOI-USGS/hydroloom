---
requires:
  pattern: [hy_topo]
  columns: [topo_sort, levelpath, total_da_sqkm]
  via:
    hy_node: add_toids
---

# add_pfafstetter

## Signature

R: `add_pfafstetter(x, max_level = 2, status = FALSE)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_leveled`, `hy_node`, and `hy_flownetwork`.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table (data.frame, tibble, or sf; Python DataFrame or GeoDataFrame) | required |
| `max_level` | count: the number of Pfafstetter levels to compute, a whole number of at least 1; R numeric length one, Python `int` | `2` |
| `status` | flag, R only: R `logical` length one | `FALSE` |

Python (ROADMAP §2, phase 2; SPEC A-9): `add_pfafstetter(network, *, max_level=2)`, returning a DataFrame, or a GeoDataFrame when the input is one. `network` is R's `x` (A-9); `max_level` is keyword-only. `status` prints R's progress messages; Python shows no progress (A-12), so the argument has nothing to do and is not in the Python signature (RULES B-5). SPEC A-16 has no row for the function, a phase-2 one.

Return: one row per input row, in input row order, every input column carried, with these columns written:

| column | type | when |
| --- | --- | --- |
| `pf_level_1` to `pf_level_<max_level>`, one per level k | code: the level-k Pfafstetter code, a whole number of k digits, each 1 to 9; R `double`, Python `float64`, never missing (SPEC I-9; Postconditions) | always, every level from 1 to `max_level`, in level order |

An input column with one of these names is replaced by the computed one; an input `pf_level_<k>` for k greater than `max_level` is carried unchanged. The columns are not vocabulary terms, so the `data.frame` route returns them under these names and every other column under the input's name (`hy_reverse`). Column position is not contract (D-14): R appends the code columns after every input column, the geometry included; Python keeps the input columns in input order, a replaced column in its place, and appends the others in level order. An `hy` input returns its `hy` class in R, as `classify_hy` stamps the result; a `data.frame` input returns with no hydroloom class; Python returns no class and no attribute. A node table is converted to read `toid` (Preconditions), and the `toid` column the conversion builds is not returned (RULES B-2).

Row order binds: both languages return the rows in input row order (D-14; cases compare under `order: exact`, except `add_pfafstetter_all_terminals`, under `order: ignore` because its `add_levelpaths` prepare returns rows in `topo_sort` order in R and input order in Python, so the two harnesses give the function different inputs).

Named kernel (K-6, Pfafstetter, DESIGN §4). Its signature binds both languages, R at extraction (K-10). It lives in Python `_kernels/sequential.py` and will live in R `R/kernel-sequential.R` (the K-9 module table), with the same names and order in both:

`pfafstetter(indptr, indices, outlet, topo_sort, area, id_rank, max_level) -> codes`

- `indptr` `NDArray[np.int64]`, length n + 1, and `indices` `NDArray[np.int64]`, length m: the upstream graph in CSR (K-2), one dense position (0 to n − 1) per flowline. The range of position i holds the positions of the flowlines whose `toid` is i (I-4: a `toid` outside the table is no connection). Order within a range does not bind.
- `outlet` `NDArray[np.int64]`, length n: for each position, the position of the outlet of its level path, the flowline with the smallest `topo_sort` among those sharing its `levelpath` (the shape `level_paths` returns, `add_levelpaths.md`).
- `topo_sort` `NDArray[np.int64]`, length n: each flowline's `topo_sort`, which increases upstream along a level path (Preconditions).
- `area` `NDArray[np.float64]`, length n: each flowline's `total_da_sqkm`. No value is missing (Preconditions).
- `id_rank` `NDArray[np.int64]`, length n: the 0-based rank of each flowline's `id` in ascending identifier byte order (D-1), all distinct.
- `max_level` `int`: the number of levels, at least 1.
- `codes` `NDArray[np.int64]`, shape (n, `max_level`): `codes[i, k − 1]` is the level-k code of position i. Every position has a code at every level.

Tie rules of the kernel, binding (Algorithm steps 5 to 10 state the walk and its fills in full):

- The tributaries chosen to split a unit are its four largest by `area`, descending; among equal areas, the smallest `id_rank` first. Areas are compared exactly, with no tolerance.
- The chosen tributaries are numbered upstream by the `topo_sort` of the main-river flowline each one enters, ascending; where two or more enter one flowline, by their own `topo_sort`, ascending, then by `id_rank`, ascending. Each key makes the order independent of range order and input row order (D-7). Tributaries entering one flowline join at one confluence, so this order carries no upstream meaning; it is a convention, and the interbasin between them holds no flowline.
- Each terminal outlet, a position with no downstream position, starts a level-1 unit, and its level path is that unit's main river. The basins are coded independently, so the same codes appear in each.
- A position the walk does not code takes, at every level, the codes of the first coded position downstream of it. A tributary not chosen at a confluence where chosen tributaries also enter therefore takes the codes of the main-river flowline they all enter, which lies in the interbasin at and below that confluence (digit 2i − 1 for the lowest chosen tributary tᵢ entering it).

Sentinel (K-4): CSR has none; a headwater has an empty range. During the walk, a position not yet coded holds −1 in Python and 0 in R; no Pfafstetter code is 0 or negative. Every position drains to a terminal outlet, so the fill (Algorithm step 10) leaves no sentinel in `codes`. R passes `double` and the R kernel casts; positions are 0-based at the kernel boundary and 1-based inside the R kernel (K-10). The R body today recurses over units with `get_pfaf_9`, holding each unit's flowlines by `id`, and fills the finer and coarser levels in `cleanup_pfaf`, then fills the flowlines the walk does not reach, and assigns each flowline to its terminal's basin, with `fill_downstream`; it takes the kernel's shape when the kernel is extracted (K-10).

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, `id_toid_pair_repeated`, the identifier and flag checks; Python `no_id_column` on a table with no `id`, where R warns and continues, RULES B-5). The function reads `id`, `toid`, `topo_sort`, `levelpath`, and `total_da_sqkm` (NHDPlus `Hydroseq`, `LevelPathI`, and `TotDASqKM` are aliases); `levelpath_outlet_id` is not read, and the level path outlets are found from `levelpath` and `topo_sort` (Algorithm step 4). `topo_sort` and `levelpath` must be the pair `add_levelpaths()` returns: `topo_sort` increases upstream, and `levelpath` is the `topo_sort` of the level path's outlet. Neither is checked (Edge cases). What runs:

- `hy_topo` and `hy_leveled` (`id` unique with `toid`) carrying `topo_sort` and `levelpath`: read as they stand.
- `hy_node` (`fromnode`/`tonode`, no `toid`) carrying `topo_sort` and `levelpath`: converted with `add_toids()` (default `return_dendritic = TRUE`), then read as a `hy_topo` (RULES B-3, the code table gives `via: add_toids`). A minor path below a divergence loses its upstream connection in the conversion and is read as a tributary where it rejoins (Definition). R prints the `hy_node_to_topo()` message first (no key; A-12, Python prints nothing). The conversion raises what `add_toids` raises: without `divergence`, `divergence_required`; with `divergence` missing on some rows, `divergence_missing`; with a divergence that has no main path or more than one, `divergence_coding_invalid`.

What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- A table with no `topo_sort` or no `levelpath` column, on any representation: stop with the representation guidance (`needs_leveled`). A `hy_flownetwork` (`id` repeated with `toid`, I-6) that carries both columns: stop with `needs_one_row_per_id`. A `hy` table (no `toid`, no `fromnode`/`tonode`) with unique `id` and both columns: stop with `needs_topo`. A Pfafstetter code follows one downstream flowline from each flowline, and `add_levelpaths()` returns the dendritic part of a flownetwork. R classes each `hydroloom_representation_error`; Python raises `RepresentationError`.
- `max_level` not one whole number of at least 1 (R: not numeric length one, missing, below 1, or with a fractional part; Python: not an `int`, a `bool` included, or below 1): stop with `max_level_invalid`. Python raises `HydroloomError`.
- No `total_da_sqkm` column: stop with `drainage_area_required`. Python raises `HydroloomError`.
- A missing value (R `NA`, Python `NaN` or `None`) in `topo_sort`, `levelpath`, or `total_da_sqkm` on any row: stop with `pfafstetter_value_missing`, naming the first of those three columns, in that order, that has one, as the caller gave it, and listing its flowlines with no value by `id`, each once, in the order of each one's first row in the input (RULES B-1, B-2; SPEC S-6). The stop is raised whether or not the value would be read. Python raises `HydroloomError`.

Geometry is not read, so no CRS is checked (RULES B-3, G-4 and G-5 bind only a function that measures geometry). In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: determines Pfafstetter codes for a dendritic network. Topo_sort and levelpath attributes must be self consistent (levelpath values are the same as the outlet topo_sort value) as generated by add_levelpaths. `max_level`: integer number of levels to attempt to calculate.

The Pfafstetter system codes a drainage basin by splitting it into nine units along its main river: the drainage basins of the four tributaries with the largest drainage area, numbered 2, 4, 6, and 8 from the mouth upstream, and the five interbasins of the main river between and around them, numbered 1, 3, 5, 7, and 9, with 1 at the mouth and 9 at the head (Verdin and Verdin 1999, after Pfafstetter 1989). Each unit is split the same way along its own main river, so each level adds one digit, and the code of a unit begins with the code of the unit that contains it. An even final digit marks a tributary basin and an odd one an interbasin, so the codes tell upstream from downstream without the network.

The function codes flowlines rather than areas. Each terminal outlet, a flowline with no downstream flowline in the table, heads a basin coded on its own: the basin's main river is the outlet's level path, so every outlet has codes 1, 11, and so on, and the same codes appear in each basin. A code is relative to its terminal and names a unit only together with it. The main river of a tributary basin is the level path of the tributary; the main river of an interbasin is its stretch of the main river it lies on. A tributary of a unit is a flowline that enters its main river from another level path, and its drainage area is the `total_da_sqkm` of that flowline, the tributary's outlet. A minor path below a divergence that a node table's conversion with `add_toids()` cuts from its upstream flowline is such a tributary where it rejoins, ranked by its `total_da_sqkm` as given, however the fabric shared drainage area across the split; like the drainage area, its rank is comparable only within the fabric that produced it. A level-k code is given to the flowlines of each level-k unit's main river and to every flowline of a tributary's level path when that tributary is a basin at level k; a flowline coded first at a finer level takes the codes of the units that contain it at the coarser levels. A unit with no tributary is not split: its flowlines carry digit 1 at each finer level, as interbasin 1 of a unit with nothing else in it. A tributary already a basin at a coarser level is not a tributary of a finer unit, though it enters that unit's main river: its outlet belongs to the basin it heads.

A flowline on a tributary that is a basin at no level up to `max_level` is reached by no unit's main river. It takes, at every level, the codes of the first coded flowline downstream of it, which lies on the main river of the interbasin it drains to, as the areal Pfafstetter system gives the land of a small tributary the code of the interbasin that holds it (SPEC I-9, RULES B-1). Every flowline therefore has a code at every level, and its level-k code does not depend on `max_level`. A tributary not chosen at a confluence where a chosen tributary also enters takes the code of the flowline they enter, the interbasin at and below the confluence. Where a unit has fewer than four tributaries, the interbasin above the last of them takes the next odd digit (3, 5, or 7) and the larger digits are unused; where two tributaries enter one flowline, the interbasin between them holds no flowline. No source in hand states the second rule for the flowline form (Citations needed in the unit's review file). Verdin and Verdin (1999) state neither the first rule nor digit 1 at the finer levels of a unit with no tributary: their §3 subdivides a basin until four tributaries can no longer be found, so these two are hydroloom's extensions. The fill of a flowline from the first coded flowline downstream and the coding of each terminal's basin on its own are hydroloom's rules, which Verdin and Verdin (1999) do not state: the paper codes areas rather than flowlines, and numbers a continent's coastal basins along the coastline.

## Algorithm

1. Route (A-3). `data.frame`: `hy(x)`, dispatch, then restore the input names (`hy_reverse`). `hy`: re-classify and dispatch, or stop with `needs_leveled` without both columns and `needs_topo` with them and unique `id`. `hy_topo`, `hy_leveled`: the body, or `needs_leveled` without `topo_sort` and `levelpath`. `hy_node`: `add_toids()` (R `hy_node_to_topo`), the body, and the code columns joined back onto the node table by `id`; `needs_leveled` without `topo_sort` and `levelpath`. `hy_flownetwork`: `needs_one_row_per_id` where it carries both columns, else `needs_leveled`. Python: `as_hy`, then `_route` with one native body for `hy_topo` and `convert` `add_toids` for `hy_node`.
2. Checks: `max_level`, then the `total_da_sqkm` column, then missing values in `topo_sort`, `levelpath`, and `total_da_sqkm`, in that column order (Preconditions). Input columns `pf_level_1` to `pf_level_<max_level>` are dropped.
3. Zero rows: return the input with the code columns added, typed, no rows (I-11).
4. Above the boundary: dense positions, the upstream CSR (K-2; the R body today joins on `toid` instead), `outlet` (for each `levelpath` value, the position of its smallest `topo_sort`), and the byte-order rank of each `id` (D-1; R the decimal string of an `integer` `id`, so `"10"` precedes `"9"`).
5. Kernel, below the boundary (K-1, K-5): `pfafstetter` (Signature). A unit is a code c (0 before level 1) and a main river M(c), a set of positions on one level path. Each terminal outlet o, a position with no downstream position, starts a level-1 unit c = 0 of its own, with M the positions whose `outlet` is o; steps 6 to 9 run for each such unit, and E, the excluded set, starts empty for each.
6. Tributaries of a unit at level k = (digits of c) + 1: the positions j outside E with a downstream position d(j) in M(c) and `outlet[j] != outlet[d(j)]`, so each j is the outlet of its level path. Choose the four with the largest `area`, smallest `id_rank` first among equal areas, or all of them where there are fewer. Number the chosen t₁ to t_m (m ≤ 4) by (`topo_sort[d(t)]`, `topo_sort[t]`, `id_rank[t]`), ascending. Let bᵢ = `topo_sort[d(tᵢ)]`.
7. Children of the unit, each a unit of level k with code 10c + digit:
   - digit 2i, for i = 1 to m: M is the positions whose `outlet` is tᵢ, the tributary's level path;
   - digit 1: the positions of M(c) with `topo_sort` ≤ b₁; digit 2i + 1, for i = 1 to m − 1: those with bᵢ < `topo_sort` ≤ bᵢ₊₁; digit 2m + 1: those with `topo_sort` > b_m;
   - with m = 0, digit 1 alone, holding all of M(c).

   A child with no position is not a unit and no flowline carries its code. Each position of a child's M takes the child's code at level k. For the children of this unit, E gains the positions of the basins (digits 2, 4, 6, 8).
8. Recurse: each child is split by steps 6 and 7 while its level is below `max_level`, except the child of a unit with m = 0, which is not split: its positions take digit 1 at each finer level up to `max_level`, so 10c + 1, then 100c + 11, and so on.
9. Fill the coarser levels, after the walk: a position first coded at level k (a member of a basin child) takes ⌊code / 10ʲ⌋ at level k − j, for j = 1 to k − 1. A position the walk codes now has a code at every level.
10. Fill from downstream: a position with no code takes, at every level, the codes of its downstream position, taken after that position is filled, so the codes of the first coded position downstream. In ascending `topo_sort`, downstream before upstream, one pass fills every position, since every position drains to a terminal outlet, coded in step 5. An unchosen tributary at a confluence that chosen tributaries share takes the codes of the main-river flowline they enter (Signature tie rules).
11. Above the boundary: the codes are R `double`, Python `float64`, joined to the input rows by position, in input row order.

Binding: the tie rules of step 6 (D-1, D-7), one level-1 unit per terminal outlet (step 5), the children of step 7, the exclusion of step 7, the unsplit unit of step 8, and the fills of steps 9 and 10. Step order does not bind beyond what the Preconditions state; the walk may run depth-first, as R recurses, or level by level, and the basins in any order. Nothing depends on randomness or scheduling. In R, `status = TRUE` prints a message at some unit codes; it changes nothing returned.

## Postconditions

- One row per input row, in input row order (D-14); every input column is carried unchanged, apart from a replaced `pf_level_<k>`, and a `hy_node` input is returned without a `toid` column.
- The columns `pf_level_1` to `pf_level_<max_level>` are present, R `double`, Python `float64`.
- A flowline has a code at every level from 1 to `max_level` (SPEC I-9).
- A level-k code is a whole number of k digits, each 1 to 9, and `pf_level_<k − 1>` equals ⌊`pf_level_<k>` / 10⌋.
- Every terminal outlet, a flowline whose `toid` is no `id` in the table (I-4), has codes 1, 11, 111, and so on; a flowline's codes are those of the basin of the terminal its path downstream, following `toid`, reaches.
- A flowline on no unit's main river and no chosen tributary's level path has the codes of the first flowline downstream of it that is on one.
- For a code c at level k − 1 split at level k, the outlets of the level paths coded 10c + 2, 10c + 4, 10c + 6, and 10c + 8, where present, are in that order upstream along the main river of c, and no other tributary of that main river, one that is not a basin at a coarser level, has a larger `total_da_sqkm` than the smallest of them.
- D-7: for a row-permuted input, the codes of every flowline are equal.
- Zero-row input returns zero rows, with the code columns present and typed (I-11).

## Complexity

O(n · L + n log n) time and O(n · L + m) space for n flowlines, m connections, and L = `max_level`: each level codes each flowline at most once, the tributary choice and ordering are sorts over the tributaries of each unit, the fill from downstream copies each uncoded flowline's L codes once, and the codes are an n by L array.

## Edge cases

- One flowline: codes 1 and 11 at `max_level = 2` (`add_pfafstetter_single_flowline`, S-6, through `add_levelpaths`).
- No connections (all terminals): every flowline is its own basin, codes 1 and 11 (`add_pfafstetter_all_terminals`, S-6).
- Two networks, each with its terminal outlet: each basin coded on its own, so 1 and 11 are both 1, 11, and 4 and 14 both 2, 21 (`add_pfafstetter_two_basins`).
- A main river with no tributary: one unit, 1 and then 11 on every flowline (`add_pfafstetter_no_tributary`); an input `pf_level_1` is replaced, and an input `pf_level_3` with `max_level = 2` is carried unchanged.
- A divergence on a node table: the minor path 5, cut from its upstream flowline by `add_toids()`, enters 2 as a tributary, ranked by its `total_da_sqkm` as given (16) among the four that split the main river, basin 4, ahead of the smaller 10; the result has no `toid` column (`add_pfafstetter_divergence`, whose layer holds every returned column).
- A tie for the fourth largest tributary: the `id` first in byte order is the basin, `"10"` over `"9"`, whatever the row order (`add_pfafstetter_area_tie`, `_shuffled`; D-1, D-7).
- Two tributaries entering one flowline: numbered by their own `topo_sort`, 9 (`topo_sort` 4) before 10 (5), though `"10"` comes first in byte order; the interbasin between them holds no flowline (`add_pfafstetter_confluence_tie`, `_shuffled`; D-7).
- A tributary already a basin at a coarser level entering the top flowline of a finer interbasin: not a tributary of it (`add_pfafstetter_ancestor_tributary`).
- `max_level = 1`: one column; 13 and 21, on tributaries that are not basins at level 1, take the codes of the flowlines they enter, 2 from 11 and 3 from 3, the codes they have at level 1 with `max_level = 2` (`add_pfafstetter_worked_example_level_1`).
- Missing drainage area: stop naming the flowline (`add_pfafstetter_missing_area`, `pfafstetter_value_missing`, S-6). No `total_da_sqkm` column: stop (`add_pfafstetter_no_drainage_area`, `drainage_area_required`).
- No `levelpath`: stop with `needs_leveled` on an edge list, a node table, and a flownetwork (`add_pfafstetter_needs_leveled`, `_node`, `_flownetwork`).
- Both columns on a flownetwork: stop with `needs_one_row_per_id` (`add_pfafstetter_needs_one_row_per_id_flownetwork`).
- `max_level = 0`: stop (`add_pfafstetter_max_level_zero`, `max_level_invalid`).
- `topo_sort` and `levelpath` that are not the pair `add_levelpaths()` returns (a `levelpath` that is not the outlet's `topo_sort`, `topo_sort` that does not increase upstream, or ties in `topo_sort` along a level path): not checked; the result there is not bound and no case covers it.
- `max_level` above 15: a code then has more digits than R `double` and Python `float64` hold exactly; the result is not bound.
- Duplicated row: a repeated (`id`, `toid`) pair stops at ingest (`id_toid_pair_repeated`, D3-57).
- Zero-length line: geometry is not read; carried through.
- Empty name: names are not read.
- Zero rows: zero rows, typed (`add_pfafstetter_zero_rows`, I-11).
- A real network: New Hope as read, a node table in NHDPlus names (`Hydroseq`, `LevelPathI`, `TotDASqKM`), converted with `add_toids()`, `max_level = 4`; every one of its 746 flowlines has a code at every level, 212 of them by the fill from downstream (`add_pfafstetter_new_hope`, and `_shuffled` for D-7).

## Remedies

| condition | what is wrong | which rows | the one call that fixes it | `remedies.json` key |
| --- | --- | --- | --- | --- |
| no `topo_sort` or `levelpath` | The function reads topo_sort, the upstream-to-downstream order, and levelpath, the identifier of the main river each flowline lies on, and the network lacks one or both. Where it also has no toid or fromnode/tonode, it has no downstream connections, and add_toids() builds them first. | all | add_levelpaths(), after add_toids() where the network has no toid, then call again. | `needs_leveled` |
| `topo_sort` and `levelpath` present, and a flownetwork or a table whose `id` is absent or repeats without `toid` | The function reads one row per id, and the network repeats id or has none. | all | Pass the table add_levelpaths() returns, one row per flowline, then call again. | `needs_one_row_per_id` |
| `topo_sort` and `levelpath` present, unique `id`, and no `toid` or `fromnode`/`tonode` | The function needs each flowline's downstream flowline (toid), and the network has none and no fromnode/tonode to build one from. | all | Add a toid column from the source data, or, where the network has fromnode and tonode, build it with add_toids(); then call again. | `needs_topo` |
| `max_level` not a whole number of at least 1 | The function adds one code column per level, so the number of levels must be 1 or more. | none | Pass max_level = 1 or more, then call again. | `max_level_invalid` |
| no `total_da_sqkm` column | Each main river is split at its four largest tributaries by total drainage area, and the network has no total drainage area. | all | Add total_da_sqkm (NHDPlus TotDASqKM), or compute it with accumulate_downstream() from each flowline's catchment area (NHDPlus AreaSqKM) and store it as total_da_sqkm, then call again. | `drainage_area_required` |
| missing value in `topo_sort`, `levelpath`, or `total_da_sqkm` | The named column, the first of `topo_sort`, `levelpath`, and `total_da_sqkm` with a missing value, has no value on the flowlines listed by `id`; every flowline needs a value in all three columns. | the flowlines with no value in the named column, by id | Give each listed flowline a value in the named column, then call again. | `pfafstetter_value_missing` |
| repeated (`id`, `toid`) pair | Two or more rows give one flowline the same downstream flowline. | the rows that repeat an (id, toid) pair, by id | Drop the repeated rows, keeping the one that is correct, before the call. | `id_toid_pair_repeated` |

`max_level_invalid`, `drainage_area_required`, and `pfafstetter_value_missing` were drafted in M6b run 5 unit 4, and their text was read and accepted 2026-11-09 (RULES P-4); `pfafstetter_value_missing` was redrafted in the fix round (hydro H-05) to name the column and list the flowlines by `id` in its first sentence; `raised_by` lists only `add_pfafstetter`. `weight_missing` was not reused, since its text speaks of the weight that decides a confluence in `add_levelpaths()`. `needs_leveled` gains `add_pfafstetter` in `raised_by`, its text reused; after the M6c run 3 read it lists the columns read, and a network that has them but not one row per id takes `needs_one_row_per_id`, whose fix passes the table `add_levelpaths()` returns. A `hy` table with unique `id`, both columns, and no `toid` or `fromnode`/`tonode` takes `needs_topo` in both languages, the key whose condition covers a network with no downstream connections; it took `needs_one_row_per_id` until the M6c run 3 close-out (unit 3 spec SP-02; REVIEW_11092026-M6c-run3 item 2; RULES B-2). The `hy_node` conversion's stops belong to `add_toids`.

## References

- Verdin, K.L., and Verdin, J.P., 1999, A topological system for delineation and codification of the Earth's river basins: Journal of Hydrology, v. 218, p. 1–12, doi:10.1016/S0022-1694(99)00011-6: the Pfafstetter system, nine units per basin, the four largest tributary basins by drainage area given even digits and the five interbasins odd digits, numbered from the mouth upstream, applied level by level. The paper codes areas and numbers a continent's coastal basins along the coastline, so it is not the source of the fill of a flowline from the first coded flowline downstream or of the coding of each terminal's basin on its own; both are hydroloom's rules. The paper states none of three more rules the function follows. With fewer than four tributaries, the interbasin above the last takes 2m + 1 and the larger digits go unused, and a unit with no tributary carries digit 1 at every finer level: §3 subdivides a basin until four tributaries can no longer be found, so both rules are hydroloom's extensions. The main river is a departure from §3, which takes the main stem strictly by greater drainage area: hydroloom takes the `add_levelpaths()` level path, where D-11 ranks name before drainage area. For the coding of each terminal's basin on its own, §4, which gives a continent level 1 and numbers its coastal basins 2 to 8 and interbasins 1 to 9 from due north, is a precedent, not a source.
- Pfafstetter, O., 1989, Classification of hydrographic basins: coding methodology, unpublished manuscript, Departamento Nacional de Obras de Saneamento, Rio de Janeiro, as cited by Verdin and Verdin (1999); not read.
- R source: `R/add_pfafstetter.R` (`add_pfafstetter` and methods, `get_pfaf_9`, `apply_fun`, `cleanup_pfaf`, the checks), `R/add_levelpaths.R` (`add_levelpath_outlet_ids`), `R/hy_classes.R` (`hy_node_to_topo`, `hy_classify_and_redispatch`, `hy_dispatch_error`, `hy_requires`).
- Tests: `tests/testthat/test_add_pfafstetter.R` (NHDPlusHR from hydrogeofetch, `max_level` 2 and 4; walker.gpkg).
- Descriptions: `algorithms/add_levelpaths.md` (the `topo_sort` and `levelpath` pair and the `level_paths` kernel, whose `outlet` this kernel reads), `algorithms/add_toids.md` (the `hy_node` conversion), `algorithms/hy_capabilities.md` (the code-table row).
- DESIGN §4 (Pfafstetter a compiled-kernel candidate); SPEC I-1, I-4, I-9, I-11, K-1 to K-6, K-9, K-10, D-1, D-7, D-14, D-16, S-6, A-3, A-4, A-9, A-10, A-12; RULES B-1, B-2, B-3, B-4, B-5.

## Worked example

Fixture `fixtures/add_pfafstetter_worked_example.gpkg`, aspatial, INTEGER `id`, `toid`, `topo_sort`, `levelpath`, REAL `total_da_sqkm`, rows in this order:

| id | toid | topo_sort | levelpath | total_da_sqkm |
| --- | --- | --- | --- | --- |
| 1 | 0 | 1 | 1 | 136 |
| 2 | 1 | 2 | 1 | 135 |
| 3 | 2 | 3 | 1 | 84 |
| 4 | 3 | 4 | 1 | 78 |
| 5 | 4 | 5 | 1 | 47 |
| 6 | 5 | 6 | 1 | 26 |
| 7 | 6 | 7 | 1 | 15 |
| 11 | 2 | 8 | 8 | 50 |
| 12 | 11 | 9 | 8 | 20 |
| 13 | 11 | 10 | 10 | 10 |
| 21 | 3 | 11 | 11 | 5 |
| 31 | 4 | 12 | 12 | 30 |
| 41 | 5 | 13 | 13 | 20 |
| 51 | 6 | 14 | 14 | 10 |

`add_pfafstetter(x, max_level = 2)`. The main river is 1 to 7. Its tributaries are 11 (50), 21 (5), 31 (30), 41 (20), and 51 (10); the four largest, 11, 31, 41, 51, enter flowlines 2, 4, 5, and 6. Level 1: interbasin 1 is 1, 2; basin 2 is 11, 12; interbasin 3 is 3, 4; basin 4 is 31; interbasin 5 is 5; basin 6 is 41; interbasin 7 is 6; basin 8 is 51; interbasin 9 is 7. Level 2: unit 1 has no tributary, since 11 is a basin at level 1, so 1 and 2 are 11. Unit 2 (11, 12) has one tributary, 13, entering 11: 11 is 21, 13 is 22, 12 is 23. Unit 3 (3, 4) has one, 21, entering 3, since 31 is a basin at level 1: 3 is 31, 21 is 32, 4 is 33. Every other unit has no tributary: 31 is 41, 5 is 51, 41 is 61, 6 is 71, 51 is 81, 7 is 91. The fill gives 13 level-1 code 2 and 21 level-1 code 3.

| id | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 11 | 12 | 13 | 21 | 31 | 41 | 51 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `pf_level_1` | 1 | 1 | 3 | 3 | 5 | 7 | 9 | 2 | 2 | 2 | 3 | 4 | 6 | 8 |
| `pf_level_2` | 11 | 11 | 31 | 33 | 51 | 71 | 91 | 21 | 23 | 22 | 32 | 41 | 61 | 81 |

With `max_level = 1` (`add_pfafstetter_worked_example_level_1`), 13 and 21, basins at no level, take the codes of the flowlines they enter: 13 is 2, from 11, and 21 is 3, from 3.

## Changes

- 2026-11-07, suite 0.1.0, M6b run 5 unit 4: first description, with the Pfafstetter kernel signature (K-6) before the Python port (ROADMAP §1 kernel gate). R changes that land with it, with NEWS, each a RULES B-3 accident fixed in R, none captured:
  - RULES B-1: a tributary already a basin at a coarser level is never a tributary of a finer unit. R 1.3.0 excluded only the basins of the parent unit, so a coarser basin entering the top flowline of an interbasin took one of its four tributary slots, and a later step kept the larger of a flowline's two codes; a smaller tributary lost its code, a flowline took the wrong interbasin digit, and a code could disagree with its own prefix. On New Hope with `max_level = 4`, 14 level-4 codes change; on the NHDPlusHR test network, four more flowlines are coded.
  - D-16 exception, an undecided tie: exactly four tributaries split a unit, ties in drainage area by identifier byte order (D-1). R 1.3.0 took every tributary tied with the fourth largest and then numbered the first four by position, so a larger tributary upstream could go uncoded.
  - D-7: tributaries entering one flowline are numbered by their own `topo_sort`, then by identifier byte order. R 1.3.0 numbered them in working row order.
  - An internal error on zero rows, on a network whose main river has no tributary, and on one flowline: zero rows typed (I-11), and codes 1, 11, and so on.
  - Every level from 1 to `max_level` is returned: R 1.3.0 returned the levels some unit reached, and with `max_level = 1` a second level.
  - RULES B-1: `max_level` not a whole number of at least 1 stops (`max_level_invalid`), where R 1.3.0 returned level 1 for 0; no `total_da_sqkm` column stops with `drainage_area_required`, where R 1.3.0 gave the `add_levelpaths()` guidance; a missing value in `topo_sort`, `levelpath`, or `total_da_sqkm` stops naming the flowlines (`pfafstetter_value_missing`, S-6), where R 1.3.0 returned codes that depended on it. Keys drafted for the M6 read (RULES P-4).
  - An evaluation-depth error on a flownetwork: stop with `needs_leveled`.
  - RULES B-3 (a code table with `via: add_toids` converts a node table): a node table with `topo_sort` and `levelpath` is converted with `add_toids()`, the codes joined back without `toid`, where R 1.3.0 stopped.
  - RULES B-4: an input `pf_level_<k>` column the call computes is replaced, where R 1.3.0 returned `.x`/`.y` columns.
  - A-4, BACKLOG M6 code-table row (D3-33, D3-70; hy_capabilities H-08): the `hy_capabilities()` row reads `hy_topo` with `topo_sort`, `levelpath`, and `total_da_sqkm`, via `hy_node: add_toids`, where R 1.3.0 listed `hy_leveled` with no columns and reported the function available without a drainage area.
  - SPEC I-9, RULES B-1 (fix round, hydro H-01, H-02): every flowline has a code at every level. A flowline on a tributary that is a basin at no level up to `max_level` takes the codes of the first coded flowline downstream, and each terminal outlet's basin is coded on its own. R 1.3.0 left both without a code, 212 of 746 New Hope flowlines at `max_level = 4`, and coded only the network draining to the smallest `topo_sort`.
  - Codes are R `double` and Python `float64`, never missing; I-9 names a 32-bit integer, which a code of ten or more digits exceeds (RULES B-4, REVIEW_11072026-M6b-run5 item 1).
- 2026-11-07, suite 0.1.0, M6b run 5 housekeeping (RULES P-2; `1bb00c5`): the row-order sentence of Signature names `add_pfafstetter_all_terminals`, which compares under `order: ignore` since `1bb00c5` because its `add_levelpaths` prepare returns rows in `topo_sort` order in R and input order in Python. Rows are still returned in input row order. No binding change.
- 2026-11-08, suite 0.1.0, M6c run 1 unit 1 (RULES P-2, P-4; REVIEW_11072026-M6b-run5): Definition and References say the fill from the first coded flowline downstream and the per-terminal coding are hydroloom's rules, not taken from Verdin and Verdin (1999), and list the three rules that still need the paper's section numbers; the Changes line on the code type cites RULES B-4. Only Definition, References, and Changes changed. No binding change.
- 2026-11-08, suite 0.1.0, M6c run 2 unit 1 (RULES P-2, P-4; REVIEW_11082026-M6c-run1 citations): References say Verdin and Verdin (1999) state none of the three rules listed as needing section numbers: the 2m + 1 interbasin and digit 1 at finer levels are hydroloom's extensions (§3), the level-path main river is a departure from §3's main stem by greater drainage area, and §4 is a precedent for the per-terminal coding, not a source. Definition's sentence on the fewer-than-four rule says the same in place of the citation still needed. Only Definition, References, and Changes changed. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to `remedies.json` after the M6c run 3 read; no binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 close-out (REVIEW_11092026-M6c-run3 item 2; RULES B-2, P-1, P-2): Preconditions and step 1 give a flownetwork `needs_one_row_per_id` where it carries both columns and `needs_leveled` otherwise, as the catalog and the new case `add_pfafstetter_needs_one_row_per_id_flownetwork` do; a `hy` table with unique `id`, both columns, and no `toid` or `fromnode`/`tonode` stops with `needs_topo`, where it stopped with `needs_one_row_per_id`. Remedies gains the `needs_topo` row.
