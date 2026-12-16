# Rock River: validation and timing at basin scale

A sidecar to the port. It is not part of either package or of the pkgdown
site, and may later become an article or a section of the case study (M8).

## Why

VERIFICATION §5 calls for the scale harness and the benchmarks on a basin-scale
network. Every committed record so far is New Hope, 746 flowlines. This runs
the same comparisons on the Rock River basin (Wisconsin and Illinois, a
tributary of the Mississippi), fetched with hydrogeofetch.

The network is NHDPlusV2, because the harness's cases are written for
NHDPlusV2 columns and run on it unchanged. NHDPlus HR for the same basin
(HU4 0709) is the next size up and is not in this plan.

## Steps

1. **Dataset.** `build_dataset.R` finds the mouth of the Rock River from the
   NLDI and the NHDPlusV2 attribute table, takes every flowline upstream, and
   writes `data/rock_river.gpkg` with hydrogeofetch. Checked: one outlet, every
   flowline reaches it, and the outlet's total drainage area as NHDPlusV2
   publishes it. The file is not committed; the script and a record of what it
   produced are.
2. **Equal results.** The scale harness (`benchmarks/scale.py`) on the Rock
   River: each ported function called in R and in Python with the arguments of
   its New Hope cases, results compared with the conformance comparison. Needs
   a registry entry for a local file and a map from the New Hope `starts` and
   `outlet` identifiers to Rock River flowlines.
3. **Timing, every public function** (maintainer, 2026-12-15: "I want
   everything benchmarked"). 47 functions. `timing.py` runs a list of cases
   through the scale harness's own runners: each case's inputs are read and
   prepared once, then the call is timed five times in R and five times in
   Python, in one process per language. Python also records peak memory of one
   more call (`tracemalloc`). The first result of each language is compared
   where the two are meant to be equal. Run on New Hope and on the Rock River;
   one JSON record per network under `results/`.

   The cases are the 65 the scale harness already runs, and `extra_cases.json`
   for the 24 functions it does not. In two parts:

   - **3a, no new data.** `add_toids`, `sort_network`, `add_topo_sort`,
     `to_flownetwork`, `make_attribute_topology`, `align_names`, `hy_reverse`,
     `capabilities`, `name_definitions`, `register_names`, `rename_geometry`,
     `check_valid`, `st_compatibalize`, `navigate_connected_paths`,
     `rescale_measures`. Each runs on the network file alone. Where the
     manifest marks the New Hope case of a function as one language only,
     because the two return different columns or row order by a recorded
     rule, the case is timed in both and not compared.
   - **3b, with fetched data.** `index_points_to_lines`,
     `disambiguate_indexes`, `get_hydro_location`, `get_partial_length`,
     `index_points_to_waterbodies`, `add_hydro_location_distance`,
     `index_hydro_location_distance`, `get_subpath`, `dissolve_polygons`.
     Needs, for each network, the streamgages in the basin (NLDI), the
     waterbodies and the catchment polygons (hydrogeofetch), and the tables
     one function hands the next (an index of the gages, the confluences).

4. **Write-up.** One page: the dataset, the equality result, the timing table
   and a figure, and what the numbers do and do not show.

Each step is handed back before the next starts.

## Log

### Step 1, dataset — 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

`build_dataset.R` wrote `data/rock_river.gpkg`; `dataset.json` records what it produced. 11,012 NHDPlusV2 flowlines, 20,583 km of channel, stream orders 1 to 7, 154 minor paths at divergences: about 15 times New Hope.

The outlet is COMID 10609468, not the last flowline of the Rock River's level path. The last three flowlines take in a Mississippi side channel, and NHDPlusV2's total drainage area jumps there from 28,102 to 255,487 square kilometers. The script takes the most downstream flowline whose total and divergence-routed drainage areas agree.

Checked by the script: one flowline flows out of the set, and the local catchment areas sum to 28,102 square kilometers, the drainage area NHDPlusV2 gives at the outlet.

The download has 138 lowercase columns in NAD83 longitude and latitude. The file is written with New Hope's 35 columns, names, projection and multi-part lines, so the scale harness's cases run on it unchanged.

The NHDPlusV2 service returned the whole basin in one call twice, then timed out (504) on requests of a few hundred flowlines. The script asks for 100 at a time, retries, and saves each piece under `data/pieces/`, so a second run resumes. It took two passes.

First look, Python only: the workflow chain of `tests/python/test_workflow.py` runs on the file in 0.4 seconds and gives one outlet. Against the NHDPlusV2 attributes in the file:

- Path length differs by one constant, 2,339.452 km, the outlet's distance to the Gulf.
- Stream order is equal on 11,010 flowlines. The two that differ (COMID 13426635 and 10607238) are minor paths leaving a node where two flowlines of equal order meet: NHDPlusV2 gives the minor path the raised order and hydroloom gives it the order of the flowlines above. New Hope has no such node.
- Level paths: 4,340 in each, but 4,353 distinct pairs, so 13 pairings are not one to one. Not looked into yet. On New Hope the pairing was one to one.

The last two are differences from NHDPlusV2, not between R and Python; step 2 says whether the two languages agree with each other on them.

### Step 2, equal results — 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

`HYDROLOOM_SCALE_FIXTURE=rock_river pixi run scale`, evidence in `benchmarks/results/scale/rock_river_9595176.json`: 65 cases across 23 functions, each called in R and in Python on the Rock River. 63 are equal under the conformance comparison. The other two are not differences between the languages:

- `get_confluences_new_hope_topo`: both languages stop with the same message. After `add_toids()` drops the minor paths, the flowlines of reach codes 07090001000257 and 07090007001290 do not link one to the next. New Hope has no such reach.
- `check_hy_graph_new_hope_divergence_check`: both languages return the same four flowlines (937090082, 10609208, 937090070, 937090092; `divergence` 1 where flow does not split), equal in all 37 columns with a largest difference of 0. The verdict "differs" is the comparison's: it reports a different type for the pass-through column `topo_sort`. On New Hope this call returns `TRUE`, so the harness had not compared a table from it before. Not fixed here; it is in the test tree.

Changes to the harness, in `benchmarks/scale_fixture.py`: a `LOCAL` table of networks built on this machine, with the Rock River in it; nine New Hope identifiers mapped to Rock River flowlines that play the same parts (outlet, three headwaters, a tributary mouth, a flowline part way up a tributary, two main-path flowlines); and `start`, `id`, `coastal_outlet_ids` and `inland_outlet_ids` remapped as `starts` and `outlet` were. On New Hope arguments pass through unchanged, as before. The first run had 13 cases stop on a New Hope identifier passed through one of those arguments.

The dataset was rebuilt from its saved pieces with New Hope's column types: the service returns whole-number attributes as decimals.

`tests/python/test_scale_invariants.py` on the Rock River (row order reversed and shuffled, Python only): 49 pass, 2 fail, the same two cases. The `get_confluences` one is the stop above. The `check_hy_graph` one is the test's own replacement of `topo_sort` with a 32-bit count before comparing; called directly on the file as read and reversed, the function returns the same four rows with the same types.

Not compared, as on New Hope: the 17 functions with no New Hope case in the manifest, which include all of the indexing and linear referencing functions.

Wall time summed over the 64 cases that ran, one call each, in the committed record: R 14.7 s, Python 4.2 s. An earlier run of the same cases gave 12.2 s and 3.6 s; these are single calls, and step 3 measures this properly.

### Step 3a, timing of the functions that need no new data — 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

`timing.py` and `extra_cases.json`; records in `results/timing_new_hope.json` and `results/timing_rock_river.json`. 81 cases over 37 of the 47 public functions: the 65 scale cases and 16 extra. Each call timed five times per language after its inputs were read and prepared; the figures below are medians, summed over a function's cases, in seconds, on one Windows laptop with nothing else controlled. Over the five repeats the slowest call is typically 1.2 times the fastest in both languages, and at worst 2.5 times in R and 1.8 in Python, so a ratio near 1 is not a difference.

`benchmarks/scale.R` takes `repeats` from its plan (once when absent, as the scale harness calls it) and writes no layer for a case marked `not_compared`. `outlets` joins the remapped identifier arguments.

Rock River, 11,012 flowlines. "x" is the Rock River time over the New Hope time; the network is 14.8 times New Hope.

| function | cases | R | Python | R / Python | R x | Python x |
| --- | --- | --- | --- | --- | --- | --- |
| check_valid | 1 | 18.977 | 0.053 | 360 | 274 | 28 |
| add_measures | 1 | 2.426 | 0.085 | 29 | 6.9 | 9.9 |
| make_attribute_topology | 1 | 2.188 | 0.057 | 38 | 11.8 | 7.8 |
| navigate_network_dfs | 17 | 1.337 | 1.065 | 1.3 | 5.4 | 9.4 |
| add_pfafstetter | 1 | 1.042 | 0.081 | 13 | 1.0 | 5.3 |
| get_bridge_flowlines | 3 | 0.952 | 0.444 | 2.1 | 10.3 | 11.2 |
| accumulate_downstream | 2 | 0.844 | 0.276 | 3.1 | 6.4 | 7.8 |
| sort_network | 2 | 0.783 | 0.176 | 4.5 | 6.4 | 7.0 |
| add_return_divergence | 1 | 0.634 | 0.191 | 3.3 | 4.6 | 9.1 |
| add_divergence | 1 | 0.526 | 0.084 | 6.3 | 2.8 | 7.8 |
| navigate_hydro_network | 8 | 0.508 | 0.408 | 1.2 | 2.0 | 8.3 |
| subset_network | 3 | 0.506 | 0.121 | 4.2 | 6.5 | 5.7 |
| add_levelpaths | 1 | 0.502 | 0.069 | 7.2 | 6.8 | 5.7 |
| add_streamorder | 1 | 0.451 | 0.088 | 5.1 | 5.2 | 6.7 |
| make_index_ids | 6 | 0.450 | 0.391 | 1.2 | 5.2 | 9.6 |
| make_node_topology | 4 | 0.427 | 0.274 | 1.6 | 5.2 | 9.0 |
| get_confluences | 2 | 0.370 | 0.070 | 5.3 | 5.7 | 3.1 |
| add_topo_sort | 1 | 0.332 | 0.129 | 2.6 | 7.4 | 11.5 |
| add_pathlength | 1 | 0.232 | 0.085 | 2.7 | 4.6 | 6.6 |
| get_node | 1 | 0.200 | 0.012 | 16 | 2.7 | 6.3 |
| add_streamlevel | 1 | 0.179 | 0.055 | 3.3 | 6.5 | 7.3 |
| check_hy_graph | 2 | 0.125 | 0.176 | 0.7 | 6.9 | 9.1 |
| add_toids | 2 | 0.116 | 0.109 | 1.1 | 4.2 | 5.0 |
| st_compatibalize | 1 | 0.097 | 0.004 | 24 | 6.5 | 14.2 |
| fix_flowdir | 3 | 0.089 | 0.294 | 0.3 | 2.4 | 9.4 |
| navigate_connected_paths | 1 | 0.071 | 0.106 | 0.7 | 3.8 | 10.5 |
| to_flownetwork | 1 | 0.034 | 0.063 | 0.5 | 2.4 | 6.2 |
| as_hy | 1 | 0.006 | 0.039 | 0.2 | 2.2 | 7.3 |
| is_dendritic | 3 | 0.005 | 0.194 | 0.03 | 2.2 | 11.2 |

Under 20 milliseconds in both languages on the Rock River and left out of the table: `align_names`, `capabilities`, `hy_reverse`, `is_hy`, `register_names`, `rename_geometry`, `representation`, `rescale_measures`.

Summed over all 81 cases: New Hope R 3.6 s, Python 0.6 s; Rock River R 34.4 s, Python 5.2 s. `check_valid` is 19 of R's 34 seconds; without it the Rock River sums are R 15.4 s and Python 5.2 s.

Python's peak traced memory in one call is at most 15 MB on the Rock River (`accumulate_downstream`).

What stands out:

- **`check_valid` in R**: 19 seconds on 11,012 lines against 0.07 on 746, 274 times the time for 15 times the rows. Python takes 0.05 seconds and the two results are equal. Not looked into.
- **`add_pfafstetter` in R** takes one second on both networks.
- **Python is the slower one** for `is_dendritic` (0.19 s against 0.005), `fix_flowdir`, `as_hy`, `to_flownetwork`, `navigate_connected_paths` and `check_hy_graph`. The M6 bench record already had `is_dendritic` past its 1.5x line.
- Every other time grows by less than the network's 14.8 times, except Python's `check_valid` (28 times, from 2 milliseconds on New Hope, too short a call to read a ratio from).

Equal results: 67 of the 81 cases compare equal on the Rock River and 69 on New Hope. The two that do not on the Rock River are the two of step 2. Twelve cases are timed and not compared, each with its reason in `extra_cases.json`: eight because the manifest marks the New Hope case of that function as one language only, by a recorded rule, and four for the reasons below.

Found and not resolved:

- **`align_names()` in R stops on New Hope** read as a spatial table: "internal error: can't find `agr` columns". It runs on the Rock River file. The manifest's `align_names` cases are on tables without geometry.
- `add_topo_sort` after `add_toids`: the generic comparison reports a difference in `toid`.
- `navigate_connected_paths`: the generic comparison reports a difference in `network_distance_km`; on New Hope the six distances agree to the three decimals printed and the six paths have the same lengths.
- `capabilities` lists different functions in the two languages, so it is timed only.

Not timed: `name_definitions`, which is a constant in R and not a call. The nine functions of step 3b.

### Bottlenecks: `dissolve_polygons()` in R — 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

Maintainer's report, 2026-12-15: about 13 ms per group against 0.7 ms for a plain GEOS union. The cost was in R. `dissolve_polygons.sfc()` ran `dissolve_impl()` once per group, so each group paid for two or three `check_valid()` calls, the buffers and a simplify, and each of those sf calls has a fixed cost; in a profile a fifth of the run was sf looking up CRS parameters. Python already did this work once over all groups, and on WBD region 01 it is faster than a plain `union_all` of the same groups (11 ms per group against 18).

Changed in `R/dissolve_polygons.R`, the grouped branch only: one union per group, with the CRS set aside for those calls and put back once, then `dissolve_impl()` once over every group's union. Each step of `dissolve_impl()` treats a geometry on its own, so the result is the same.

| input | groups | before | after |
| --- | --- | --- | --- |
| Walker catchments, three to a group | 21 | 29.5 ms per group | 8.6 |
| Walker catchments copied 20 times | 420 | not measured | 1.1 |
| WBD region 01, HUC12 to HUC10 | 414 | 56.1 | 32.3 |
| the same with `gap_tolerance` 50 and `max_hole_area` 1e6 | 414 | 119.3 | 80.4 |
| WBD region 01, HUC12 to HUC8, `single_polygon` | 59 | 281.4 | 267.8 |

On the 420 small groups `sf::st_union()` alone, called per group with the CRS attached, takes 1.9 ms per group, more than the whole function now does. Large groups gain little because the union itself is the cost (22 ms per HUC10 group).

Results before and after are `identical()`, attributes and geometry, in five runs: the Walker row, the three WBD rows, and the Walker catchments dissolved to one polygon with no `group_id`. `pixi run r-test dissolve` passes (151) and `pixi run r-test conformance` passes (6,825). NEWS has a line under "Changes that do not alter output".

One visible change: with `work_crs = NULL` on longitude and latitude, sf no longer prints "although coordinates are longitude/latitude, st_union assumes that they are planar" once per group.

Next in order of time lost on the Rock River: R `check_valid` (19 s), R `add_measures` (2.4 s), R `make_attribute_topology` (2.2 s), R `add_pfafstetter` (1 s on any network), Python `is_dendritic` (0.19 s against R's 0.005).

### Bottlenecks: the three slowest R functions — plan, 2026-12-15

In order: `check_valid` (19.0 s on the Rock River), `add_measures` (2.4 s), `make_attribute_topology` (2.2 s). For each: profile on the Rock River with the arguments of its timing case, change the cause where it is a matter of how the work is arranged and not of what is computed, keep the result `identical()` to the result before the change, run the function's tests and the conformance tests, add a NEWS line, commit on its own.

### Bottlenecks: the three slowest R functions — done, 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

Times are one call on the 11,012 Rock River flowlines, the function called as its timing case calls it. Each result after the change is `identical()` to the result before it.

| function | before | after | cause |
| --- | --- | --- | --- |
| `check_valid` | 20.8 s | 0.4 to 0.6 | `sf::st_is_valid()` on a CRS with no EPSG code |
| `make_attribute_topology` | 2.45 s | 1.18 | every end compared with every start |
| `add_measures` | 2.97 s | 1.59 | the same helper |

`check_valid`: 97% of the time was inside `sf::st_is_valid()`. On 2,000 of the flowlines it takes 3.25 s with the file's CRS, which has no EPSG code, 0.14 s after a transform to EPSG:5070, and 0.03 s with no CRS, and returns the same values each time (sf 1.1.3). `check_valid.sfc()` now tests validity with the CRS set aside; it has s2 off at that point, so the test is planar either way. The step 3a remark that R's time grew 274 times from New Hope to the Rock River was this: the time is linear in the number of geometries, about 1.5 ms each. The cost is sf's and could be reported there.

`make_attribute_topology` and `add_measures`: both call `attribute_topology()` in `R/make_attribute_topology.R`, which computed, for each flowline end, the distance to every flowline start. It now sorts the starts by x and compares each end with the starts whose x is within `min_distance` of the end's, widened by a rounding allowance; the distance test and the tie rule are unchanged.

What remains in both is `get_node()`, which reads every coordinate of every line with `sf::st_coordinates()` to keep the first or last of each: 0.4 s of the 0.7 s profiled in `make_attribute_topology`. Not changed.

Tests: `pixi run r-test` with `check_valid` (39 pass), `dissolve` (151), `make_attribute_topology` (5, with one deprecation warning the test had before), `add_measures` (3, 1 skip), `index` (73, 8 skips), `conformance` (6,825). NEWS has a line for each change under "Changes that do not alter output". The Rock River timing record in `results/` was not run again.

### Bottlenecks: `get_node` and four small changes — 2026-12-15

Assisted-by `Claude (claude-fable-5-2)`.

Rule for this pass: change a function only where its profile shows one cause and the fix is a few lines. Every timing case of the 17 R functions that were more than twice as slow as Python was run before and after on the Rock River, 23 cases that return a result; each result after is `identical()` to the one before. The whole R suite passes (9,196, with 13 warnings and 19 skips).

| change | where | case | before | after |
| --- | --- | --- | --- | --- |
| end points read from each feature's own coordinates, not from a table of every coordinate | `get_node()` | `get_node` | 0.238 s | 0.064 |
| the running sum per aggregate flowpath with `stats::ave()`, not a grouped `mutate` | `aggregate_flowpath_axis()` | `get_confluences` | 0.431 | 0.111 |
| the first row per id with `duplicated()`, not a grouped `filter` | `get_hyg()` | `sort_network` | 0.400 | 0.316 |
| | | `add_topo_sort` | 0.379 | 0.314 |
| the least `topo_sort` per level path with `stats::ave()`, not a grouped `filter` | `add_levelpath_outlet_ids()` | `add_levelpaths` | 0.627 | 0.499 |
| the row-order `sort()` moved from every window to the rows kept | `attribute_topology()` | `make_attribute_topology` | 0.618 | 0.512 |

Times are the median of three calls, with other work on the machine; cases this pass did not touch moved by up to 0.13 s between the two runs (`accumulate_downstream` 0.262 to 0.391), so the last three rows are within that spread and the profile, not the timing, is the evidence for them.

Looked at and left alone:

- `add_pfafstetter` (1.3 s): `get_pfaf_9()` calls itself once per basin and runs several dplyr verbs in each call. No single line to change.
- `add_return_divergence` (0.9 s): 63% in `navigate_network_dfs_internal()`, called per divergence.
- `add_divergence` (0.6 s): a dplyr `filter` inside a loop in `winnow_upstream()`; a rewrite of the loop, not a line.
- `add_streamorder`, `add_pathlength`, `accumulate_downstream`, `get_bridge_flowlines`, `subset_network`: time is spread over `sort_network_impl()`, `make_index_ids_impl()` and `find_bridges()`, the R loops that do the work.
- `add_measures` (0.9 s): half is `measures_line_length()`, which reads every coordinate through `sf::st_coordinates()`.
- `st_compatibalize` (0.1 s): 89% is sf reading CRS parameters.

### Bottlenecks: loop rewrites — plan, 2026-12-15

Maintainer, 2026-12-15: rewriting loops is in scope where the refactor is low risk. Order: `add_divergence` (`winnow_upstream()`), `add_pfafstetter` (`get_pfaf_9()`), then the shared loops `sort_network_impl()`, `make_index_ids_impl()` and `find_bridges()`. Low risk here means the same values computed in the same order with base R indexing in place of a dplyr verb inside the loop; anything that needs a different algorithm is described and left. Checks as in the last pass: the 23 Rock River results `identical()` before and after, the whole R suite, one commit per function.

### Bottlenecks: loop rewrites — done, 2026-12-16

Assisted-by `Claude (claude-fable-5-2)`.

The 23 Rock River results are `identical()` to those saved before the `get_node` pass, and the whole R suite passes (9,196, 13 warnings, 19 skips) with all of these in.

| function | change | before | after |
| --- | --- | --- | --- |
| `add_divergence` | base indexing in place of five dplyr `filter` calls in `winnow_upstream()`, run once per split node | 0.64 s | 0.34 |
| `get_bridge_flowlines` | `find_bridges()` keeps its stack in two integer vectors and a count, in place of two fastmap stack objects | 0.31 | 0.18 |
| `add_pfafstetter` | in `get_pfaf_9()`, which calls itself once per basin: `order()` and `match()` in place of `arrange` and `left_join`, a direct table build in place of `tidyr::unnest()` | 3.1 | 1.18 |
| `add_measures` | `measures_line_length()` adds up each feature's segments from its own coordinates | 2.5 | 2.1 |

The first two rows were timed on the machine as it was for the earlier passes. The last two were timed later with the machine busier, old and new versions alternated twice, nine calls each; the medians are comparable within a row and not with the other tables (`add_pfafstetter` measured 1.39 s before the load rose).

fastmap had no other use and is out of Imports, NAMESPACE and the roxygen import.

Left alone:

- `sort_network_impl()` and `make_index_ids_impl()`: 0.11 s and 0.06 s alone on the Rock River, which is Python's time for the whole call. The step before this one named them as the cost of `sort_network`, `add_topo_sort`, `add_streamorder`, `add_pathlength`, `accumulate_downstream` and `subset_network`; that was wrong. The time in those functions is in what surrounds the loop: converting `hy_node` to `hy_topo`, the cycle check, and joining geometry back.
- `add_return_divergence`: one walk toward the outlet per split, inside `navigate_network_dfs_internal()`, whose loop carries several documented special cases. Python takes 0.2 s for the same work.

The timing record in `results/` was not rerun: the machine is under other load and the record's numbers would not compare with the earlier ones.

### Step 3b — plan, 2026-12-16

The nine functions that read points, waterbodies or catchments: `index_points_to_lines`, `disambiguate_indexes`, `get_hydro_location`, `get_partial_length`, `index_points_to_waterbodies`, `add_hydro_location_distance`, `index_hydro_location_distance`, `get_subpath`, `dissolve_polygons`.

`build_extras.R <network>` runs for `new_hope` and `rock_river` and writes `data/extras/<network>/`, not committed:

1. Fetched, each kept as it came so a rerun does not download again: the NWIS sites upstream of the outlet from the NLDI, the NHDPlusV2 waterbodies in the network's bounding box, and the catchment of every flowline in pieces of 100.
2. Derived with hydroloom in R, by the recipes of the New Hope conformance fixtures (`inst/extdata/conformance/fixtures/make/`), as the input files of the cases: the network as lines with reach measures in EPSG:5070, the sites as points, their indexes with one and with five matches, the flowline and site names and drainage areas, the confluences, a position at the middle of every flowline, the two ends of a set of subpaths, and the catchments with a HUC8 and a level path column.

`extra_cases.json` gains a case per function reading those files, and `timing.py` copies a network's extras beside its fixtures. Checked by the record: each of the nine has a case on both networks, compared between the languages where the manifest compares it.

### Step 3b — done, 2026-12-16

Assisted-by `Claude (claude-fable-5-2)`.

`fetch_extras.R` downloads and `build_extras.R` builds the case inputs (the plan above named one script; the download is its own so a build does not need the services). What was fetched and built is in `extras_new_hope.json` and `extras_rock_river.json`:

| | New Hope | Rock River |
| --- | --- | --- |
| NWIS sites upstream of the outlet (NLDI) | 33 | 663 |
| sites indexed within the default search radius | 33 | 583 |
| waterbodies in the bounding box | 94 | 901 |
| catchments | 695 | 10,907 |
| confluences | 172 | 9,033 |
| catchment groups by HUC8, by level path | 1, 209 | 7, 4,326 |

`extra_cases.json` has twelve more cases, so `timing.py` now runs 93 cases over 46 functions on each network. The one public function with no case is `name_definitions`, a constant in R. New Hope: 81 equal, 12 not compared. Rock River: 78 equal, 2 differ, 1 error, 12 not compared.

Rock River medians of five calls for the nine functions, seconds, the machine under other load:

| function | R | Python | rows |
| --- | --- | --- | --- |
| `index_points_to_lines` | 0.22 | 0.12 | 583 |
| `disambiguate_indexes` | 0.05 | 0.09 | 583 |
| `get_hydro_location` | 0.10 | 0.06 | 583 |
| `get_partial_length` | 0.11 | 0.03 | 583 |
| `index_points_to_waterbodies` | 0.25 | 0.02 | 663 |
| `add_hydro_location_distance` | 0.12 | 0.10 | 583 and 11,012 |
| `index_hydro_location_distance` | 0.17 | 0.11 | 11,012 |
| `get_subpath` | 3.78 | 0.75 | 11,012 |
| `dissolve_polygons` by HUC8 | 3.04 | 2.87 | 7 |
| `dissolve_polygons` by level path | 6.63 | 1.94 | 4,326 |

What the comparison covers: `dissolve_polygons` is compared on its attribute table and row order only, since the plan the harness builds does not carry the manifest's area comparison of geometry; `disambiguate_indexes` and `add_hydro_location_distance` are compared by stored value, since identifiers pass through them as the file holds them.

Two findings on the Rock River from `index_points_to_lines` with `max_matches = 5`:

1. **An R defect, fixed.** Points 413 and 466 sit where one candidate flowline ends and another starts. The boundary rule (step 6, G-9) puts the lower flowline first; R left the pair in identifier order. The kernel's fraction for the projection onto the upper flowline's last vertex was 1.0000000000000002, so the rule's test for a fraction of exactly 1 missed it. `R/kernel-geom.R` now takes the running length through the winning segment where the projection is its end, as the Python kernel does, and caps the fraction at 1. NEWS under "Changes to behavior", ROADMAP §4 row (D-16). R tests `index` (73 pass, 8 skips) and `conformance` (6,825) pass.
2. **A documented difference, seen for the first time.** The case still differs in one of 887 rows: point 521 on COMID 19286769, `REACHCODE_measure` 41.4699 in R and 41.47 in Python. The value is `ToMeas` 41.46995, stored as 41.469949999999997. The description (step 7) says R `round(x, 4)` and numpy `np.round(x, 4)` can differ in the last kept digit there "and no case has such a value". This one does. Not changed.

The other two non-equal cases are those of step 2.

On the Rock River the aggregate flowpath is the reach code, which the file has in place of New Hope's mainstem; `get_confluences` warns that it places no confluence for some tributaries whose receiving reach cannot be told, and 9,033 confluences come back.

### Step 4 — the article, 2026-12-16

Assisted-by `Claude (claude-fable-5-2)`.

Maintainer, 2026-12-16: "make an article". `vignettes/articles/scale_benchmark.Rmd`, "R and Python on a river basin: results and timing", listed in `_pkgdown.yml` after `api_shape`. A draft for maintainer review, written in one pass with no outline pass.

Every number in its tables, its figure and its three computed sentences is read at build time from `results/timing_new_hope.json`, `results/timing_rock_river.json`, `dataset.json`, `extras_new_hope.json` and `extras_rock_river.json`, so a rerun of `timing.py` and a rebuild update the page. The numbers typed into the prose are the before and after times in "What the study changed in R", from this log, the 14.8 ratio of flowline counts, and the reach measure of the rounding case.

The figure is one row per function, R and Python medians on a log axis, drawn with base graphics; the two colors pass the palette check for color-vision deficiency and the two series also differ in marker shape. The table under it holds the same values.

Both records were run again for the article at commit `be0b38a` with all the R changes in: Rock River 78 equal, 2 differ, 1 error, 12 not compared; R 25.3 s and Python 9.6 s over the 92 cases timed in both, the machine still under other load.

Checked: `pkgdown::build_article("articles/scale_benchmark")` with chunks run, and `pkgdown::check_pkgdown()` passes. Not checked: the GitHub deploy job, which has not run since M7 began; the article reads `benchmarks/rock_river/` by a relative path from `vignettes/articles/`, as the overview's map reads `inst/extdata/`.

New from the growth column: `get_subpath` in R takes 39 times as long on the Rock River as on New Hope for 14.8 times the flowlines (3.19 s against 0.08 s); Python's ratio is 18. Not profiled.
