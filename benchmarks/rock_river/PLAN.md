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
3. **Timing.** Each function several times in each language on the Rock River
   and on New Hope: median wall time, peak memory in Python, and the ratio
   between the two networks.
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
