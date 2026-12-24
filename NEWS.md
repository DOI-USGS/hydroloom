hydroloom 1.4.1
==========

- `add_streamlevel()` and `sort_network()` no longer run out of memory where
  many level paths or flowlines drain to one (#113). Results are unchanged.

hydroloom 1.4.0
==========

While implementing a new python version of hydroloom, every exported R function 
was reviewed. Changes that alter behavior and may impact compatibility with 
existing hydroloom dependencies are listed below. 
Speed improvements, reworded messages, and inputs that
now run where they raised internal errors are not included.

Changes to existing functions are all improvement or refinement and in all cases 
make hydroloom more consistent and faithful to the intention of cited algorithms. 

One contribution, `clean_coverage()` with `coverage_log()` and `coverage_gaps()`, 
was added to both the R and Python packages to test and show how a contribution 
is made to both. It is listed under "New functions" below.

## Return values and types

Identifiers and computed attributes come back in fixed types (`integer` or
`character` identifiers, `integer` attributes, `logical` flags). Funnctions
that add an attribute replace a source column of the same name.
Several functions return different columns, or one row where they returned
many.

<details>
<summary>14 changes</summary>

- `hy_capabilities()` returns a data.frame (`function`, `available`, `via`)
  instead of a named logical vector.
- `hy()` coerces identifier columns to `integer` when every value fits,
  otherwise `character`, and 0/1 flag columns to `logical`. `add_toids()`
  returns `toid` in the type of `id`.
- Computed attributes are `integer` rather than `double`: `topo_sort`,
  `levelpath`, `stream_order`, `stream_calculator`, `stream_level`, and
  `divergence`. `return_divergence` is `logical`.
- A function that adds an attribute replaces a source column of the same
  hydroloom name (such as NHDPlus `Hydroseq`, `StreamOrde`, `StreamLeve`,
  `FromMeas`), where it kept both, added `.x`/`.y` suffixes, or stopped.
- `check_hy_graph()` reports cycles of any length with `component` and
  `reciprocal` columns; `toid_check`, the `row` column, and `loop_check` are
  gone. Where an `id` and `toid` pair repeats it returns those pairs.
- `accumulate_downstream()` always returns a double vector.
- `index_points_to_waterbodies()` returns the columns `near_wbid`,
  `near_wb_dist`, `in_wbid`, and `wb_outlet_id` for every waterbody source,
  where `COMID` waterbodies gave `near_wb_COMID`, `in_wb_COMID`, and
  `outlet_fline_COMID`. It returns a data.frame, one row per point.
- `disambiguate_indexes()` returns at most one row per point, where it
  returned every tied candidate.
- `navigate_connected_paths()` returns flowline identifiers in `path`, where
  it returned positions in an internal index, and no row for outlets on
  separate trees.
- `navigate_hydro_network()` returns each identifier once, in input row
  order.
- `get_subpath()` lists the pieces of a subpath from the `from` position to
  the `to` position, where it listed them from downstream to upstream.
- `check_valid()` returns one feature per input feature, empty where the
  repair leaves nothing of the feature's dimension, where it dropped rows.
- `dissolve_polygons()` keeps the input's geometry column name and the type
  of the `group_id` column.
- `hydroloom_names()` lowercases aliases, so `outletID` is `outletid`, and
  `clear = TRUE` resets to the package aliases rather than removing all of
  them.

</details>

## Units and coordinate reference systems

Distance arguments are read in meters, or km for navigation, and distances
are returned in meters, whatever the units of the projection. Geographic
coordinates and a missing coordinate reference system now warn; a later
release will stop.

<details>
<summary>5 changes</summary>

- `index_points_to_lines()` and `index_points_to_waterbodies()` take
  `search_radius` in meters, a bare number included, and return `offset` and
  `near_wb_dist` in meters, whatever the units of the projection.
- `make_attribute_topology()` takes `min_distance` in meters, and
  `dissolve_polygons()` takes `gap_tolerance` in meters and `max_hole_area`
  in square meters.
- `navigate_hydro_network()` takes `distance` in km; a bare number warns.
- Geographic coordinates, or no coordinate reference system, now warn in the
  indexing, measure, and topology functions and are read as before. A later
  release will stop.
- `dissolve_polygons()` warns when `work_crs` is not given. A later release
  will require it.

</details>

## Results that change

Ties are broken by identifier, not input row order, so `topo_sort`,
`levelpath`, and Pfafstetter codes change slightly on most networks. Indexing measures
to the line, not its nearest vertex, and stream order, stream level,
divergence, and Pfafstetter results change where they disagreed with NHDPlus
or were wrong.

<details>
<summary>19 changes</summary>

- Ties are broken by identifier compared as text, not by input row order.
  `topo_sort`, `levelpath`, Pfafstetter codes, and the paths from
  `navigate_network_dfs()` change on most networks with a confluence, a
  divergence, or more than one outlet.
- `index_points_to_lines()` places a point at its projection onto the
  nearest flowline, in place of the nearest vertex, so measures and offsets
  change. `precision` now affects only the search for candidates.
- `index_points_to_waterbodies()` measures to the nearest point of the
  shoreline, in place of the nearest vertex.
- `disambiguate_indexes()` by name normalizes names and expands common
  abbreviations before scoring, and keeps the nearest candidate that matches.
- `add_streamorder()` on a node table reads every downstream connection, so
  a minor path keeps the order of the flowline above it, as NHDPlus
  `StreamOrde` does. It made every minor path a headwater of order 1.
- `add_streamlevel()` gives level 1 to a level path that ends at the edge of
  the table, where it returned no level and made each tributary a terminal.
- `add_divergence()` picks the main path by the rules of the NHDPlusV2 User
  Guide and no longer writes `divergence_checks.txt`.
- `add_return_divergence()` marks every return of a split, where it marked
  the most upstream one.
- `add_pfafstetter()` gives every flowline a code at every level and codes
  each terminal basin on its own. Some existing codes change where a larger
  basin had taken a tributary slot.
- `add_pathlength()` gives 0, not `NA`, to a flowline whose `toid` is not in
  the network.
- `add_measures()` measures each flowline from its own line, so measures
  change near splits.
- `navigate_hydro_network()` with `UM` or `UT` and a distance measures from
  the start's downstream end, and `DD` follows every flowline that leaves
  its level path.
- `subset_network()` with more than one outlet returns every flowline that
  any one outlet keeps alone.
- `fix_flowdir()` no longer reverses every headwater flowline.
- `rescale_measures()` never returns a value outside 0 to 100.
- `get_partial_length()` puts a position at the shared end of two flowlines
  on the lower one.
- `get_bridge_flowlines()` on an `sf` network no longer misses bridges.
- `is_dendritic()` aligns names first, and reads two flowlines leaving one
  `fromnode` as a divergence.
- A text `divergence` of "none", "main", or "minor" is read as 0, 1, or 2.

</details>

## Calls that now stop

Input that used to give a warning, missing values, or a partial result now
stops with a message that says what is wrong and how to fix it: a cycle, a
missing value in a column a function reads, or an identifier or flag `hy()`
cannot read.

<details>
<summary>8 changes</summary>

- Sorting and indexing functions stop on a cycle, where they warned and
  dropped rows.
- `hy()` stops on a repeated `id` and `toid` pair, a missing `id`, a
  fractional or infinite identifier, and a flag column
  (`terminal_flag`, `start_flag`, `upmain`, `downmain`) with a missing value
  or a value other than 0, 1, `TRUE`, or `FALSE`.
- `add_toids()` stops when `divergence` is missing or a split has no main
  path or more than one.
- A missing value in a column a function reads stops it, where it returned
  missing or partial results: `var` in `accumulate_downstream()`, the weight
  in `add_levelpaths()`, `length_km` in `add_pathlength()` and the
  mainstem distance functions, and `topo_sort`, `levelpath`, or
  `total_da_sqkm` in `add_pfafstetter()`.
- `add_measures()` stops where the flowlines of an `aggregate_id` are not
  one unbroken line.
- `navigate_hydro_network()` stops on a start that is not in the network,
  and `sort_network()` and `add_topo_sort()` on an unknown `outlets` value.
- `hydroloom_names()` stops on a value that is not a hydroloom name.
- Errors raised when a network is not the representation a function needs
  carry the condition class `hydroloom_representation_error`. Most messages
  are reworded, so code that matches on message text needs updating.

</details>

## New functions

- `clean_coverage()` turns polygons that overlap and leave small gaps into a
  coverage where each location belongs to one feature, and records each choice
  of owner in a log. `coverage_log()` and `coverage_gaps()` read the log and
  the gaps it left unfilled from the result. Areas are in square meters whatever
  the unit of the coordinate reference system.

hydroloom 1.3.0
==========

Distances from confluences and subpaths along identified mainstems. Four
new functions place and recover positions relative to the confluences of
identified mainstems (`aggregate_id` as a mainstem URI), working kilometer
values along each aggregate flowpath axis, built from flowline lengths
rather than coordinates. A mainstem is one kind of aggregate flowpath (the
flowlines that share an `aggregate_id` and link end to end), so any
`aggregate_id` whose flowlines form one unbranched path works the same way.

- `get_confluences()` returns each confluence of two identified mainstems as
  a hydro location on the receiving mainstem just below the tributary.
- `add_hydro_location_distance()` records the signed distance along a mainstem
  from the nearest hydro location; negative toward the outlet, positive toward
  the head.
- `index_hydro_location_distance()` is the inverse, mapping a distance from a
  hydro location back to a flowline `id` and `id_measure`.
- `get_subpath()` returns the subpath between two positions on one aggregate
  flowpath (such as an identified mainstem) as ordered flowline pieces, with
  piece geometry cut by `lwgeom::st_linesubstring()` when the input is `sf`
  and `lwgeom` is installed.
- `index_points_to_lines()` returns `id_measure` on every call and accepts
  `aggregate_ids` to constrain a point to one mainstem's flowlines.
- `hy_capabilities()` reports the four new functions. A new website article,
  "Distances from confluences along mainstems", walks a worked example.
- The "Indexing points to a network" website article moves over from
  hydrogeofetch and is rewritten around hydroloom's indexing functions.

hydroloom 1.2.2
==========

Correctness fix on `make_node_topology()` for dendritic networks. Outlet
`tonode`s were seeded from `max(non-outlet tonode) + 1`. When the highest
`fromnode`s belonged to outlets (whose `tonode` is NA and excluded from that
max), the seed fell inside the `fromnode` range and a terminal flowline's
`tonode` collided with another feature's `fromnode`, fabricating a connection
that `add_toids()` would then rediscover. Outlet `tonode`s are now seeded above
every assigned node (`max(c(fromnode, tonode))`), so terminals keep independent
pendant nodes. Observed on the Alaska reference network (2 of 2,122 outlets).

Performance fix on `accumulate_downstream()`. No user-facing behavior change; output is identical.

Correctness fix on `add_pathlength()` for networks with character ids. The
terminal test was `toid != 0`, which recognizes only the numeric outlet
sentinel. With character ids the sentinel is `""`, the comparison is made as
strings and is `TRUE`, so terminals took the accumulating branch, indexed with
`NA`, and the `NA` propagated up every path above them — the whole
`pathlength_km` column came back `NA`. Now uses `get_outlet_value()`, as
`add_streamorder()` and `add_levelpaths()` do. Networks with numeric ids are
unaffected.

`nhdplusTools` has been renamed `hydrogeofetch`. Examples, tests, and articles that pull sample data now suggest and source from `hydrogeofetch`, and package URLs point at the new repository.

hydroloom 1.2.1
==========

Maintenance release completing the USGS official software release
review (#72). No package code changed.

- Cleaned up vignette messages noted in review (#96).
- Web service walkthroughs are now website-only articles at
  https://doi-usgs.github.io/hydroloom/; `hydroloom.Rmd` is the only
  installed vignette.
- Citation updated to the software release DOI,
  https://doi.org/10.5066/P16RS3UZ.

hydroloom 1.2.0
==========

This release introduces an S3 class hierarchy (`hy_topo`,
`hy_leveled`, `hy_node`, `hy_flownetwork`) that lets hydroloom
validate input at dispatch time and emit guided error messages.
Existing code that passes `data.frame` or `hy` objects keeps
working -- the new classes are assigned automatically by `hy()`
and by producer functions. See `?hy_topo`, `?hy_leveled`,
`?hy_node`, and `?hy_flownetwork` for representation patterns,
required columns, and conversion paths;
the non-dendritic networks and network navigation articles at
https://doi-usgs.github.io/hydroloom/ provide end-to-end walkthroughs. Package developers should note
that returned objects now carry subclass attributes which are
stripped by standard dplyr operations.

- Outlet detection is explicit (#85): a row is an outlet when its
  `toid` is not in `id`. Canonical reserved values (`0` / `""`),
  `NA`, implicit absence, foreign reserved values, and
  unique-per-outlet ids are all accepted. Calls that previously
  errored on `NA` or orphan `toid` now succeed; warnings are
  narrower (`check_hy_outlets()` only on type mismatch,
  `sort_network()` only on zero outlets).
- S3 class hierarchy (#73). Producer functions stamp output
  classes (`add_toids()`, `sort_network()`, `add_levelpaths()`,
  `make_node_topology()`, `to_flownetwork()`); dispatch is on
  subclass with guided errors for wrong input. `hy_flownetwork`
  is a separate junction table -- it does not inherit from `hy`.
- New exported helpers: `hy_network_type()`, `is_dendritic()`,
  `hy_capabilities()`. Print methods for `hy_topo`, `hy_node`,
  `hy_flownetwork`.
- `hy()` gains `add_topo` to auto-build `toid` from
  `fromnode`/`tonode`.
- `add_toids(return_dendritic = FALSE)` is deprecated; use
  `to_flownetwork()`.
- `add_levelpaths()` is faster (data.table conversion).
- New `check_valid()` for sf/sfc geometry repair, including
  `GEOMETRYCOLLECTION` artifacts from `sf::st_make_valid()`. See
  `?check_valid`.
- New `dissolve_polygons()` for unioning catchment or HUC-style
  polygon coverages, with optional grouping and interior-hole
  fill. Uses `geos` (added to Suggests) for accelerated unions
  when installed. See `?dissolve_polygons`.
- Fix `get_bridge_flowlines()` on networks with independent
  terminals -- `make_nondendritic_topology()` had collapsed all
  rows carrying the reserved outlet value into one synthetic
  node, misclassifying bridges and exhausting memory on
  continental networks.
- Fix `make_to_dt()` dendritic branch on tibble input.
- Welcome new contributor Andrew Psoras.
- **Deprecation notice:** A future release will require that
  `hy_topo` objects have unique `id` values (one row per
  catchment). Non-dendritic connectivity with duplicated ids in a
  toid-based edge list will need to be represented as
  `hy_flownetwork` (via `to_flownetwork()`). Developers passing
  non-dendritic toid tables through hydroloom functions should
  migrate to `to_flownetwork()` or `make_node_topology()`.

hydroloom 1.1.3
==========

Update test tolerances for failing Fedora CRAN tests

hydroloom 1.1.2
==========

Hydroloom 1.1.2 introduces new functionality in `accumulate_downstream()`, reworks the `make_index_ids()`, 
and deprecates `make_fromids()` and `format_index_ids()` for clarity of package function. Deprecated functions
will be removed in the next major version release.

- `subset_network()` has been added to support subsetting networks to include all diversions that emanate from the basin. -- #60
- `accumulate_downstream()` now supports "total upstream" and "divergence routed" accumulation. -- #17
- `make_index_ids()` has been rewritten. It now uses four modes ("to", "from", and "both"). 
- `make_fromids()` is deprecated in favor of `make_index_ids()` with mode = "from".
- `format_index_ids()` is deprecated. The *_list element of `make_index_ids()` can be unnested instead.

hydroloom 1.1.1
==========

- fix bug with sort_network when duplicate entries are in the extended attributes -- #52
- add specific id search to index_points_to_lines for #24
- error handling #49

hydroloom 1.1.0
==========

- Add new vignette for network navigation `vignette("network_navigation")`
- Add support for upmain and downmain navigation in `navigate_network_dfs()`
- Add support for upmain and downmain in `make_index_ids()` and `make_fromids()`.
- Add function to create a "flownetwork" representation of the network with a `to_flownetwork` function.
- Improved handling / fix bugs with edge cases in `add_toids()`
- Improved error conditions when missing suggested packages.
- `navigate_hydro_network()` will now navigate from a diverted path to a main path where it previously only followed traditional tributaries..

hydroloom 1.0.1 and 1.0.2
==========

- Add checks if nhdplusTools is available.

hydroloom 1.0.0
==========

- Initialized new project
- Create basic `hy` s3 object handling `hy()`
- Ensure tibble is used throughout
- Support generic depth first search navigation `navigate_network_dfs()`
- Complete migration of nhdplusTools functions to hydroloom. #1
- Support sorting non-dendritic network in `sort_network()`
- Implemented non-dendritic network support in `add_toids()`
- Implemented complete stream order / stream calculator attribute `add_streamorder()` and `add_streamcalculator()` https://github.com/DOI-USGS/hydrogeofetch/issues/188
- Support for both numeric and character identifiers #2
- Support for NHDPlus and NHD 24k naming schemes #5 `hydroloom_names()`
- Support for linear indexing for lines that do not have measure attributes #6 `index_points_to_lines()`
- Implemented creation of an attribute topology from a geometric network `make_attribute_topology()`
- Added vignette showing how to work with the NHD flow table. https://github.com/DOI-USGS/hydrogeofetch/issues/340 `vignette("flow-table")`
- Implement method to add divergence attribute to a non-dendritic network. `add_divergence()`
- Implement basic graph and sophisticate loop detection algorithm #7 and #9. `check_hy_graph()`
