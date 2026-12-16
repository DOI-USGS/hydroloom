hydroloom (development version)
==========

Changes that do not alter output:

- `add_pfafstetter()` is about twice as fast, and `add_measures()` faster
  again by about a sixth.
- `add_divergence()` and `get_bridge_flowlines()` are about twice as fast on
  11,000 flowlines, and `accumulate_downstream()` with `total = TRUE` with
  them. hydroloom no longer imports fastmap.
- `get_node()` and `get_confluences()` are about four times as fast on
  11,000 flowlines; `sort_network()`, `add_topo_sort()` and
  `add_levelpaths()` are about a fifth faster.
- `make_attribute_topology()` and `add_measures()` are about twice as fast on
  11,000 flowlines: each flowline end is compared with the flowline starts
  near it, where it was compared with every start.
- `check_valid()` is faster on geometry whose coordinate reference system
  has no EPSG code, 40 times on 11,000 flowlines: the validity test runs
  with the coordinate reference system set aside.
- `dissolve_polygons()` with `group_id` is faster where groups are small:
  the union runs once per group and the validity checks, gap closing and
  hole filling once over all groups, where each ran once per group.
- The attribute vocabulary is read from `inst/extdata/hy_vocab.json`
  instead of R code; jsonlite moves to Imports.
- Errors raised when a network is not the representation a function needs
  carry the condition class `hydroloom_representation_error`.
- The stop and warning messages of `sort_network()`, `add_topo_sort()`,
  `make_index_ids()`, `check_hy_graph()`, `add_toids()`, `add_levelpaths()`,
  `add_pathlength()`, `add_streamorder()`, `add_streamlevel()`,
  `add_divergence()`, `add_return_divergence()`, `add_pfafstetter()`,
  `accumulate_downstream()`, `navigate_network_dfs()`,
  `navigate_hydro_network()`, `to_flownetwork()`, `make_node_topology()`,
  `get_bridge_flowlines()`, `subset_network()`, `hy()`, `hy_reverse()`,
  `align_names()`, `hydroloom_names()`, `is_dendritic()`, `get_subpath()`,
  `get_confluences()`, `add_hydro_location_distance()`, and
  `index_hydro_location_distance()` are reworded to say what is wrong, which
  flowlines, and the call that fixes it; a cycle, overlapping `outlets`,
  repeated main-path flags, and repeated node pairs now list the flowlines by
  `id`.
- The stop and warning messages of `index_points_to_lines()`,
  `index_points_to_waterbodies()`, `add_measures()`, `rescale_measures()`,
  `get_hydro_location()`, `get_partial_length()`,
  `navigate_connected_paths()`, `get_node()`, `fix_flowdir()`, and
  `rename_geometry()` are reworded, and those of the functions above are
  reworded again where they gloss a term or name the call that fixes them;
  `fix_flowdir()` names the flowline it checked and the table it read.
- `add_pathlength()` on a flownetwork and `add_streamlevel()` on level paths
  that drain back into themselves stop with their own messages.
  `to_flownetwork()`, `add_streamlevel()`, and `add_pfafstetter()` given a
  table with one row per id and no `toid` or `fromnode`/`tonode` say it needs
  `toid`, where they asked for one row per id.
- `hydroloom_names()` lowercases aliases on registration, so capitalized
  aliases now match. The `outletID` alias is `outletid`. `clear = TRUE`
  resets to the package aliases rather than removing all of them.
- 3DHP `hydrosequence`, `dnhydrosequence`, and `uphydrosequence` are
  aliases of `topo_sort`, `dn_topo_sort`, and `up_topo_sort`.
- 3DHP `streamorder` and `streamcalculator` are aliases of `stream_order`
  and `stream_calculator`.
- 3DHP `streamlevel` and `dnlevelpath` are aliases of `stream_level` and
  `dn_levelpath`.
- `hy_reverse()` and `is.hy()` work on `hy()` output with repeated `id`.
- `make_index_ids()`, `sort_network()`, `add_topo_sort()`, and
  `navigate_network_dfs()` accept a network with no rows.
- `hy_capabilities()` returns a data.frame (`function`, `available`,
  `via`) instead of a named logical vector.

Changes to behavior:

- `index_points_to_lines()` with `max_matches` above 1 orders a point at the
  vertex where one candidate flowline ends and another starts with the lower
  flowline first, as documented, on every such point. The position along the
  upper flowline could come out a rounding step past its end, and the two
  rows were then left in identifier order: 2 of 663 points on an
  11,012-flowline network.
- A flag column (`terminal_flag`, `start_flag`, `upmain`, `downmain`) must hold
  0/1 or `TRUE`/`FALSE` on every row. `hy()` stops on a missing value or any
  other value, naming the column and the rows by `id`, where it warned and
  left the column as it arrived.
- Row order and neighbor order are deterministic. `sort_network()`,
  `add_topo_sort()`, `make_index_ids()`, and `navigate_network_dfs()`
  order ties by identifier compared as text instead of by input row.
  `topo_sort`, `levelpath`, Pfafstetter codes, and DFS paths change on
  most networks with a confluence, divergence, or more than one outlet.
  `navigate_network_dfs()` also ends upstream paths at headwaters.
- `hy()` coerces identifier columns to `integer` when every value fits,
  otherwise `character`, and 1/0 flag columns to `logical`. It stops on
  fractional or infinite identifiers and warns on other flag values.
  `add_toids()` returns `toid` in the type of `id`; integer outlets are `0L`.
- `check_hy_graph()` reports cycles of any length with `component` and
  `reciprocal` columns; `toid_check`, the `row` column, and `loop_check`
  are gone. Sorting and indexing functions stop on any cycle instead of
  warning and dropping rows. `divergence_check = TRUE` counts each
  flowline once, so correctly coded flownetworks pass.
- `add_topo_sort()` writes an integer `topo_sort` and replaces an existing
  one (e.g. `Hydroseq`) rather than keeping both. `sort_network()` and
  `add_topo_sort()` stop when `outlets` names an unknown `id`.
- `make_index_ids()` with `mode = "from"` reads `upmain` from each
  connection's own row.
- `add_toids()` stops when `divergence` is missing or a split has no
  main path or more than one; connects a lone `divergence = 2` outflow
  with a warning; warns when the main path is coded 0; keeps a flowline
  with missing `tonode` in place and still connects to it. Functions that
  build `toid` through `add_toids()` change the same way.
- `align_names()` keeps `permanent_identifier` beside `id` instead of
  stopping, so a second call on its own output returns it unchanged.
- `hydroloom_names()` stops when a value is not a hydroloom name or an
  alias is a different hydroloom name; nothing is registered.
- `align_names()` uses a registered alias over another name's built-in
  alias: after `hydroloom_names(c(comid = "toid"))`, `COMID` becomes `toid`.
- `hy_capabilities()` no longer offers `make_node_topology()` as the
  route to `add_toids()` for a table that has `toid`.
- `sort_network()` and `add_topo_sort()` no longer stop with "runaway
  while loop" when `outlets` names a flowline upstream of another and
  divergences that rejoin lie above it.
- `check_hy_graph()` returns a table of the `id` and `toid` pairs that
  appear on more than one row, one row per pair, where it returned `TRUE`
  or listed the repeated rows as cycle rows. It looks for repeated pairs
  before cycles and lists cycles only when no pair repeats.
- `hy()` stops when an `id` and `toid` pair appears on more than one row,
  naming the flowlines by `id`, where it returned the rows as a
  flownetwork, and stops on a missing `id` value, naming the rows by
  position, where it kept the value. Every function that calls `hy()`
  stops the same way. `is_dendritic()` stops on a repeated pair rather
  than reading it as a divergence.
- `is_dendritic()` aligns names first, as `hy()` does, so a table in
  source names (`COMID`, `ToCOMID`, `Divergence`) is read under
  hydroloom names, where it read only columns already in those names. It stops on a
  missing `id` value, naming the rows by position, as `hy()` does. A
  table with `fromnode` and `tonode` and no `divergence` column is
  not dendritic when two flowlines leave one `fromnode`, where it was
  `TRUE`; a missing `fromnode` is not a node. Like the repeated-`id`
  test, this test is skipped when `validate_data = FALSE`.
- `is_dendritic()` reads two flowlines leaving one `fromnode` as a
  divergence whenever no `divergence` value is 2, so such a split beside a
  `divergence` column that is all missing, or holds only 0 and 1, is not
  dendritic, where it was `TRUE`. It now stops, as `hy()` does, on an
  identifier with a fractional part or an infinite value and on a flag
  value other than 0 or 1. It also stops on a table with no `id` column,
  where `hy()` warns.
- `to_flownetwork()` takes its error and warning text from the shared
  remedies catalog and names the flowlines by `id` where a flowline has two
  main downstream paths or receives two main rivers, where it stopped with
  "duplicated down mains?" or "duplicated up mains?". It accepts an `id`,
  `toid` table that keeps every downstream connection, with `divergence` and
  `levelpath`, again; it recursed without end on one. In such a table a
  connection leaving the network is the main path only when no connection
  of the same flowline inside it is and no other connection of that
  flowline leaves it. It stops when a flowline's rows disagree in
  `divergence` or `levelpath`, and when `levelpath` is missing where a
  connection is read, where `upmain` came back missing. It stops, naming
  the flowlines, when `divergence` is missing on a flowline a connection
  drains to, where it read that connection as the main path. A table with
  `toid` and `levelpath` but no `divergence` gets the divergence error
  rather than the advice to add levelpaths.
- `hy_capabilities()` reports `to_flownetwork()` available on a node or
  `toid` table that carries `divergence` and `levelpath`, such as
  `new_hope` after `hy()`, where it reported the function unavailable on
  input the function accepts.
- `make_node_topology()` takes its error text from the shared remedies
  catalog. A node table, or a `toid` table that already has `fromnode` or
  `tonode`, stops saying so, where a node table got advice to add `toid`.
  It returns zero rows for a network with none, and accepts
  `add_div = FALSE` and `add_div = TRUE` with `add = FALSE`, where each
  stopped. With `add_div = TRUE` nodes are numbered in identifier order
  compared as text rather than input row order, so the numbers no longer
  change when rows are reordered; `upmain` and `downmain` are dropped with
  `toid`. It stops, naming the flowlines, where no node table can hold
  the connections given: where the flowlines draining to one flowline
  drain to different sets of flowlines, where it returned that flowline
  twice, and where an `add_div` table would cut a `toid` connection or add
  one, where it dropped or added it. It stops where a flowline's rows
  disagree in another column, where it returned the flowline twice. The
  `divergence` it adds is `integer` rather than `double`. An `add_div` row
  that `toid` already holds is read as the main connection it is, where it
  coded the main path below a divergence 2.
- `get_bridge_flowlines()` builds its node table from `id` and `toid`
  alone. On an `sf` network the geometry reached that table and repeated
  flowlines in it, so flowlines of a dendritic network, every one of which
  is a bridge, were reported as not bridges. On a flownetwork whose
  flowlines draining to one flowline drain to different sets of flowlines
  it stops, naming them and saying how to give them one junction, with its
  text from the shared remedies catalog. `accumulate_downstream(total =
  TRUE)`, which calls it, gives the same values as before: it walks
  upstream through every flowline not reported as a bridge, so a missed
  bridge only made that walk longer.
- `hy_capabilities()` reports `make_node_topology()` available on a
  flownetwork and as the route to `add_divergence()`,
  `add_return_divergence()`, and `subset_network()` from one, and no
  longer offers `add_toids()` as its route from a node table, whose
  result it stops on.
- `hy_capabilities()` reports `get_bridge_flowlines()`: available on a
  `toid` table or a flownetwork, with `to_flownetwork()` as the route from
  a node table.
- `subset_network()` runs on a node table without `divergence`, where it
  stopped with advice to call `add_toids()`; `divergence` was never read.
  On a flownetwork it stopped with "evaluation nested too deeply"; one
  that carries `fromnode` and `tonode` now runs on its own `toid`, as a
  `toid` table carrying them does, and one without them stops. With more
  than one outlet, the subset is now every flowline that any one outlet
  keeps alone: a flowline below an outlet could be taken for a missed
  diversion, bringing in the basin of the river it drains to, and a
  missed diversion starting where an outlet upstream of another ends was
  left out. A flowline with no `fromnode` was taken to start where a
  flowline with no `tonode` ends; it no longer is, as in `add_toids()`.
  An outlet that is not an `id` stops naming it, and the representation
  stop takes its text from the shared remedies catalog. The `only_up`
  message counts flowlines, not rows.
- `add_levelpaths()` breaks a tie on name and weight at a confluence by
  identifier compared as text, so `10` continues the river over `9`. It
  took the first row, which followed the input row order where the input
  supplied `topo_sort` (NHDPlus `Hydroseq`). It stops on a missing value in
  the weight column, naming the flowlines by `id`, where it ranked the
  missing value last. An empty name `""` is no name, as a missing name,
  `" "`, and `-1` were, so two unnamed flowlines no longer continue each
  other by name. `levelpath` is an identifier column, `integer`, or
  `character` beyond 32 bits, where it took the type of `topo_sort`;
  `levelpath_outlet_id` on zero rows takes the type of `id`. On a
  flownetwork, a flowline whose only connection leads to a minor path
  keeps it, with a warning, where the flowline was dropped; a flowline
  with no main connection, or more than one, stops. The stop for a
  flownetwork without `divergence` takes its text from the shared remedies
  catalog.
- `hy_capabilities()` reports `add_levelpaths()` available on a
  flownetwork, which it runs.
- `add_pathlength()` gives a path length of 0 to a flowline whose `toid`
  is not an `id` in the network, whatever the `toid` value, where it
  returned `NA` for that flowline and every flowline upstream of it unless
  the `toid` was `0` or `""`. It converts a node table with `add_toids()`,
  where it stopped with advice to call `add_toids()`. On a flownetwork it
  stops with the representation guidance, where it stopped with
  "evaluation nested too deeply". It stops on a missing `length_km` value,
  naming the flowlines by `id`, where it returned a missing path length for
  every flowline upstream of it.
- `hy_capabilities()` reports `add_pathlength()` available only on a
  network with `length_km`, which it reads.
- `add_streamorder()` reads a node table, and any table that carries
  `fromnode` and `tonode`, with every downstream connection. A minor path
  keeps the order of the flowline above it and does not raise the order
  where it rejoins, as NHDPlus `StreamOrde` does. It converted a node table
  with `add_toids()`, which made every minor path a headwater of order 1; on
  `new_hope` 171 of 746 orders differed from `StreamOrde`, and now none do.
  It no longer prints the conversion message.
- `add_streamorder()` overwrites a source `stream_order` and
  `stream_calculator` in the input (NHDPlus `StreamOrde`, `StreamCalc`)
  with the values computed from the table given. It stopped on
  `stream_order` and gave `stream_calculator` a `.x`/`.y` suffix. Both
  columns are `integer` rather than `double`.
- `add_streamorder()` stops on a network that keeps every downstream
  connection and has no `divergence` column, where a returning minor path
  raised the order. It stops on a missing `divergence` on a flowline that
  leaves a split, naming the flowlines by `id`, where it read the value as
  not a minor path. It stops on a flowline whose rows disagree in
  `divergence`, on a `divergence` value other than 0, 1, or 2, and on a
  split with no main path or more than one. Error text comes from the
  shared remedies catalog.
- `add_streamorder()` raises the order where two or more main-path
  flowlines of the top order meet beside a minor path, as NHDPlus
  `StreamOrde` does. A minor path (stream calculator 0) at the junction
  blocked the increment, so the flowline below kept the top order.
  `new_hope` orders are unchanged.
- `hy_capabilities()` reports `add_streamorder()` available on a node table
  and a flownetwork, which it runs.
- `add_streamlevel()` gives stream level 1 to a level path whose
  `dn_levelpath` names only itself, as where a table ends partway along a
  level path. It returned no stream level on that level path and made each
  of its tributaries a terminal; on `new_hope` 75 values were missing and
  every other was 1 less than now.
- `add_streamlevel()` runs on the output of `add_levelpaths()`: with no
  `dn_levelpath`, it takes the level path of each flowline's `toid`, and it
  converts a node table that carries `levelpath` alone with `add_toids()`.
  It stopped on both. It runs on a flownetwork that carries `dn_levelpath`,
  or `downmain`, from whose `toid` it takes `dn_levelpath`, where it
  recursed until "evaluation nested too deeply".
- `add_streamlevel()` overwrites a source `stream_level` (NHDPlus
  `StreamLeve`) with the value computed from the table given, where it gave
  the column a `.x`/`.y` suffix. The column is `integer` rather than
  `double`. `dn_levelpath` comes back as given, where missing values came
  back as 0.
- `add_streamlevel()` reads `coastal` as a flag and stops on a missing value
  or any value other than 0, 1, `TRUE`, `FALSE`, naming the rows by `id`,
  where it read a missing value as coastal. It stops when `coastal` names no
  column, where it read every terminal as coastal. A `coastal` given by a
  source name that `hy()` renames is read under its hydroloom name, where
  it was ignored. It stops on a missing
  `levelpath` and on a level path given two downstream level paths, naming
  the flowlines by `id`, where it returned no value or repeated rows. Error
  text comes from the shared remedies catalog.
- `add_streamlevel()` stops when `coastal` is `TRUE` on some and `FALSE` on
  others of the flowlines it reads for one terminal level path, naming the
  level paths. It reads the flowlines that reach the terminal, or every
  flowline of a level path that names only itself.
- `hy_capabilities()` reports `add_streamlevel()` available on a `hy_topo`
  with `levelpath`, and through `add_toids()` on a node table.
- `add_divergence()` breaks a tie that none of its rules settles by taking
  the identifier first in byte order, the identifier compared as text, at
  both the upstream and the downstream choice. It took the numeric or locale
  minimum, so with integer ids 10 now comes before 9, and with text ids `B`
  before `b`. `new_hope` and `coastal_example` agree with NHDPlus
  `Divergence` on every flowline, as before.
- `add_divergence()` reads whether a downstream flowline reaches the coast
  from every coastal terminal at once. With more than 64 terminals it read
  them in groups of neighbouring rows, so a flowline that reached a coastal
  and an inland terminal of one group could be read as inland, and the
  answer depended on row order.
- `add_divergence()` no longer matches a missing upstream name to a missing
  downstream name when it picks the upstream flowline whose name continues,
  and it no longer writes `divergence_checks.txt` into the working
  directory. The name column comes back as given, where names of white
  space only came back missing and numbers as text.
- `add_divergence()` runs where it stopped with internal errors: on a split
  that no flowline reaches, on a terminal with no `tonode`, and on a network
  with no rows. It reads a flownetwork that carries `fromnode` and `tonode`
  through its nodes, where it recursed until "evaluation nested too
  deeply", and stops where the rows of one flowline give two pairs of nodes
  or two names or types. It stops when `name_attr` or `type_attr` names no
  column.
- `add_divergence()` stops when a terminal is in both `coastal_outlet_ids`
  and `inland_outlet_ids`, where it read it as coastal, and names the
  terminals in neither. A network with no `fromnode` and `tonode` stops with
  the text `subset_network()` gives. Error text comes from the shared
  remedies catalog. `divergence` is `integer` rather than `double`.
- `add_divergence()` picks the main path by the rules of the NHDPlusV2 User
  Guide (Appendix A, "Main path at a flow split"). A downstream flowline
  that carries the upstream name but is not a major type (`major_types`) no
  longer wins for its name alone; where none reaches the coast, a named
  flowline wins only when it is also a major type. An unnamed river that
  reaches the coast now wins over a named canal that does. The first rule
  any downstream flowline matches decides; where two or more match it, the
  first of those in identifier byte order is the main path, where before
  the next rule ran. `new_hope` and `coastal_example` agree with NHDPlus
  `Divergence` on every flowline, as before.
- `add_return_divergence()` reads a flownetwork that carries `fromnode` and
  `tonode` (the node identifiers at the upstream and downstream end of each
  flowline) through those nodes and keeps its `toid`, where it recursed until
  "evaluation nested too deeply". A network without `fromnode` and `tonode`
  stops with a message saying to build them with `make_node_topology()`.
- `add_return_divergence()` reads `divergence` only on the flowlines that
  leave a split. It stops where one of them has no value or a value other
  than 0, 1, or 2, or where a split has no main path or more than one, and
  reads a main path coded 0 as the main path with a warning. It returned
  values for these codings, or stopped with an internal error on a missing
  value.
- `add_return_divergence()` no longer reads flowlines with a missing
  `fromnode` as one split, and no longer warns from `max()` where a minor
  path ends at two terminals. `return_divergence` is `logical`, `TRUE` where
  a minor path returns, rather than `double` 0 and 1; code that compares it
  to 0 or 1, or to NHDPlus `RtnDiv`, still works, and code that tests
  `== 1` can test the value directly.
- `add_return_divergence()` marks every return of a split, as NHDPlus
  `RtnDiv` does: every flowline at whose upstream end two flowlines below
  the split meet, at least one of them on a minor path. It marked one return
  per split, the most upstream, and missed the junction where two minor
  paths of one split meet each other before rejoining the main path, and the
  second of two junctions where minor paths rejoin it. `new_hope` now agrees
  with NHDPlus `RtnDiv` on all 746 flowlines, where it agreed on 745.
- `add_pfafstetter()` never makes a tributary that is a basin at a coarser
  level a tributary of a finer interbasin. A basin entering the top flowline
  of an interbasin took one of its four tributary slots, so a smaller
  tributary went uncoded or a flowline took the wrong interbasin digit; on
  `new_hope` with `max_level = 4`, 14 level-4 codes change.
- `add_pfafstetter()` splits a unit at exactly four tributaries, breaking a
  tie in drainage area by the identifier compared as text. It took every
  tributary tied with the fourth largest and coded the four most
  downstream, so a larger one upstream could go uncoded. Tributaries that
  enter one flowline are numbered by their own `topo_sort`, where they
  followed input row order.
- `add_pfafstetter()` returns every level from 1 to `max_level`, with digit
  1 at each finer level of a unit that has no tributary to split it, where
  it stopped with internal errors on a network whose main river has no
  tributary, on one flowline, and on zero rows, and returned a second level
  for `max_level = 1`. It stops when `max_level` is not a whole number of
  at least 1, when `total_da_sqkm` is absent, and on a missing value in
  `topo_sort`, `levelpath`, or `total_da_sqkm`, naming the flowlines by
  `id`. Error text comes from the shared remedies catalog.
- `add_pfafstetter()` converts a node table that carries `topo_sort` and
  `levelpath` with `add_toids()` and returns it without `toid`, where it
  stopped, and stops on a flownetwork with advice to call `add_levelpaths()`,
  where it recursed until "evaluation nested too deeply". It replaces an
  input `pf_level_<k>` column it computes, where it gave it a `.x`/`.y`
  suffix.
- `add_pfafstetter()` gives every flowline a code at every level. A
  flowline on a tributary too small to split any unit up to `max_level`
  takes the codes of the first coded flowline downstream, the interbasin it
  drains to, and each terminal outlet's basin is coded on its own, so codes
  repeat across basins. Both were left without a code, 212 of 746 flowlines
  on `new_hope` with `max_level = 4`, and only the network draining to the
  smallest `topo_sort` was coded. No code a flowline had changes.
- `hy_capabilities()` reports `add_pfafstetter()` available on a `hy_topo`
  with `topo_sort`, `levelpath`, and `total_da_sqkm`, and through
  `add_toids()` on a node table, where it reported it available on any
  `hy_leveled`, with or without a drainage area, and on no `hy_topo`.
- `accumulate_downstream()` stops on a missing value in `var`, listing the
  flowlines by `id`, where it warned and returned missing totals; on a
  network where flow splits, with `total = FALSE`, it stops the same way on
  a missing `divergence_fraction`, or on a missing `divergence` where the
  table has no `divergence_fraction`; total routing reads neither, and
  divergence-apportioned routing reads the fraction in place of
  `divergence`. It stops when the rows of one flowline disagree in a
  column it reads, `divergence` only where there is no
  `divergence_fraction`, where it returned more values than input rows. Error
  text comes from the shared remedies catalog.
- `accumulate_downstream()` runs on a network where flow splits and the
  table has no `divergence` column, edge list or node table, with
  `total = TRUE`, or with `total = FALSE` where the table has
  `divergence_fraction`, which it reads in place of `divergence`, where it
  stopped asking for a column neither route reads. With neither column,
  `total = FALSE` still stops.
- `accumulate_downstream(total = TRUE)` lists by `id` the flowlines whose
  junction points cannot be placed, where it gave their positions in a
  sorted working table.
- `accumulate_downstream()` returns a double vector, `numeric(0)` on zero
  rows, where it returned an integer vector for an integer `var` with
  `total = TRUE` or on a network of headwaters, and `NULL` on zero rows. A
  node table with no `divergence` is converted with `add_toids()`, where it
  stopped asking for `toid`.
- `accumulate_downstream()` with `total = FALSE`, on a network where flow
  splits and the table has no `divergence_fraction`, stops on a
  `divergence` that is present and is not a number or one of the labels
  "none", "main", "minor", such as "Minor", listing the flowlines by `id`,
  where it read the value as not a minor path and carried
  the full total down it. A `divergence` text that reads as a number, such
  as "2.0", is that number, where it was read as not a minor path.
- `hy_capabilities()` reports `accumulate_downstream()` available on a
  flownetwork, which it runs.
- `navigate_hydro_network()` returns each identifier once, in input row
  order and in the type of `id`, where the order followed the walk and a
  start shorter than the distance came back as given. It stops on a start
  that is not an `id` in the network, where it returned an empty vector, on
  more than one start or mode, where it raised an internal error, and on a
  missing value in a column the mode reads, listing the column and the
  flowlines by `id`. Error text comes from the shared remedies catalog.
- `navigate_hydro_network()` takes `distance` as km: a bare number warns
  (class `hydroloom_units_assumed_warning`), and a units object is
  converted to km without a warning. A `distance` that is not one number
  of 0 or more stops.
- `navigate_hydro_network()` with mode `DD` follows every flowline that
  leaves its level path, where a walk that reached one level path at two
  places missed the flowlines between them (one more flowline below
  11689316 in the package test network). With a distance, `DM` and `DD`
  go on below a flowline only where its downstream end lies within the
  distance, and a flowline whose upstream end lies at the distance is
  included in `DD` as in `DM`.
- `navigate_hydro_network()` with mode `UM` or `UT` and a distance
  measures from the start's downstream end, as the NLDI does, so the
  flowline the distance ends in is included, as documented; it subtracted
  the start's length from the distance. With mode `UT` and a distance, it
  follows minor connections within the distance and goes no farther than
  the distance, where it added through a minor connection only flowlines
  beyond the distance and measured the distance again from each.
- `navigate_hydro_network()` stops with the `add_levelpaths()` guidance on
  a flownetwork, where it recursed until R stopped; it runs on any table
  with one row per `id`, `topo_sort`, and `levelpath`, and lists the
  other columns a mode needs when they are absent. `hy_capabilities()`
  reports it available on such a table, a node table included, and not on
  one without `levelpath`. Called with `mode` alone, it lists the columns
  the mode reads again.
- `make_attribute_topology()` takes `min_distance` in meters and converts it
  to the units of the projection, so a network in a feet-based state plane
  zone gives the connections it gives in EPSG:5070; it read `min_distance`
  in the units of the projection. On a geographic coordinate reference
  system it warns and, for this release, reads `min_distance` in degrees as
  before; a later release will stop.
- `make_attribute_topology()` never matches a flowline's end to its own
  start, so a short flowline or a closed loop drains to the flowline
  starting near its end, where it was made an outlet. Starts whose distance
  from an end rounds to the same meter are ties and all are kept, where only
  starts at exactly the smallest distance were; the rows of one flowline
  are in identifier byte order of `toid`, where they followed input row
  order. On `new_hope` the connections are unchanged. `add_measures()` on a
  table with no `toid` likewise no longer matches a flowline's end to its
  own start.
- `make_attribute_topology()` stops, with text from the shared remedies
  catalog, on a `min_distance` that is not one number of 0 or more (text
  was compared as text and a negative value made every flowline an outlet);
  on a table with no geometry, no `id`, empty geometry, or geometry that is
  not LINESTRING or MULTILINESTRING, where it raised internal errors; and on
  an `id` given to more than one
  feature, where it returned repeated rows. Zero rows return a zero-row
  `id` and `toid`, where it raised an internal error.
- `index_points_to_lines()` places each point at its projection onto the
  nearest candidate flowline, in place of the nearest flowline vertex, so
  `id_measure`, `aggregate_id_measure`, and `offset` are the position and
  distance of the nearest point along the line. A flowline is a candidate
  when one of its vertices is within `search_radius`; `precision` adds
  vertices, each segment split into equal parts no longer than `precision`,
  for that search only and no longer changes the measures, and a warning is
  given when `precision` is greater than `search_radius`. Candidates whose
  distances round to the same meter are ties, taken in identifier order
  compared as text, except that a point as near the end of one flowline as
  the start of the next, at the vertex they share, goes on the lower
  flowline at `id_measure` 100. In the indexing article, 28 of 31 gages land on their gage-layer
  flowline without `precision` (26 before) and 31 with it, and the
  reachcode measures differ from the gage layer's by less than 0.1 (up to
  20 before).
- `index_points_to_lines()` takes `search_radius` in meters, a bare number
  included, and returns `offset` in meters, converting by the projection's
  exact factor, so points and flowlines in a feet-based state plane zone
  give the indexes they give in EPSG:5070; it read a bare `search_radius`
  in the projection's units with a warning and returned `offset` in them.
  On points in a geographic coordinate reference system it warns and, for
  this release, reads `search_radius` and returns `offset` in degrees, with
  the 0.01 degree default, as before; a later release will stop. The
  separate warning that a `search_radius` over 1 degree is large is gone,
  since every call on geographic points now warns.
- `index_points_to_lines()` gives a point on a zero-length flowline
  `id_measure` 0 with a warning, where it returned `NaN`.
- `index_points_to_lines()` stops, with text from the shared remedies
  catalog, on a `search_radius`, `precision`, or `max_matches` that is not
  one number in range (`max_matches = 0` returned no rows); on flowlines
  with empty geometry or geometry that is not LINESTRING or
  MULTILINESTRING, and points that are not POINT geometry, where it
  returned rows; on a table with no geometry, and on points or flowlines
  with no coordinate reference system when the other has one, where it
  raised internal errors. The `ids` and `aggregate_ids` stops are reworded,
  and `ids` no longer stops on an sf points table, whose column count it
  read as its length, nor misses a named flowline that was not among the
  50 nearest. Zero points return zero rows, where it raised an internal
  error. The CRS and multipart-flowline warnings are reworded.
- `index_points_to_waterbodies()` measures `near_wb_dist` to the nearest
  point of a waterbody's shoreline, its outer boundary and the shores of its
  islands, in place of the nearest boundary vertex, and finds every
  waterbody whose shoreline is within `search_radius`, where it missed one
  whose vertices were all farther. In the indexing article the lake gages
  keep their waterbodies and outlets, nearer the shore (Lake Monona 13.7 m,
  37.6 m before).
- `index_points_to_waterbodies()` takes waterbodies whose distances round
  to the same meter as ties, in identifier order compared as text; a point
  in or on more than one waterbody takes the first in that order, and of two
  flowlines with a waterbody's lowest `topo_sort` the outlet is the first
  `id` in that order. A point in two waterbodies, and two flowlines sharing
  a waterbody's lowest `topo_sort`, each returned a row per match, so the
  result could have more rows than points.
- `index_points_to_waterbodies()` takes `search_radius` in meters, a bare
  number included, returns `near_wb_dist` in meters, converting by the
  projection's exact factor, and transforms the waterbodies to the points'
  coordinate reference system; it read a bare `search_radius` in the
  projection's units with a warning, returned distances in them, and
  transformed the points to the waterbodies' system. On points in a
  geographic coordinate reference system it warns and, for this release,
  reads `search_radius` and returns `near_wb_dist` in degrees, with the 0.01
  degree default, as before; a later release will stop.
- `index_points_to_waterbodies()` returns a `data.frame` with `flines` as
  without, where it returned a tibble; gives no outlet to a point in or near
  no waterbody, where it matched the point to a flowline with a missing
  `wbid`. It stops, with text from the shared remedies catalog, on
  waterbodies with no geometry, no identifier column, a missing identifier,
  or geometry that is not POLYGON or MULTIPOLYGON, where it returned rows
  or raised internal errors; on points that are not POINT geometry; on a
  `search_radius` that is not one number greater than 0; on `flines`
  lacking `id`, `wbid`, or `topo_sort`; on a flowline of a waterbody
  a point reaches with no `topo_sort`, where it returned that flowline;
  and on points or waterbodies with no coordinate reference system when the
  other has one. Points and waterbodies that both
  have no coordinate reference system are read as meters, and zero points
  return zero rows, where both raised internal errors. The multipart and
  CRS messages are reworded.
- `index_points_to_waterbodies()` reads the waterbody identifier from `wbid`
  or a column named as a source names it on a waterbody table: NHDPlus
  `COMID`, NHDPlusHR `Permanent_Identifier`, or 3DHP `id3dhp`, in any case,
  where it read only `wbid` or `COMID`. The identifier is read as `hy()`
  reads one: whole numbers become integers when they fit in 32 bits,
  otherwise text. The result columns are always `near_wbid`,
  `near_wb_dist`, `in_wbid`, and `wb_outlet_id`, where waterbodies with
  `COMID` returned `near_wb_COMID`, `in_wb_COMID`, and
  `outlet_fline_COMID`. Waterbodies with more than one such column, as
  `wbid` beside `COMID`, stop, where they raised an internal error.
  `COMID` on a flowline table is still `id`.
- `disambiguate_indexes()` by name normalizes both names before scoring
  them: lowercased, punctuation replaced by spaces, white space collapsed,
  and the abbreviations of USGS hydrolink (`ck` for creek, `rv` for river,
  `br` for branch, `st` for stream, and others, in
  `inst/extdata/abbreviations.json`) expanded. An empty or missing name
  scores 0. Of each point's candidates it keeps the nearest whose normalized
  name matches exactly, else the nearest scoring 0.6 or more, or the nearest
  if none does, where it kept every candidate with the highest score, so a
  "Bear Creek" point keeps Bear Creek over a nearer Mill Creek, which scores
  0.6. In the indexing article the reported gage sites, whose
  station names carry location words and score below 0.6, each keep their
  nearest candidate: 22 of 30 land on the gage layer's flowline, where 19
  did.
- `disambiguate_indexes()` returns at most one row per point: a tie, in
  difference or in name match and distance, goes to the flowline whose
  identifier comes first compared as text, where every tied row was
  returned. At a confluence, where the tied candidates include a flowline
  starting at the point's position (`id_measure` 100) and one ending there
  (`id_measure` 0), the point goes on the one starting there, the lower
  flowline, never the tributary. By a numeric value, a candidate with no
  value is left out, where one such candidate dropped the point; a point
  with no value still has no row. It no longer requires `aggregate_id` and
  `aggregate_id_measure`, reads `flowpath` by position without `hy()` and
  its warning, joins identifiers as text, and returns the rows of `indexes`
  in its class rather than a tibble. It stops, with text from the shared
  remedies catalog, on an identifier repeated in `flowpath` or
  `hydro_location`, where it returned a row for each, and on a row of
  `indexes` with no `point_id`, `id`, or `offset`; the two-column and
  value-type messages are reworded.
- `rescale_measures()` reads a measure less than 0.1 outside the flowline's
  `from` to `to` range as the nearer end, 0 or 100, and never returns a value
  outside 0 to 100, where it rescaled the three values rounded to one decimal
  place, which gave values such as -0.2 and 100.2, and `NaN` where the rounded
  `from` and `to` met. It stops where `from` is not less than `to`, where it
  returned `NaN` or a value near one end, and on a measure 0.1 or more outside
  with text from the shared remedies catalog. It now works element by element
  on vectors, recycling an argument of one value, where it stopped on any
  vector longer than one; returns a missing value for a missing input and an
  empty vector for empty input, where both raised internal errors; and stops
  on arguments of unequal lengths.
- `add_measures()` stops, with text from the shared remedies catalog, where
  the flowlines of an `aggregate_id` are not one unbroken line from top to
  bottom (a split, a confluence, a gap, or a cycle among them), where it
  returned measures that ran across the gap or read one branch as lying
  below the other. It measures each flowline from its own line: a flowline
  at a split is read once, where its vertices were read once for each
  flowline below it, which gave the flowlines above it too small a share
  (on `new_hope` 1.3.0 was off NHDPlus `FromMeas` by more than 1 on four
  flowlines, and every flowline is now within 0.45 of NHDPlus `FromMeas`
  and `ToMeas`); neither a gap that `toid` spans nor the gap between two
  parts of a flowline adds length; and
  a multipart flowline is measured as its parts, where each part became its
  own row. A flowline of zero length gets equal from and to measures with a
  warning: an aggregate feature of zero length gets 0 and 0, where it got
  `NaN`, and a zero-length flowline inside a longer feature, which got no
  warning, now gets one. A geographic coordinate reference system
  warns that lengths are measured in degrees; a later release will stop.
  Input measure columns (NHDPlus `FromMeas`, `ToMeas`) are replaced, where
  they were kept with `.x` and `.y` suffixes; a flownetwork and a table of
  zero rows return measures, where they raised internal errors; and a table
  with no `aggregate_id` or without line geometry stops with text from the
  shared remedies catalog. With no `toid`, ends and starts link within
  0.0001 m, converted to the units of the projection, where the distance was
  0.0001 in those units.
- `get_hydro_location()` reads `indexes` in hydroloom names, as
  `index_points_to_lines()` returns them for an `hy()` network, where it
  renamed `id` to `point_id` and stopped; an `id` column beside `COMID` with
  no `point_id`, as nhdplusTools' flowline index has, is still read as the
  point. An `indexes` with no `aggregate_id_measure`, as
  `index_points_to_lines()` returns on a network without aggregate measures,
  is read by its `id_measure` along the flowline, and `flowpath` then needs
  no aggregate measures, where it failed with "undefined columns selected".
  The point is placed by distance along the line, so a repeated vertex
  no longer gives an empty point, and a flowline of zero length gives its one
  place, where it stopped. A missing measure or
  `id` gives an empty point, where it stopped, and zero rows give an empty
  `sfc_POINT`, where it returned `NULL`. It stops, with text from the shared
  remedies catalog, on an `id` that is not in `flowpath`, on `indexes` or
  `flowpath` without the columns it reads, and on flowlines without line
  geometry, where it raised internal errors; on an `id` whose rows of
  `flowpath` differ in geometry or measures, as casting a multipart flowline
  to single-part lines gives, where it read the first row; and on a measure
  outside its flowline's range or a flowline whose from-measure is not less
  than its to-measure, naming the rows of `indexes` and the measures of
  `flowpath`. A multipart flowline warns that its parts are joined in stored
  order and says to merge them, as `index_points_to_lines()` now says in
  place of casting them to single-part lines, and a geographic
  coordinate reference system warns that lengths are measured in degrees; a
  later release will stop.
- `get_partial_length()` measures a location that carries an `id`, as
  `index_points_to_lines()` returns, on the flowline that `id` names, where
  it found the flowline from the position, so a measure rounded to four
  decimals just past the shared end of two flowlines is no longer measured
  on the neighbouring one; a position less than 0.1 outside that flowline's
  range reads as its nearer end. It stops where that `id` is not among the
  flowlines, is on rows that differ, or names a flowline of another
  `aggregate_id` or one that does not hold the position, and where the
  locations carry `id` and the flowlines do not. For a location with no
  `id`, it puts a position at the shared end of two flowlines
  of one `aggregate_id` on the lower flowline, at its upstream end, so `dn`
  is that flowline's `length_km` and `up` 0, where it put the position on
  the upper flowline with `dn` 0; `index_points_to_lines()` places such a
  point on the lower flowline. It searches `flowpath` as it searches
  `network`, so a position on another `aggregate_id` or outside the range
  of a one-row `flowpath` stops, where it returned lengths from that
  flowpath's measures, reading a position less than 0.1 outside as the
  nearer end. It returns one `dn` and `up` for each row of a table of
  locations, and empty vectors for none, where both stopped; returns missing
  lengths for a missing measure or `length_km`, where it stopped or
  returned empty vectors; and reads `network` without `hy()`, so a table
  with no `id` runs without a warning when the locations carry none. It
  stops, with text from the shared remedies catalog, where a location's
  flowlines overlap at its position or
  one of the flowlines of its `aggregate_id` has a missing or reversed
  measure, and on tables without the columns it reads, `length_km` among
  them.
- `navigate_connected_paths()` returns in `path` the identifiers of the
  flowlines between the two outlets, from `id_1` to `id_2`, where it
  returned their positions in an internal index, and returns `id_1` and
  `id_2` in the type of `id`. It measures from outlet to outlet where one
  outlet is a terminal or one flowline above it, where it returned the
  other outlet's whole path to the terminal, and returns no row for
  outlets on separate trees, where it paired them. Two flowlines that join
  at a confluence, and an outlet paired with itself, are 0 km apart, where
  the pair had no row. One outlet, or a list of two single outlets,
  returns a result where it stopped, on a network with no cycle; a cycle
  still stops the call. A node table is converted with `add_toids()`.
  It stops, with text from the shared remedies catalog, on a missing
  `length_km`, where it returned a missing distance, and on `outlets` in
  no form it reads, an outlet not in the network, a repeated `id`, and a
  network without `length_km`.
- `get_confluences()` on a flownetwork stops and says to keep each
  flowline's main path, where it recursed until "evaluation nested too
  deeply". In a node table a flowline with no `tonode` joins no flowline
  with no `fromnode`, where it placed a confluence at the missing node; the
  same holds for the link along each mainstem in
  `add_hydro_location_distance()`, `index_hydro_location_distance()`, and
  `get_subpath()`. The four stop on a `topo_sort` that ties two flowlines of
  one aggregate flowpath, which ran or stopped depending on row order. The
  stops and warnings of `get_confluences()` come from the shared remedies
  catalog, and the node-table warning names the tributary's bottom flowline
  by `id`, where it named its `aggregate_id`.
- `get_confluences()`, `add_hydro_location_distance()`,
  `index_hydro_location_distance()`, and `get_subpath()` stop on a missing
  `length_km` on a flowline with an `aggregate_id`, naming the flowlines,
  where the distances above it were missing and `get_confluences()`
  returned its rows. A missing `length_km` on a flowline with no
  `aggregate_id` is not read. The four take each flowline's distance up its
  aggregate flowpath as the distance of the flowline below plus its
  `length_km`, one double-precision addition at a time, where `cumsum()`
  added in extended precision on some platforms; distances change in the
  last place, and a position equally near a hydro location below and one
  above can take the other (7 of the 746 flowline midpoints of the New Hope
  network in `add_hydro_location_distance()`).
- `get_confluences()`, `add_hydro_location_distance()`, and
  `index_hydro_location_distance()` stop on an infinite or negative
  `length_km` on a flowline with an `aggregate_id`, naming the flowlines, as
  `get_subpath()` does, where the distances above an infinite length were
  infinite or `NaN`, those above a negative one decreased up the aggregate
  flowpath, and `get_confluences()` returned its rows.
- `get_confluences()`, `add_hydro_location_distance()`,
  `index_hydro_location_distance()`, and `get_subpath()` read a `length_km`
  stored as text as its number, where they stopped with "non-numeric
  argument to binary operator" on any text `length_km` column. Text with no
  number on a flowline with an `aggregate_id` stops as a missing
  `length_km` does; on a flowline with no `aggregate_id` it is not read.
- `hy_capabilities()` reports `get_confluences()` available only on a
  network with `aggregate_id` and `length_km`, which it needs.
- `add_hydro_location_distance()` stops where a position or hydro location
  names a flowline that is not in `x`, where it returned missing values for
  the position and left the hydro location out; where an `id_measure` is
  0.1 or more outside 0 to 100, where it measured past the end of the
  flowline, and reads one less than 0.1 outside as the nearer end, as
  `get_hydro_location()` does; and
  where a hydro location has no `id`, `id_measure`, or `hydro_location_id`,
  where it left it out. Of several hydro locations at one place below a
  position it takes the one with the smallest `hydro_location_id`, as
  documented, where it took the largest, and it compares
  `hydro_location_id` in byte order, not the session's collation, when one
  below and one above are equally near. It reads `indexes` and
  `hydro_locations` through `align_names()`, so NHDPlus `COMID` is `id`,
  where `indexes` in those names gave missing values, and writes
  `aggregate_id` into the column of `indexes` read as it, such as
  `mainstemid`, where it added `aggregate_id` beside that column, so a
  second call on its result runs; stops with text from
  the shared remedies catalog on a table without the columns it reads; and
  on a flownetwork stops and says to keep each flowline's main path, where
  it recursed until "evaluation nested too deeply". Its stops on the
  aggregate flowpath axis name `add_hydro_location_distance()`, where they
  named an internal function, and the message "some positions are on an
  aggregate flowpath with no hydro location" is printed only for a
  position with a km, where it said "mainstem" and was printed also for a
  position with no `id_measure`.
- `index_hydro_location_distance()` takes each hydro location's
  `aggregate_id` from its flowline in `x`, as
  `add_hydro_location_distance()` does, and does not read an
  `aggregate_id` column of `hydro_locations`, where it matched on that
  column. It stops where a hydro location names a flowline that is not in
  `x`, where the records naming it got `hydro_location_not_in_x`; where a
  hydro location's `id_measure` is 0.1 or more outside 0 to 100, where it
  measured past the end of the flowline, and reads one less than 0.1
  outside as the nearer end; where a hydro location has no `id`,
  `id_measure`, or `hydro_location_id`; and where one `aggregate_id` and
  `hydro_location_id` pair is on more than one row, where it took the
  first. A record with no `distance_km` gets `NA` `status`, where it got
  `hydro_location_not_in_x`; it and a record that names no hydro location
  get `NA` `past_end_km`, where they got 0. It reads `positions` and `hydro_locations`
  through `align_names()`, so `mainstemid` is `aggregate_id` and NHDPlus
  `COMID` is `id`, where tables in those names gave
  `hydro_location_not_in_x` or stopped, and writes `id` and `id_measure`
  into the columns of `positions` read as them, such as `COMID`. On a
  flownetwork it stops and says to keep each flowline's main path, where it
  recursed until "evaluation nested too deeply", and its stops on the
  aggregate flowpath axis name `index_hydro_location_distance()`, where
  they named an internal function.
- `get_subpath()` lists the pieces of each subpath in walk order from the
  `from` position to the `to` position, where it listed them from
  downstream to upstream whichever end was `from`; `id_from_measure` is
  still the downstream end of each piece. It stops where an `id_measure` of
  `from` or `to` is 0.1 or more outside 0 to 100, where it measured past
  the end of the flowline, and reads one less than 0.1 outside as the nearer
  end, as `add_hydro_location_distance()` does. It cuts the pieces at the
  positions' own measures, so a whole flowline, from `id_measure` 0 to 100,
  is that flowline alone, where a piece of about 1e-15 km of a neighbouring
  flowline could come with it, and a position at the downstream end of a
  flowline is the upstream end of the flowline below. `snap_m` moves an end
  to the nearer end of its own flowline. A subpath with a missing `id` or
  `id_measure` gives one row of `NA` values, where it was dropped. It reads
  `from` and `to` through `align_names()`, so NHDPlus `COMID` is `id`; a
  multipart flowline is cut as its parts joined in stored order, with a
  warning, where lwgeom stopped. It stops, with text from the shared
  remedies catalog, on a flownetwork, where it recursed until "evaluation
  nested too deeply"; on `from` and `to` without the columns it reads or of
  different lengths; on an `id` not in `x` and on an end on a flowline with
  no `aggregate_id`, which it stopped on with one message; on two ends on
  different aggregate flowpaths; on `snap_m` that is not one number; on an
  infinite or negative `length_km`, where it raised an internal error or
  returned an empty row; and on a flowline with no line geometry. Its stops
  on the aggregate flowpath axis name `get_subpath()`, where they named an
  internal function.
- `get_confluences()` on a network with `toid` stops on a `divergence` with
  no numeric reading, such as "?", naming the flowlines, where it read
  the value as not 2 and placed a confluence, with no warning, for a
  tributary draining to that flowline; a text that reads as a number is
  that number, so "2.0" is a minor path as "2" already was.
  `add_hydro_location_distance()` on an `id_measure` of `indexes`, and
  `index_hydro_location_distance()` on a `distance_km` of `positions`, with
  no numeric reading stop with text from the shared remedies catalog,
  naming the rows by `id` and by `hydro_location_id`, where they stopped
  with "non-numeric argument to binary operator" on any text column, and
  read a text that is a number, such as "50", as that number.
  `get_subpath()` on an `id_measure` of `from` or `to`, and both distance
  functions on an `id_measure` of `hydro_locations`, do the same: a value
  with no numeric reading stops with text from the shared remedies catalog,
  naming the rows by `id` and by `hydro_location_id`, and a text that is a
  number is that number. A row of `from` or `to` with no `id` gives the
  row of missing values whatever its `id_measure` holds.
- `rename_geometry()` stops, with text from the shared remedies catalog,
  on a `g` that is not an sf object, where it returned the input with an
  `sf_column` attribute; on a `name` that is not one non-empty character
  string, and on a `name` that is already a column of `g` other than its
  geometry, where it returned a table whose geometry sf could not find.
- `st_compatibalize()` stops, with text from the shared remedies catalog,
  on an `sf1` or `sf2` that is not an sf object, where an `sfc` or `crs` as
  `sf2` returned `sf1` with no geometry name sf could read; and on one table
  with a coordinate reference system and the other without, where sf or
  GDAL stopped with text that named neither; and on an `sf1` with a column
  other than its geometry named as the geometry column of `sf2`, where it
  returned a table whose geometry sf could not find. Two tables without a
  coordinate reference system return `sf1` renamed, its coordinates
  unchanged, where two with none at all stopped in sf.
- `get_node()` stops, with text from the shared remedies catalog, on a line
  with empty geometry, where it dropped the line and returned fewer points
  than lines; on a `position` other than `"start"` or `"end"`, where any
  other string returned every vertex; on features that are not lines, where
  points stopped inside data.table and a polygon returned a vertex of its
  ring; and on an input with no geometry. A table with no rows, and one that
  mixes `LINESTRING` and `MULTILINESTRING`, return their points, where both
  stopped inside data.table or sf.
- `get_node()` and `fix_flowdir()` name the lines with empty geometry, and
  the features that are not lines with their types, by `id` where the table
  has one (a source name such as `COMID` included), and count them otherwise.
  A table with two columns named `id` stops there, where the first was read.
- `fix_flowdir()` reads a flowline as an outlet only when its `toid` is not
  an `id` of the network, where it asked of the one row it had selected and
  so reversed every headwater flowline; an outlet's start is checked against
  every flowline upstream, where only the first was read. A
  `MULTILINESTRING` is reversed with its parts in reverse order, where
  `sf::st_reverse()` kept the parts in order and the reversed line still
  ended upstream. A flowline with nothing to check against (an outlet no
  flowline flows to, a neighbor with empty geometry, or an `fn_list` network
  with no rows) returns a `try-error`, where it was reversed. An `fn_list`
  network with more than one feature is read, where it stopped, and needs no
  `id`. As before, a failed check returns a `try-error`; its text now comes
  from the shared remedies catalog.
- `check_valid()` tests and repairs geometry on the plane with GEOS whatever
  the coordinate reference system, as its polygon buffer already did, so a
  self-intersecting polygon in longitude and latitude keeps all its area
  where s2 kept part of it. It returns one feature per input feature, each of
  its own input dimension, so a line among polygons stays a line and a
  polygon among flowlines a polygon: a feature with nothing of its dimension
  left after the repair (a polygon of no area, a line of no length) comes
  back as an empty geometry of that dimension, where every row not of the
  most common type was dropped when a `GEOMETRYCOLLECTION` was present and
  the repair's line or point was returned otherwise. Only invalid features are
  repaired and every polygon is buffered, so a valid polygon beside an
  invalid one can start at another vertex. The sf and sfc methods do the
  same. Geometry with no coordinate reference system stops when `out_prj`
  names one, where it stopped in sf or ended the R session, and a failed
  repair stops where it warned and returned the invalid geometry. Its stop
  text comes from the shared remedies catalog.
- `make_attribute_topology()`, `index_points_to_lines()`,
  `index_points_to_waterbodies()`, `add_measures()`, and
  `get_hydro_location()` warn on flowlines, points, or waterbodies with no
  coordinate reference system, or with the undefined Cartesian one a
  GeoPackage written without a coordinate reference system reads back with,
  since longitude and latitude with none are read as meters and give a wrong
  answer. For this release the coordinates are read as before, as meters
  (as planar coordinates in `get_hydro_location()`); a later release will
  stop. The two index functions warn where neither input has a coordinate
  reference system with a unit of length, and stop where only one input has
  it, where they stopped inside sf when the other had the undefined
  Cartesian one.
- `dissolve_polygons()` warns when `work_crs` is not given and works in
  EPSG:5070 as before; a later release will require `work_crs`. It also
  warns, and works as before, where the coordinate reference system it works
  in is geographic, so `gap_tolerance` is read in degrees, and where `polys`
  has none and `work_crs` is `NULL`, so the coordinates are read as meters;
  a later release will stop on both. `polys` with no coordinate reference
  system and a `work_crs` stops, where it stopped inside sf.
- `dissolve_polygons()` reads `gap_tolerance` in meters and `max_hole_area`
  in square meters in a coordinate reference system in feet, converting by
  its exact factor, where it read them in feet and square feet. It stops on
  a polygon with empty geometry, such as `check_valid()` returns for a
  polygon of no area, where it unioned it away and returned an empty polygon
  for a group of only empty ones, and on a line or point among the polygons,
  where it unioned a line in a column of mixed types away. The result keeps
  the input's geometry column name and the type of the `group_id` column,
  where it was named `geometry` and the groups were character. A missing
  `group_id` value is a group of its own, where its polygons were lost; zero
  rows with a `group_id` return zero rows, where they stopped inside R; and
  among parts of equal area `single_polygon` keeps the one farthest west,
  then south. The stop for an input with no geometry and the `.fns` stop
  take their text from the shared remedies catalog.
- `dissolve_polygons()` stops on a `.fns` name equal to `group_id` or to the
  geometry column's name, where it returned the group column twice with no
  summary, dropped the summary, or stopped inside `rename_geometry()`, and on
  a missing (`NA`) `max_hole_area` or `gap_tolerance`, where it stopped
  inside R. It also stops on a `NULL` one, and on one that is not one number,
  such as a text or more than one value, where it compared a text
  `max_hole_area` with each hole's area as text and removed holes it should
  have kept, read `TRUE` as 1, and stopped inside R on the others.
- `hy()` reads a text `divergence` of "none", "main", or "minor", the labels
  the vocabulary gives the codes 0, 1, and 2, as those codes, and so does
  `is_dendritic()` on a table that is not `hy()` output, so every function
  that reads `divergence` reads the labels. Where it read "minor" as not 2,
  `accumulate_downstream()` routed flow down a minor path as a main path,
  `get_confluences()` placed a confluence for a tributary draining to one,
  `is_dendritic()` and the `dendritic` attribute of `hy()` read the table as
  dendritic, `add_return_divergence()` returned no return divergence,
  `add_toids()` and `add_streamorder()` kept both connections at a split,
  `add_levelpaths()` on a flownetwork returned the outlet alone,
  `to_flownetwork()` stopped, and `check_hy_graph()` reported every row as a
  divergence not in 0, 1, or 2. A column of labels alone becomes integer; one
  that also holds other text keeps it, each label replaced by its code, and
  `get_confluences()` still stops on text such as "?".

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
