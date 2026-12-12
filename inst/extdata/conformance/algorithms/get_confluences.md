---
requires:
  pattern: [hy_topo, hy_node]
  columns: [aggregate_id, length_km]
  via: {}
---

# get_confluences

## Signature

R: `get_confluences(x)`, with methods for `data.frame`, `hy`, `hy_topo`, `hy_node`, and
`hy_flownetwork`. Python (ROADMAP §2, phase 3; SPEC A-9): `get_confluences(network)`.
`network` is R's `x` (A-9), as in `navigate_connected_paths`, and positional. R has no other
argument, so nothing is dropped (RULES B-5).

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table of flowlines with `id`, `aggregate_id`, `length_km`, and either `toid` (`hy_topo`) or `fromnode` and `tonode` (`hy_node`); optionally `topo_sort`, and `divergence` where `toid` is read (R data.frame or sf; Python DataFrame or GeoDataFrame) | required |

Return: one row per confluence, in the order of Algorithm step 5:

| column | type | meaning |
| --- | --- | --- |
| `aggregate_id` | `id`, the type of the input's `aggregate_id` (I-1) | the receiving aggregate flowpath |
| `hydro_location_id` | `id`, the type of the input's `aggregate_id` | the tributary aggregate flowpath that joins it |
| `id` | `id`, the type of the input's `id` | the receiving flowline, the first flowline of the receiving aggregate flowpath below the junction |
| `id_measure` | `measure`, percent (S-2 unit `percent`): R `double`, Python `float64` | always 100, the upstream end of that flowline (G-9) |

R returns a tibble with identifiers in their input type, `integer` or `character` (I-1);
Python a `pd.DataFrame` with a fresh `RangeIndex` and identifiers as `str`. On a table input
in source names, `id` and `aggregate_id` come back under the caller's names (NHDPlus `COMID`,
`mainstemid`, 3DHP `id3dhp`), as `index_points_to_lines` returns them; `hydro_location_id`
and `id_measure` are always the hydroloom names, since no input column carries them. On an
`hy` input every column has its hydroloom name. Zero confluences give zero rows with the
four columns, typed (I-11). The row order binds and the cases compare under
`order: exact`. The expectation layer stores the four columns, identifiers as text (S-7).

The output is the `hydrolocation` feature type of OGC 25-045, with `aggregate_id` in the role
of `mainstem_id` and `hydro_location_id` in the role of `link` (roxygen).

No named kernel (K-6): K-6's list does not include the aggregate flowpath axis, and no tie
rule in it runs on numbers. The axis (Definition) is written once here, and
`add_hydro_location_distance.md`, `index_hydro_location_distance.md`, and `get_subpath.md`
cite it; each language builds it with its own code below the boundary (K-1). No CSR index is
built: the work is one join per flowline and a sort.

## Preconditions

R: the `data.frame` method calls `hy()`, dispatches, and restores the caller's names; the
`hy` method classifies and dispatches or stops. Python: `as_hy`, then the representation
(A-2). `hy()` and `as_hy` raise their own conditions (`no_id_column`, `id_missing`, the
identifier and flag checks). A table with `toid` is read as `hy_topo`, whatever node columns it
also carries, and `hy_leveled` is read as `hy_topo` (A-3); a table with `fromnode` and
`tonode` and no `toid` is read as `hy_node`. The function reads `id`, `aggregate_id`, `toid`
(`hy_topo`) or `fromnode` and `tonode` (`hy_node`), `topo_sort` where the table has it,
`divergence` where an `hy_topo` table has it, and `length_km`, which builds the axis and
reaches no output column. No other
column is read or returned. What is raised, in both languages unless marked; which comes
first on an input with two of these problems does not bind:

- An `id` on more than one row with `toid` (a flownetwork, A-2 `hy_flownetwork`): stop with
  `needs_one_toid`, a representation error, naming those ids, each once, in the order of each
  one's first row. The axis follows one link per flowline. R 1.3.0 recursed until "evaluation
  nested too deeply" (accident, RULES B-3).
- No `toid` and no `fromnode` and `tonode` (A-2 `hy`): stop with `needs_topo`, a
  representation error.
- No column read as `aggregate_id`: stop with `aggregate_flowpath_aggregate_id_required`.
- No column read as `length_km`: stop with `aggregate_flowpath_length_required`, as the A-4
  code table requires `length_km` (`requires`). R only: an sf network with no `length_km`
  runs, with `length_km` measured from its geometry in km (`sf::st_length()`), as 1.3.0 did
  (`get_confluences_geometry`); Python reads `length_km` only and stops (RULES B-5,
  `get_confluences_geometry_python`).
- A flowline with an `aggregate_id` and no `length_km` value (Definition, the aggregate
  flowpath axis): stop with `aggregate_flowpath_length_missing`, naming those flowlines by
  `id`, in input row order (RULES B-1). A missing `length_km` on a flowline with no
  `aggregate_id` is not read. R 1.3.0 left the km above it missing and returned the rows
  (ROADMAP §4).
- A flowline with an `aggregate_id` whose `length_km` is infinite or below 0 (Definition, the
  aggregate flowpath axis): stop with `aggregate_flowpath_length_invalid`, naming those
  flowlines by `id`, in input row order (RULES B-1). Such a `length_km` on a flowline with no
  `aggregate_id` is not read. R 1.3.0 gave the km above it infinite, NaN, or decreasing and
  returned the rows (ROADMAP §4).
- An aggregate flowpath that is not one chain (Definition, the aggregate flowpath axis): stop
  with `aggregate_flowpath_not_continuous`, naming the `aggregate_id` values, each once, in
  the order of each one's first row in the input (G-9: the axis is refused when the
  flowlines of an `aggregate_id` do not link one to the next; RULES B-1).
- `hy_topo` with `divergence`: a flowline whose `divergence` is present and has no numeric
  reading, such as the text "?": stop with `confluences_divergence_not_number`, naming
  those flowlines by `id`, in input row order, whether or not a tributary drains to them
  (RULES B-1: read as missing it is not 2, and a tributary that drains to a minor path would
  get a confluence with no warning; B-2: a coding with no physical reading is refused). A
  text that reads as a decimal number, such as "2" or "2.0", is that number (B-2: it has one
  physical reading; B-4: the type is the meaning, not the source's coding), so "2" is a minor
  path. The labels `hy_vocab.json` gives the codes, "none", "main", and "minor", are refused as
  any other text is. B-2 alone would read a label, which has one physical reading; refusing
  it departs from B-2 until the BACKLOG M6 `divergence` labels row decides whether every
  function that reads `divergence` reads the labels, since no function of the package reads
  one now and reading them here alone would read one table two ways.
  How other text forms read, such as surrounding spaces, hexadecimal, or "Inf", does not
  bind. A `hy_node` table's `divergence` is not read and stops nothing. R 1.3.0 read "minor"
  and "2.0" as not 2 (ROADMAP §4, the text `divergence` row).

Warnings, after which the function returns the other confluences:

- `hy_topo` with `divergence`: a tributary's bottom flowline whose `toid` is a flowline with
  `divergence` 2 gives no row; warn `confluences_divergence_dropped`, naming those bottom
  flowlines by `id`, in input row order.
- `hy_node`: a tributary's bottom flowline whose receiver cannot be told (Definition) gives no
  row; warn `confluences_receiver_ambiguous`, naming those bottom flowlines by `id`, each
  once, in input row order.

In both languages the text of every stop and warning comes from `remedies.json` by key
(A-10).

## Definition

Roxygen: returns a hydro location for each confluence where one aggregate flowpath flows
into another, such as a tributary mainstem joining the mainstem it drains to.

### The aggregate flowpath axis

An aggregate flowpath is the run of flowlines that share one `aggregate_id` and link end to
end (roxygen; NEWS 1.3.0), such as a mainstem, the third class of HY_Flowpath in OGC 25-045
§9.1. A flowline with a missing `aggregate_id` is on no aggregate flowpath and not on the
axis. This section defines the axis for `get_confluences`, `add_hydro_location_distance`,
`index_hydro_location_distance`, and `get_subpath`.

The link of a flowline f is the next flowline down its aggregate flowpath:

- `hy_topo`: f's `toid`, where that is an `id` in the table carrying f's `aggregate_id`;
  otherwise f has no link (its `toid` is a terminal, I-4, or a flowline of another aggregate
  flowpath or of none).
- `hy_node`: the flowline g carrying f's `aggregate_id` whose `fromnode` is f's `tonode`;
  otherwise f has no link. A missing node links nothing (RULES B-1). Two such flowlines, one
  `aggregate_id` on both paths below a divergence, mean the aggregate flowpath is not one
  chain.

An aggregate flowpath is one chain when exactly one of its flowlines has no link, its bottom
flowline; no two of its flowlines link to the same flowline; and following the links from
every flowline reaches the bottom. That is the shape `add_measures.md` calls one unbroken
line, here on the one link per flowline. Its flowlines are then ordered bottom first, f(1)
the bottom and f(j + 1) the flowline whose link is f(j). Where the table has `topo_sort`, the
order is ascending `topo_sort` within each `aggregate_id` (`topo_sort` increases upstream:
`add_topo_sort.md`, NHDPlus `Hydroseq`), and that order must be the chain order: a
`topo_sort` that orders the flowlines otherwise, or ties two flowlines of one aggregate
flowpath, stops with `aggregate_flowpath_not_continuous`. Where it has none, the order
follows the links. Every other way an aggregate flowpath fails to be one chain (a gap, two
runs given one `aggregate_id`, a confluence within it, a cycle) stops with the same key.

Along the chain, in km (G-2, S-2 unit `km`): `from_km` of f(1) is 0, and `from_km` of f(j)
= `from_km` of f(j − 1) + `length_km` of f(j − 1), one float64 addition per flowline taken
in chain order from the bottom up. `to_km` of f(j) = `from_km` of f(j) + `length_km` of
f(j), the same addition, so `to_km` of one flowline is the `from_km` of the next. This
sequential float64 sum gives the same km on every platform in both languages. It is not the
exact sum of the lengths rounded once and can differ from it in the last place: on lengths
0.1, 0.2, 0.3, 0.4 from the bottom, `from_km` of the top flowline is 0.6000000000000001,
where the exact sum rounds to 0.6 (`add_hydro_location_distance_axis_recurrence`). So
`from_km` is the distance along the aggregate flowpath from the downstream end of its bottom flowline in
the table to the downstream end of the flowline, and a position (`id`, `id_measure`) on the
axis lies at `from_km + length_km · id_measure / 100`, `id_measure` 0 at the flowline's
downstream end and 100 at its upstream end (G-9). The axis is built from `length_km` alone
and does not read `aggregate_id_from_measure` or `aggregate_id_to_measure` (G-9), so it
needs no measures from `add_measures`. An aggregate flowpath cut by the edge of the table is
measured from its lowest flowline present: the km of one position differ between a full
and a truncated network, and the difference between two positions above the cut does not. The
axis sums `length_km` over every flowline with an `aggregate_id`, so a missing `length_km`
on any of them stops the call with `aggregate_flowpath_length_missing`, naming those
flowlines by `id` in input row order (RULES B-1: a missing value in a column a function adds
up along the network stops the call). The stop holds in every function that builds the
axis, `get_confluences` among them though it reads no km, and whether or not a position the
call reads lies above the flowline. A missing `length_km` on a flowline with no
`aggregate_id` is not on the axis and is not read. A `length_km` that is infinite or below 0
on a flowline with an `aggregate_id` stops the call in the same functions, with
`aggregate_flowpath_length_invalid`, naming those flowlines by `id` in input row order
(RULES B-1): under the recurrence an infinite length makes `from_km` infinite on every
flowline above it, an infinite and a negative infinite length make it NaN, and a negative
length makes the km decrease up the chain, so the km of a position above it, and the order of
positions along it, are lost. A `length_km` of 0 is a length and is read.

### Confluences

A confluence is where the bottom flowline b of one aggregate flowpath T, the tributary, drains
to a flowline r of another aggregate flowpath R, the receiver. Its row is `aggregate_id` R,
`hydro_location_id` T, `id` r, and `id_measure` 100: the upstream end of r, on the receiving
aggregate flowpath just below the junction and never on the tributary (G-9). Placed there, it
is on R's axis, and it stays on a network where R is cut just above the junction (roxygen;
the mainstem referencing article).

The receiver r of a tributary bottom flowline b:

- `hy_topo`: b's `toid`, where that is a flowline in the table carrying an `aggregate_id`
  other than T's. Where the table has `divergence` and r's is 2, b drains to a minor path
  below a split and there is no row, with the warning. A missing `divergence` is not 2.
- `hy_node`: the candidates are the flowlines whose `fromnode` is b's `tonode`, both present,
  carrying an `aggregate_id` other than T's. A candidate passes through the node when a
  flowline of its aggregate flowpath has that node as its `tonode`. r is the one candidate
  that passes through, where exactly one does; otherwise the one candidate, where there is
  only one; otherwise, two or more candidates of which none or more than one passes through,
  there is no row, with the warning. No candidate, no row.

A tributary whose bottom flowline drains to a terminal, to a flowline with no
`aggregate_id`, or, in a node table, has no `tonode`, gives no row; so does a flowline with
no `aggregate_id`. Each aggregate flowpath has one bottom flowline, so each tributary gives
at most one row, and `hydro_location_id` is unique in the result. Two tributaries that join
one receiving flowline give two rows with the same `aggregate_id`, `id`, and `id_measure`.
Only topology decides a row: no km, no geometry, and no `length_km` value, though a missing
one stops the call (the aggregate flowpath axis).

A row is a junction between two aggregate flowpaths, and it is a tributary confluence only
where `aggregate_id` is a mainstem, the predominant pathway of a drainage basin that
continues up the main inflow at each confluence (OGC 25-045 §7.5; Blodgett et al. 2021),
such as `mainstemid` or a level path (NHDPlus `LevelPathI`). On an `aggregate_id` that cuts
one river into pieces, such as an NHDPlus `REACHCODE`, which the catalog reads as an alias of
`aggregate_id`, or the flowpaths of a hydrofabric, every boundary between two pieces of one
river is a row too: the piece above is returned as the `hydro_location_id` beside the true
tributaries.

The two representations read different columns and answer the same question. Where no node
has more than one flowline leaving it, each tributary bottom has one candidate and it is the
`toid` of the edge list, so the `hy_topo` and `hy_node` forms of one network give the same
rows in the same order (`get_confluences_worked_example` and `get_confluences_node`;
`get_confluences_new_hope` and `get_confluences_new_hope_topo`). At a split they can differ:
an `hy_topo` `toid` down a minor path gives no row where the node form picks the flowline
that passes through, and a node where two other aggregate flowpaths start and none passes
through gives no row in the node form where the edge list follows its `toid`.

## Algorithm

1. Route and check, as Preconditions state. R: the `hy_flownetwork` method stops; the
   `hy_topo` and `hy_node` methods run the body. Python: `as_hy`, the representation, the
   checks, the body.
2. Links: for each flowline with an `aggregate_id`, its link (Definition), by an exact match
   of identifiers (`hy_topo`) or of (`aggregate_id`, node) pairs (`hy_node`), compared as
   text (I-1).
3. The chain check of each aggregate flowpath, with `topo_sort` where the table has it, and
   the stop. R orders by `aggregate_id` and `topo_sort`, running `sort_network`'s sort on the
   links where there is no `topo_sort`; that internal order does not reach the output. The km
   of the axis are not needed here.
4. Tributary bottoms: the flowlines with an `aggregate_id` and no link, in input row order.
5. For each bottom, its receiver (Definition), with the warnings; one row per bottom that has
   one, in the input row order of the bottoms, `id_measure` 100. Return the rows.

Binding: the link rules of step 2, the missing-node rule among them; the chain rule and its
stop, the `topo_sort` reading among them; the missing `length_km` stop, the infinite or
negative `length_km` stop, and the flowlines they read; the receiver rules of each
representation, the
`divergence` 2 rule and the pass-through rule with their warnings; the placement at
`id_measure` 100 on the receiving flowline; the columns, their types and names; and the row
order of step 5 (D-14). Tie rule: two tributaries that join one receiving flowline both give
rows, in the input row order of their bottom flowlines, not ordered by `hydro_location_id`;
no string sort binds the output, so D-1 is not relied on, and the nearest hydro location
tie SPEC gives `add_hydro_location_distance` does not apply. There is no sentinel
(K-4): a tributary with no receiver has no row. The order of the internal sort of step 3
does not bind.

## Postconditions

- One row per tributary aggregate flowpath whose bottom flowline has a receiver (Definition),
  and no other row; `hydro_location_id` is unique.
- On every row `aggregate_id` differs from `hydro_location_id`; `id` is a flowline of the
  table whose `aggregate_id` is the row's `aggregate_id`; and the bottom flowline of the
  aggregate flowpath `hydro_location_id` drains to `id` (its `toid`, or its `tonode` is the
  `fromnode` of `id`).
- `id_measure` is 100 on every row.
- The rows are in the input row order of the tributaries' bottom flowlines (D-14).
- D-7: for a row-permuted input the rows are the same set, in the permuted order of their
  bottom flowlines; sorted by `hydro_location_id`, the two results are equal.
- On a network where no node has more than one flowline leaving it, the `hy_topo` and
  `hy_node` forms give equal results, row order included.
- The inputs are not modified (A-8).
- Zero rows in, or no confluence, give zero rows with the four columns, typed (I-11).
- The call stops with `aggregate_flowpath_not_continuous` exactly where some aggregate
  flowpath is not one chain, naming every such `aggregate_id`.
- The call stops with `aggregate_flowpath_length_missing` exactly where some flowline with
  an `aggregate_id` has no `length_km`, naming every such flowline.
- The call stops with `aggregate_flowpath_length_invalid` exactly where some flowline with
  an `aggregate_id` has an infinite or negative `length_km`, naming every such flowline.

## Complexity

O(n log n) time for n flowlines: the links are hash joins, and the order of each aggregate
flowpath a sort (or `topo_sort`); O(n) space.

## Edge cases

- The worked example (`get_confluences_worked_example`) and its node form
  (`get_confluences_node`): four confluences, two of them at one receiving flowline, one at
  the top flowline of its receiver, and none for a tributary with no `aggregate_id` or one
  that drains to a flowline with none. On mainstems a single inflow at the top of a
  receiver continues the receiver, so a confluence at the receiver's top flowline happens
  only where the receiver is cut above the junction, by the edge of the table or a gap in
  its `aggregate_id`; that is the case the placement at `id_measure` 100 is chosen for, and
  the row stays on the receiver (Confluences).
- Rows permuted: the same rows in the permuted tributary order (`get_confluences_permuted`,
  D-7).
- A `topo_sort` that orders each aggregate flowpath bottom first is read in place of a sort
  (`get_confluences_topo_sort`); one that orders one otherwise stops
  (`get_confluences_topo_sort_reversed`), and so does one that ties two flowlines of one
  aggregate flowpath (`get_confluences_topo_sort_tied`). R 1.3.0 ran on a tie when the
  input rows happened to be in chain order and stopped otherwise (accident, D-7, B-3).
- A tributary draining down a minor path (`divergence` 2) in an edge list: no row, with
  `confluences_divergence_dropped` (`get_confluences_divergence`, `_divergence_warning`). A
  receiving flowline with a missing `divergence` is not a minor path: its row is kept, with
  no warning (`get_confluences_divergence_missing`). A `divergence` with no numeric reading
  stops, naming the flowline whether or not a tributary drains to it: c1's label "minor" and
  d1's "?" alike (`get_confluences_divergence_not_number`); a text column whose values read
  as decimal numbers gives the rows and warning of the numbers
  (`get_confluences_divergence_text_number`, `_divergence_text_number_warning`). A node
  table's `divergence` is not read: the node worked example with a text `divergence` gives
  its rows (`get_confluences_node_divergence_text`).
- A node table where the receiving aggregate flowpath passes through the node beside a
  starting distributary: the one that passes through (`get_confluences_node_through`). Two
  that start and none that passes through: no row, with `confluences_receiver_ambiguous`
  (`get_confluences_node_ambiguous`, `_node_ambiguous_warning`); so do two that both pass
  through the node (`get_confluences_node_two_through`, `_node_two_through_warning`). R
  1.3.0 named the tributary by its `aggregate_id`; the warning names its bottom flowline by
  `id` (B-2).
- A missing `tonode` on a tributary bottom, or a missing `fromnode` on a flowline: no
  confluence through it (`get_confluences_node_missing`). R 1.3.0 joined a missing `tonode`
  to a missing `fromnode`, giving a confluence at a node that does not exist (accident, B-1,
  B-3).
- A flownetwork, no topology, no `aggregate_id`, no `length_km`: stop
  (`get_confluences_flownetwork`, `_no_topology`, `_no_aggregate_id`, `_no_length`). A
  missing `length_km` on a flowline with an `aggregate_id`: stop
  (`get_confluences_length_missing`); on one with none: the rows, unchanged
  (`get_confluences_length_missing_off_axis`). An infinite or a negative `length_km` on a2:
  stop, though no km is read (`get_confluences_length_infinite`, `_length_negative`).
- Two runs given one `aggregate_id`, and one `aggregate_id` on both paths below a split in a
  node table: stop (`get_confluences_two_runs`, `_node_split`).
- An sf network without `length_km`: R measures the lines and runs; Python stops
  (`get_confluences_geometry`, `_geometry_python`).
- Zero rows: zero rows, four columns (`get_confluences_zero_rows`, I-11).
- One flowline, or no aggregate flowpath draining to another (every flowline on its own
  aggregate flowpath to a terminal, or no `aggregate_id` values): zero rows.
- A tributary whose bottom flowline's `toid` names a flowline outside the table: a terminal,
  no row (`get_confluences_toid_outside`).
- Real networks: `new_hope`, a node table in NHDPlus names with `mainstemid`, gives 172
  confluences on 173 mainstems, two at the top of flowline 8893218
  (`get_confluences_new_hope`); with `toid` from `add_toids` it gives the same rows in the
  same order (`get_confluences_new_hope_topo`); `new_hope_3dhp`, an edge list in 3DHP names,
  gives 884 (`get_confluences_new_hope_3dhp`).
- Duplicated row: a flownetwork, stop. Missing weight: a missing `length_km` value on a
  flowline with an `aggregate_id` stops (Preconditions). Zero-length line, empty name: not
  read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| an `id` on more than one row with `toid` (a flownetwork) | `needs_one_toid` |
| no `toid` and no `fromnode` and `tonode` | `needs_topo` |
| no `aggregate_id` column | `aggregate_flowpath_aggregate_id_required` |
| no `length_km` column (R: and not sf) | `aggregate_flowpath_length_required` |
| a flowline with an `aggregate_id` and no `length_km` value | `aggregate_flowpath_length_missing` |
| a flowline with an `aggregate_id` and an infinite or negative `length_km` | `aggregate_flowpath_length_invalid` |
| an aggregate flowpath that is not one chain | `aggregate_flowpath_not_continuous` |
| a `divergence` with no numeric reading (`hy_topo`) | `confluences_divergence_not_number` |
| a tributary bottom whose `toid` has `divergence` 2 (warning, `hy_topo`) | `confluences_divergence_dropped` |
| a tributary bottom whose receiver cannot be told (warning, `hy_node`) | `confluences_receiver_ambiguous` |

The four `aggregate_flowpath_` keys and the two `confluences_` keys were drafted for these
conditions (agent-drafted, for the M6 read; RULES P-4), `aggregate_flowpath_length_missing`
in the fix round. The `aggregate_flowpath_` keys name
the function called, so the three later functions of the group raise them too.
`aggregate_flowpath_length_invalid`, drafted for `get_subpath` (`get_subpath.md` Remedies),
names the function called and gains `get_confluences`, `add_hydro_location_distance`, and
`index_hydro_location_distance` in `raised_by`, its text reused, since every function that
builds the axis raises it.
`confluences_divergence_not_number` was drafted in M6h run 2 unit 1 (agent-drafted, RULES
P-4); `get_confluences` alone raises it, since no other function of the group reads
`divergence`.
`needs_one_toid` and `needs_topo` gain `get_confluences` in `raised_by`.

## References

- R source: `R/hydro_location_distance.R` (`get_confluences` and its methods,
  `get_confluences_rows`, `aggregate_flowpath_axis`, `aggregate_flowpath_link_topo`,
  `aggregate_flowpath_link_node`, `check_axis_continuity`), `R/hy_classes.R` (the A-4 code
  table, `hy_requires`).
- Tests: `tests/testthat/test_hydro_location_distance.R` (the confluence on a small network,
  the divergence warning, the chain stops, the `hy_node` form on 3DHP with the receiver
  truncated above the node).
- The mainstem referencing article,
  https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html: confluences as
  durable reference points along mainstems.
- OGC 25-045 (Blodgett, ed., 2026), Logical data model for hydrographic data based on
  HY_Features concepts, https://docs.ogc.org/per/25-045.html: §9.1 Three Classes of
  HY_Flowpath (flowline, flowpath, mainstem); the `hydrolocation` feature type.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `Divergence` 1 on the main path and
  2 on a minor path below a split; `Hydroseq`, increasing upstream; PlusFlowlineVAA
  `LevelPathI`, the level path a flowline is on, the NHDPlus aggregate flowpath that mainstem
  identifiers derive from; `LENGTHKM`, the length of a flowline in km, the length the axis
  sums.
- Blodgett et al. 2021, Environmental Modelling & Software 135,
  doi:10.1016/j.envsoft.2020.104927: a mainstem as the predominant flowpath of a drainage
  basin, nested basins giving nested mainstems.
- Descriptions: `algorithms/add_toids.md` (`toid` from node columns, the main path at a
  split), `algorithms/make_node_topology.md` (the node form of an edge list),
  `algorithms/sort_network.md` and `algorithms/add_topo_sort.md` (the sort and `topo_sort`),
  `algorithms/add_measures.md` (aggregate-id measures and its one-unbroken-line rule, which
  the axis does not read), `algorithms/get_partial_length.md` (`length_km` read in km).
- SPEC G-2, G-9, D-1, D-7, D-14, I-1, I-4, I-11, K-1, K-4, K-6, A-2, A-3, A-4, A-8,
  A-9, A-10, S-2, S-7; RULES B-1, B-2, B-3, B-4, B-5, P-3; ROADMAP §4 (the missing
  `length_km` stop).

## Worked example

Fixture `fixtures/get_confluences_worked_example.gpkg`, an attribute table. A is a3 → a2 → a1,
a1 an outlet; B (b2 → b1) and F (f1) join A at the top of a2, G (g1) at the top of a1; C (c1)
joins B at the top of b2, B's top flowline; u1 and u2 have no `aggregate_id`, u1 draining to
a3 and u2, which E (e1) drains to, to a1; H (h1) is an outlet of its own.

| id | toid | aggregate_id | length_km |
| --- | --- | --- | --- |
| a1 | "" | A | 1 |
| a2 | a1 | A | 2 |
| a3 | a2 | A | 3 |
| g1 | a1 | G | 1 |
| f1 | a2 | F | 1 |
| b1 | a2 | B | 2 |
| b2 | b1 | B | 1 |
| c1 | b2 | C | 1 |
| u1 | a3 | NA | 1 |
| e1 | u2 | E | 1 |
| u2 | a1 | NA | 1 |
| h1 | "" | H | 1 |

The bottoms, in row order, are a1, g1, f1, b1, c1, e1, h1. a1, e1, and h1 have no receiver
(a terminal, a flowline with no `aggregate_id`, a terminal), so the result is:

| aggregate_id | hydro_location_id | id | id_measure |
| --- | --- | --- | --- |
| A | G | a1 | 100 |
| A | F | a2 | 100 |
| A | B | a2 | 100 |
| B | C | b2 | 100 |

F comes before B at a2 by row, though B sorts first. On the axis, A's flowlines are a1, a2,
a3 with `from_km` 0, 1, 3 and `to_km` 1, 3, 6, so the confluences of G and of F and B are at
1 km and 3 km along A; B's are b1, b2 at 0 and 2, and C's confluence is at 3 km along B, its
top. In the node form (`get_confluences_node`) each flowline starts at its own node and ends
at its `toid`'s; c1 ends where b2 starts, and b2 is its only candidate though nothing of B
passes through that node, so the rows are the same.
