---
requires:
  pattern: [hy_topo]
  columns: [geom]
  via: {}
---

# fix_flowdir

## Signature

R: `fix_flowdir(id, network = NULL, fn_list = NULL)`.

| argument | type | default |
| --- | --- | --- |
| `id` | identifier: one value of `id` in `network`, the flowline to check; R `character` or numeric length one, Python `str`; not read when `fn_list` is given | required in R; Python `None` |
| `network` | table of flowlines with `id`, `toid`, and line geometry (R: an sf table; Python: a GeoDataFrame with an active geometry column) | `NULL` / `None` |
| `fn_list` | the pair to check, built by the caller: R a list, Python a mapping, holding `flowline` (one flowline, a table of one row with line geometry), `network` (a table with geometry of the features upstream or downstream of it, in the same CRS), and `check_end` (`"start"` where `network` is upstream of `flowline`, `"end"` where it is downstream) | `NULL` / `None` |

Python (ROADMAP §2, phase 3; SPEC A-9): `fix_flowdir(network=None, id=None, *, fn_list=None)`, returning a GeoSeries. The table comes first (A-9: data first, then keyword-only), so the order of `id` and `network` differs from R, whose first argument is `id`; `id` stays positional after it, as `start` does in `navigate_hydro_network`, and `fn_list` is keyword-only. Both are optional, since a call passes `network` and `id` or `fn_list` alone. No R argument is dropped (RULES B-5). In Python, `fn_list` is a mapping with the three keys R's list holds.

Return: one geometry, the flowline's, in stored order or with every coordinate reversed (Definition), in the flowline's CRS and of its geometry type. R returns an sfc of length one, which the R example assigns back as `sf::st_geometry(x)[10] <- fix_flowdir(x$id[10], x)`; Python a GeoSeries of length one, the flowline's row of its active geometry column, on that row's index label and with the column's name (RULES B-4): the row of `id` in `network`, or the one row of `fn_list["flowline"]`. No attribute is returned, and the input is not changed.

R wraps the body in `try()`, as 1.3.0 does: where a check of Preconditions fails, R prints the condition's message and returns an object of class `try-error` that holds the condition, where Python raises it. Pipelines that check many flowlines collect the failures as `try-error` values and keep going, so R keeps this form (RULES B-3); Python raises (B-5). Everything raised inside the body is in that form in R, the text of each condition from `remedies.json` (A-10). `hy()` on `network` runs before the `try()` and stops as it does elsewhere.

The expectation layer holds the geometry alone, one feature, under `geometry: true`, compared exactly: the coordinates are copied, not computed (G-12). The R harness writes a geometry list of lines as a layer of that geometry; a point result stored as `x` and `y` (RULES P-3) is the form for a list of points. No case gives `geometry_name`, since the R result is a geometry list with no column name. A case of the `fn_list` form has no fixture and passes `fn_list` as a map of literals and fixture paths (SPEC S-4).

No named kernel (K-6). ROADMAP §2 names `shapely.reverse`, which gives this reversal for a `LINESTRING`; for a `MULTILINESTRING` it reverses each part and keeps the parts in order, as `sf::st_reverse()` does (GEOS 3.14), so the body also reverses the order of the parts.

## Preconditions

The `network` form reads `id`, `toid`, and the geometry; `network` goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions. The `fn_list` form reads geometry only: `fn_list$network` does not go through `hy()` and needs no `id`. What is raised, R returning it as a `try-error` and Python raising it; which comes first on an input with two of these problems does not bind:

- Neither `network` nor `fn_list` given: `fix_flowdir_input_required`. Python raises `HydroloomError`.
- `fn_list` given and not a list (Python: a mapping) holding a `flowline` that is a table with geometry of one row (R an sf table, Python a GeoDataFrame), a `network` that is a table with geometry in the same CRS as `flowline` (CRS equality as each language reads it, R `sf::st_crs()` and Python `GeoDataFrame.crs`), and a `check_end` that is `"start"` or `"end"`: `fix_flowdir_fn_list_invalid`. Python raises `HydroloomError`. When `fn_list` is given, `id` and `network` are not read, `hy()` aside.
- `network` with no `toid`: `needs_topo`, a representation error. A node table (`fromnode`, `tonode`) is not converted; the text names `add_toids()`.
- `id` missing, not one value, a missing value, or not an `id` of `network`: `fix_flowdir_id_invalid` (RULES B-1). Python reads `id` as a `str` and compares it with the text identifiers `as_hy` gives (I-1); R compares with `==` and `%in%`, so `"10"` and `10` both find the flowline `10`. Python raises `HydroloomError`.
- `id` on more than one row of `network`: `needs_one_toid`, naming `id`, a representation error. A flownetwork is read where the flowline checked has one row (Edge cases).
- The flowline's geometry is checked as `get_node` checks it (`algorithms/get_node.md`, Preconditions), with its keys: no geometry (a `network` with no geometry column), `get_node_geometry_required`; empty or missing geometry, `get_node_geometry_empty_ids`; a geometry other than `LINESTRING` or `MULTILINESTRING`, `get_node_geometry_type_invalid_ids`. The flowline of the `network` form is a row of `network`, which has an `id`, so the two take their `_ids` form, naming it (RULES B-2); an `fn_list` flowline with no `id` gets `get_node_geometry_empty` and `get_node_geometry_type_invalid`, the count forms. A flowline with two attribute columns named `id` stops with `column_name_duplicate`, naming both, where a feature stop would name the flowline, since either column could be the `id` (RULES B-4); Python raises `KeyError`.
- No feature to check against (Algorithm step 2): `fix_flowdir_no_neighbor`. Python raises `HydroloomError`.

The CRS is not checked beyond the `fn_list` pair: nothing is measured, so a geographic CRS and no CRS are read as they are (G-4 binds a distance-taking function).

## Definition

Roxygen: if flowlines aren't digitized in the expected direction, this will reorder the nodes so they are.

A flowline is digitized in the direction of flow when its start is its upstream end and its end its downstream end, as `get_node` reads them: the start is the first point of the first part and the end the last point of the last part (`algorithms/get_node.md`, Definition). Connected flowlines meet at their ends: a flowline's end lies on the flowline downstream of it, and its start on each flowline upstream of it.

The function reads one end of the flowline against its neighbors. A flowline whose `toid` is the `id` of a flowline in `network` has its end checked against that downstream flowline. An outlet, a flowline whose `toid` is not an `id` of `network` whatever its value (I-4), has its start checked against every flowline whose `toid` is its `id`. With `fn_list`, the end `check_end` names is checked against the features of `fn_list$network`. The flowline is returned as it is when the checked end intersects at least one of the features checked against, and with every coordinate in reverse order when it intersects none.

Intersection is the simple feature predicate on the stored coordinates (OGC 06-103r4), with no tolerance and no snapping (G-12): the checked end touches a feature where it lies on it, at a vertex or between two, so a tributary that ends on the interior of the flowline below it reads as connected. Reversal puts the parts of a `MULTILINESTRING` in reverse order and the coordinates of each part in reverse order, so the start of the result is the end of the input and its end the start; a `LINESTRING` has one part. A flowline neither of whose ends touches its neighbors is reversed, and reads the same way after it.

## Algorithm

1. Checks, as Preconditions state. With `fn_list`: the flowline is `fn_list$flowline`, the features checked against are those of `fn_list$network`, and the end is `check_end`. Otherwise the flowline is the row of `network` whose `id` is `id`; where its `toid` is an `id` of `network`, the features are the rows of `network` with that `id` and the end is `"end"`; otherwise the features are the rows whose `toid` is the flowline's `id` and the end is `"start"`.
2. Drop the features whose geometry is empty or missing. Where none is left, stop with `fix_flowdir_no_neighbor`.
3. Take the checked end of the flowline with `get_node(flowline, position = end)`.
4. Where that point intersects none of the features, reverse the flowline: for a `MULTILINESTRING`, the parts in reverse order and each part's coordinates in reverse order; for a `LINESTRING`, its coordinates in reverse order. R: `sf::st_reverse()` on a `LINESTRING`, and the parts of a `MULTILINESTRING` reversed in a helper; Python: `shapely.reverse` on a `LINESTRING`, and on the reversed order of a `MULTILINESTRING`'s parts.
5. Return the flowline's geometry, one element, in its CRS.

Binding: the choice of end and features in step 1 (the end against the downstream flowline, an outlet's start against every upstream flowline), the empty features dropped and the stop of step 2, the intersection test of steps 3 and 4 against any of the features, and the reversal of step 4, parts and coordinates. There is no tie: the test reads every feature, so their row order does not matter. There is no sentinel and no D rule.

## Postconditions

- The result is one geometry of the flowline's geometry type, in its CRS; Python on the index label of the flowline's row.
- The result is either the flowline's geometry unchanged or its exact reversal: the same parts in reverse order, each with the same coordinates in reverse order; no coordinate is changed (G-12).
- The result is the reversal exactly when the flowline's checked end, as `get_node` reads it, intersects none of the features checked against with non-empty geometry.
- When the result is the reversal, its start is the input's end and its end the input's start.
- A call that would check against no feature with geometry does not return a geometry: R returns a `try-error`, Python raises `fix_flowdir_no_neighbor`.
- Python: `network` and `fn_list` are unchanged after the call.

## Complexity

O(n) time in the rows of `network` to find the flowline and its neighbors, and O(v) in the vertices of the flowline and its neighbors for the test and the reversal; O(v) space.

## Edge cases

- The worked example: a flowline digitized upstream is reversed against the flowline below it (`fix_flowdir_worked_example`).
- A headwater, with no flowline upstream, digitized downstream: returned as it is (`fix_flowdir_headwater`); digitized upstream: reversed (`fix_flowdir_headwater_reversed`). R 1.3.0 read every flowline whose `toid` was not its own `id` as an outlet, since it asked whether `toid` was an `id` of the one row it had selected, so it checked every flowline's start against the flowlines upstream and reversed every headwater: on New Hope, none of the first 20 headwaters came back as it was (RULES B-1, B-3).
- An outlet with `toid` 0, digitized downstream, checked at its start against the flowline upstream: returned as it is (`fix_flowdir_outlet`). An outlet whose `toid` is not an `id` of the network (I-4), digitized upstream: reversed (`fix_flowdir_outlet_reversed`).
- An outlet whose first upstream flowline in row order does not touch it and whose second does: returned as it is, since the test reads every upstream flowline (`fix_flowdir_outlet_any_upstream`). R 1.3.0 read only the first.
- A tributary that ends on the interior of the flowline below it: returned as it is (`fix_flowdir_interior`).
- `MULTILINESTRING` flowlines: a two-part flowline digitized upstream comes back with its parts and their coordinates reversed (`fix_flowdir_multilinestring`); a two-part flowline digitized downstream, and an outlet below two flowlines, as they are (`_multilinestring_correct`, `_multilinestring_outlet`). R 1.3.0's `sf::st_reverse()` kept the parts in order, so a reversed two-part flowline still ended at its upstream end.
- Lines with Z: the reversal keeps each coordinate's Z with it, in both languages; no case stores Z.
- A flownetwork: a flowline with one row whose downstream flowline has two rows, one per path below a split, is read as any other (`fix_flowdir_flownetwork`); a flowline with two rows stops (`fix_flowdir_flownetwork_repeated`, `needs_one_toid`).
- A real network: New Hope, through `add_toids()`, digitized downstream throughout: a headwater, the flowline the R example uses, and the outlet come back as they are (`fix_flowdir_new_hope_headwater`, `_new_hope`, `_new_hope_outlet`).
- `fn_list`: a flowline digitized upstream against the flowline below it, `check_end` `"end"`: reversed (`fix_flowdir_fn_list_end`); against the two flowlines above it, `check_end` `"start"`: reversed (`_fn_list_start_reversed`), and digitized downstream, as it is (`_fn_list_start`). R 1.3.0 stopped in `if` where the start touched both, and read `fn_list$network` through `hy()`, so it needed an `id` it did not use.
- No neighbor, each a stop (`fix_flowdir_no_neighbor`): an outlet no flowline flows to (`fix_flowdir_no_neighbor`), a flowline whose downstream flowline has empty geometry (`_neighbor_empty`), and an `fn_list` whose `network` has no rows (`_fn_list_zero_rows`). R 1.3.0 reversed each, so a line digitized downstream came back digitized upstream.
- The other stops: no `network` and no `fn_list` (`fix_flowdir_input_required`); an `id` not in the network, two values, and none (`_id_unknown`, `_id_two`, `_id_null`, `fix_flowdir_id_invalid`); no `toid` (`_no_toid`, `needs_topo`); no geometry (`_no_geometry`, `get_node_geometry_required`); empty geometry (`_geometry_empty`, `get_node_geometry_empty_ids`); a point (`_points`, `get_node_geometry_type_invalid_ids`); an `fn_list` whose `check_end` is another string, whose `flowline` has two rows, or whose two tables differ in CRS (`_fn_list_check_end`, `_fn_list_flowline_two`, `_fn_list_crs`, `fix_flowdir_fn_list_invalid`). R 1.3.0 returned a `try-error` for each of these, with text from R or sf, and R returns one now with the keyed text. These cases are Python's (`supported_by: [python]`), since R returns the condition; `test_utils.R` checks the R text.
- A geographic CRS: R's sf tests intersection on the sphere (s2) by default and Python on the plane; the two agree where the checked end is a vertex of the feature it touches, as at the shared nodes of NHDPlus flowlines. No case stores a geographic network.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| neither `network` nor `fn_list` | `fix_flowdir_input_required` |
| `fn_list` not in the form Signature gives | `fix_flowdir_fn_list_invalid` |
| `network` with no `toid` | `needs_topo` |
| `id` not one identifier of `network` | `fix_flowdir_id_invalid` |
| `id` on more than one row | `needs_one_toid` |
| a `network` with no geometry | `get_node_geometry_required` |
| the flowline's geometry empty or missing | `get_node_geometry_empty_ids` |
| the same, for an `fn_list` flowline with no `id` | `get_node_geometry_empty` |
| the flowline not a `LINESTRING` or `MULTILINESTRING` | `get_node_geometry_type_invalid_ids` |
| the same, for an `fn_list` flowline with no `id` | `get_node_geometry_type_invalid` |
| two attribute columns named `id`, where a feature stop is reached | `column_name_duplicate` |
| no feature with geometry to check against | `fix_flowdir_no_neighbor` |

The four `fix_flowdir_` keys were drafted for these conditions (agent-drafted, for the M6 read; RULES P-4). `needs_topo` and `needs_one_toid` are reused with `fix_flowdir` added to `raised_by`, and so are the five `get_node` geometry keys, which `get_node` raises on the flowline; their text speaks of `x` and the lines in it, which a `fix_flowdir` caller reads as the flowline. `column_name_duplicate` is `align_names`'s, which `get_node` raises on the flowline, with `fix_flowdir` in `raised_by`.

## References

- R source: `R/utils.R` (`fix_flowdir`, `get_node`, `is_outlet`).
- Tests: `tests/testthat/test_utils.R` (New Hope flowlines reversed and restored, the `network` and `fn_list` forms).
- OGC Simple Feature Access, Part 1 (OGC 06-103r4): the `Intersects` predicate, a `LineString`'s start and end points, and a `MultiLineString` as an ordered collection of `LineString`s.
- GEOS and shapely documentation: `reverse`, which reverses each part of a multipart geometry in place; sf documentation: `st_reverse`, `st_intersects`, and `sf_use_s2` (Pebesma, 2018, "Simple Features for R: Standardized Support for Spatial Vector Data," The R Journal 10(1)).
- NHDPlus Version 2 User Guide (McKay and others, 2012): flowlines are digitized in the direction of flow, upstream to downstream, the convention this function restores; the source `make_attribute_topology.md` cites for it.
- Descriptions: `algorithms/get_node.md` (the start and end of a line, and the geometry stops), `algorithms/add_pathlength.md` (`needs_one_toid` on a flownetwork), `algorithms/hy.md`.
- SPEC A-9, A-10, G-4, G-10, G-12, I-1, I-4, K-6, S-4; RULES B-1, B-2, B-3, B-4, B-5, P-3.

## Worked example

Fixture `fixtures/fix_flowdir_network.gpkg`, EPSG:5070, eleven flowlines with `id` and `toid`. Three of them:

| `id` | `toid` | geometry |
| --- | --- | --- |
| 1 | 2 | LINESTRING (0 300, 0 200) |
| 2 | 3 | LINESTRING (0 100, 0 200) |
| 3 | 0 | LINESTRING (0 100, 0 0) |

Flowline 2 is digitized upstream. `fix_flowdir("2", network)` (R `fix_flowdir(2, network)`) checks its end, POINT (0 200), against flowline 3, the flowline its `toid` names; the point is not on 3, so the result is LINESTRING (0 200, 0 100), whose end lies on 3. Flowline 1, a headwater, has its end POINT (0 200) checked against 2, on which it lies, and comes back as LINESTRING (0 300, 0 200). Flowline 3, an outlet, has its start POINT (0 100) checked against 2, and comes back as it is.
