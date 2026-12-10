---
requires:
  pattern: [any]
  columns: [geom]
  via: {}
---

# make_attribute_topology

## Signature

R: `make_attribute_topology(x, min_distance)`, with methods for `data.frame` and `hy`.

| argument | type | default |
| --- | --- | --- |
| `x` / `lines` | table of flowlines with a line geometry (sf; Python GeoDataFrame) | required |
| `min_distance` | number: the largest distance, in meters, from the end of a flowline to the start of a flowline it drains to; R `numeric` length one, Python `int` or `float` | required |

Python (ROADMAP §2, phase 3; SPEC A-9): `make_attribute_topology(lines, *, min_distance)`. The first argument is R's `x`, named for its operand, `lines`, as phase-3 functions are (A-9); `min_distance` is keyword-only and has no default, as in R. Every R argument has work to do in Python, so none is dropped (RULES B-5). R uses `future` workers for the distance search when a plan is set; Python has no such option and prints nothing (A-12).

Return: one row per connection, these two columns in this order.

| column | type | meaning |
| --- | --- | --- |
| `id` | identifier, the type of `id` (I-1, I-2): R `integer` or `character`, Python `str` | the upstream flowline |
| `toid` | identifier, the type of `id` | a flowline whose start lies at the end of `id`; the reserved outlet value where none does |

A flowline whose end meets the starts of two or more flowlines (a split, or a tie, Algorithm) has one row for each; every other flowline has one row. The reserved outlet value is `0` for an integer `id` and `""` for a character `id` in R, and `""` in Python (I-5). Rows follow the flowlines in input row order, and the rows of one flowline follow `toid` in identifier byte order (D-1, D-10): both bind, and cases compare under `order: exact`. No other input column is returned: a `toid`, `fromnode`, or `tonode` in the input is not read, and the geometry is not returned. The result is a plain table: R a tibble, of class `hy` when the input was an `hy` object; Python a `pd.DataFrame` with a fresh `RangeIndex`, not a GeoDataFrame. A table input returns `id` under the caller's column name (as NHDPlus `COMID`), and `toid` under its hydroloom name, in both languages.

No named kernel (K-6). Endpoint matching is not among the DESIGN §4 compiled-kernel candidates, and it compares points with points, so `project_point_to_line` (G-6) is not called. The tie rule of Algorithm step 5 binds through this description; the search below it is language-local (K-1), and its shape is the author's.

## Preconditions

The input goes through `hy()` (R) or `as_hy` (Python), which raise their own conditions (`id_missing`, the identifier checks). The function reads `id` and the geometry column, whatever its name (G-14, `make_attribute_topology_shape`). It needs no topology: the pattern is `any`, with `geom` for the geometry (`hy_capabilities.md`). What is raised, each in both languages unless marked; which comes first on an input with two of these problems does not bind:

- `min_distance` that is not one number of 0 or more: stop with `min_distance_invalid`. R stops on a value that is not numeric, has length other than one, is missing, or is below 0; Python on anything other than an `int` or `float` of 0 or more, a `bool` included, or a missing value. Python raises `HydroloomError`.
- No column read as `id`: stop with `no_id_column` (R's `hy()` warns first). A representation error in both languages.
- No geometry column (R: not an `sf` object; Python: not a GeoDataFrame with an active geometry column): stop with `geometry_required`, a representation error in both languages.
- A flowline with empty or missing geometry: stop with `geometry_empty`, naming the flowlines by `id` in input row order (G-13). Python raises `HydroloomError`.
- A feature whose geometry is not `LINESTRING` or `MULTILINESTRING`: stop with `geometry_type_invalid`, naming the features by `id` in input row order (G-10). Python raises `HydroloomError`.
- An `id` on more than one row: stop with `lines_id_repeated`, naming the repeated ids, each once, in the order of each one's first row (RULES B-1). In R a table with a repeated `id` and a `toid` is a flownetwork after `hy()`, and the `data.frame` method stops on it the same way. Python raises `HydroloomError`.
- The coordinate reference system (G-4), read on entry:
  - projected, or neither projected nor geographic (an engineering CRS), with an axis unit of length: `min_distance` is converted to that unit by the CRS's exact factor (G-2, G-4): EPSG:5070 in meters as given; EPSG:2264 (US survey feet) divided by 1200/3937 m.
  - geographic: Python raises `crs_geographic` (`CRSError`), naming the CRS. R warns `crs_geographic_degrees` and, for this minor release, reads `min_distance` in degrees and ranks candidates on their unrounded distance, as 1.3.0 did; a later release raises `crs_geographic` (ROADMAP §4, G-4 row). Two keys, since the two languages raise different conditions (RULES P-3).
  - none, or one with no axis unit of length (such as the undefined Cartesian CRS GDAL gives a GeoPackage layer written without one): Python raises `crs_missing` (`CRSError`). R warns `crs_missing_meters` and, for this minor release, reads the coordinates as meters and ranks candidates on their unrounded distance, as 1.3.0 did; a later release raises `crs_missing` (ROADMAP §4, the no-CRS row; RULES B-5; `make_attribute_topology_no_crs`, `_no_crs_warning`, `_no_crs_lonlat`).

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: given a set of lines with starting and ending nodes that form a geometric network, construct an attribute topology.

Each flowline is a line digitized in the direction of flow, so it starts upstream and ends downstream. Write s(i) for the start of flowline i, the first point of its first part, and e(i) for its end, the last point of its last part; a `LINESTRING` has one part. Write d(i, j) for the distance in meters from e(i) to s(j), on the plane of the CRS, x and y only (a Z or M value is not read). The candidates of i are the flowlines j other than i with d(i, j) ≤ `min_distance`; a flowline's own start is never a candidate, so a closed loop, whose start is its end, or a flowline shorter than `min_distance` does not drain to itself. Flowline i drains to every candidate j whose distance rounded to `tie_tol` (1 m, D-10) equals the smallest rounded distance among its candidates. Where flow splits, the flowlines below start at one point, at distance 0, and all are kept, so the result holds every downstream connection at a split, as `add_toids(return_dendritic = FALSE)` gives from NHDPlus `FromNode` and `ToNode`: on `new_hope` the 832 connections are the same (`make_attribute_topology_new_hope`). A flowline with no candidate is an outlet.

The connections depend on the geometry and `min_distance` alone: not on row order (D-7), and not on the CRS of a projected input beyond the distances it gives (`make_attribute_topology_new_hope_state_plane` equals the EPSG:5070 case).

The method assumes the flowlines are split at every confluence and every split, as NHD flowlines are, so each connection is an end meeting a start. An outlet in the result means only that no other flowline in this table starts within `min_distance` of its end; on an extract, a flowline whose downstream flowline lies outside the extract is an outlet like a coastal or inland one. At a split the result holds every downstream connection and no `divergence` or `divergence_fraction`: which of the flowlines below is the main path is chosen afterward, as `add_divergence` does.

## Algorithm

1. Route. R: the `data.frame` method calls `hy(x)`, stops with `lines_id_repeated` where that gives a flownetwork, dispatches, and restores the caller's names with `hy_reverse()`; the `hy` method (also reached by `hy_topo` and `hy_node`) runs the checks and the body. Python: `as_hy`, then the checks and the body for any pattern.
2. Checks, as Preconditions state, and the CRS factor m, the meters in one CRS unit. The search radius in CRS units is `min_distance` / m.
3. Zero rows: return a zero-row `id` and `toid`, typed as `id` (I-11).
4. Endpoints: s(i) and e(i) for every flowline, as Definition gives them. R reads them with `st_coordinates()` grouped by feature; Python from the first and last coordinate of the first and last part.
5. For each flowline i in input row order: the candidates are the j ≠ i with distance from e(i) to s(j), in CRS units, at most the search radius. The distance is `sqrt((x_e - x_s)^2 + (y_e - y_s)^2)` in float64. Rank each candidate by r(j) = round(distance · m / `tie_tol`), the nearest whole number of meters with halves to even (R `round()`, numpy `np.round`), and keep every j with r(j) equal to the smallest r; R on a geographic CRS, or with no CRS, ranks on the unrounded distance (Preconditions). Order the kept j by identifier byte order: identifiers compared as text in code-point order, an integer `id` as its decimal string, so `10` comes before `9` and `B` before `b` (D-1). With no candidate, i has one row with the reserved outlet value (I-5).
6. Return the rows, flowlines in input row order (D-14), with `id` under the caller's name for a table input.

Binding: the candidate set of step 5 with its `<=` comparison and the exclusion of i's own start, the rank and the keep-every-tie rule, the byte order within a flowline, the reserved value, and the row order of step 6. Step order otherwise does not bind beyond Preconditions. `tie_tol` is the D-10 constant, 1 m, not an argument. D-10's `max_matches` has no counterpart: every candidate in the first rank is kept, since keeping one of the flowlines that start at a split would cut the others from the network, a wrong answer the user cannot see (RULES B-1); R 1.3.0 kept every start at the smallest distance. A kd-tree or any other search may find the candidates, provided it returns every start within the radius, the boundary included.

## Postconditions

- Every input flowline is an `id` in the result, its rows together, the flowlines in input row order.
- Every `toid` is either an `id` of the input other than its row's `id`, or the reserved outlet value; no (`id`, `toid`) pair repeats.
- For a row of flowline i with `toid` j, in a projected CRS with an axis unit of length: the distance from the end of i to the start of j is at most `min_distance`, in meters, and rounded to the meter it equals the smallest rounded distance from the end of i to the start of any other flowline within `min_distance`. R reads `min_distance` in degrees and compares unrounded distances on a geographic CRS, and reads the coordinates as meters and compares unrounded distances with no CRS (Preconditions).
- A flowline has the reserved outlet value, on one row, exactly when no other flowline starts within `min_distance` of its end.
- The rows of one flowline are in strictly increasing identifier byte order of `toid`.
- `id` and `toid` have the type of the input `id`: R `integer` or `character`, Python `str`.
- D-7: for a row-permuted input, the rows of each flowline are equal, in the same `toid` order.
- A network in a projected CRS gives the same rows in another projected CRS with another unit of length, compared exactly, except where a start's distance falls on different sides of `min_distance` or of a half-meter rounding boundary in the two CRSs, since each projection scales planar distances by its own factor (G-4).
- Zero-row input returns zero rows, typed (I-11).

## Complexity

R compares each end with every start: O(n²) time and O(n) space beyond the result for n flowlines. A kd-tree over the starts gives O(n log n + k) for k candidates within the radius.

## Edge cases

- One flowline: an outlet (`make_attribute_topology_single_flowline`, S-6).
- No connections: every flowline an outlet, one row each (the outlets of `make_attribute_topology_min_distance`).
- A split and a confluence, with ids out of byte order (`make_attribute_topology_worked_example`); the rows reversed (`_worked_example_shuffled`, D-7); `min_distance = 0`, where only points that coincide connect (`_worked_example_zero_distance`).
- An exact tie at 5 m, a near tie at 5 m and 5.385 m kept as a tie, and starts at 5 m and 6 m that are not a tie (`make_attribute_topology_ties`, D-10, G-7).
- Rounding halves to even: starts 2.5 m and 3 m from an end rank 2 and 3, so only the nearer is kept, where half-up rounding would keep both (`make_attribute_topology_rounding`).
- A flowline shorter than 0.5 m: from the end of the flowline above it, its own start and the start of the flowline below it both rank 0, so the flowline above drains to both, a split the lines do not have (`make_attribute_topology_rounding`, 4 to 5 and 6). Zero-length and sub-meter flowlines occur in NHDPlus-lineage data; merge or remove them before the call.
- A tributary whose end touches the interior of another flowline, not its start, has no candidate and is an outlet, with no warning; split the flowlines at every confluence before the call.
- A flowline digitized against flow gives a wrong topology that this function cannot detect: its start lies downstream, so it is an outlet or drains to the wrong flowline, and the flowlines above it lose their connection. Reverse it before the call.
- Two flowlines whose ends each lie at the other's start, such as a braided pair digitized in opposite directions, give a cycle in `toid`, which `check_hy_graph` reports and sorting functions stop on.
- A start exactly `min_distance` from an end connects; one 1 m farther does not (`make_attribute_topology_min_distance`).
- A flowline whose own start is nearer its end than the next flowline's start: a 2 m flowline, a closed loop, and a zero-length line each drain to the flowline below (`make_attribute_topology_own_start`). R 1.3.0 compared each end with its own start too and dropped that match afterwards, which made the first two outlets.
- Character identifiers: byte order, outlet `""` (`make_attribute_topology_character`).
- `MULTILINESTRING` flowlines: the first point of the first part and the last point of the last part (`make_attribute_topology_multilinestring`); parts out of order are read as given, as in R (G-10).
- Duplicated row or repeated `id`: stop (`make_attribute_topology_id_repeated`, `lines_id_repeated`).
- Missing or empty geometry: stop (`make_attribute_topology_empty_geometry`, `geometry_empty`).
- Points: stop (`make_attribute_topology_points`, `geometry_type_invalid`).
- No geometry column: stop (`make_attribute_topology_no_geometry`, `geometry_required`); no `id`: stop (`make_attribute_topology_no_id`, `no_id_column`).
- A geographic CRS: R warns `crs_geographic_degrees` and reads degrees (`make_attribute_topology_geographic`); Python raises `crs_geographic` (`_geographic_python`). No CRS: R warns `crs_missing_meters` and reads meters (`make_attribute_topology_no_crs`, `_no_crs_warning`); Python raises (`_no_crs_python`). On longitude and latitude with no CRS a unit is a degree, so a rank rounded to `tie_tol` would tie every candidate within half a degree, about 50 km, and leave the choice to identifier order; R ranks on the unrounded distance there, as on a geographic CRS, as 1.3.0 did, so a flowline drains only to the nearest start (`_no_crs_lonlat`).
- `min_distance` negative, text, a logical, NaN, a missing value, no value, or two values: stop (`make_attribute_topology_min_distance_negative`, `_min_distance_text`, `_min_distance_bool`, `_min_distance_nan`, `_min_distance_na`, `_min_distance_null`, `_min_distance_two`, `min_distance_invalid`). R 1.3.0 compared text with the distances as text and made every flowline an outlet on a negative value. The `_na` case passes R a logical `NA` and Python a one-element list holding `None`; no manifest literal gives R a numeric `NA_real_`, which the same check stops.
- A geometry column named `shape`: the worked example's rows (`make_attribute_topology_shape`, G-14).
- R's `future` workers, where a plan is set, each compute whole rows, so the rows do not depend on the plan; no case runs under a plan.
- Zero rows: zero rows (`make_attribute_topology_zero_rows`, I-11).
- A real network: New Hope in EPSG:5070 (`make_attribute_topology_new_hope`), in EPSG:2264 (`_new_hope_state_plane`), and permuted (`_new_hope_shuffled`). Every New Hope connection is at distance 0, so the state-plane case checks that the CRS changes nothing; `make_attribute_topology_feet`, in US survey feet, checks the conversion: a start 30 ft (9.144 m) from an end connects at `min_distance = 10` and one 35 ft (10.668 m) away does not. R 1.3.0 read 10 ft and connected neither.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| `min_distance` not one number of 0 or more | `min_distance_invalid` |
| no column read as `id` | `no_id_column` |
| no geometry column | `geometry_required` |
| empty or missing geometry | `geometry_empty` |
| geometry not `LINESTRING` or `MULTILINESTRING` | `geometry_type_invalid` |
| an `id` on more than one row | `lines_id_repeated` |
| geographic CRS, Python | `crs_geographic` |
| geographic CRS, R warning for this release | `crs_geographic_degrees` |
| no CRS, or no axis unit of length, Python | `crs_missing` |
| no CRS, or no axis unit of length, R warning for this release | `crs_missing_meters` |

`min_distance_invalid`, `geometry_required`, `geometry_empty`, `geometry_type_invalid`, `lines_id_repeated`, `crs_geographic`, `crs_geographic_degrees`, and `crs_missing` were drafted for these stops (agent-drafted, for the M6 read; RULES P-4). `crs_missing_meters` was drafted for the R warning (agent-drafted, M6h run 2 unit 8; RULES P-4). `no_id_column` gains `make_attribute_topology` in `raised_by`, its text reused.

## References

- R source: `R/make_attribute_topology.R` (`make_attribute_topology` and methods, `attribute_topology`, the checks), `R/utils.R` (`get_node`, `get_outlet_value`), `R/add_measures.R` (calls `attribute_topology()` with 0.0001 in CRS units where the table has no `toid`).
- Tests: `tests/testthat/test_make_attribute_topology.R` (New Hope against `add_toids(return_dendritic = FALSE)`, and the node topology made from the result).
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromNode` and `ToNode`, the nodes at the upstream and downstream ends of each flowline, from which `add_toids()` builds the connections this function finds from geometry; flowlines are digitized in the direction of flow.
- Descriptions: `algorithms/add_toids.md` (the node route to the same connections), `algorithms/hy_capabilities.md` (the code-table row, `any` with `geom`).
- SPEC D-1, D-7, D-10, D-14, D-16, G-2, G-4, G-7, G-10, G-12, G-13, G-14, I-1, I-2, I-4, I-5, I-11, K-1, K-6, A-9, A-10, A-12; RULES B-1, B-2, B-3, B-5.

## Worked example

Fixture `fixtures/make_attribute_topology_worked_example.gpkg`, EPSG:5070, coordinates in meters, rows in this order, with the rows `make_attribute_topology(x, min_distance = 10)` returns:

| id | start | end |
| --- | --- | --- |
| 1 | (0, 0) | (0, 100) |
| 9 | (0, 100) | (100, 200) |
| 10 | (0, 100) | (-100, 200) |
| 3 | (100, 200) | (0, 300) |
| 4 | (-100, 200) | (0, 300) |
| 5 | (0, 300) | (0, 400) |
| 6 | (500, 0) | (500, 100) |

| id | toid |
| --- | --- |
| 1 | 10 |
| 1 | 9 |
| 9 | 3 |
| 10 | 4 |
| 3 | 5 |
| 4 | 5 |
| 5 | 0 |
| 6 | 0 |

Flow splits at the end of 1: 9 and 10 both start there, at distance 0, so 1 has two rows, `10` before `9` in byte order though 9 comes first in the rows and in numeric order. 3 and 4 both end at the start of 5, a confluence. The ends of 5 and 6 are more than 10 m from every start, so both are outlets with `toid` 0.
