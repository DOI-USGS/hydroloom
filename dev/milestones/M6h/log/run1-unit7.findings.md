# Findings — get_node (Python, M6h run 1 unit 7) — spec — 2026-12-09

Description 63df00c, diff 132f50b..a397be8. `pixi run gate get_node` passes (19 cases). `pixi run test-fn get_node` 91 passed. `pixi run lint` passes. `test-fn` on `make_attribute_topology or index_points_to_lines or st_compatibalize or crs` 352 passed, 22 skipped. `test-fn` on `docstring or api or doctest` 218 passed.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist S-7 | tests/python/test_get_node.py (the three tests named) | `test_multilinestring_reads_first_and_last_part`, `test_z_is_not_returned`, and `test_crs_is_not_checked` assert computed coordinates as inline literals. The manifest cases `get_node_multilinestring_start`, `_end`, `get_node_xyz`, and `get_node_geographic` hold these results, and `test_postconditions` draws MULTILINESTRING, Z, and the three CRSs and checks each point against `shapely.get_coordinates`. | Drop the literal asserts and keep the interface checks (CRS equals input, `has_z` false, one column), or compare to `shapely.get_coordinates` as the property does. |
| S-02 | verify | G-4, description §Preconditions | src/hydroloom/geometry.py:77-90, 94-106 | The notes say a non-geographic CRS with no axes "raised `IndexError`, now raises the missing key". Before the change, a CRS with no coordinate system already reached the missing key through `_has_length_axes`. The `IndexError` was reachable only by a projected CRS with empty `axis_info`, which I could not construct. The change keeps `make_attribute_topology`, `index_points_to_lines`, and `st_compatibalize` as G-4 and their descriptions bind; their tests pass. | None; the PR body can say the behavior is unchanged for every CRS pyproj builds, so the one-line note does not suggest a change. |

## Checks against the binding sections

- Signature: `get_node(lines, *, position="end")`, operand noun first, keyword-only `position` with R's default (A-9, A-16). Returns a GeoDataFrame whose one column is `geometry`, on the index of `lines`. Matches §Signature.
- Preconditions: `@requires(columns=["geom"])`, no pattern, `_route` with only the `hy` body, no `as_hy` call; the registry entry equals the front matter (`test_api` passes). All four stops use their catalog keys through `msg` (A-10): `RepresentationError` for `get_node_geometry_required`, `HydroloomError` for the other three. `"End"`, a list, `None`, `[None]`, `1`, and `True` stop. The CRS is not read.
- Algorithm and Postconditions: first coordinate of the first part and last of the last, x and y only (shared `_endpoints`, the read `make_attribute_topology` makes); one row per input row on the input index; 2-D `POINT`; CRS passed through; zero rows give zero rows in the input CRS (I-11); input unchanged. Each Postcondition has a property in `test_postconditions` or a named test. No sort in the function (D-14).
- Edge cases: all 19 manifest cases are present. `test_other_types_are_named_once_in_row_order` and `test_empty_and_missing_geometry_are_counted` cover what the manifest does not: the type order and de-duplication (G-10), and a missing (`None`) geometry counted with the empty (G-13).
- No kernel (K-6); no R phrasing in the doctest (A-13); `__all__` and changelog fragment present (A-18; checklist).
- Helper reuse: `_endpoints`, `_active_geometry_name`, `_LINES`, and `_has_length_unit` are reused. `_has_length_unit` removes the duplicated CRS tests in `_meters_per_unit` and `_has_crs`, and the three functions that call them are unchanged in behavior.
- Harness change, `tests/python/conformance.py:804-818`: sorting both layers on WKB when the layer holds only `geometry` under `order: ignore` applies only to that case, covers the D-7 permutation test, and has its own test. Frames with an attribute column are unchanged.
- Checklist A-8, I-1/I-2, I-9, D-3 (`kind="stable"` in `_sort_geometry`), K-5, A-11: not affected or satisfied.

## Description silent on

- A GeoSeries is wrapped as a one-column GeoDataFrame named `geometry`. §Signature decides it: Python takes a GeoSeries, and the result's column is `geometry` whatever the name of the input. It leaves open a GeoSeries with a name of its own and an index that is not a range; the code keeps the index and drops the name, which follows the table case. Gap, minor: add "on the index of the GeoSeries" to §Signature.
- The `hy_capabilities` Python layers gained a `get_node` row (38 to 39). `hy_capabilities.md` §Postconditions and Edge cases say Python reports the rows its `@requires` registry holds (B-4), so the row follows from the registration. The description's code table lists no row for `get_node`, `rename_geometry`, or `st_compatibalize`, and its "Not passed through `hy()` (R)" edge case names only `make_attribute_topology` and `index_points_to_lines` as callable without a representation. Gap: if R's `hy_requires` gains the row, both tables and the edge case need it.
- The harness sorts a geometry-only layer on WKB under `order: ignore`. The description gives no key for a result with no attribute column (S-4 `key` is per function; `get_node` has none). Decided by D-7 and the manifest rule that `order: ignore` has a defined meaning; the fix is in the harness and the manifest has no entry for it. Gap, minor.
- A `str` subclass (for example `numpy.str_`) equal to `"start"` or `"end"` is accepted as `position`. §Preconditions says "the `str` `"start"` or `"end"`"; a subclass instance is a `str`, so this is decided, but no case holds it.
- The names in `get_node_geometry_type_invalid` for a type with no sf spelling come from upper-casing shapely's names (`LINEARRING`, `GEOMETRYCOLLECTION`). §Preconditions gives `POINT` and `POLYGON` as the examples. Gap: say whether shapely's `LinearRing` is `LINEARRING`.
- A line whose coordinates hold NaN passes through as a point with NaN; §Definition and G-12 say coordinates are copied, which decides it, but G-13 does not say a NaN coordinate is empty.

The merge question: a geopandas maintainer would likely merge it, since the function is one `_endpoints` call and a frame constructor, and the checks are vectorized.

VERDICT: APPROVED
