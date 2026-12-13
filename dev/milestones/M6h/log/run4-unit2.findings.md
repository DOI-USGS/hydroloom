# Findings — dissolve_polygons review items (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | description §Preconditions | remedies.json dissolve_number_missing message (R) and r_text | The R text says "{argument} is missing (NA)", but the stop also fires on `NaN`, and both manifest cases (`dissolve_polygons_hole_area_nan`, `_gap_nan`) pass `NaN`, so the R user who passed `NaN` reads a value they did not pass. | Proposed for the maintainer: "{argument} is missing (NA or NaN), and dissolve_polygons() reads ..." in `message` and `r_text`. |  |
| H-02 | should | prose Avoid | remedies.json dissolve_fns_name_taken message, message_python, r_text | ".fns names {names}, the group_id column or the geometry column of polys" uses "names" as a verb for refer to, and the sentence does not say which of the two columns each name matches. | Proposed for the maintainer: "A .fns entry is called {names}, the same as the group_id column or the geometry column of polys, and the result holds those columns under the same names, so the summary would replace one of them." with the same change in the Python text. |  |
| S-01 | should | description §Preconditions (`.fns` name taken; missing number) | tests/python/test_dissolve_polygons.py:`test_fns_name_taken_by_group_id_or_geometry_stops`, `test_a_missing_number_stops` | Two binding statements have no assertion. "Naming those names in `.fns` order" is untested, because each call has one clashing name. "`max_hole_area` where both are missing" is untested, because each call has one NaN. The code satisfies both (`clash` follows `fns` order; the loop checks `max_hole_area` first). | Add one call with two clashing names in reverse of their column order, and one call with both numbers NaN that asserts `max_hole_area is NaN`. |  |

## 2. Description

- A `max_hole_area` or `gap_tolerance` that is not a real number (`None`, `pd.NA`, a string): `math.isnan` raises `TypeError` with no catalog key. The description names only NaN and says the arguments are "not otherwise checked", so this fits, but it does not say whether `None` or `pd.NA` count as missing in Python. A numpy float NaN and a `Decimal` NaN take the key.
- The separator and layout of `names` in `dissolve_fns_name_taken` when two names clash: the code joins with ", ", and the catalog text reads "fns names grp, geometry, the group_id column or the geometry column of polygons", which runs the names into the clause that follows. The description gives the order only.
- A `fns` key equal to a non-active geometry column: the key is a column, not `group_id` and not the active geometry name, so it is summarised and the stop does not fire. The description names only the active geometry column.
- The new stops run after the `KeyError` checks and before `_check_polygons` and the CRS checks. The description says order does not bind. A call with a missing `fns` column and a clashing name raises `KeyError`.
- With a GeoSeries the clash test is unreachable, since any `group_id` or `fns` raises `KeyError` first (Preconditions). The code still builds `taken` for it.
- The Returns line "Table with geometry or geometry column (matching input class) with dissolved, hole-filled polygon(s)." is left. It is true of both return types. No binding section says what the Returns text should read.
- The `polys` substitution counts 6 over `docstrings.json`, 3 of them in R's `groups` text, which Python does not compose. The count is over the file and not the composed text, so it matches `EXPECTED_FIRES` as designed.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| H-03 | verify | source usgs_hydrofabric_theme.md, Catchments | algorithms/dissolve_polygons.md § Edge cases, the `single_polygon` bullet | "the coastal island catchments of a HUC12" mixes a hydrologic unit with catchments; a HUC12 polygon is a hydrologic unit, and its dropped parts are islands of that unit, which are coastal catchments only on a catchment fabric. Edge cases do not bind (P-4). | "the coastal islands of a HUC12, or the island catchments of a coastal basin," or keep one of the two. |
| S-02 | verify | SPEC A-13 (column-name arguments) | docstring dissolve_polygons, `fns` | The composed `fns` text still gives the example `{"AreaSqKM": sum}`, a column from one dataset. A-13 asks a column-name argument to say what the column has to mean. The sentence is existing roxygen and S-01 of run 3 asked only for Python syntax. | Maintainer: keep the example, or reword the roxygen. |
| S-03 | verify | description §Signature (`work_crs` has no default) | docstring dissolve_polygons, `work_crs` | The text now says "When `None`, the input CRS is used as-is", which is true. Nothing in the composed text says that omitting `work_crs` raises `dissolve_work_crs_required`; only the signature line `default <required>` shows it. R's "unset warns" sentence is dropped as R-only. | Maintainer: add a Python sentence to `PYTHON_ARGUMENTS`, or accept the signature line. |
| S-04 | verify | SPEC A-13 (every other sentence true in both languages) | docstring dissolve_polygons, `polygons` | "When a geometry column is provided, the return value is a geometry column" comes from the existing `sfc` pairs. A Python caller who passes a GeoSeries gets a GeoSeries, and the type slot already shows `GeoDataFrame \| GeoSeries`. The sentence is true if "geometry column" means GeoSeries. | Maintainer: leave, or add a pair that says GeoSeries here. |

VERDICT: APPROVED
