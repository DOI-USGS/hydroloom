# Findings — st_compatibalize (Python, 4d4ae93) — spec — 2026-12-09

Checked: `pixi run gate st_compatibalize` pass (9 cases); `pixi run test-fn st_compatibalize` 42 passed; docstring, test_api and capabilities tests 298 passed; `pixi run lint` clean. Signature, `@requires` (pattern none, `columns=["geom"]`, no `via`), the three stops and their classes (`RepresentationError`, `CRSError`, `HydroloomError`, each from its catalog key with the stated placeholders), the pass-through of step 2, steps 3 and 4, and the Postconditions match the description. No other function has a `compare: tolerance` case with `geometry: true` (checked by `git diff -G` over `manifest/` against the empty tree), so the harness change affects only this function's cases today.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist Helper reuse | src/hydroloom/utils.py:74-87 | `_has_crs` repeats the CRS tests of `_meters_per_unit` in `geometry.py` (None, geographic, projected or length axes, `axis_info[0].unit_conversion_factor > 0`). The description says "no CRS" is as G-4 reads it, so two copies can drift apart. | Put one predicate beside `_meters_per_unit` (or call it with `CRSError` caught for the missing case and a geographic CRS handled first) and import it in `utils.py`. |
| S-02 | should | checklist S-7 | tests/python/test_st_compatibalize.py:127-134 | `test_transformed_values` asserts the transformed X and Y of the Albers origin inline. `st_compatibalize_worked_example` holds that point (its first row) and the same tolerance. | Delete the test. The doctest and `test_postconditions` cover the rest. |
| S-03 | verify | description §Definition, "no CRS" | src/hydroloom/utils.py:81-83 | A compound CRS whose horizontal part is an engineering CRS in meters has no `coordinate_system` in its PROJJSON, so `_has_length_axes` is false and `_has_crs` counts it as no CRS. §Definition says an engineering CRS in meters has a CRS. No test uses a compound CRS. | Maintainer: say in §Definition how a compound CRS reads, then add a test. |
| S-04 | verify | description §Signature, "Coordinates that are not transformed compare exactly" | tests/python/conformance.py:888-891 | Under `compare: exact`, geometry still goes through `assert_geoseries_equal`, which tests topological equality (`geom_equals`). `st_compatibalize_same_crs` and `_no_crs` therefore do not detect a changed vertex order or a redundant vertex. `test_postconditions` (`geom_equals_exact(..., 0)`) and `test_neither_crs_keeps_coordinates` do check it. | Maintainer: leave as is, or send `compare: exact` geometry through `_assert_geometry_close` with atol 0. |
| S-05 | verify | source tests/python/conformance.py, `assert_layer_equal` | tests/python/conformance.py:888 | The notes say atol 0 equals the earlier exact comparison for other functions' tolerance cases. It does not: the new code compares vertex by vertex and also requires the same geometry type and Z presence, where `assert_geoseries_equal` used `geom_equals` with `check_geom_type=False`. No present case is affected, so a later `geometry: true` tolerance case would meet the stricter rule. | Record it in the S-4 text, or leave it. |

## Description silent on

- Compound CRS. "No CRS" reads a CRS by G-4's projected and engineering forms, and a compound CRS is neither. The code reads a compound CRS by its horizontal part through `is_projected` and `is_geographic` (a compound CRS with a projected or geographic horizontal part has a CRS); a compound CRS with an engineering horizontal part counts as no CRS (S-03).
- A geometry column name that `rename_geometry` rejects. `sf2` can have an active geometry column named by a non-string or an empty string. The pre-check passes, and `rename_geometry` then raises `geometry_name_invalid`, whose text names `name` and `g`, arguments this function does not have (RULES B-2). Neither §Preconditions nor §Remedies covers it.
- The geometry column name check runs after the CRS check. §Preconditions says the order does not bind, but the first stop reported on an input with two problems is now CRS, then name.
- A second geometry column of `sf1` keeps its own CRS, since `GeoDataFrame.to_crs` transforms the active column only. §Postconditions state "every other column" as in `sf1`, so it holds, but the column's CRS then differs from the result's CRS.
- Zero-row `sf1` goes through `to_crs` where the CRSs differ. Step 3 and the I-11 Postcondition decide it; no gap.
- The rename runs `rename_geometry`'s checks a second time. Step 4 names `rename_geometry`, and §Preconditions says its `geometry_name_taken` is not raised from here; the pre-check makes it unreachable. No gap.
- CRS equality is pyproj's `CRS.__eq__`. §Definition says each language's own equality decides. No gap.
- The harness compares CRS and Z presence exactly in `_assert_geometry_close`; S-4 names type and coordinate count only.

Merge question: a geopandas maintainer would ask for one CRS predicate in place of the two copies (S-01) and would not take the inline value test (S-02).

VERDICT: APPROVED
