# Findings — rename_geometry (Python, M6h run 1 unit 3) — hl-spec-reviewer — 2026-11-09

Description SHA 56b4bf9, Python commit bf0f1ba, diff 43f71f5..bf0f1ba (the diff shows no change to `docstrings.json`; that file last changed in 2336272, so the `EXPECTED_FIRES` edit follows the R-side text). `pixi run gate rename_geometry` pass (11 cases). `pixi run test-fn rename_geometry` 45 passed. `pixi run test-fn docstrings` 86 passed, `pixi run test-fn test_api` 85 passed. `pixi run lint` clean (ruff, format, import-linter, mypy). The whole suite was not run.

Binding sections checked against `src/hydroloom/utils.py`:

- Signature: `rename_geometry(g, *, name)`, first argument `g`, `name` keyword-only with no default, returns a GeoDataFrame (A-9, A-16).
- Registration: `@requires(columns=["geom"])` with no needs, equal to the front matter `pattern: [any]`, `columns: [geom]`, `via: {}`.
- Preconditions: the three stops use the catalog keys `rename_geometry_required` (`RepresentationError`), `geometry_name_invalid` and `geometry_name_taken` (`HydroloomError`), each through `msg` (A-10). A GeoSeries, a pandas DataFrame and a GeoDataFrame with no active geometry stop (test `test_not_a_geodataframe_with_geometry`). A second geometry column counts as a column (`test_name_is_a_second_geometry_column`).
- Algorithm steps 2 and 3: a name equal to the current name returns `g.copy()`. Otherwise the call is `GeoDataFrame.rename_geometry`, which keeps the column's position. No coordinate is touched (G-12).
- Postconditions: name, column order and positions, CRS, index and rows, and `g` unchanged are covered by `test_postconditions`. Zero rows is covered by the manifest case and `test_zero_rows` (I-11).
- Edge cases: each listed manifest case is present. The second geometry column and the case-differing name have pytest tests, as the description says no GeoPackage can store the first.
- Harness: the `geometry_name` check in `run_case` reads `result.geometry.name` on every non-raise case that carries the field, as S-4 and Signature say. It runs before the layer is built and does not touch the write path.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist Helper reuse | src/hydroloom/utils.py:16 | `_active_geometry_name` repeats `_hy._geometry_name` (`_hy.py` near `_align_frame`), which returns `network.geometry.name` for a GeoDataFrame and `None` otherwise. The new helper differs only by catching `AttributeError` for a GeoDataFrame with no active geometry. | Import `_geometry_name` and wrap the call in `try/except AttributeError`, or move that catch into `_geometry_name` if its other callers can take it. |
| S-02 | verify | SPEC S-4 `compare: values` | tests/python/conformance.py:94 | Adding `rename_geometry` to `TEXT_IDENTIFIER_FIXTURES` makes the harness read a fixture's integer `id` as text, so no conformance case feeds Python an integer `id`. S-4 offers `compare: values` for a function that types nothing, and the manifest cases say `compare: exact`. Three functions already use the fixture list, so this follows precedent. | Maintainer to choose: keep the fixture list, or change the manifest cases to `compare: values` on the description side. The pytest property test already checks integer columns pass through unchanged. |
| S-03 | verify | description §Preconditions | src/hydroloom/utils.py:66 | `_route` runs `_classify` on `g`, which reads `df["id"]` when `g` has `id` and `toid`. By reading, a table with those columns and a repeated `id` column label would fail with `AttributeError` there, not rename. I did not run it. The description says the input does not go through `hy()`, and `_classify` is not `hy()`. | None needed unless the maintainer wants the any-table path to skip `_route`; A-3 says a function with no needs takes the `hy` body, so the call is as the rule says. |

## Description silent on

- Module placement: `rename_geometry` lives in a new `src/hydroloom/utils.py`, named after `R/utils.R` in References. The description names no Python module. Gap, low stakes.
- Whether the body goes through `_route`. §Preconditions says the input does not go through `hy()` or `as_hy`, and says nothing of `_route`. A-3 and A-17 decide it: a function with no needs takes the `hy` body, so the code's one-entry `native` map is covered by the SPEC.
- `bool`, `bytes` and tuple `name` stop with `geometry_name_invalid`. Decided by §Preconditions ("anything other than a `str` that is not `""`"). Not a gap.
- A `str` subclass such as `numpy.str_` passes the `isinstance` check and is accepted. The description says "a `str`" and does not say whether a subclass counts. Gap.
- A geometry column whose label is not a string (an integer label, for example), or a `name` such as `"1"` beside an integer column label `1`. §Definition says names compare as text, which does not say how a non-text label compares. Gap.
- What the result carries beyond columns, rows, index and CRS: `DataFrame.attrs`, a GeoDataFrame subclass, and column-level flags. R keeps "other attributes" per Signature; Python's counterpart is unstated. The code returns whatever `GeoDataFrame.rename_geometry` and `copy` keep. Gap.
- The harness lists `rename_geometry` in `TEXT_IDENTIFIER_FIXTURES` because the fixture has an integer `id`. The description does not say how an identifier column is compared for a function that types nothing. See S-02.
- The `sf data\.table` pair is removed from `SUBSTITUTIONS` in `_docstrings.py` and `EXPECTED_FIRES` moves 1 to 0 and 16 to 17. This follows the R-side text in `docstrings.json`; no description covers substitution bookkeeping, and the SPEC (A-13) says only that a substitution table exists. The removal is outside the function's own files.
- The check order on an input with several problems does not bind (§Preconditions). The code checks `g`, then `name` validity, then `name` taken.

Merge question: a geopandas maintainer would merge the body, which is a validated call to `GeoDataFrame.rename_geometry`, once it reuses the existing geometry-name helper.

VERDICT: APPROVED
