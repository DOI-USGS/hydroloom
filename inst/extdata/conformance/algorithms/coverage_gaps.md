---
requires:
  pattern: [any]
  columns: []
  via: {}
---

# coverage_gaps

## Signature

R: `coverage_gaps(x)`. Python (SPEC A-9): `coverage_gaps(polygons)`. The one argument is the result of `clean_coverage()`, named `polygons` in Python as the table it is.

The return is the gaps the call that made the result left unfilled: one row for each, with the columns `area` (float64, square meters, G-2) and the geometry under the name `geometry`, in the CRS of the polygons `clean_coverage()` was given. Each geometry is a `MULTIPOLYGON` of the one polygon of the gap, which can have holes of its own where a feature lies inside the gap. R returns an `sf` data frame; Python a `GeoDataFrame` on a `RangeIndex`, as a copy, so changing it leaves the result's attributes as they were. The result is never changed (A-8). Python holds the two tables on the result so that `pd.concat` of two results drops them and does not raise (`algorithms/clean_coverage.md`, Signature); how it holds them does not bind, and this function returns the gaps as a table.

No named kernel (K-6); no CSR index.

## Preconditions

The argument is a table that carries the gaps `clean_coverage()` stored on its result: R the attribute `coverage_gaps`, Python the key `coverage_gaps` of `attrs`. A table without it, whether it never came from `clean_coverage()` or lost the attribute by being written to a file, or rebuilt by a call that drops attributes, stops with `coverage_result_required`, naming `coverage_gaps`. The function reads nothing else of the table; it does not pass it through `hy()` or `as_hy`.

## Definition

Roxygen: returns the gaps `clean_coverage()` left unfilled.

A gap is a hole between the features of the result, bounded by them and under none. `clean_coverage()` fills a gap of `max_gap` or less when a bordering feature that is not fixed can take it, and keeps the others. The gaps are the table stored on the result when `clean_coverage()` returned; they are not found again.

## Algorithm

1. Look up `coverage_gaps` on the argument (R `attr(x, "coverage_gaps", exact = TRUE)`, Python `polygons.attrs.get("coverage_gaps")`). Where it is absent, stop with `coverage_result_required`, with `coverage_gaps` as `which`.
2. Return it (Python: a copy).

There is no tie rule, sentinel or D rule. The order of the rows does not bind (`clean_coverage.md`, Algorithm, step 8).

## Postconditions

- The columns are `area` and `geometry`, the geometry a `MULTIPOLYGON` in the CRS of the polygons.
- `coverage_gaps(clean_coverage(x))` has one row for each gap `clean_coverage` kept, and none a feature of the result covers; its total `area` is the area the union of the result lacks inside its own outline (`clean_coverage.md`, Postconditions).
- With nothing kept, zero rows with the columns, the area typed and the geometry in the CRS of the polygons (I-11).
- A table with no stored gaps is not returned: the function stops.
- The argument is not changed (A-8).
- Python: changing the returned table does not change `attrs["coverage_gaps"]`.

## Complexity

O(1) to look it up; O(g) to copy g gaps in Python.

## Edge cases

- A kept gap (`coverage_gaps_kept`): a hole of 10,000 m² with `max_gap` 5000 is one row. With `max_gap` 0 (`coverage_gaps_zero`) nothing is filled and the same hole is reported; the hf_to_gf function reported none for `max_gap` 0.
- A gap with an island (`coverage_gaps_island`): the face of 9,600 m² around an island of 400 m² is one row whose polygon has a hole, since the island is a feature of the result.
- Feet (`coverage_gaps_feet`): the hole of 10,000 ft² is reported as 929.03 m².
- Nothing kept (`coverage_gaps_none`, `_zero_rows`): zero rows, with the columns.
- A table `clean_coverage()` did not return (`coverage_gaps_not_a_result`): stop.
- A table rebuilt from a result: the attribute is gone, and the call stops; each language's tests cover it, as for `coverage_log`. A subset by row may carry it.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| the table has no stored gaps | `coverage_result_required` |

## References

- `algorithms/clean_coverage.md`: how a gap is filled or kept.
- R source: `R/clean_coverage.R` in the hf_to_gf repository (`coverage_gaps`, `cc_attr`).
- SPEC A-8, A-9, A-10, G-2, I-11.

## Worked example

After `x <- clean_coverage(ring, max_gap = 5000)` on fixture `fixtures/clean_coverage_ring.gpkg`, EPSG:5070, four squares around a hole of 100 by 100 m, `coverage_gaps(x)` returns one row: `area` 10,000, and the geometry `MULTIPOLYGON (((1000 1000, 1100 1000, 1100 1100, 1000 1100, 1000 1000)))`, the vertex order not binding. With the default `max_gap` the gap is filled by feature 3 and `coverage_gaps(x)` has zero rows.
