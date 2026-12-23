---
requires:
  pattern: [any]
  columns: []
  via: {}
---

# coverage_log

## Signature

R: `coverage_log(x)`. Python (SPEC A-9): `coverage_log(polygons)`. The one argument is the result of `clean_coverage()`, named `polygons` in Python as the table it is.

The return is the log of the call that made the result: one row for each choice `clean_coverage` made, with the columns `action`, `from`, `to`, `area`, `share` and `rule`, whose types, meanings and values `algorithms/clean_coverage.md` gives (Signature, the `coverage_log` table). R returns a data frame; Python a `pandas.DataFrame` on a `RangeIndex`, as a copy, so changing it leaves the result's attributes as they were. R keeps the arguments of the call as `attr(, "settings")` of the log; that does not bind. The result is never changed (A-8). Python holds the two tables on the result so that `pd.concat` of two results drops them and does not raise (`algorithms/clean_coverage.md`, Signature); how it holds them does not bind, and this function returns the log as a table.

No named kernel (K-6); no CSR index.

## Preconditions

The argument is a table that carries the log `clean_coverage()` stored on its result: R the attribute `coverage_log`, Python the key `coverage_log` of `attrs`. A table without it, whether it never came from `clean_coverage()` or lost the attribute by being written to a file, or rebuilt by a call that drops attributes, stops with `coverage_result_required`, naming `coverage_log`. The function reads nothing else of the table; it does not pass it through `hy()` or `as_hy`, and it reads no geometry, id or CRS.

## Definition

Roxygen: returns the record of what `clean_coverage()` changed.

The log is the table stored on the result when `clean_coverage()` returned. It is not recomputed: the function reads the stored table and returns it.

## Algorithm

1. Look up `coverage_log` on the argument (R `attr(x, "coverage_log", exact = TRUE)`, Python `polygons.attrs.get("coverage_log")`). Where it is absent, stop with `coverage_result_required`, with `coverage_log` as `which`.
2. Return it (Python: a copy).

There is no tie rule, sentinel or D rule beyond the order of rows, which `clean_coverage.md` fixes (Algorithm, step 14) and this function keeps as stored.

## Postconditions

- The columns, types and row order are those `clean_coverage.md` gives for the log.
- `coverage_log(clean_coverage(x))` has the rows `clean_coverage(x)` logged, so a table of zero rows comes back with the columns and types of the log and zero rows (I-11).
- A table with no stored log is not returned: the function stops.
- The argument is not changed (A-8).
- Python: changing the returned table does not change `attrs["coverage_log"]`.

## Complexity

O(1) to look it up; O(r) to copy r rows in Python.

## Edge cases

- A result straight from `clean_coverage()` (`coverage_log_worked_example` and the cases after it): the log, as the description of `clean_coverage` gives it. Each case runs `clean_coverage` through `prepare` with the arguments it lists, so the result still holds its attributes.
- A repaired feature (`coverage_log_bowtie`): one `repaired` row, from 1, no `to`, `area` 500,000, no `share`, rule `invalid`.
- An empty log (`coverage_log_sliver`, `_clean`, `_zero_rows`): zero rows, with the columns.
- A table `clean_coverage()` did not return (`coverage_log_not_a_result`): stop.
- A table rebuilt from a result, such as a column subset (R `data.frame(result)`): the attribute is gone, and the call stops. A subset by row may carry it, so the log can describe rows the subset no longer holds. No case: `prepare` is one call, so a case cannot rebuild first; each language's tests do, with a call that drops the attribute.
- `attr(, "settings")` of the log in R: not tested by a case.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| the table has no stored log | `coverage_result_required` |

## References

- `algorithms/clean_coverage.md`: the log's columns, the rules that fill it and its order.
- R source: `R/clean_coverage.R` in the hf_to_gf repository (`coverage_log`, `cc_attr`).
- SPEC A-8, A-9, A-10, I-11.

## Worked example

After `x <- clean_coverage(overlap)` on fixture `fixtures/clean_coverage_overlap.gpkg` (the worked example of `clean_coverage.md`), `coverage_log(x)` returns one row:

| action | from | to | area | share | rule |
| --- | --- | --- | --- | --- | --- |
| overlap | 2 | 1 | 100,000 | 0.1 | smallest_area |

`coverage_log(overlap)`, on the fixture as read, stops with `coverage_result_required`.
