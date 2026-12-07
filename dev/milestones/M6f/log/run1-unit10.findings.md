# Findings — get_partial_length — spec — 2026-05-14

Description `get_partial_length.md` at 1d10a62 (last changed d61fa9b); Python commit 04439da. `pixi run gate get_partial_length` passes (27 cases), `pixi run lint` passes, `pixi run test-summary` passes (4846 passed, 134 skipped). Two throwaway probe files are left under this directory (`probe_partial_length.py`, `probe_partial_length_2.py`); they are not part of the suite and can be deleted.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | blocker | description §Algorithm step 3, §Postconditions | src/hydroloom/measures.py:568 | A flowlines table with zero rows and at least one location row with no `id` raises `TypeError: ufunc 'bitwise_and' not supported` (probed). `np.array([a is not None for a in flow_agg])` is float64 when empty, so `broken & ...` fails. The description gives a result: a present row is not found (`partial_length_location_not_found`) and a row with a missing position is missing. The line `table[[a is not None for a in flow_agg]]` further down (about line 631) also takes an empty list as a column selection and would fail on `drop_duplicates` once the first line is fixed. | Build the not-missing mask once as a bool array, for example `np.fromiter((a is not None for a in flow_agg), dtype=bool, count=len(flow_agg))`, and use it at both places. Add a language-local test of zero-row flowlines (present row raises `partial_length_location_not_found`, missing row gives NaN). |
| S-02 | should | checklist A-13 | docstring get_partial_length, Returns and Parameters | The composed Returns text is "List containing `up` and `dn` elements with numeric length in km", and Python returns a `pd.DataFrame` with columns `dn` and `up` (description §Signature). `hydro_location` says "List containing a hydrologic locations", and Python takes a mapping or a table. No "In R," sentence marks these as R-only, and the substitution table has no pair for them, so two sentences are false in Python. | Roxygen edit, which is maintainer-authored: put the list shapes in "In R," sentences and state the Python shapes in the description's Docstring terms, or add a substitution pair in a reviewed table item. |
| S-03 | should | prose Avoid | changelog.d/+get_partial_length.added.md:1 | "Name" is used as a verb for refer to or identify ("the flowline that `id` names", "naming the rows"). | Use "identifies" and "listing the rows", or "gives the rows". |

## Binding sections checked

- Signature: `get_partial_length(hydro_location, network=None, flowpath=None)`, all positional, no Python-only argument; A-9 and A-17 hold. Return is a float64 frame with `dn`, `up` and the index of `hydro_location`; a mapping of scalars gives a `RangeIndex` of length 1 (probed and tested).
- Preconditions: `flowpath` else `network`; `network` is not read when both are given (property test); both tables read through `align_names` (NHDPlus test); no `hy()`; `id` read only when the locations carry it; no geometry read, no CRS check (a GeoDataFrame network and locations run, probed). `@requires(columns=[...])` with no needs matches front matter `pattern: [any]`, `via: {}`; `_route` is not called, as the description says. Every raise site uses a catalog key from §Remedies, with `argument`, `columns`, and `rows` as the placeholders define.
- Algorithm step 3: the named-row rule (id's first row, `aggregate_id` equal, `from - M < 0.1`, `M - to < 0.1`), the holding set counted by distinct (from, to, length) triple with from < to and the closed range, and the boundary rule (size 2, one `to == M`, one `from == M`, lower taken) all match. A zero-extent flowline is dropped from the set and stops only when an `id` names it. Missing results (position, `aggregate_id`, or `length_km`) are NaN.
- Steps 4 and 5: `rescale_measures` over every row, then `dn = L * f`, `up = L * (1 - f)`; `dn` is exactly 0 and `up` exactly L at the from-measure.
- Postconditions: properties in `test_get_partial_length.py` cover the split, the share, the boundary, permutation of both tables (D-7), missing positions, no mutation (A-8), `flowpath` precedence, zero rows (I-11), and the named flowline winning over the position. The manifest cases cover each Edge case entry.

## Description silent on

- A flowlines table with zero rows and non-empty locations. Step 3 (H empty) and the Postconditions decide the result, but no Edge case or manifest case lists it, and it is the case S-01 found broken.
- Where `id` sits in `partial_length_flowlines_columns_missing`'s `columns` when it is missing: the catalog placeholder lists only the four measure columns, and Preconditions says "naming the argument and the missing columns". The code appends `id` last. Implementer note 1; a gap between the placeholder and Preconditions.
- A `hydro_location` that is neither a table nor a mapping (a `pd.Series`, a list) goes to `pd.DataFrame(...)`; a `Series` gives a one-column frame and then `partial_length_location_columns_missing`. Implementer note 3; a gap.
- `aggregate_id` and `id` are read with the I-2 ingest, so a fractional float or a column mixing text and numbers raises the ingest error before any key here, and a flowline `id` column that fails ingest raises even when no location names it. I-1 and I-3 decide the compare as text; the ingest of an unread row is a gap. Implementer note 4.
- `aggregate_id_measure` or a flowline measure column of text: `pd.to_numeric` reads "75" as 75 and raises pandas' `ValueError` for "x" with no catalog key (probed). Description §Preconditions says nothing on a non-numeric measure.
- A negative `length_km`: no stop, and `dn` and `up` come out negative (probed, -1.0 and -1.0). Postconditions assume `L >= 0`.
- A non-finite measure on a location (`inf`) is a present row and gives `partial_length_location_not_found`; Preconditions does not say.
- The order in which the stops are tried: decided, Preconditions says it does not bind. Implementer note 5.
- `_route` not called: decided by §Preconditions and the front matter. Implementer note 2.

The merge question: a pandas or geopandas maintainer would ask for the zero-row flowlines fix and the vectorized `table[[... for a in flow_agg]]` mask before merging, and would accept the rest.

VERDICT: REVISE
