# Findings — navigate_connected_paths (Python, commit 58b5b81) — spec reviewer — 2026-12-06

Description `algorithms/navigate_connected_paths.md` at adefde3 (the file is unchanged from cd38dec and a0f9677). Diff `adefde3..58b5b81`. `pixi run gate navigate_connected_paths`: pass (19 cases). `pixi run lint`: clean. `pixi run test-summary`: 4964 passed, 134 skipped, with the staged `hy_capabilities.gpkg`.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| S-01 | should | checklist S-7 | tests/python/test_navigate_connected_paths.py:`test_worked_example_rows` | The test asserts the six computed rows inline on the worked-example network and the same outlets as manifest case `navigate_connected_paths_worked_example`. | Delete it, or compare against a second call (for example the permuted network) instead of literal rows. |
| S-02 | should | checklist S-7 | tests/python/test_navigate_connected_paths.py:`test_nhdplus_names_are_read` | The test asserts literal rows for the worked-example network renamed to `COMID`, `ToCOMID`, `LENGTHKM`, which case `navigate_connected_paths_nhdplus_names` already covers on the same network with outlets `5, 1, 2`. | Compare the renamed-table result to the result on the plain names, or drop the test. |
| S-03 | verify | description §Algorithm step 2, §Edge cases | manifest/navigate_connected_paths.yaml, case `navigate_connected_paths_cycle` | The cycle case uses outlets `["1", "4"]`, so no manifest case pins a cycle with one unique outlet. Python stops with `network_cycle` there, from a language-local test only. | After R applies D-02, add a case on the cycle fixture with outlets `["1", "1"]`. |
| S-04 | verify | none | tests/python/conformance.py:70-76, 276-277, 293-308 | `id_1`, `id_2`, and `path` are added to `WATERBODY_TYPES`, a map keyed on column name that applies to every `returns: frame` function. A later frame function with a column of one of those names takes the new type. `_join_paths` also turns an empty `path` column into object dtype, since `.all()` on an empty column is true. | Key the join on the function or on a manifest marker. No change is needed for this unit. |

## Checks you asked for

1. Cycle check before the no-pair return. The description binds the Python order. Preconditions lists "A cycle in the network: stop with `network_cycle`", and Algorithm step 2 is "Check the network and the outlets (Preconditions) ... With no pair, return the empty result", so the check comes first and a cyclic network with one unique outlet stops. Python is right and R is off, as unit 11 D-02 says. Python's `_connected_paths_impl` builds the index (the D-8 check) before it reads pairs, and `test_cycle_stops_with_network_cycle_even_with_no_pair` covers `[1, 1]` and `[1, 3]`. No manifest case distinguishes the two (S-03), so R's conformance run passes until D-02 is applied.
2. Harness change for the `path` list column. No other function's comparison changes in the current suite. `frame_to_layer` runs only for `returns: frame`. `navigate_network_dfs` is `returns: traversal`, so it goes through `traversal_to_layer`, and `column_types` applies `TRAVERSAL_TYPES` after `WATERBODY_TYPES`, so its `path` stays `count`. `_join_paths` returns the frame unchanged unless every cell is a `list`. The full suite passes. The latent risk is S-04.

## Other checks

- Signature matches §Signature and A-9: `navigate_connected_paths(network, outlets)`, both positional, no `status`. Return is a `pd.DataFrame` with a `RangeIndex`, four columns in order, `id_1` and `id_2` object `str`, distance float64, `path` object of `list[str]`. The zero-row result carries the same columns and dtypes (I-11).
- `@requires(TOPO, convert NODE, columns length_km, via add_toids)` matches the front matter.
- Pair order (vector `combn`, equal-length list or table elementwise, unequal-length list `expand.grid` with the first varying fastest), the dropping of unconnected pairs, the path and its walk order, the self pair, and the sum over `path` match steps 1 to 5. I traced the kernel for a terminal paired with a flowline above it, for `b` below `a`, for `a` below `b`, and for siblings. The kernel is language-local (K-6), uses int64 positions, an empty range for a terminal (K-4), no names (K-5), no sort (D-3), and import-linter holds (K-9).
- Every raise site uses a catalog key: `needs_topo`, `connected_paths_length_required`, `connected_paths_outlets_form`, `outlet_not_in_network`, `connected_paths_not_dendritic`, `connected_paths_length_missing`, `network_cycle` (A-10).
- Postconditions are covered by the property tests: no repeat, end-to-end, first and last element, swap, self pair, row-order invariance, inputs unmodified. The function is in `ORDERED` in `test_permutation_invariance.py`, which the Postcondition "row order and `path` order included" supports.
- Checklist items A-8, I-1/I-2, D-3, K-5, A-9, A-10, A-13 (doctest present, `test_docstring_validates` passes, `EXPECTED_FIRES` recounted to 123), A-18 (`__all__`), helper reuse (`_repeated_ids`, `_join`, `_numbers_or_stop`, `_identifier_values`, `_geometry_name`), and the changelog fragment: no finding. I-9 and A-11 do not apply.
- The merge question: a pandas or geopandas maintainer would merge this, with S-01 and S-02 trimmed.

## Description silent on

The implementer's list, each marked decided or a gap:

- Order of `outlet_not_in_network` names for the list and table forms (first vector or column, then second, each once): a gap. Preconditions says "each once, in the order given" and does not say what "given" means across two vectors.
- A missing outlet named as `None`: a gap. Preconditions names missing outlets but gives no text for one.
- A repeated `id` checked before the representation check, so a node table with an `id` on more than one row gives `connected_paths_not_dendritic` and not `needs_topo` or `node_rows_repeated`: a gap. Both Preconditions bullets apply, and the description says only that the order does not bind among them.
- `length_km` checked after the node conversion, a non-numeric text value read as missing: decided for the first part (Preconditions: the function reads the columns after conversion); a gap for the text value.
- An outlet that ingest cannot type (a fractional float, strings mixed with numbers) raises the ingest key and not `outlet_not_in_network`: a gap. Preconditions gives I-1 text comparison and does not say which stop wins.
- A negative `length_km` added as it stands: a gap. The description neither stops on it nor describes it.
- A one-dimensional array, Series, or Index is a vector and a Series index is not read: decided (Preconditions, vector form).

Additions from the review:

- Postconditions say the distance "is 0 exactly when `path` is empty", and Edge cases say "a zero-length flowline on a path adds 0". A path of zero-length flowlines has distance 0 and a non-empty `path`. The Postcondition and the Edge case disagree; the code follows the sum, and the property test draws lengths of at least 0.1 so it never meets the case.
- A tuple of two scalars, such as `(1, 4)`, is a vector under Preconditions (a vector is a list, tuple, array, Series, or Index of scalars), so it is not the list form. The code reads it as a vector. The description does not say this for a tuple of two.
- `outlets` values that are Python `bool` are accepted as scalars and typed by ingest; the description does not say.
- The checks run in the order ingest, repeated `id`, representation, missing `length_km`, cycle, outlet form, unknown outlets. The description says the order does not bind.

VERDICT: APPROVED
