# Findings — M6h run 4 unit 5, get_subpath and a text length_km in R — hl-diff-reviewer — 2026-12-12

Diff: `af6e5ad` (R, NEWS, testthat) and `1c10e9d` (case, fixture, index, make script, parity.md). No Python in the diff.

Gates run: `pixi run validate` (69 pass), `pixi run r-test hydro_location_distance` (24 pass, 5 skips for the absent 3DHP sample), `pixi run r-test get_subpath` (28 pass, 3 skips), `pixi run r-test conformance` (6791 pass). `pixi run remedy aggregate_flowpath_length_missing` read for the stop text.

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| D-01 | should | RULES P-3 | inst/extdata/conformance/algorithms/get_subpath.md § Edge cases | The new case `get_subpath_length_text` shows the Preconditions sentences "A flowline with no `aggregate_id` is not read" (the `aggregate_flowpath_length_invalid` bullet), but no Edge cases bullet cites `_length_text`, so the description names no case that shows them. | Add a bullet to Edge cases citing `_length_text`: the worked example's network with `length_km` as text and "unknown" on u1 and u2, which are off the axis, gives the worked example's rows. |
| D-02 | verify | none | tests/testthat/test_hydro_location_distance.R:52 | The testthat block builds only a `hy_topo` network, so the `hy_node` form of the axis with a text `length_km` has no R assertion. The change sits above the topo/node split in `aggregate_flowpath_axis()`, so the node form takes the same line. | Maintainer's call: add a node-form assertion, or leave it. |

## Checked, no finding
- Unit text: R reads a text `length_km` as its number (`R/hydro_location_distance.R:101-104`, one line before the missing-length stop), NEWS only, no §4 row, then the case equal to the numeric network's result. The case's manifest entry uses the worked example's `from` and `to` with `x` as `get_subpath_length_text.gpkg`, and the expected layer passes in R conformance.
- A-10: no new stop text. The missing-length stop is unchanged and its key `aggregate_flowpath_length_missing` is the one the unit names; the testthat regex matches the catalog message.
- NEWS bullet: under "Changes to behavior", names the four functions, the old error text, and both on-axis and off-axis readings. The error text it quotes is the one the case comment quotes.
- Fixture: `get_subpath_length_text.gpkg` 73728 bytes, expected gpkg 368640 bytes, both under 1 MiB. The index entry has `file`, `source`, `rows`, `geometry`, `columns`, `exercises`, `rules`, and `bytes`, in the order of the make script, and `validate` passes.
- parity.md: `get_subpath` cases 36 to 37, matching the one case added.

## Description silent on
- A text `length_km` in `x` is not mentioned in Preconditions or Definition. The case binds Python and R to the number on the axis and to not reading text off it, but no sentence says so, as `id_measure` text is said in the `hydro_location_distance_number_invalid` bullet. The unit did not name a description edit; the maintainer decides whether Preconditions gains the sentence.

Not run: Python (`pixi run test`), outside this reviewer's shell and the unit's R scope. The unit sends Python to `hl-implementer` only if the new case fails there.

VERDICT: APPROVED
