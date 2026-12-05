---
requires:
  # Renaming reads names, not topology. R runs on any object hy() returned:
  # hy_topo, hy_leveled, hy_node, a plain hy with neither toid nor nodes, and
  # an hy_flownetwork carrying orig_names (D3-16, D3-64, D3-170). Python needs
  # nothing on the frame (I-14). Restored to [any] by D3-63.
  pattern: [any]
  columns: []
  via: {}
---

# hy_reverse

## Signature

R: `hy_reverse(x)`. Python: `hy_reverse(network, *, source=None)` (SPEC A-16; ROADMAP §2 naming row).

| argument | type | default | language |
| --- | --- | --- | --- |
| `x` / `network` | table with hydroloom names, as returned by `hy()` / `as_hy()` | none | both |
| `source` | `text`, one of the S-2 alias sources `nhdplus`, `nhdplushr`, `3dhp`, `hydrofabric`, or `None` | `None` | Python only, appended (A-9) |

Returns the same table, same class as the input after its hydroloom subclasses are removed (`sf`, `tbl_df`, `data.frame`; GeoDataFrame or DataFrame in Python, A-8), with column names mapped back to the names the user supplied. No column is added, dropped, or retyped. The function names no kernel (K-6).

## Preconditions

R: `x` must pass `is.hy(x)`, which needs the `orig_names` attribute and either the `hy` class or the `hy_flownetwork` class (D3-64). An object that fails stops with the `not_hy_object` remedy, after `is.hy()` emits its own message for the missing class or attribute; the stop carries the condition class `hydroloom_representation_error` (A-10, D3-90). A table that `hy()` routed to `hy_flownetwork` (repeated `id` with `toid`, I-6) does not inherit `hy` but carries `orig_names`, so it passes `is.hy()` and `hy_reverse()` restores its names (D3-16). `hy_reverse()` is a plain function, not an S3 generic; accepting `hy_flownetwork` in `is.hy()` is the whole of that behavior (D3-170). A plain `hy` table (an `id` with neither `toid` nor `fromnode`/`tonode`) also passes although A-2 gives it no pattern name; `requires.pattern` is `[any]` for these reasons (D3-63).

Python: any frame. No state rides on the frame (I-14), so the inverse mapping comes from `source` or, with `source=None`, from the aliases registered with `register_names()`. An unknown `source` raises `KeyError` with the `unknown_alias_source` remedy (A-10, vocabulary problems). Until the naming block of M5 (ROADMAP M5 "Do not touch"), only the private `_hy_reverse(out, names)` exists, taking the local mapping `as_hy` returned (A-17).

## Definition

The output is the input with every column that `hy()` renamed carrying its original name again, and nothing else changed. In R the original names are the names of the `orig_names` attribute, whose values are the hydroloom names `hy()` assigned. A column whose current name is a value of `orig_names` takes the matching name; a column absent from `orig_names` (one a hydroloom function added after `hy()`, such as `toid` from `add_toids()` or `topo_sort`) keeps its hydroloom name. In Python the mapping is the inverse of the aliases tagged with `source` in the vocabulary, or, with `source=None`, of the registry `register_names()` fills: each hydroloom name with a registered alias takes the alias most recently registered for it, lowercase as the registry holds it (B-4, D3-65), and a name with no registered alias stays as is, the vocabulary aliases the registry is seeded with not counting. The private `_hy_reverse` takes the `names` mapping passed to it.

## Algorithm

1. R: check `is.hy(x)`; stop with `not_hy_object` if it fails.
2. Read `orig_names`, then remove the attribute from `x`.
3. For each column of `x` in its current order, look up its name among the values of `orig_names`; where found, replace it with the corresponding original name. Unmatched columns keep their names. Column order and row order are untouched (D-14).
4. Remove every class in `hy`, `hy_topo`, `hy_leveled`, `hy_node`, `hy_flownetwork` and the `dendritic` attribute.
5. If `x` is `sf`, set `sf_column` to the original name of the geometry column and re-stamp with `st_sf()`.

Python: build the inverse map (hydroloom name to alias) from the vocabulary for `source`, or, with `source=None`, from the registered entries of the registry (the vocabulary aliases it is seeded with are not read), and rename with `DataFrame.rename(columns=...)`, returning a new frame (A-8). Geometry follows `GeoDataFrame.rename`, which keeps the active geometry when the column is renamed.

Tie rules, binding: with `source`, none apply; each term carries at most one alias per source tag (S-2). With `source=None`, a hydroloom name that several registered aliases map to takes the one registered last, lowercase as the registry holds it (B-4, D3-65). In R each hydroloom name maps to at most one original name, because `hy()` renames one input column to each hydroloom name. Nothing is sorted, so no order rule is needed; no sentinel (K-4); everything is above the kernel boundary (K-1) and no CSR index is built.

## Postconditions

- Row count and row order equal the input's (D-14, D-7).
- Column order equals the input's (D-14).
- Column count equals the input's; every column's values are identical to the input's, type included.
- Each column whose name is a value of `orig_names` (R) or a key of the inverse map (Python) is renamed to the matching original name; every other column keeps its name.
- The output inherits none of `hy`, `hy_topo`, `hy_leveled`, `hy_node`, `hy_flownetwork` and has no `orig_names` or `dendritic` attribute (R).
- An `sf` input gives an `sf` output whose `sf_column` is the original geometry name (R); a GeoDataFrame input gives a GeoDataFrame with the same active geometry (Python).
- Round trip, R: for a tibble or `sf` tibble `y` with no missing `toid`, identifier columns whose type `hy()` leaves alone (I-2), and no 1/0 flag column `hy()` converts to logical (M-18), `hy_reverse(hy(y))` equals `y`; this holds for a `y` with repeated `id` too (D3-16). A `toid` filled on ingest (I-5) is not restored to missing.
- Round trip, Python: for any frame `df` and source `s`, `as_hy(hy_reverse(as_hy(df), source=s))` has the same columns and values as `as_hy(df)`.
- The input is not modified (A-8).

## Complexity

Time O(c) in the number of columns c for the rename, plus O(n) for the `st_sf()` re-stamp of an `sf` input. Space O(c); columns are not copied.

## Edge cases

One flowline: returns the row with its names restored; on `single_flowline.gpkg`, whose columns already carry hydroloom names, the rename is the identity and the row comes back unchanged. No connections (all terminals): returns the rows with their names restored, and each terminal `toid` comes back as it arrived; on `all_terminals.gpkg` the names are already hydroloom names, so the rows come back unchanged. The renaming path is shown by `hy_reverse_renamed` and the `new_hope` cases. Zero rows: returns zero rows with the original names and column types (I-11). Duplicated `id` with `toid`, a divergence written as one row per downstream flowline: `hy()` returns an `hy_flownetwork` carrying `orig_names`, and R returns the rows with their names restored and the `hy_flownetwork` class removed (D3-16). A repeated row, the same `id` and `toid` twice, never reaches `hy_reverse()`: `hy()` stops on it (`id_toid_pair_repeated`, S-6, D3-57). Python restores the vocabulary's alias for `source`, which is lowercase (`comid`, not `COMID`), not the case the user supplied, and leaves at its hydroloom name any column with no alias tagged `source`: untagged terms (`reachcode`, `ftype`, `fcode`) under every source, and tagged terms under another source (`toid` under `nhdplushr` and `3dhp`, `id` under `hydrofabric`). With `source=None`, Python restores the alias most recently registered with `register_names()` for each hydroloom name, lowercase as the registry holds it, since registration lowercases the alias (D3-65): after registering `FlowlineID` as `id`, `id` comes back as `flowlineid`. A column whose hydroloom name has no registered alias keeps that name, and with nothing registered the frame comes back with its names unchanged (B-4, REVIEW_11032026 item 4). When the alias to restore is already a column of the table (`nhdplusid` beside `comid`), Python raises `KeyError` with the `column_name_duplicate` remedy, the key `align_names` uses for the same collision (D3-26), rather than returning two columns of one name (reader round H-03). A data frame passed to `hy()` comes back from `hy_reverse()` as a tibble, and a 1/0 flag column such as NHDPlusV2 `StartFlag` or `TerminalFl` comes back logical, as `hy()` converted it (M-18). With `hy(clean = TRUE)` the dropped columns stay dropped and the geometry is gone. With `hy(add_topo = TRUE)` the added `toid` keeps its hydroloom name and `add_toids()` has already moved `fromnode` to the end of the table; `hy_reverse()` restores names, not order. A column renamed or removed between `hy()` and `hy_reverse()` keeps whatever name it has. The table `to_flownetwork()` returns carries no `orig_names`, so `hy_reverse()` stops on it with `not_hy_object`; restore names on the `hy()` output before calling `to_flownetwork()`. Missing weight, zero-length line, and empty name do not apply.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| input is not an hy object (R) | `not_hy_object` |
| unknown alias source (Python) | `unknown_alias_source` |
| restored name already a column (Python) | `column_name_duplicate` |
| restored name already a column (Python) | `column_name_duplicate` |
| restored name already a column (Python) | `column_name_duplicate` |

The `not_hy_object` row follows the text the M6c run 3 read accepted (H-33): a table with no record of its source names, one that did not come from `hy()` or that `to_flownetwork()` returned (Edge cases). The `hy_flownetwork` clause D3-144 removed does not return.

## References

- `R/hy.R` (`hy_reverse()`, `hy()`, `is.hy()`); `R/00_hydroloom.R` (`hy_classes`); `R/align_names.R`.
- `inst/extdata/hy_vocab.json`, the `aliases` and their `source` tags (S-2).
- NHDPlus Version 2 User Guide (McKay and others, 2012): the NHDPlusV2 attribute names (`COMID`, `ToCOMID`, `StartFlag`, `TerminalFl`) that the `nhdplus` aliases restore, and the 0 written at a terminal that the worked example follows.
- SPEC I-5, I-6, I-14, A-4, A-5, A-8, A-9, A-16, A-17.
- USGS, USGS hydrofabric data theme, section "Hydrofabric datasets", which describes NHDPlusV2, NHDPlusHR, and 3DHP, the datasets whose attribute names the `nhdplus`, `nhdplushr`, and `3dhp` alias sets restore: https://water.usgs.gov/themes/hydrofabric/.

## Worked example

Fixture `fixtures/hy_reverse_renamed.gpkg`, aspatial, three rows:

| ID | toID | extra |
| --- | --- | --- |
| 1 | 2 | a |
| 2 | 3 | b |
| 3 | missing | c |

`hy()` maps `ID` to `id` and `toID` to `toid`, fills the missing `toid` with 0, and leaves `extra`. The 0 follows the NHDPlusV2 convention of 0 at a terminal, which I-5 adopts as the reserved value for integer identifiers. `hy_reverse(hy(x))` returns a tibble:

| ID | toID | extra |
| --- | --- | --- |
| 1 | 2 | a |
| 2 | 3 | b |
| 3 | 0 | c |
