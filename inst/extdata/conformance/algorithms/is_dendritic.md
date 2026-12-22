---
requires:
  pattern: [any]
  columns: []
  via: {}
---

# is_dendritic

## Signature

R: `is_dendritic(x, validate_data = TRUE)`. Python: `is_dendritic(network, *,
validate_data=True)` (SPEC A-16; A-9 keeps the R argument).

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | a table; any representation or none | none |
| `validate_data` | `flag`: R `logical` length one, Python `bool` | `TRUE` / `True` |

Returns one value of vocabulary type `flag`: R `logical` of length one, never `NA`;
Python `bool`. The expectation is the S-7 scalar layer: one row, one column named
`value`, compared `exact`. A case on a fixture that trips a Preconditions condition
raises with its key (`id_toid_pair_repeated`, `id_missing`, `no_id_column`,
`identifier_not_whole`, `identifier_not_finite`, `flag_value_not_binary`, and, from
alignment, `name_alias_conflict`; Python also `identifier_mixed_type` and
`validate_data_not_bool`) and stores no
layer. Every other case stores a layer.

Roxygen gives the argument and return prose: "Checks whether the network contains any
divergences"; `x` "data.frame or hy object to test"; `validate_data` "If `TRUE`
(default), also checks for duplicated ids and for flowlines that share a `fromnode`. In
R, if `FALSE`, only checks the `divergence` column (fast)"; returns "logical. TRUE if the
network is dendritic."

No kernel is involved (K-1, K-11).

## Preconditions

None. The function accepts any table, including a zero-row table and one in source
names; `requires` is `[any]`. Both languages align names first (RULES B-4, D3-29,
D3-197): R calls `align_names()` on input that is not `hy()` output, and Python calls
`as_hy`, as `representation` does (D3-34). A table in source names (`COMID`, `ToCOMID`,
`Divergence`) is read under the hydroloom names alignment gives its columns, and
alignment raises what it raises on its own (`name_alias_conflict`).

After alignment the ingest conditions stop, in this order: R's `hy()` raises the second
to fifth the same way, and Python's `as_hy` raises all five (D3-29, RULES B-3):

1. no `id` column (`no_id_column`, a representation error, D3-130), where R's `hy()`
   still warns (ROADMAP §4 `no_id_column` row);
2. an identifier column, `id` first and then the other vocabulary identifier terms
   (`toid`, `fromnode`, `tonode`, and the rest), holding a number with a fractional part
   (`identifier_not_whole`, D3-07) or an infinite number (`identifier_not_finite`,
   I2-3), naming the column and the rows by position; the missing-`id` check comes after
   the `id` column's two and before the other columns';
3. a missing `id` value (`id_missing`, naming the rows by position, RULES B-1, I-12);
4. a flag column (`terminal_flag`, `start_flag`, `upmain`, `downmain`) holding a
   missing value or a value other than 0, 1, `TRUE`, `FALSE` (`flag_value_not_binary`,
   naming the column and the rows by `id`, RULES B-1);
5. a repeated (`id`, `toid`) pair (`id_toid_pair_repeated`, S-6, D3-57).

Each holds for both values of `validate_data`, since each is a data error, not a
divergence. `hy()` output has passed the same checks and R reads it as it stands.
Python also raises `identifier_mixed_type`, which is Python only. No representation
check and no conversion is applied. For its answer it reads five columns when present,
by their hydroloom names: `divergence`, `toid`, `id`, `fromnode`, and `tonode`. A
`divergence` label `hy_vocab.json` gives its codes, "none", "main", or "minor", is read
as that code, 0, 1, or 2, on ingest (SPEC I-16): R reads it so on input that is not
`hy()` output, after the flag check, as `hy()` does, and Python in `as_hy`.

`validate_data` must be a single `TRUE` or `FALSE`. R stops with the base error
"missing value where TRUE/FALSE needed" on `NA`, and only when the divergence test has
not already returned; that error is not a hydroloom condition and stays outside A-10.
Python requires `bool` and raises `validate_data_not_bool` on any other value, such as
`None`, `0`, `"no"`, or `nan`, which it would otherwise read by its truth value (SPEC
A-10, BACKLOG M6d).

## Definition

The result is `FALSE` when any of these holds, and `TRUE` otherwise:

1. a `divergence` column is present and holds at least one value equal to 2 (a minor
   path leaving a divergence, NHDPlus coding: 0 none, 1 main, 2 minor); missing values
   are ignored;
2. `validate_data` is true, a `toid` column is present, and `id` repeats (the
   flownetwork pattern, I-6, where a flowline with two downstream connections has two
   rows);
3. `validate_data` is true, no `divergence` value is 2, `fromnode` and `tonode` are both
   present, and two flowlines with different `id` share a `fromnode` (the node form of a
   divergence, A-2 `hy_node`, where two flowlines leave one node). A missing
   `fromnode` is no node, so it matches nothing; rows that repeat one flowline's `id`
   and `fromnode` count as one flowline.

The answer is about what the table records, not about the river. A node-topology table
(`fromnode`/`tonode`, unique `id`) whose divergences are encoded only by a shared
`fromnode` is `FALSE` by rule 3, whether it has no `divergence` column (cases
`is_dendritic_node_split` and `is_dendritic_divergence_no_attribute`) or one that holds
no 2 (cases `is_dendritic_node_split_divergence_missing`, all missing, and
`is_dendritic_node_split_divergence_zero_one`, 0 and 1 only). A `divergence` column with
no 2 does not say which channel of a split is minor: an all-missing column records
nothing, and a 0 on either channel leaving the split, or a 1 on both, is a broken
coding, so the shared `fromnode` decides (RULES B-1). Where a `divergence` value is 2, rule 1 answers. An NHDPlusV2 table
after `hy()` is `hy_topo`, with unique `id` and a `toid` graph that is a tree, and it is
`FALSE` because its minor-path flowlines keep `divergence` 2 (case
`is_dendritic_new_hope`). A table in source names gets the answer for the aligned table
in both languages (case `is_dendritic_new_hope_source_names`, `FALSE`, D3-197). The
`dendritic` attribute that R's `hy()` sets is not read.

## Algorithm

0. R, input that is not `hy()` output: align names (`align_names()`), then stop on the
   Preconditions conditions in their order: no `id` column (`no_id_column`); a
   fractional or infinite identifier (`identifier_not_whole`, `identifier_not_finite`)
   and a missing `id` value (`id_missing`), through `hy()`'s identifier ingest; a
   missing flag value or one other than 0 or 1 (`flag_value_not_binary`), through
   `hy()`'s flag ingest; and,
   with `id` and `toid` columns, two rows that repeat an (`id`, `toid`) pair
   (`id_toid_pair_repeated`). Python raises all five in `as_hy`.
1. If `divergence` is a column and any non-missing value equals 2, return `FALSE`.
2. If `validate_data`, `toid` is a column, and any `id` value is a repeat of an earlier
   one, return `FALSE`. That step 1 ignores a missing `divergence` is captured behavior
   stated in Edge cases, not a tie rule (reader round H-05).
3. If `validate_data`, and `fromnode` and `tonode` are columns: take the distinct (`id`,
   `fromnode`) rows, drop those whose `fromnode` is missing, and return `FALSE` if any
   `fromnode` value repeats. Step 1 has already returned where a `divergence` value is
   2, so this step reads a table with no `divergence` column and one whose column holds
   no 2 alike.
4. Return `TRUE`.

No tie rule applies. Step 3's sentinel binds: a missing `fromnode` is no node and is
never a repeat (case `is_dendritic_node_missing_fromnode`). The result does not depend on
row order (D-7); case
`is_dendritic_new_hope_shuffled` holds the same value as `is_dendritic_new_hope` on the
permuted rows of `new_hope_shuffled.gpkg`. No CSR index is built.

## Postconditions

- The result is a single non-missing logical (R) or `bool` (Python).
- The result is unchanged by any permutation of the input rows (D-7).
- `is_dendritic(x, validate_data = TRUE)` implies `is_dendritic(x, validate_data =
  FALSE)`: setting `validate_data` false can only turn `FALSE` into `TRUE`.
- If `divergence` is present and contains 2, the result is `FALSE` for both values of
  `validate_data`.
- If `divergence` is absent or holds no 2, the result with `validate_data = FALSE` is
  `TRUE`.
- With `validate_data` true, a table with `toid` is `FALSE` whenever its representation
  is `hy_flownetwork` (A-2).
- With `validate_data` true, a table with `fromnode` and `tonode` is `FALSE` whenever two
  flowlines with different `id` share a non-missing `fromnode`, whether or not it has a
  `divergence` column.
- For an input that passes the Preconditions, the result is unchanged by adding,
  removing, or changing any column other than `divergence`, `toid`, `id`, `fromnode`,
  and `tonode`, and other than those that name alignment maps to them.
- The input is not modified (A-8).

## Complexity

O(n) time: one pass over `divergence`, one hash pass over `id`, and one over the
(`id`, `fromnode`) rows. O(n) space for the repeat tests, O(1) otherwise.

## Edge cases

- One flowline: `TRUE`, unless its `divergence` is 2.
- No connections (all terminals): `TRUE`; `toid` values are not read.
- Divergence in flownetwork form (a repeated `id` with distinct `toid` values, I-6): `FALSE`
  with `validate_data` true; `TRUE` with it false when there is no `divergence` 2.
- Duplicated edge (the same `id`/`toid` pair listed twice, S-6 `duplicated_edge.gpkg`): a
  data error, not a divergence. S-6 places the raise on a repeated (`id`, `toid`) pair in
  the ingest step, `hy()` (Python `as_hy`), and `is_dendritic` raises it in both languages
  and for both values of `validate_data` (`id_toid_pair_repeated`, D3-57, ROADMAP §4 S-6
  row): cases `is_dendritic_duplicated_edge` and
  `is_dendritic_duplicated_edge_no_validate` assert the error. The NextGen table
  `sort_network_dups.gpkg` repeats three (`id`, `toid`) pairs and no other `id`, so under
  D3-57 the fixture is the defect: the shared cases `is_dendritic_sort_network_dups` and
  `is_dendritic_sort_network_dups_no_validate` read its distinct rows,
  `sort_network_dups_distinct.gpkg`, whose `id` is unique, and both are `TRUE` (D3-210).
  The raise case on `sort_network_dups.gpkg` is `hy_sort_network_dups_pair_repeated`
  (M5 run 4 unit 4).
- Divergence shown only by a shared `fromnode` in a node table with no `divergence`
  column (`divergence_no_attribute.gpkg`, case `is_dendritic_divergence_no_attribute`;
  `is_dendritic_node_split.gpkg`, case `is_dendritic_node_split`;
  `new_hope_no_divergence.gpkg`, case `is_dendritic_new_hope_no_divergence`, where the
  83 shared `FromNode` values are the nodes above the 83 `Divergence` 2 rows of
  `new_hope.gpkg`): `FALSE` by
  Definition rule 3, which landed for `add_divergence` (BACKLOG M6, D3-34). With
  `validate_data` false the test is skipped and the result is `TRUE`
  (`is_dendritic_node_split_no_validate`). `print()` on a `hy_node` calls
  `is_dendritic(x, validate_data = FALSE)`, so it still prints such a table as
  dendritic.
- A `divergence` column that is present and holds no 2 (all missing, or only 0 and 1)
  beside two flowlines that share a `fromnode`: `FALSE` under `validate_data` true, by
  Definition rule 3, since the column does not say which channel is minor and the node
  columns record a split (RULES B-1; cases `is_dendritic_node_split_divergence_missing`,
  all missing, and `is_dendritic_node_split_divergence_zero_one`, 0 on one channel and 1
  on the other). With `validate_data` false the test is skipped and the result is
  `TRUE` (`is_dendritic_node_split_divergence_zero_one_no_validate`).
- Missing `fromnode` on two flowlines that join below (`is_dendritic_node_missing_fromnode`):
  `TRUE`; a missing `fromnode` is no node.
- 3DHP `divergence` (`new_hope_3dhp.gpkg`, case `is_dendritic_new_hope_3dhp`): read as
  NHDPlus 0/1/2 coding after alignment, in R by `align_names()`. That reading is
  unconfirmed (D3-69); if the 3DHP coding differs, the 3DHP alias carries its own values
  map (S-2) and `hy()` converts on ingest. The fixture has no `fromnode` or `tonode`
  column, and its `toid`, built from `dnhydrosequence`, follows the main path only, so
  only a `divergence` value of 2 can make it `FALSE`; whether `FALSE` is right rests on
  D3-69.
- Minor path that leaves a divergence and returns to the main stem downstream
  (`return_divergence.gpkg`): `FALSE` for both values of `validate_data`, by the
  `divergence` 2 test.
- Repeated `id` without `toid` (node topology): not a divergence by rule 2, which needs
  `toid`. With `fromnode` and `tonode`, rule 3 reads the distinct (`id`, `fromnode`)
  rows, so one flowline listed twice from one node is `TRUE`, and the result is `FALSE`
  only where two flowlines with different `id` leave one node.
- No `id` column: both languages stop with `no_id_column` after alignment (case
  `is_dendritic_no_id_column`, a node table with `fromnode` and `tonode` only), where
  R read `fromnode` alone before M6b run 4 unit 4. R's `hy()` warns on the same table.
- Identifier and flag values `hy()` refuses: both languages stop with its key (cases
  `is_dendritic_identifier_not_whole`, `COMID` 3.5; `is_dendritic_identifier_not_finite`,
  `COMID` `Inf`; `is_dendritic_flag_value_not_binary`, `TerminalFl` 2), naming the column
  and the rows as `hy()` does.
- Missing `divergence` value: ignored. Missing `id` values: both languages stop with
  `id_missing` after alignment, naming the rows by position, ahead of the repeated-pair
  check that two missing values with one `toid` would also trip (I-12, B-1; case
  `is_dendritic_id_missing_two`, in NHDPlus names).
- Source names: the answer is the aligned table's. `is_dendritic_new_hope_source_names`
  reads `Divergence` and is `FALSE`; `is_dendritic_repeated_id_source_names` reads
  `COMID` and `ToCOMID` as `id` and `toid` and is `FALSE` by rule 2.
- `divergence` stored as text, or coded outside 0, 1, 2: R compares with `==` against 2,
  so text `"2"` reads as minor and 3 is ignored. This is captured R behavior, not
  contract; no case. A label, such as "minor", is read as its code on ingest
  (Preconditions, SPEC I-16): `is_dendritic_divergence_labels`, with `validate_data`
  false so the shared `fromnode` does not answer, is `FALSE`, where R 1.3.0 gave `TRUE`.
- Zero-row table: `TRUE`.
- Missing weight, zero-length line, empty name: not read; `TRUE` on the S-6 fixtures.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| Python: `validate_data` not a `bool` | `validate_data_not_bool` |

`validate_data_not_bool` is Python only and was drafted in M6d run 1 unit 1 (BACKLOG
M6d, SPEC A-10) for the M6 read (RULES P-4). Beyond it the function raises and warns on
nothing of its own. In R, the stops are `hy()`'s keys,
`identifier_not_whole`, `identifier_not_finite`, `id_missing`, `flag_value_not_binary`,
and `id_toid_pair_repeated`, raised through `hy()`'s ingest helpers, and
`no_id_column`, which `hy()` warns on and `is_dendritic()` raises as a representation
error; each is checked here after alignment on input `hy()` has not read, and
alignment raises `align_names()`'s own conditions. In Python the keys `as_hy` raises
at alignment are inherited from `as_hy`. The base R error on `validate_data = NA` is
outside A-10.

## References

- `R/hy_classes.R`: `is_dendritic()`; `classify_hy()` for the repeated-`id` rule; the
  `print` methods that call `is_dendritic(x, validate_data = FALSE)`.
- `R/hy.R`: `hy()`, which sets the `dendritic` attribute by the same divergence test;
  `ingest_ids()`, `ingest_flags()`, `stop_id_missing()`, `stop_repeated_pairs()`, and
  `stop_no_id_column()`, the ingest stops. `R/align_names.R`: `align_names()`.
- `tests/testthat/test_hy_classes.R`: "is_dendritic works correctly", "is_dendritic
  detects duplicated id with toid".
- NHDPlus Version 2 User Guide (McKay and others, 2012), `Divergence` attribute coding.
- NHDPlus Version 2 User Guide, Data Model Version 2.1, March 13, 2019, the source for
  reading a shared `fromnode` as a split, by section and attribute name: PlusFlowlineVAA
  `FromNode` and `ToNode`, the points at the top and the end of each flowline; DivFracMP,
  whose rows for the paths of one divergence share one `NodeNumber`, defined as
  PlusFlowlineVAA `FromNode`; PlusFlow `NodeNumber`, the node at the bottom of
  `FromComID` and the top of `ToComID`; Appendix A, Step 6, `Fromnode`/`Tonode`.
- SPEC A-2, A-8, A-9, A-16, D-7, I-6, S-6, S-7.

## Worked example

A four-flowline table in flownetwork form, where flowline 1 divides and both branches
reach flowline 4:

| id | toid |
| --- | --- |
| 1 | 2 |
| 1 | 3 |
| 2 | 4 |
| 3 | 4 |
| 4 | 0 |

`is_dendritic(x)` is `FALSE`: `toid` is present and `id` 1 repeats, so flowline 1 has two
downstream connections. `is_dendritic(x, validate_data = FALSE)` is `TRUE`: the repeat
test is skipped and there is no `divergence` column to say which branch is minor.

With a `divergence` column the second form also finds it. Fixture
`fixtures/divergence_attribute.gpkg` codes the minor path leaving its divergence as 2, so
`is_dendritic(x)` and `is_dendritic(x, validate_data = FALSE)` are both `FALSE`;
expectation layer `is_dendritic_divergence_attribute` holds one row, `value = FALSE`.
