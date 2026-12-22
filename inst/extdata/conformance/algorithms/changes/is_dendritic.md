# is_dendritic: Changes

The dated history of `is_dendritic.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior. SPEC
  A-16 does not list `is_dendritic`; the signature follows R (A-9) with `network` first.
  No ROADMAP §4 change alters the result. The I-2 identifier ingest change alters the
  type of `id` after `hy()` but not whether it repeats, so cases that run `hy()` first
  keep their values; `is_dendritic_nhdplushr` pins this on identifiers outside 32-bit
  range.
- 2026-10-26, suite 0.1.0: review round. Worked example moved from the duplicated edge
  to a divergence; divergence and duplicated edge separated in Edge cases, with the S-6
  departure stated (D3-57); return-divergence and NHDPlusHR cases added.
- 2026-10-27, suite 0.1.0: M3 close. SPEC A-16 now lists `is_dendritic` with the
  signature above (D3-35); Signature cites it. No binding change.
- 2026-10-28, suite 0.1.0: M3 close-out sweep. No R change in this run touches
  `is_dendritic`. D-7 case `is_dendritic_new_hope_shuffled` added (D3-175, D3-177).
  Edge cases give the ROADMAP §4 M6 row for the duplicated edge (D3-57), the deferred
  node-table detection (D3-34), and the unconfirmed 3DHP coding (D3-69). No binding
  change.
- 2026-10-29, suite 0.1.0, M3 close run 3, D3-197: Python `is_dendritic` aligns names
  first (D3-34, D3-29); R does no alias lookup (Preconditions, Definition,
  Postconditions). Case
  `is_dendritic_new_hope_source_names`, which passes source names, is R-only. Open for
  M6 with D3-34: whether R `is_dendritic` aligns names too; no R change now.
- 2026-10-29 (M3 close run 3, reader round D3-201): H-01, H-03, H-04.
- 2026-10-30, suite 0.1.0, M3 close run 4, D3-210: Python `is_dendritic` raises what
  `as_hy` raises, as before. Cases `is_dendritic_sort_network_dups` and
  `is_dendritic_sort_network_dups_no_validate` read `sort_network_dups_distinct.gpkg` and
  are shared; the first moves from `FALSE` to `TRUE`. The Python raise case on
  `sort_network_dups.gpkg` lands at M5 (duplicated-edge Edge case). No binding change.
- 2026-11-03, suite 0.1.0, M5 run 4 unit 4 (RULES P-2): the duplicated-edge Edge case
  names the Python raise case on `sort_network_dups.gpkg`,
  `hy_sort_network_dups_pair_repeated`, which has landed under `hy`. No binding change.
- 2026-11-03, suite 0.1.0, M5 run 4 unit 8 fix round (SP-06): the missing-`id` Edge
  case says Python raises `id_missing` at ingest (I-12, B-1), so two or more missing ids
  counting as a repeat is R's reading. No binding change.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 2, ROADMAP §4 S-6 row (D3-57, D3-209, RULES
  B-1): `is_dendritic` no longer reads a repeated (`id`, `toid`) pair as a divergence; R
  stops with `id_toid_pair_repeated` on input that is not `hy()` output, for both values
  of `validate_data`, as Python does (Signature, Preconditions, Algorithm step 0, Edge
  cases, Remedies). Cases `is_dendritic_duplicated_edge` and
  `is_dendritic_duplicated_edge_no_validate` are raise cases `[r, python]`, their layers
  deleted. R raises no `id_missing` here, since it reads `id` without `hy()` (BACKLOG M6).
  Fix round: Preconditions scope R's pair stop to hydroloom-named `id` and `toid`
  columns, as step 0 does (S-07); hy.md scopes its Signature flag sentence (H-01) and
  states the R and Python `toid` fill difference for the pair check (S-05).
- 2026-11-07, suite 0.1.0, M6b run 3 unit 6, the two BACKLOG M6 `is_dendritic` rows the
  maintainer decided 2026-11-05 (D3-34, D3-197, M6a run 1 unit 2; RULES B-1, B-4; ROADMAP
  §4 M6 rows): R aligns names first and stops on a missing `id` (`id_missing`) before the
  pair check, as Python does; Definition rule 3 makes a node table whose divergences show
  only as a shared `fromnode`, with no `divergence` column, `FALSE` under `validate_data`
  true, a missing `fromnode` being no node (Signature, Preconditions, Definition,
  Algorithm, Postconditions, Edge cases, Remedies). `is_dendritic_divergence_no_attribute`
  and `is_dendritic_new_hope_source_names` move from `TRUE` to `FALSE`, and the second is
  shared, its `r_only` dropped. New cases `is_dendritic_node_split`,
  `is_dendritic_node_split_no_validate`, `is_dendritic_node_missing_fromnode`,
  `is_dendritic_repeated_id_source_names`, `is_dendritic_id_missing_two`. Fix round
  (hydro H-01 to H-03): new cases `is_dendritic_new_hope_no_divergence` (`FALSE`) and
  `is_dendritic_node_split_divergence_missing` (`TRUE`); Edge cases state a present
  `divergence` column with no 2 beside a shared `fromnode`; References cite the User
  Guide node numbering. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 3 housekeeping (RULES P-2): the 3DHP Edge case says R
  reads `divergence` after `align_names()`, as unit 6 made it. No binding change.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 1 (REVIEW_11072026-M6b-run3 Citations needed):
  References cite the NHDPlusV2 User Guide by section and attribute name, with no page.
  No binding change.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 4, the two BACKLOG M6 `is_dendritic` rows
  ("returns `TRUE` where a `divergence` column holds no 2", M6b run 3 unit 6 hydro H-02,
  RULES B-1; "R `is_dendritic()` checks only two of the ingest conditions", M6b run 3
  unit 6 builder, RULES B-3; ROADMAP §4 M6 rows): Definition rule 3 is read whenever no
  `divergence` value is 2, so a node table whose `divergence` column holds no 2 beside a
  shared `fromnode` is `FALSE` under `validate_data` true; R stops on every ingest
  condition Python raises, `no_id_column`, `identifier_not_whole`,
  `identifier_not_finite`, and `flag_value_not_binary` beside `id_missing` and
  `id_toid_pair_repeated` (Signature, Preconditions, Definition, Algorithm,
  Postconditions, Edge cases, Remedies). `is_dendritic_node_split_divergence_missing`
  moves from `TRUE` to `FALSE`. New cases `is_dendritic_node_split_divergence_zero_one`
  (`FALSE`), and the raise cases `is_dendritic_no_id_column`,
  `is_dendritic_identifier_not_whole`, `is_dendritic_identifier_not_finite`,
  `is_dendritic_flag_value_not_binary`. Fix round (hydro H-01 to H-06): new case
  `is_dendritic_node_split_divergence_zero_one_no_validate` (`TRUE`); the 3DHP Edge case
  drops the passed M5 deadline and says only `divergence` 2 can make that fixture
  `FALSE`; the Signature raise keys name `name_alias_conflict` and
  `identifier_mixed_type`; Algorithm step 0 names the missing flag value; Definition
  names the broken codings.
- 2026-12-05, suite 0.1.0, M6d run 1 unit 1 (BACKLOG M6d, M6b run 4 unit 5 spec S-01;
  SPEC A-10): Python raises the drafted key `validate_data_not_bool` on a
  `validate_data` that is not a `bool` (Signature, Preconditions, Remedies); R's base
  error on `NA` stays outside A-10. New raise case
  `is_dendritic_validate_data_not_bool_python`, Python only.
- 2026-12-11, suite 0.1.0, M6h run 3 unit 4 (BACKLOG M6, the `divergence` labels row; SPEC I-16; ROADMAP §4, the `divergence` labels row; RULES B-2, B-4): Preconditions: a `divergence` label of `hy_vocab.json` is read as its code, R on input that is not `hy()` output after the flag check and Python in `as_hy`; Edge cases name `is_dendritic_divergence_labels` (`validate_data` false, `FALSE`, where 1.3.0 gave `TRUE`).
