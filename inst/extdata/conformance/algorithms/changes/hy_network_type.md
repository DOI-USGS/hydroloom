# hy_network_type: Changes

The dated history of `hy_network_type.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior. Gap
  with SPEC A-16 and A-2, which give "one of the four pattern names": R also returns
  `"hy"` and `"not a hydroloom object"`; A-9 keeps R's values. Python returns `"hy"` for
  a frame that matches no pattern and never `"not a hydroloom object"`, since it
  computes the pattern from columns after the `as_hy` alignment rather than reading a
  class. No ROADMAP §4 change alters the value: I-2 changes identifier types, not the
  column set or `id` repetition, and the A-10 condition class applies to the
  representation errors whose text quotes this value, not to this function.
- 2026-10-26, suite 0.1.0: hydrology review round. Definition says what "dendritic"
  and the optional `upmain`/`downmain` mean for the value, glosses a repeated `id` as a
  divergence, and states that the value does not tell flowlines from catchments; the
  divergence attribute pair and the 3DHP and NHDPlusHR cases are added; the
  `name_alias_ambiguous` row is added (D3-60). Behavior is unchanged.
- 2026-10-27, suite 0.1.0, M3 close: D3-28's plan edit gives `"hy"` in SPEC A-2 and the
  A-16 table, which closes the gap the 2026-10-25 line records for that value; the sixth
  R value stays R-only. D3-07 (ROADMAP §4 identifier-ingest row, I-2): a non-whole
  floating-point identifier raises `identifier_not_whole` in `as_hy`, and so in
  `representation` (Remedies). D3-130: Python raises `RepresentationError` on a table with
  no `id` column, where R's `hy()` warns and gives `"hy"` (Preconditions, Postconditions,
  Edge cases, Remedies). D3-146: Remedies texts aligned with `remedies.json`. H-08: the
  NHDPlusV2 PlusFlow table is cited.
- 2026-10-28, suite 0.1.0, M3 close unit 2: H-01, H-02 applied. Remedies says the R
  warning and raise come from `hy()` in `prepare`, not from `hy_network_type`, and the
  `identifier_not_whole` row covers R `hy()` too; the `identifier_mixed_type` fix reads
  "before the call". Behavior is unchanged.
- 2026-10-28, suite 0.1.0, M3 close run 2 sweep: the I-2 clause of the ROADMAP §4
  identifier-ingest row has landed in R `hy()`: an infinite identifier raises
  `identifier_not_finite` (I2-3, key drafted under D3-180), in `prepare` in R and in
  `representation` in Python (Remedies row added); `hy_network_type` itself is unchanged.
  Cases `hy_network_type_new_hope_shuffled` (D-7) and `hy_network_type_no_id` (H-03) are
  named where the description states their rule. Remedies drops its dated wording
  (D3-159, D3-172). H-05: under D3-147, R's `no_id_column` becomes an error in M6, with
  the ROADMAP §4 row "Error text from the per-function `remedies` table" (A-10); R's
  `hy()` then raises on a table with no `id`, as Python does, case
  `hy_network_type_no_id` becomes an error case, and the Postconditions exclusion of
  tables on which `hy()` warns `no_id_column` falls away.
- 2026-11-03, suite 0.1.0, M5 run 2 unit 2, REVIEW_11022026 item 3 (SP-03, SP-04; P-1):
  Preconditions are the section corrected. Python's `representation` aligns names and
  types `id`, as Algorithm step 1 reads, and validates no edge: a repeated (`id`, `toid`)
  pair, a non-whole, infinite, or mixed-type `toid`, `fromnode`, or `tonode`, the
  `upmain`/`downmain` invariants, and a flag not coded 0/1 do not raise or warn here.
  Remedies lists the name-alignment rows `column_name_duplicate` and `column_name_empty`,
  narrows the identifier rows to `id`, and states which `as_hy` conditions are not
  checked. Postconditions qualify `representation(as_hy(network))` by what `as_hy`
  accepts; Edge cases add the non-whole node value. REVIEW_11022026 item 4 (SP-07,
  SP-S3; B-1): a missing `id` value raises `id_missing` (Preconditions, Edge cases,
  Remedies; key agent-drafted for the M6 read).
- 2026-11-03, suite 0.1.0, M5 run 2 unit 2 fix round: S-01, the Definition sentence and
  the R-equals-Python Postcondition hold when `id` has no missing value. S-02, the
  Preconditions list of unvalidated edge values reads "non-whole, infinite, or of mixed
  type", as the 2026-11-03 line above now does. S-06, the `identifier_not_whole` and
  `identifier_not_finite` Remedies rows scope the column per language. H-02, the
  `id_missing` fix leads with giving each row its identifier and says that dropping rows
  removes their area from accumulated values (Remedies, mirroring the `remedies.json`
  draft).
- 2026-11-05, suite 0.1.0, M6a run 1 unit 2, ROADMAP §4 S-6 row and §4 `id_missing` row
  (RULES B-1, D3-191, D3-57, D3-209): R's `hy()` raises `id_toid_pair_repeated` and
  `id_missing`, so the duplicated-row and missing-`id` Edge cases say R has no value, and
  the Remedies row and note name the R raise. Case `hy_network_type_duplicated_edge`,
  whose `prepare: hy` neither harness can run, is dropped and its layer deleted (BACKLOG
  M6 row); the raise is `hy_duplicated_edge_pair_repeated` under `hy`. No binding change.
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to
  `remedies.json` after the M6c run 3 read; no binding change.
