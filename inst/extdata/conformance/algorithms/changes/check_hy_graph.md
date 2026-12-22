# check_hy_graph: Changes

The dated history of `check_hy_graph.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior and the
  D-8 change (ROADMAP §4, M3): strongly connected components always run, `loop_check` is
  removed, and cycle rows carry `row`, `component`, and `reciprocal` in input order in
  place of today's `toid_check` join ordered by `toid`. Cases capturing today's cycle
  result and every `loop_check` case carry `changes_with: D-8`; the `loop_check` cases
  are dropped, not regenerated. A-16 has no row for this function; the signature follows
  R (A-9). A-10's "returns a table" is read as "returns problem rows, never raises on
  them"; `TRUE` on a clean network is kept in both languages. R does not convert a
  node-topology input as Python does (A-3).
- 2026-10-26, suite 0.1.0: review fixes. Duplicated edge stays `TRUE`, S-6 not applied
  (D3-57); node-input limits stated (D3-58); flownetwork `sort_network` route named as
  not calling the check (D3-55); Remedies rows split one per fix; a fixture for a
  divergence with its minor branch absent; `divergence_fraction` reference.
- 2026-10-26, suite 0.1.0: remedies pass. Preconditions give R's stop on a table with no
  `toid` as the D-8 text ("check_hy_graph requires toid"), raised as
  `hydroloom_representation_error`, in place of the dplyr error (D3-88). No behavior
  change.
- 2026-10-28, suite 0.1.0: M3 close. D3-54 (ROADMAP §4, D-8 row): the cycle result
  drops `row`; Signature, Algorithm step 7, Postconditions, and the worked example
  restated. D3-41 (ROADMAP §4, D-8 row): `sort_network()` and `make_index_ids()` call the
  check on the flownetwork route too, so `loop2` and `flownetwork_cycle` stop with
  `network_cycle` there. D3-45 supersedes D3-58: no conversion of a node table in
  either language, `needs_topo` in both, and the divergence check runs before the `toid`
  requirement so node-table cases share. D3-75: the "almost always" sentence replaced by
  what `reciprocal` marks. D3-47: A-16 now carries this signature. D3-146: Remedies
  conditions and fixes aligned with `remedies.json`.
- 2026-10-28, suite 0.1.0: unit-2 fixes H-01, H-02, H-05. H-01 (D3-57, D3-166): a
  repeated (`id`, `toid`) pair is listed in the result, Python from its first release
  and R in M6; Postconditions and Edge cases restated, the `duplicated_edge` case keeps
  R's `TRUE`. H-02: the node-table fix is `add_toids(return_dendritic = FALSE)` in
  Preconditions and Remedies. H-05: the `reciprocal` sentence in Definition.
- 2026-10-28, suite 0.1.0: M3 close-out run 2. D3-160 (ROADMAP §4, D-8 row; R change
  in this run): the divergence result drops `row` as the cycle result did (D3-54), so
  Signature item 2, Algorithm step 2, and Postconditions say neither result carries it.
  D3-159, D3-172: text dating behavior ("today", "after D-8") restated in present tense;
  the flownetwork call of D3-41 is stated as landed. The 1.3.0 behavior the earlier text
  carried is recorded here only: the cycle test was a reciprocal-pair join returning
  `toid_check` ordered by `toid`, which found two-flowline cycles and self-loops and
  missed longer cycles (`three_cycle` returned `TRUE`), and `loop_check = TRUE` ran a
  headwater walk that warned and, on `loop2`, reported three rows on no cycle. D3-146:
  Remedies states the key kinds and classes and lists the `remedies.json` fields left
  for M6 (H-03, D3-153). The quoted `needs_topo` R text in Preconditions is replaced by
  the key (A-10). References give `check_cycles_internal()`, `scc_labels()`, and the
  flownetwork callers.
- 2026-10-29 (M3 close run 3, reader round D3-201): H-01 in part (Algorithm step 1 for
  Python reads `as_hy` without the repeated-pair raise; Signature says the shape of
  repeated-pair rows is open, D3-209; the `component` Postcondition is qualified to rows
  on a cycle), H-02, H-03 (description part), H-04 (rows counted, from
  `check_divergence_internal()`), H-05, H-06 (exact comparison, from
  `check_divergence_internal()`), H-07, H-08 (the divergence table keeps the input's
  class, as R does).
- 2026-10-29 (M3 close run 4): D3-213 (R change in this run): the divergence check counts
  each `id` once per `fromnode`, in the counts of checks 2 to 4 and the sum of check 6, so
  a flownetwork with correct coding passes; case
  `check_hy_graph_divergence_attribute_flownetwork_divergence_check`. Both result tables
  are the class `hy()` gives the subset. Definition and Signature restated.
- 2026-10-30 (M3 close run 4): D3-209: a repeated (`id`, `toid`) pair returns its own
  table, `id` and `toid`, one row per distinct pair, checked after the divergence check
  and before the cycle check; Python from its first release, R in M6 (D3-166). Signature
  gives four return values in check order, Algorithm gains step 3, and Postconditions
  and Edge cases restated; the `component` Postcondition is stated for the cycle result.
- 2026-11-05 (M6a run 1 unit 1; R change, ROADMAP §4 S-6 row, D3-166, D3-209): R returns
  the repeated-pair table, checked after the divergence check and before the cycle check,
  as Python does. Signature item 3, Algorithm step 3, Postconditions, and the duplicated
  row edge case restated as landed. `sort_network()` and `make_index_ids()` run the cycle
  check alone, so their stop on a cycle is unchanged. Case
  `check_hy_graph_duplicated_edge` regenerates to the one-row pair table and is shared:
  not a B-5 raise, so R closes under B-3 and no `[python]` case is added (P-5
  2026-11-04).
- 2026-11-09, suite 0.1.0, M6c run 3 unit 4 (D3-146; RULES P-2): Remedies aligned to
  `remedies.json` after the M6c run 3 read; no binding change.
- 2026-12-11, suite 0.1.0, M6h run 3 unit 1 (REVIEW_12102026-M6h-run2 item 1; M6h run 2
  unit 1 hydro H-08): the `needs_topo` pointer reads "the key's `r_text`", as the key has
  one entry; no binding change.
- 2026-12-11, suite 0.1.0, M6h run 3 unit 4 (BACKLOG M6, the `divergence` labels row; SPEC I-16; ROADMAP §4, the `divergence` labels row; RULES B-2, B-4): Preconditions: a `divergence` label of `hy_vocab.json` is read as its code on ingest, so check 1 does not label it; Edge cases name `check_hy_graph_divergence_labels`.
