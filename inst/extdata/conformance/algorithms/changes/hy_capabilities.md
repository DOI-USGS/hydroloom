# hy_capabilities: Changes

The dated history of `hy_capabilities.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior (a
  named logical vector) and stating the ROADMAP §4 change A-4: `hy_capabilities()`
  returns the (`function`, `available`, `via`) frame from a hand-written code table,
  with a testthat test asserting each entry for a manifest function equals that
  function's `requires`. Each case's manifest comment names `changes_with: A-4`; the
  annotation itself is stripped under D3-14, and the A-4 step regenerates the layers in
  the frame shape. Gap with SPEC A-4 and A-16, which
  give `hy_capabilities(x)` and `capabilities(network)`: R has `include_conversions =
  FALSE`, which A-9 keeps on both sides.
- 2026-10-26, suite 0.1.0: review round. The code table takes the phase-1 entries from
  their descriptions, so `sort_network`, `add_topo_sort`, and `check_hy_graph` accept
  `hy_flownetwork` after A-4 (D3-42); Definition states that `available` tests shape,
  not data or argument-named attributes; edge cases for a divergence and for a node
  table without `divergence`.
- 2026-10-26, suite 0.1.0: A-4 landed (`c215e3a`). Hydroloom 1.3.0 returned a named
  logical vector with the same names in the same order (expectation layer `name`,
  `value`, D3-13), built from class and column flags, and with `include_conversions =
  TRUE` set the rows with a `hy_node` via entry on a node input and those with a
  `hy_topo` via entry on a topo input. It reported `sort_network`, `add_topo_sort`, and
  `check_hy_graph` unavailable on a flownetwork. R now walks the `hy_requires` code
  table and returns the frame; all layers were regenerated in the frame shape.
- 2026-10-28, suite 0.1.0: per D3-31 and D3-89, Python `capabilities(network)` takes no
  `include_conversions` argument, as SPEC A-4 and A-16 give it; R keeps the argument.
  The cases that pass `include_conversions = TRUE` stay R only. This closes the A-4 and
  A-16 gap the first entry recorded; the argument now differs between the languages,
  which A-9 does not exempt (D3-31).
- 2026-10-28, suite 0.1.0: M3 close unit 2, H2-01 to H2-03. Python `capabilities` never
  raises; a table with no `id` column has no representation (D3-167). The A-9 gap is
  named in the entry above; the `include_conversions = TRUE` statements in the worked
  example and edge cases are marked R only.
- 2026-10-28, suite 0.1.0: M3 close-out sweep (D3-159, D3-172). Signature, Definition,
  Algorithm, and Postconditions state the A-4 frame in present tense; the 1.3.0 vector
  and steps move to the A-4 entry above. Roxygen quotations follow the current
  `@description`. D-14 is no longer cited, since row order is the code table's (A-4),
  not the input's (decision 7a, D3-177). Algorithm names the D-7 case
  `hy_capabilities_new_hope_node_shuffled`; Edge cases name the zero-row cases
  (H2-04) and the D3-57 ingest raise on a repeated pair. References drop the removed
  testthat name and add `test-conformance-capabilities.R`. No R change in this run
  touches the function.
- 2026-10-29, suite 0.1.0, M3 close run 3, D3-196: on a raw table with a repeated
  (`id`, `toid`) pair, Python `capabilities` returns the `hy_flownetwork` answer and does
  not raise (Preconditions, Edge cases, Remedies).
- 2026-10-29 (M3 close run 3, reader round D3-201): H-02, H-05, H-06, H-07.
- 2026-10-30, suite 0.1.0, M3 close run 4, D3-215: the two `sort_network_dups` cases
  read `sort_network_dups_distinct.gpkg`, which has unique `id` and is `hy_topo`; the
  Divergence edge case keeps `loop2.gpkg` only, and a new edge case states the
  `hy_topo` answer on the distinct NextGen table.
- 2026-11-03, suite 0.1.0, M5 run 4 unit 2 (REVIEW_11032026-run3 item 2, RULES P-1): the
  `add_toids` code-table entry drops its `hy_topo: make_node_topology` via, since
  `add_toids` stops a table that has `toid` (`toid_already_present`). Definition, the
  NextGen edge case and the worked example now give three node rows with
  `via = "make_node_topology"` on a topo input; the regenerated layers are named in the
  M5 Log entry for the unit. No binding section changes.
- 2026-11-04, suite 0.1.0, M5 run 5 unit 1 (REVIEW_11042026 item 2, RULES B-4, P-1):
  the Postcondition on row order states each language's order, R's `hy_requires` order
  and Python's function-name order. The 14 shared cases carry
  `r_only: hy_capabilities.md §Algorithm`, and each has a `generator: [python]` case on
  the same fixture and `args`, id ending `_python`.
- 2026-11-04, suite 0.1.0, M5 run 5 unit 2 (SP-01, SP-02, RULES P-2): the worked
  example's fifteen are stated as R's code table, and Edge cases open with a sentence
  that their row counts and named rows refer to `hy_requires`, with Python reporting
  only its `@requires` registry rows (B-4). No binding section changes.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 2, ROADMAP §4 S-6 row (D3-57, D3-209, RULES B-1): R `hy()` raises `id_toid_pair_repeated` at ingest, as Python does. Cases `hy_capabilities_duplicated_edge` and `hy_capabilities_duplicated_edge_conversions`, whose `prepare: hy` now raises in both harnesses, are dropped and their layers deleted; the duplicated-row and divergence Edge cases are restated. No binding change.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 4 (A-4, BACKLOG M6 code-table row, the `to_flownetwork` row only; RULES P-2): the `to_flownetwork` row of the code table is `algorithms/to_flownetwork.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy_flownetwork` patterns with `divergence` and `levelpath`, in place of 1.3.0's `hy_leveled` with `divergence`. The `to_flownetwork` row of the `new_hope` node and topo cases becomes available; no binding section changes.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 5 (A-4, BACKLOG M6 code-table row, the `to_flownetwork` row; RULES P-2): the `hy_flownetwork` Postcondition, made false by the unit 4 code-table row, names `to_flownetwork` as available on a flownetwork carrying `divergence` and `levelpath`; the `loop2.gpkg` Edge case says why it is not available there. No case or layer changes: no case runs `hy_capabilities` on a flownetwork with those columns.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 1 (BACKLOG M6 row from M6a run 1 unit 2; S-6, RULES B-4, P-1): cases `hy_capabilities_duplicated_id` (`r_only: hy_capabilities.md §Algorithm`) and `hy_capabilities_duplicated_id_python` (`generator: [python]`) run `hy_capabilities` on a valid flownetwork read through `hy()`, `hy_duplicated_id.gpkg`, in place of the dropped `hy_capabilities_duplicated_edge`; the divergence Edge case lists them. Fifteen shared cases now carry `r_only: hy_capabilities.md §Algorithm`. No binding section changes.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 2 (A-4, BACKLOG M6 code-table row, the flownetwork `make_node_topology` via key, D3-70, H-10; RULES P-1, P-2): the `make_node_topology` row is `algorithms/make_node_topology.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with no via, in place of `hy_topo` with `hy_node: add_toids`, a conversion whose result keeps `fromnode` and `tonode` and so stops with `node_topology_present`. The `add_divergence`, `add_return_divergence`, and `subset_network` rows gain `hy_flownetwork: make_node_topology`. The `hy_flownetwork` Postcondition and the Divergence Edge case are restated to match. R layers regenerated: `make_node_topology` loses `via` `add_toids` on `hy_capabilities_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, `_node_bare`, and also `available` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`; on `hy_capabilities_duplicated_id`, `make_node_topology` becomes available and the three `hy_node` rows take `via` `make_node_topology`. No Python layer changes: Python's registry has no `make_node_topology` row yet.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 4 fix round (style S-08; RULES P-2): the Definition sentence on `FALSE` rows names a flownetwork carrying `fromnode` and `tonode`, on which `subset_network` runs natively while its row reports it unavailable. No binding section, case, or layer changes.
- 2026-11-06, suite 0.1.0, M6a run 2 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the code table gains a `get_bridge_flowlines` row, `algorithms/get_bridge_flowlines.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: to_flownetwork`; R 1.3.0 had no row. The Postcondition on `via` admits `to_flownetwork`; the `hy_flownetwork` Postcondition lists `get_bridge_flowlines`; the worked example's counts become sixteen and nineteen, the Divergence Edge case's seven, the NextGen Edge case's thirteen and sixteen. Every R layer gains the row; Python layers do not change until Python registers the function.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 2 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_levelpaths` row is `algorithms/add_levelpaths.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: add_toids`, since R runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (eight rows) are restated to match, and the Definition no longer lists `add_levelpaths` among the 1.3.0 entries. R layer regenerated: `hy_capabilities_duplicated_id` gains `add_levelpaths` available. No Python layer changes: Python's registry has no `add_levelpaths` row yet.
- 2026-11-06, suite 0.1.0, M6b run 1 unit 5 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_pathlength` row is `algorithms/add_pathlength.md`'s `requires`, the `hy_topo` pattern with `length_km` and `hy_node: add_toids`; R 1.3.0 did not read the column. The worked example's counts become fifteen and eighteen and the NextGen Edge case's twelve and fifteen. R layers regenerated: `add_pathlength` becomes unavailable on `hy_capabilities_leveled`, `_leveled_conversions`, `_empty_network`, `_empty_network_no_conversions`, `_missing_weight`, `_sort_network_dups`, and `_sort_network_dups_conversions`, whose fixtures have no `length_km`. No Python layer changes: Python's registry has no `add_pathlength` row yet.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 4 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_streamorder` row is `algorithms/add_streamorder.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy_flownetwork` patterns with no via, since R reads a node table with every connection and runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (nine rows) are restated to match, and the Definition no longer lists `add_streamorder` among the 1.3.0 entries. R layers regenerated: `add_streamorder` becomes available, with `via` `""` in place of `add_toids`, on `hy_capabilities_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, and `_node_bare`; its `via` becomes `""` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`; it becomes available on `_duplicated_id`. No Python layer changes: Python's registry has no `add_streamorder` row yet.
- 2026-11-06, suite 0.1.0, M6b run 2 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `add_streamlevel` row is `algorithms/add_streamlevel.md`'s `requires`, the `hy_topo` pattern with `levelpath` and `hy_node: add_toids`, in place of 1.3.0's `hy_leveled`, since R takes `dn_levelpath` from `toid` and converts a node table that carries `levelpath` alone. The Definition sentence on `FALSE` rows names the tables that carry both `levelpath` and `dn_levelpath`, on which the function runs whatever the row says. R layers regenerated: `add_streamlevel` becomes available on `hy_capabilities_new_hope_topo`, which carries `LevelPathI`; it takes `via` `add_toids` on `_new_hope_node`, `_new_hope_node_shuffled`, `_return_divergence`, `_divergence_no_attribute`, `_node_aggregate`, and `_node_bare`, and becomes available with that `via` on `_new_hope_node_conversions` and `_divergence_no_attribute_conversions`. No Python layer changes: Python's registry has no `add_streamlevel` row yet.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 6 fix round (hydro H-08; RULES B-1, P-2): the Definition sentence on `FALSE` rows also names a flownetwork carrying `levelpath` and `downmain`, from which `add_streamlevel` now takes `dn_levelpath`. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 2 unit 7 fix round (style ST-01; A-3, A-4, D3-70; RULES P-2): the `add_streamlevel` row is `algorithms/add_streamlevel.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `levelpath` and `hy_node: add_toids`, since R and Python run a flownetwork carrying `levelpath` and `downmain` or `dn_levelpath`. The Definition sentence on `FALSE` rows drops the flownetwork and names the `hy` and node tables that carry both columns; the sentence on `TRUE` rows names a flownetwork with `levelpath` alone, which stops (`dn_levelpath_required`). The `hy_flownetwork` Postcondition and the Divergence Edge case name `add_streamlevel` as available only with `levelpath`. No layer changes: no case runs `hy_capabilities` on a flownetwork carrying `levelpath`, and Python's registry row follows in the implementer's fix round.
- 2026-11-07, suite 0.1.0, M6b run 3 unit 8 (A-4, BACKLOG M6 code-table row, D3-70; RULES B-1, P-2): the `add_divergence` row is `algorithms/add_divergence.md`'s `requires`, unchanged (`hy_node`, via `hy_topo, hy_flownetwork: make_node_topology`). The Definition sentence on `FALSE` rows names `add_divergence` beside `subset_network` on a flownetwork carrying `fromnode`/`tonode`, which it now reads natively. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 4 unit 6 (A-4, BACKLOG M6 code-table row, D3-70; RULES B-1, P-2): the `add_return_divergence` row is `algorithms/add_return_divergence.md`'s `requires`, unchanged (`hy_node` with `divergence`, via `hy_topo, hy_flownetwork: make_node_topology`). The Definition sentence on `FALSE` rows names `add_return_divergence` beside `add_divergence` and `subset_network` on a flownetwork carrying `fromnode`/`tonode`, which it now reads natively. No layer changes.
- 2026-11-07, suite 0.1.0, M6b run 5 unit 4 (A-4, BACKLOG M6 code-table row, D3-33, D3-70, hy_capabilities H-08; RULES P-2): the `add_pfafstetter` row is `algorithms/add_pfafstetter.md`'s `requires`, the `hy_topo` pattern with `topo_sort`, `levelpath`, and `total_da_sqkm` and `hy_node: add_toids`, in place of 1.3.0's `hy_leveled` with no columns. The Worked example's table has no `total_da_sqkm`, so fourteen rows are available, and seventeen with `include_conversions = TRUE`. Eleven R layers change in the `add_pfafstetter` row only: `available` on the leveled, `new_hope` topo, and three conversions cases, `via` on the node-table cases. No binding section changes.
- 2026-11-08, suite 0.1.0, M6c run 1 unit 2 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `accumulate_downstream` row is `algorithms/accumulate_downstream.md`'s `requires`, the `hy_topo` and `hy_flownetwork` patterns with `hy_node: add_toids`, since R runs a flownetwork. The `hy_flownetwork` Postcondition and the Divergence Edge case (ten rows) are restated to match, and the Definition no longer lists the 1.3.0 entry among the `FALSE` rows that run. One R layer changes, `hy_capabilities_duplicated_id`, in the `accumulate_downstream` row only.
- 2026-11-08, suite 0.1.0, M6c run 1 unit 4 (A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `navigate_hydro_network` row is `algorithms/navigate_hydro_network.md`'s `requires`, the `hy_topo`, `hy_node`, and `hy` patterns with `topo_sort` and `levelpath` and no via, in place of 1.3.0's `hy_topo` with no columns and `hy_node: add_toids`, since the walk reads attributes, not `toid`, and runs on a node table or a plain `hy` table that carries them. Definition states the `hy` pattern; the NextGen Edge case's counts become eleven and fourteen. R layers regenerated: the 19 `hy_capabilities` cases whose input is `hy_topo` without `levelpath`, or a node table (`navigate_hydro_network` now available on New Hope as read and `via` `""` elsewhere). The Python-generated layers move when Python registers the function (unit 5).
- 2026-12-07, suite 0.1.0, M6g run 1 unit 2 fix round (diff D-01; A-4, BACKLOG M6 code-table row, D3-70; RULES P-2): the `get_confluences` row is `algorithms/get_confluences.md`'s `requires`, the `hy_topo` and `hy_node` patterns with `aggregate_id` and `length_km`, which landed in R at 051ff2b with the 15 R layers it moves (available `TRUE` to `FALSE` on the inputs without both columns). This entry restates the description to match: the code-table row, the aggregate-flowpath group as the last four rows, the Worked example's counts (thirteen available, twelve not, sixteen with `include_conversions = TRUE`), and the NextGen Edge case's (ten and thirteen); the manifest comments on `hy_capabilities_divergence_no_attribute`, `_leveled_conversions`, and `_node_aggregate` follow the layers. No layer changes in this entry.
