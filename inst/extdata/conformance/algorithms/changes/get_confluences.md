# get_confluences: Changes

The dated history of `get_confluences.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-07, suite 0.1.0, M6g run 1 unit 2: first description. Python takes `network` for
  R's `x` (A-9). The description defines the aggregate flowpath axis for the four functions
  of the group and names it as no kernel (K-6: its list does not include the axis). The front
  matter `requires` and the R code table give `aggregate_id` and `length_km` (BACKLOG M6 A-4
  row; disposition of hy_capabilities H-09, REVIEW_10272026), and the `hy_capabilities`
  layers change on that row only. R changes that land with it, with NEWS (accidents, RULES
  B-1, B-3): a flownetwork stops with `needs_one_toid` where 1.3.0 recursed until
  "evaluation nested too deeply"; a missing node in a node table joins nothing, where 1.3.0
  matched a missing `tonode` to a missing `fromnode`; a `topo_sort` tied within an aggregate
  flowpath stops whatever the row order (D-7); the typed stops and warnings take drafted
  keys (`aggregate_flowpath_aggregate_id_required`, `aggregate_flowpath_length_required`,
  `aggregate_flowpath_not_continuous`, `confluences_divergence_dropped`,
  `confluences_receiver_ambiguous`), and the node-table warning names the tributary's bottom
  flowline by `id` where 1.3.0 named its `aggregate_id` (B-2). R keeps measuring `length_km`
  from an sf network's geometry; Python reads `length_km` only (B-5).
- 2026-12-07, suite 0.1.0, M6g run 1 unit 2 fix round (hydro H-01 to H-06, diff D-02 to
  D-04; RULES B-1, P-3, P-4): the aggregate flowpath axis stops on a missing `length_km` on a
  flowline with an `aggregate_id`, naming the flowlines by `id` (drafted key
  `aggregate_flowpath_length_missing`), in every function that builds it, `get_confluences`
  among them, where the first description let the value through as 1.3.0 did (B-1; ROADMAP
  §4 row, with NEWS); a missing `length_km` on a flowline with no `aggregate_id` is not read.
  Definition says a row is a tributary confluence only where `aggregate_id` is a mainstem,
  and a reach boundary on a `REACHCODE` or flowpath `aggregate_id`; Edge cases say a
  confluence at the receiver's top flowline means the receiver is cut above the junction.
  New cases: a missing `divergence` on a receiving flowline, a `toid` outside the table, two
  node-table receivers that both pass through the node (no row, warning), and the missing
  `length_km` stop and its off-axis counterpart. References add NHDPlus `LevelPathI` and
  `LENGTHKM` and Blodgett et al. 2021. The drafted `confluences_receiver_ambiguous` text
  names the point where flowlines meet beside "node" (P-4).
- 2026-12-07, suite 0.1.0, M6g run 1 unit 6 fix round (M6g run 1 unit 5 spec S-01;
  unit 6 hydro H-01, diff D-04; RULES P-4, an implementer finding): Definition, "The
  aggregate flowpath axis", gives the axis arithmetic R computes: `from_km` the exact sum
  of the `length_km` below the flowline rounded once to float64 (R's `cumsum` with an
  extended `long double`), `to_km` that `from_km` plus `length_km` rounded once, so `to_km`
  of one flowline and `from_km` of the next can differ in the last place, where it said
  `from_km` of f(j + 1) is `to_km` of f(j). Where `long double` is `double` the plain
  float64 sum can differ in the last place, and real-network cases compare with the
  harness atol. No R change and no layer changes.
- 2026-12-08, suite 0.1.0, M6h run 1 unit 1 (REVIEW_12072026-M6g-run1, the axis item, disposition reverse (RULES P-1, B-3)): Definition, "The aggregate
  flowpath axis", binds `from_km` of f(j) = `from_km` of f(j − 1) + `length_km` of
  f(j − 1), a sequential float64 sum from the bottom at 0, and `to_km` = `from_km` +
  `length_km`, so `to_km` of one flowline is the `from_km` of the next, where it bound
  the exact sum rounded once as R's `cumsum` gave it with an extended `long double`. The
  platform sentences go: the recurrence is the same on every platform. The Definition
  still names no kernel (K-6). It cites the new case
  `add_hydro_location_distance_axis_recurrence`, where the two sums differ. R changes
  under a ROADMAP §4 row, with NEWS; no `get_confluences` layer changes (it reads no km).
- 2026-12-09, suite 0.1.0, M6h run 2 unit 4 (BACKLOG M6, the text `divergence` row; M6h run
  1 unit 19 spec S-01): Preconditions stop on a `divergence` of an `hy_topo` table that is
  present and has no numeric reading, with `confluences_divergence_not_number`, naming the
  flowlines by `id` in input row order (RULES B-1, B-2), and read a text that is a decimal
  number as that number (B-2, B-4); Edge cases and Remedies name the key and the cases
  `get_confluences_divergence_not_number` and `_divergence_text_number`. R read "minor" and
  "2.0" as not 2 and changes under a ROADMAP §4 row, with NEWS. `get_subpath` reads no
  `divergence` and leaves the key's `raised_by`.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 7 (BACKLOG M6, the infinite or negative
  `length_km` row; M6g run 1 unit 7 spec S-02): the Definition, "The aggregate flowpath
  axis", gains the stop on an infinite or negative `length_km` on a flowline with an
  `aggregate_id`, `aggregate_flowpath_length_invalid`, in every function that builds the axis
  (RULES B-1): under the recurrence such a length gives infinite, NaN, or decreasing km above
  it. Preconditions, Postconditions, the Algorithm binding list, Remedies, and Edge cases
  (`get_confluences_length_infinite`, `_length_negative`) carry it. R returned the rows and
  changes under a ROADMAP §4 row, with NEWS. From unit 4 hydro H-01: the example of a
  `divergence` with no numeric reading is "?", and the labels "none", "main", "minor" of
  `hy_vocab.json` are refused, as no other function reads them (RULES B-2, B-4; BACKLOG M6,
  the `divergence` labels row); no behavior change. From unit 4 spec S-01: Edge cases name
  `get_confluences_node_divergence_text`, a node table's text `divergence` not read.
- 2026-12-11, suite 0.1.0, M6h run 3 unit 1 (REVIEW_12102026-M6h-run2 items 1 and 3; M6h
  run 2 unit 7 hydro H-02): the Preconditions sentence on the refused `divergence` labels
  says the refusal departs from RULES B-2 until the BACKLOG M6 `divergence` labels row is
  decided, rather than citing B-4 as requiring it; no behavior change. `remedies.json`
  `confluences_divergence_not_number` is raised by `get_confluences` alone (M6h run 2
  unit 1 hydro H-03), and the messages of the Remedies keys were reworded (the same unit's
  H-01 to H-20 and M-01 to M-26); the keys are unchanged.
- 2026-12-11, suite 0.1.0, M6h run 3 unit 4 (BACKLOG M6, the `divergence` labels row; SPEC I-16; ROADMAP §4, the `divergence` labels row; RULES B-2, B-4): Preconditions: the refusal of the labels "none", "main", "minor" and the sentence that it departs from RULES B-2 are removed; a label is read as its code on ingest, so "minor" is a minor path, and text with no reading, such as "?", still stops with `confluences_divergence_not_number`. Fixture row c1 of `get_confluences_divergence_not_number` is "?" in place of "minor", so both refused values are text with no reading; the case and its key are unchanged. Edge cases name `get_confluences_divergence_labels` and `_divergence_labels_warning`. The key's `condition` says the labels are read.
