# index_hydro_location_distance: Changes

The dated history of `index_hydro_location_distance.md` (SPEC S-8), one entry per change,
tied to the suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-07, suite 0.1.0, M6g run 1 unit 6: first description. All three arguments keep R's
  names in Python (A-9). The aggregate flowpath axis is cited from `get_confluences.md`, and
  no kernel is named (K-6). The front matter `requires` matches the R code table row,
  unchanged (`hy_topo`, `hy_node` with `aggregate_id` and `length_km`, no via). Definition
  binds the axis km arithmetic: `from_km` the exact sum of `length_km` rounded once, as R's
  `cumsum` gives it in `long double` on x86-64 (on `new_hope`, 679 of 679 rows), `to_km` one
  addition, and the placement of a target t = k(h) + `distance_km` with the 1e-9 km boundary
  rule (G-9) and the outcomes `placed`, `past_end`, `hydro_location_not_in_x`, and missing.
  The round trip of `add_hydro_location_distance` output is a case and a stated property. R
  changes that land with it: stops on a hydro location `id` not in `x`, an `id_measure` 0.1
  or more outside 0 to 100 (less than 0.1 read as the nearer end), a hydro location with a
  missing value, and a repeated (`aggregate_id`, `hydro_location_id`) pair; a hydro
  location's `aggregate_id` taken from its flowline in `x`; a missing `status` for a record
  with no `distance_km`; `id` and `id_measure` written into the caller's columns (RULES B-1,
  B-4; ROADMAP §4 row, with NEWS); and, as accidents with NEWS only (B-3), a flownetwork
  stops with `needs_one_toid` where 1.3.0 recursed, the two tables are read through
  `align_names`, a table without the columns read stops with a drafted key, and the axis
  stops name the function called. Drafted keys: `distance_placement_columns_missing`,
  `_id_unknown`, `_value_missing`, `_pair_repeated` (P-4). R keeps measuring `length_km` from
  an sf `x`'s geometry; Python reads `length_km` only (B-5).
- 2026-12-07, suite 0.1.0, M6g run 1 unit 6 fix round (hydro H-01 to H-09, diff D-01 to
  D-04; M6g run 1 unit 5 spec S-01; RULES B-1, B-4, P-3, P-4): Definition, "The km on
  the axis", cites the axis arithmetic of `get_confluences.md` Definition in place of
  restating it, drops the appeal to another function's Python code and the 2^-64 bound,
  and gives the size of the difference from the float64 recurrence in km (at most 2e-14 km
  on `new_hope`, about 1e-13 km on a 1000 km mainstem). `past_end_km` is missing on a
  record with no placement (`hydro_location_not_in_x`, or a missing `distance_km`), where
  it was 0 (B-1; ROADMAP §4 row, with NEWS), and the Signature row says it is positive at
  either end, the end told by `id_measure` 0 or 100. Sentences on the 3DHP identifiers
  written into `COMID` when records move fabrics, on the transfer holding only for a
  mainstem identifier both networks carry, and on NHDPlus `FromMeas` and `ToMeas` as
  measures on the reach. The tie rule for the top flowline joins the Binding paragraph.
  Cases added: `_zero_length` (both tie rules on a chain with zero-length flowlines in the
  middle and at the top), `_pair_off_axis` (one `hydro_location_id` on two flowlines with
  no `aggregate_id` does not stop), `_tolerance_edge` (100.1 reads as 100) and
  `_measure_outside_edge` (−0.1 stops). The drafted `distance_placement_pair_repeated`
  text names the aggregate flowpath of the rows' flowlines on `x` (P-4).
- 2026-12-08, suite 0.1.0, M6h run 1 unit 1 (REVIEW_12072026-M6g-run1, the axis item, disposition reverse (RULES P-1, B-3)): Definition, "The km on the
  axis", and the Binding paragraph give `from_km` as the float64 recurrence of
  `get_confluences.md` Definition, `from_km` of f(j + 1) the `to_km` of f(j), where they
  gave the exact sum rounded once; the 2e-14 km bound on `new_hope` now describes the
  exact sum against the recurrence. References drop R's `cumsum`. R changes under a
  ROADMAP §4 row, with NEWS; the `new_hope` layers are regenerated from R.
- 2026-12-09, suite 0.1.0, M6h run 2 unit 4 (BACKLOG M6, the text `divergence` row; M6h run
  1 unit 19 spec S-02): Preconditions stop on a `distance_km` of `positions` that is present
  and has no numeric reading, with `hydro_location_distance_number_invalid`, naming the
  records by `hydro_location_id`, each once, in input row order (RULES B-1, B-2), and read a
  text that is a decimal number as that number (B-2, B-4); Edge cases and Remedies name the
  key and the cases `index_hydro_location_distance_number_invalid` and `_text_number`. R
  stopped on any text with "non-numeric argument to binary operator" (accident, B-3; NEWS,
  no ROADMAP §4 row). A text `id_measure` of `hydro_locations` is a BACKLOG M6 row.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 7 (BACKLOG M6, the infinite or negative
  `length_km` row): Preconditions and Remedies gain the axis stop
  `aggregate_flowpath_length_invalid` on a flowline with an `aggregate_id` and an infinite or
  negative `length_km` (`get_confluences.md` Definition; RULES B-1); Edge cases name
  `index_hydro_location_distance_length_infinite` and `_length_negative`. R placed records on
  infinite, NaN, or decreasing km and changes under a ROADMAP §4 row, with NEWS.
- 2026-12-12, suite 0.1.0, M6h run 3 unit 5 (BACKLOG M6, the text `id_measure` row):
  Preconditions stop on an `id_measure` of `hydro_locations` that is present, on a row with
  a `hydro_location_id`, and has no numeric reading, with the agent-drafted key
  `hydro_location_measure_number_invalid`, naming the rows by `hydro_location_id`, each
  once, in input row order (RULES B-1, B-2), and read a text that is a decimal number as that
  number (B-2, B-4). `hydro_location_distance_number_invalid` is not widened to this table:
  its text says a row may be left empty, and an empty `id_measure` here stops (B-2: draft a
  key rather than widen one whose text would be false). Postconditions, Edge cases, and
  Remedies name the key and the cases `_hydro_location_number_invalid` and
  `_hydro_location_text_number`. R stopped on any text with "non-numeric argument to binary
  operator" (accident, B-3; NEWS, no ROADMAP §4 row).
