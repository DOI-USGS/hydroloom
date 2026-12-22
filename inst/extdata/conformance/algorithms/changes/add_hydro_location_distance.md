# add_hydro_location_distance: Changes

The dated history of `add_hydro_location_distance.md` (SPEC S-8), one entry per change, tied
to the suite version. Description-side sessions write here; the implementer and the reviewers
of the Python port read the description, not this file.

- 2026-12-07, suite 0.1.0, M6g run 1 unit 4: first description. All three arguments keep R's
  names in Python, `x` among them, since the first is not the network (A-9). The aggregate
  flowpath axis is cited from `get_confluences.md`, and no kernel is named (K-6). The front
  matter `requires` matches the R code table row, unchanged (`hy_topo`, `hy_node` with
  `aggregate_id` and `length_km`, no via). The D-17 tie binds between hydro locations at one km
  and between one below and one above, in byte order (D-1). R changes that land with it:
  stops on an `id` of either table not in `x`, an `id_measure` outside 0 to 100, and a hydro
  location with a missing value (RULES B-1; ROADMAP §4 row, with NEWS); and, as accidents with
  NEWS only (B-3), a flownetwork stops with `needs_one_toid` where 1.3.0 recursed, the two
  tables are read through `align_names` so NHDPlus `COMID` is `id`, a table without the
  columns read stops with a drafted key, the axis stops name the function called, hydro
  locations at one km below a position give the smallest `hydro_location_id` where 1.3.0 gave
  the largest, the tie between one below and one above is compared in byte order where 1.3.0
  used the session's collation, and the message is printed only for positions with a km.
  Drafted keys: `hydro_location_distance_columns_missing`, `_id_unknown`, `_measure_outside`,
  `_value_missing` (P-4). R keeps measuring `length_km` from an sf `x`'s geometry; Python
  reads `length_km` only (B-5).
- 2026-12-07, suite 0.1.0, M6g run 1 unit 4 fix round (hydro H-01 to H-08, diff D-01 to
  D-04): the three columns are written into the column of `indexes` that `align_names` reads
  as each term, under the caller's name (`mainstemid`, `REACHCODE`), and appended only where
  there is none, so a second call on the result runs (RULES B-4, B-1); an `id_measure` less
  than 0.1 outside 0 to 100 is read as the nearer end, as `get_hydro_location` reads it
  through the `rescale_measures` tolerance, and 0.1 or more stops (B-4); the boundary between
  two flowlines is one km up to float64 rounding; Definition sentences on headwater mainstems
  and on what a distance carries to another network; the smallest `hydro_location_id` among
  hydro locations at one km is a change under D-17 with a ROADMAP §4 clause, not an accident;
  the R message says "aggregate flowpath"; References add `FromMeas`, `ToMeas` and Blodgett et
  al. 2021. Cases added: tolerance, near-boundary stop, headwater, boundary, the second call on
  new_hope, and the missing `id` and `hydro_location_id` stops.
- 2026-12-07, suite 0.1.0, M6g run 1 unit 6 fix round (M6g run 1 unit 5 spec S-01;
  unit 6 hydro H-01, diff D-04; RULES P-4, an implementer finding): Algorithm step 3
  gives `from_km` as the exact sum of the `length_km` below the flowline rounded once to
  float64 and `to_km` as `from_km` plus `length_km` rounded once, citing
  `get_confluences.md` Definition, where it said "in float64, the running sum"; the Python
  `running_sum` of unit 5 already computes it. No R change and no layer changes.
- 2026-12-08, suite 0.1.0, M6h run 1 unit 1 (REVIEW_12072026-M6g-run1, the axis item, disposition reverse (RULES P-1, B-3)): Algorithm step 3 cites
  `from_km` as the float64 recurrence of `get_confluences.md` Definition, "The aggregate
  flowpath axis", where it restated the exact sum rounded once and the platform
  sentences. New Edge case and case `add_hydro_location_distance_axis_recurrence`
  (lengths 0.1, 0.2, 0.3, 0.4: a position at 0.6000000000000001 km, compared exactly),
  closing the BACKLOG M6 arithmetic-case row. R changes under a ROADMAP §4 row, with
  NEWS; the `new_hope` layers are regenerated from R.
- 2026-12-09, suite 0.1.0, M6h run 2 unit 4 (BACKLOG M6, the text `divergence` row; M6h run
  1 unit 19 spec S-02): Preconditions stop on an `id_measure` of `indexes` that is present
  and has no numeric reading, with `hydro_location_distance_number_invalid`, naming the rows
  by `id`, each once, in input row order (RULES B-1, B-2), and read a text that is a decimal
  number as that number (B-2, B-4); Edge cases and Remedies name the key and the cases
  `add_hydro_location_distance_number_invalid` and `_text_number`. R stopped on any text
  with "non-numeric argument to binary operator" (accident, B-3; NEWS, no ROADMAP §4 row).
  A text `id_measure` of `hydro_locations` is a BACKLOG M6 row.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 7 (BACKLOG M6, the infinite or negative
  `length_km` row): Preconditions and Remedies gain the axis stop
  `aggregate_flowpath_length_invalid` on a flowline with an `aggregate_id` and an infinite or
  negative `length_km` (`get_confluences.md` Definition; RULES B-1); Edge cases name
  `add_hydro_location_distance_length_infinite` and `_length_negative`. R returned distances
  from infinite, NaN, or decreasing km and changes under a ROADMAP §4 row, with NEWS.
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
