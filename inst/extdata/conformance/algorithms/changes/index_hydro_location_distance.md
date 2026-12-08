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
