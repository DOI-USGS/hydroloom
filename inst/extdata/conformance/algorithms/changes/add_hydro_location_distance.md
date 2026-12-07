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
