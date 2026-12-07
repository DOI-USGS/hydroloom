# get_partial_length: Changes

The dated history of `get_partial_length.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6f run 1 unit 9: first description. Python keeps R's argument
  names (A-9: the first argument is a location, not the network `x`) and returns a frame of
  `dn` and `up` with the index of `hydro_location` (B-5). Lengths come from `length_km` in km,
  not from geometry, so no CRS is checked (RULES B-3); SPEC G-2 and G-5 list the function as
  measuring geometry. R changes that land with it, with NEWS:
  - ROADMAP §4 row (this unit's `plan:` commit), SPEC G-9: a position at the shared end of
    two flowlines is on the lower one at 100, where 1.3.0 put it on the upper one at 0; a
    `flowpath` is searched as `network` is, so a position less than 0.1 outside its range
    stops, where 1.3.0 read it as the nearer end.
  - RULES B-1, B-2, B-3 (accidents): several locations give one answer each, and zero give an
    empty result, where 1.3.0 stopped; a missing value gives missing lengths; a `flowpath` of
    another `aggregate_id`, overlapping ranges, and a missing or reversed measure on a
    candidate stop, where 1.3.0 returned lengths; `network` is read through `align_names`, not
    `hy()`, so a table with no `id` runs without a warning; keyed stops for a missing table and
    missing columns, `length_km` among them.
- 2026-12-06, suite 0.1.0, M6f run 1 unit 9 fix round (hydro H-01 to H-05, diff D-01 to
  D-04, D-06): a location with an `id` is measured on the flowline that `id` names, of its
  `aggregate_id` and within `rescale_measures`' 0.1, so a four-decimal measure just past a
  shared end stays on its own flowline (RULES B-1; ROADMAP §4 row, this round's `plan:`
  commit); new keys `partial_length_id_unknown` and `partial_length_id_repeated`, the
  flowlines need `id` where the locations carry it, and a named flowline of no extent stops
  with `partial_length_measures_invalid`; SPEC G-2 and G-5 no longer list the function
  (RULES B-3); `dn` and `up` stated as unsigned lengths; the `flowpath` lineage (OGC
  25-045 §9.1); the measures "intended to be" proportional; nhdplusTools in References;
  cases `get_partial_length_id`, `_id_outside`, `_id_unknown`, `_id_repeated`,
  `_id_repeated_rows`, `_id_zero_extent`, `_id_flowpath`, `_ambiguous_length`,
  `_missing_repeated`, `_measures_reversed`, `_measures_other`.
