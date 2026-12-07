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
