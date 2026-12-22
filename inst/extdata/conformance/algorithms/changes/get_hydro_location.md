# get_hydro_location: Changes

The dated history of `get_hydro_location.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6f run 1 unit 7: first description. Python keeps R's argument
  names (A-9: neither is the network `x`) and returns a GeoSeries with the index of `indexes`;
  R's reading of an `id` column as the point beside a `COMID` (the nhdplusTools layout) is
  R-only (B-5). The expectation layer is `x`, `y` in row order. R changes that land with it,
  with NEWS:
  - ROADMAP §4 G-4 row: a geographic CRS warns (`hydro_location_crs_geographic_degrees`).
  - SPEC G-10, as `index_points_to_lines` reads a multipart flowline: the warning
    `lines_multipart_combined`; the point is unchanged.
  - RULES B-1, B-3 (accidents): an `indexes` in hydroloom names (`point_id`, `id`) is read,
    where `id` was renamed to `point_id` and the call stopped; the point is interpolated by
    distance along the line, so a repeated vertex is never a segment interpolated on (at
    m = 100 with the first two vertices repeated 1.3.0 returned `POINT EMPTY` and `0bec37d`
    stopped; D-03 of the unit 3 diff review); a zero-length flowline gives its one place; a
    missing value gives an empty point; `rescale_measures` runs once over every row, so its
    stops name rows of `indexes`; keyed stops for an unknown `id`, missing columns, no
    geometry, and non-line geometry; zero rows give an empty `sfc_POINT`, where 1.3.0
    returned `NULL`.
- 2026-12-08, suite 0.1.0, M6f run 1 unit 7 fix round (hydro H-01 to H-08, diff D-01 to
  D-04): a named `id` whose rows of `flowpath` differ in geometry or measures stops with
  `hydro_location_id_repeated` (B-1; rows that agree run, the first read); the measure stops
  are the function's own keys, `hydro_location_measure_range_invalid` and
  `hydro_location_measure_outside_range`, checked before `rescale_measures`; the fix of
  `lines_multipart_combined` merges the parts rather than casting them; the reason for the
  unknown-`id` stop, the inverse of `index_points_to_lines` bounded to flowlines whose
  from-measure is less than their to-measure, the geographic mechanism (cosine of latitude),
  what `flowpath` holds (OGC 25-045 §9.1), and an NHD reach named by its reachcode; the
  geographic warning and the zero-row return under a ROADMAP §4 row of their own; cases
  `get_hydro_location_id_repeated`, `_id_repeated_equal`, `_no_id_column`, `_new_hope`.
- 2026-12-07, suite 0.1.0, M6g run 1 unit 1 (REVIEW_12062026-M6f-run1, `get_hydro_location`
  without `aggregate_id_measure`, disposition reverse; RULES P-1): an index with no
  `aggregate_id_measure` is read by its `id_measure`, m = `rescale_measures(id_measure, 0, 100)`
  (G-9), and `flowpath`'s aggregate measures are then not read, in the front matter
  `requires`, the Signature `indexes` and `flowpath` rows, Preconditions, Definition,
  Algorithm step 4, Postconditions, Edge cases, and Remedies;
  `hydro_location_indexes_columns_missing` stops only on a missing `id` or on neither measure
  column. Where both columns are present `aggregate_id_measure` is read, as before; a missing
  value in the column read is still an empty point (B-1). Case `get_hydro_location_id_measure`;
  `get_hydro_location_indexes_columns_missing` moves to an index with neither measure.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 8 (BACKLOG M6, the R `make_attribute_topology()` no-CRS row; REVIEW_12052026-M6d-run1 item 1; ROADMAP §4, the no-CRS row; RULES B-5, P-2): Preconditions and Edge cases say R warns `hydro_location_crs_missing_planar` on a `flowpath` with no CRS, or one with no axis unit of length, and reads the coordinates as planar for this minor release, then raises `hydro_location_crs_missing`, where they said R read them with no warning. Remedies gain the R warning key, agent-drafted beside `hydro_location_crs_missing` since a key is one `kind` (P-4). Case `get_hydro_location_no_crs_warning`; the `_no_crs` layer is unchanged.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 8 fix round (diff D-04; RULES P-2): the Remedies paragraph counts eleven of twelve `hydro_location_` keys and gives `hydro_location_crs_missing_planar` its own sentence, rewrapped. Not a binding section.
