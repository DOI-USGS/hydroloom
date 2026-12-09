# st_compatibalize: Changes

The dated history of `st_compatibalize.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-09, suite 0.1.0, M6h run 1 unit 4: first description. R changes that land with it, with NEWS:
  - RULES B-1, B-3 (accidents: an internal error in sf or GDAL where the output can be formed or the problem named): two tables with no CRS return `sf1` renamed, where two with no CRS at all stopped in sf (two undefined Cartesian tables already passed); one table with a CRS and one without stops with `compatibalize_crs_missing`, where sf or GDAL stopped with text naming no argument; an `sf1` or `sf2` that is not an sf object stops with `compatibalize_geometry_required`, where an `sfc` or `crs` as `sf2` returned `sf1` with no geometry name. No ROADMAP §4 row: no user could rely on an error from sf or a table whose geometry sf cannot find.
  - RULES B-3 (G-4 and G-5 bind only where a function measures geometry): a geographic CRS is transformed like any other, with no G-4 stop.
  - SPEC S-4, D-13, RULES P-3: under `compare: tolerance` a case's geometry compares coordinate by coordinate within its `atol`, in the units of the CRS, since transformed coordinates from two PROJ builds need not agree to the last bit (builder notes, M6h run 1 unit 4).
