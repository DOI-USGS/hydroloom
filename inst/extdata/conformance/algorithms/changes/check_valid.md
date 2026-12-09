# check_valid: Changes

The dated history of `check_valid.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-10, suite 0.1.0, M6h run 1 unit 10: first description. R changes that land with it, under a ROADMAP §4 row, with NEWS:
  - RULES B-1, B-3, SPEC G-13: validity and repair on the plane with GEOS whatever the CRS, s2 off for the whole call, where 1.3.0 tested and repaired a geographic input on the sphere and returned one triangle of a bowtie; every row kept, a feature with nothing of the input's highest dimension coming back as an empty geometry of it, where 1.3.0 dropped every row not of the most common type when a collection was present and otherwise returned points and lines among polygons; only the invalid features repaired, every polygon buffered by zero, and the sf and sfc methods given one body; a CRS check before the transform, `check_valid_crs_missing`, where 1.3.0 stopped in sf or ended the R session inside `sf::st_transform`; a GEOS repair error stops, where 1.3.0 warned and returned the invalid geometry. The §4 row names these, since a user could have relied on the rows or the coordinates 1.3.0 returned.
  - SPEC A-10: the default method's stop takes its text from the drafted key `check_valid_geometry_required`; both keys agent-drafted, for the M6 read (RULES P-4).
  - SPEC A-9, RULES B-5: Python `check_valid(x, *, out_prj=None)`; R's `...` dropped; Python raises on `None`, where R returns `NULL`.
  - SPEC S-4: the R harness reads fixtures and expectation layers with `promote_to_multi = FALSE`, so a layer that mixes `POLYGON` and `MULTIPOLYGON` reads with each feature's type, as GeoPandas reads it; no other layer changed.
