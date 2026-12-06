# make_attribute_topology: Changes

The dated history of `make_attribute_topology.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-05, suite 0.1.0, M6d run 1 unit 3: first description. R changes that land with it, with NEWS:
  - SPEC G-2, G-4, ROADMAP §4 (new row, this unit): `min_distance` is in meters, converted to the CRS's unit by its exact factor; R 1.3.0 read it in the CRS's unit. A geographic CRS warns `crs_geographic_degrees` in R and reads degrees for this release (ROADMAP §4 G-4 row); Python raises `crs_geographic`. No CRS: R reads meters as 1.3.0 did; Python raises `crs_missing` (Elevate, builder notes).
  - SPEC D-10, D-16 (accident, an undecided tie): candidates rank on distance rounded to `tie_tol` and every candidate in the first rank is kept; the rows of one flowline follow `toid` byte order (D-1). R 1.3.0 kept starts at exactly the smallest distance, in input row order.
  - RULES B-1, B-3 (accident): a flowline's own start is never a candidate; R 1.3.0 matched it and dropped the match, making a short flowline or a closed loop an outlet.
  - RULES B-1, B-2, SPEC G-10, G-13, I-11 (accidents, internal errors or repeated rows in 1.3.0): stops `min_distance_invalid`, `no_id_column`, `geometry_required`, `geometry_empty`, `geometry_type_invalid`, `lines_id_repeated`; zero rows return zero rows.
