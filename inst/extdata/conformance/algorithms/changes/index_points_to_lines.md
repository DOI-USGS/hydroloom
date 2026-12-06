# index_points_to_lines: Changes

The dated history of `index_points_to_lines.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-05, suite 0.1.0, M6e run 1 unit 1: first description, with the A-13 points of the BACKLOG M6 row answered in Signature. R changes that land with it, with NEWS:
  - SPEC G-6, ROADMAP §4 ("Projection-based point indexing in place of nearest vertex"): a flowline with a vertex within `search_radius` is a candidate, and the point is placed by `project_point_to_line` (named kernel, K-6, `R/kernel-geom.R`) on the original geometry; `precision` densifies for the search only (G-8), with the `precision_exceeds_search_radius` warning. R 1.3.0 returned the nearest vertex's flowline, measure, and distance. The indexing article's "Higher precision" section and counts are rewritten; the "Resolving ambiguity" counts (22 of 30, 12 with more than one candidate, 15 by area, 19 by name, Windsor 33 m and 67 m, 28 constrained) come out as before.
  - SPEC D-10, D-16 (accident, an undecided tie): candidates rank on distance rounded to `tie_tol` and then identifier byte order; R 1.3.0 took the kd-tree's order.
  - SPEC G-2, G-4, G-5, ROADMAP §4 G-4 row and a new §4 row (this unit's `plan:` commit): `search_radius` in meters, a bare number included, `offset` in meters, by the CRS's exact factor; the network transformed to the points' CRS. On geographic points R warns `points_crs_geographic_degrees` and reads degrees with the 0.01 degree default for this release; Python raises `points_crs_geographic`. No CRS on either: R reads meters as 1.3.0 did; Python raises `index_crs_missing`.
  - SPEC S-6, ROADMAP §4 ("Zero-length geometry yields measure 0 with a warning"): `line_zero_length`; R 1.3.0 returned NaN.
  - RULES B-1, B-2, B-3, SPEC G-10, G-13, I-11 (accidents): stops on invalid `search_radius`, `precision`, `max_matches`, line and point geometry, and one of points and network without a CRS; the `ids` length read from an sf table's column count and the 50-candidate cap under `ids`; zero points return zero rows. The `ids`, `aggregate_ids`, CRS, and multipart texts come from drafted `remedies.json` keys (A-10).
