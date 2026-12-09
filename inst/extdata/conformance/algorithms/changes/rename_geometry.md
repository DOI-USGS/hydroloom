# rename_geometry: Changes

The dated history of `rename_geometry.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-08, suite 0.1.0, M6h run 1 unit 2: first description. R changes that land with it, with NEWS:
  - RULES B-1, B-3 (accidents, a table sf cannot read or an input returned as it came in 1.3.0): stops `rename_geometry_required` (not an sf object), `geometry_name_invalid` (`name` not one non-empty string), and `geometry_name_taken` (`name` already a column other than the geometry). Renaming to the current name stays a no-op. No ROADMAP §4 row: no user could rely on a table whose geometry sf cannot find.
  - RULES P-3, SPEC S-4, S-7: the case field `geometry_name` names the active geometry column a result must have, checked on the result, since neither harness stores the column's name in the expectation layer (builder notes, M6h run 1 unit 2).
