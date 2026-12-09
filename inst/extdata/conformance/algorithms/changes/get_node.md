# get_node: Changes

The dated history of `get_node.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-09, suite 0.1.0, M6h run 1 unit 6: first description. R changes that land with it, with NEWS:
  - RULES B-1, B-3 (accidents: an answer that no longer lines up with the input rows, an answer no documented `position` gives, or an internal error where the output can be formed or the problem named): empty geometry stops with `get_node_geometry_empty`, where 1.3.0 dropped the feature; a `position` other than `"start"` or `"end"` stops with `get_node_position_invalid`, where any other string returned every vertex; a feature that is not a line stops with `get_node_geometry_type_invalid`, where points stopped in data.table and a polygon returned a ring vertex; an input with no geometry stops with `get_node_geometry_required`; zero rows and a table that mixes `LINESTRING` and `MULTILINESTRING` return their points, where both stopped inside data.table or sf. No ROADMAP §4 row: no user could rely on these.
  - RULES B-2: the two feature stops give a count and the geometry types, since the input need not carry an `id` (bin 3 call, `.kiro/workflow-output/M6h-run-1/unit-6/builder.md`).
  - RULES P-3, SPEC S-4: the result is stored as its geometry under `geometry: true`, not as `x` and `y` columns, since it is a table and not a geometry list (bin 3 call, same file).
