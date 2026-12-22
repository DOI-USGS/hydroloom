# get_subpath: Changes

The dated history of `get_subpath.md` (SPEC S-8), one entry per change, tied to the suite
version. Description-side sessions write here; the implementer and the reviewers of the Python
port read the description, not this file.

- 2026-12-07, suite 0.1.0, M6g run 1 unit 8: first description. Python spells the first
  argument `from_` and takes `snap_m` keyword-only (A-9); `x` keeps R's name. The aggregate
  flowpath axis is cited from `get_confluences.md` for its chain order and stops; no km of it
  is read, and no kernel is named (K-6). The front matter `requires` matches the R code table
  row, unchanged (`hy_topo`, `hy_node` with `aggregate_id` and `length_km`, no via).
  Definition binds positions by flowline and measure, the G-9 naming of a boundary on the
  lower flowline, the zero-length rule, snapping to an end of the position's own flowline
  along `length_km` (`snap_m` / 1000 km, both comparisons with equality, the downstream end
  on a tie; G-2), pieces cut at the positions' own measures with `length_km` = L · (b − a) /
  100, walk order from `from` to `to` (RULES B-4), the empty and missing rows, and the cut
  with `lwgeom::st_linesubstring()` and `shapely.ops.substring()` at 1 − b / 100 to
  1 − a / 100 of the line's planar length (G-11), exact on every `new_hope` piece tried. R
  changes that land with it (ROADMAP §4 `get_subpath` row, with NEWS): the walk order, and a
  stop on an `id_measure` 0.1 or more outside 0 to 100 (less than 0.1 read as the nearer end,
  B-4). As accidents with NEWS only (B-3): a flownetwork stops with `needs_one_toid` where
  1.3.0 recursed; the axis stops name the function; an `id` not in `x` and an end with no
  `aggregate_id`, which 1.3.0 stopped on with one text, stop with a key each; a subpath with a
  missing end gives a row
  of missing values where it was dropped; no sliver of a neighbour at a boundary and measures
  as given, where 1.3.0 cut from km; `from` and `to` read through `align_names`; stops on a
  table without the columns read, on `snap_m` not one number, and on an infinite or negative
  `length_km` (M6g run 1 unit 7 spec S-02); a multipart flowline cut with
  `lines_multipart_combined` and a flowline with no line geometry stopped. Drafted keys:
  `aggregate_flowpath_length_invalid`, `subpath_snap_invalid`, `_rows_differ`,
  `_columns_missing`, `_id_unknown`, `_aggregate_id_missing`, `_aggregate_flowpath_differs`,
  `_geometry_invalid` (P-4). R keeps measuring `length_km` from an sf `x`'s geometry; Python
  reads `length_km` only (B-5).
- 2026-12-08, suite 0.1.0, M6g run 1 end housekeeping: the Signature's roxygen quote for
  `from` follows the corrected roxygen, "the subpath is walked from this end to `to`, either of
  which may be upstream", for "the ends are unordered", false under walk order (unit 8 hydro
  H-01, RULES B-4). A sync of roxygen text; no behavior change.
- 2026-12-10, suite 0.1.0, M6h run 2 unit 7 (BACKLOG M6, the infinite or negative
  `length_km` row): the Preconditions sentence on `aggregate_flowpath_length_invalid` cites
  the axis recurrence of `get_confluences.md` (infinite or NaN km above an infinite length,
  decreasing km above a negative one) in place of "undefined as an exact sum (NaN in
  Python's once-rounded sum)", the sum M6h run 1 unit 1 replaced. The stop is now the axis's,
  raised by the four functions of the group; Remedies says so. No `get_subpath` behavior
  change.
- 2026-12-12, suite 0.1.0, M6h run 3 unit 5 (BACKLOG M6, the text `id_measure` row):
  Preconditions stop on an `id_measure` of `from` or `to` that is present, on a row with
  an `id`, and has no numeric reading, with `hydro_location_distance_number_invalid`,
  naming the rows by `id`, each once, in row order (RULES B-1, B-2), and read a text that is
  a decimal number as that number (B-2, B-4); a row with a missing `id` is the missing row
  and its `id_measure` is not read. Postconditions, Edge cases, and Remedies name the key
  and the cases `get_subpath_number_invalid` and `_text_number`. R stopped on any text with
  "non-numeric argument to binary operator" (accident, B-3; NEWS, no ROADMAP §4 row).
- 2026-12-12, suite 0.1.0, M6h run 4 housekeeping (unit 5 diff D-01): Edge cases cite the case
  `get_subpath_length_text`, the worked example with `length_km` as text and "unknown" on u1 and
  u2, off the axis, whose result equals `get_subpath_worked_example`: a flowline with no
  `aggregate_id` is not read. R before 1.3.x stopped inside dplyr (accident, B-3). A citation
  of a case unit 5 added; no behavior change.
