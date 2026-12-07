# add_measures: Changes

The dated history of `add_measures.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6f run 1 unit 5: first description. Python names the argument
  `lines` (A-9, phase 3) and returns each computed column under the name of the input column
  it replaces, else the hydroloom name, without R's `<aggregate>_from_measure` naming (B-5).
  R changes that land with it, with NEWS:
  - ROADMAP §4 row (this unit's `plan:` commit), RULES B-1, SPEC G-9: a feature whose
    flowlines are not one unbroken line stops (`aggregate_id_not_linear`), in place of
    measures across a split, confluence, or gap.
  - ROADMAP §4 S-6 row: a feature of zero length gets 0 and 0 with the warning
    `measures_line_zero_length`, in place of `NaN`.
  - ROADMAP §4 G-4 row: a geographic CRS warns (`measures_crs_geographic_degrees`).
  - RULES B-3, B-4 (accidents): an input `aggregate_id_from_measure` or
    `aggregate_id_to_measure` is replaced, not suffixed `.x`/`.y`; a flowline at a split is
    measured once, not once per link; no length between parts or across a `toid` gap; a
    multipart flowline is measured as its parts, with no typed warning; flownetwork and
    zero-row input return; the keyed stops for no `aggregate_id` and for missing or
    non-line geometry; the link radius of 0.0001 m in place of 0.0001 CRS units. The
    own-start exclusion of `attribute_topology()`, already in NEWS, is captured as the
    intended behavior (`add_measures_own_start`; `8825b2e` closed the BACKLOG M6 own-start
    row).
