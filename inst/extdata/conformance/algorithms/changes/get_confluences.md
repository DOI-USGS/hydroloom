# get_confluences: Changes

The dated history of `get_confluences.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-07, suite 0.1.0, M6g run 1 unit 2: first description. Python takes `network` for
  R's `x` (A-9). The description defines the aggregate flowpath axis for the four functions
  of the group and names it as no kernel (K-6: its list does not include the axis). The front
  matter `requires` and the R code table give `aggregate_id` and `length_km` (BACKLOG M6 A-4
  row; disposition of hy_capabilities H-09, REVIEW_10272026), and the `hy_capabilities`
  layers change on that row only. R changes that land with it, with NEWS (accidents, RULES
  B-1, B-3): a flownetwork stops with `needs_one_toid` where 1.3.0 recursed until
  "evaluation nested too deeply"; a missing node in a node table joins nothing, where 1.3.0
  matched a missing `tonode` to a missing `fromnode`; a `topo_sort` tied within an aggregate
  flowpath stops whatever the row order (D-7); the typed stops and warnings take drafted
  keys (`aggregate_flowpath_aggregate_id_required`, `aggregate_flowpath_length_required`,
  `aggregate_flowpath_not_continuous`, `confluences_divergence_dropped`,
  `confluences_receiver_ambiguous`), and the node-table warning names the tributary's bottom
  flowline by `id` where 1.3.0 named its `aggregate_id` (B-2). R keeps measuring `length_km`
  from an sf network's geometry; Python reads `length_km` only (B-5).
