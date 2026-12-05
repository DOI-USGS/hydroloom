# is.hy: Changes

The dated history of `is.hy.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description, recording hydroloom 1.3.0 behavior. Gap
  with SPEC A-16: the table gives `is_hy(network)`; R has `silent = FALSE`, which A-9
  keeps, and Python accepts it with no effect. The Python definition (name, identifier
  type, and pattern test) stands in for R's class test, which I-14 makes impossible in
  Python; cases on tables already in hydroloom names are `supported_by: [r]` only. No
  ROADMAP §4 change applies.
- 2026-10-26, suite 0.1.0: review round. Divergence and duplicated row separated in Edge
  cases; terminal for a `toid` outside `id`; the zero-row table and `loop.gpkg` gain
  cases. No behavior change.
- 2026-10-26, suite 0.1.0: remedies pass. Worked example states that the `TRUE` path
  after `hy()` is case `is_hy_after_hy` (D3-84). No behavior change.
- 2026-10-28, suite 0.1.0: M3 close. D3-17: Python `is_hy(network)` has no `silent`,
  as A-16 lists it; the 2026-10-25 gap is closed. D3-64 with D3-16 (pre-M5 R change set,
  D3-148): `is.hy(hy(x))` on a divergent network changes from `FALSE` to `TRUE`, a
  changed result recorded by NEWS (D3-64), with its ROADMAP §4 row proposed in D3-151;
  D3-16's additivity covers only `hy_reverse()`. `is.hy()` returns `TRUE` for an
  `hy_flownetwork` carrying `orig_names`, so
  `hy_reverse()` can run on it; Definition, Algorithm, Postconditions, and Edge cases
  state this, and Python drops its flownetwork condition to match (D3-64 over D3-18).
  D3-19: the two R messages get no remedies keys, stated in Remedies.
- 2026-10-28, suite 0.1.0: M3 close, unit 2 fix (H-01, H-02, H-04). Edge cases give
  Python `False` on `loop.gpkg` and `empty_network.gpkg` by condition 2; the D3-64 entry
  above records the `is.hy` flip as a changed result and cites D3-151. No behavior change.
- 2026-10-28, suite 0.1.0: M3 close, run 2 sweep. The D3-64 change has landed in
  `R/hy.R` with a NEWS line, and its ROADMAP §4 row is accepted (D3-151).
  `hy_reverse()` stays a plain function, so Definition says `hy_reverse()` rather than
  `hy_reverse.hy_flownetwork` (D3-170). Algorithm gives the D-7 case
  `is_hy_new_hope_shuffled`; Edge cases give the loop and duplicated-row cases and state
  that the boundary cases and `is_hy_empty_network` are shared and run without `silent`
  (is.hy H-03, D3-190). No behavior change.
- 2026-11-03, suite 0.1.0, M5 run 3 unit 3 fix round (U3-01, RULES P-2): the
  divergence bullet in Edge cases called `is_hy_loop_after_hy` R only; the case passes
  in the Python harness, so it and `is_hy_after_hy` and `is_hy_comid_nodes_after_hy`
  are shared, and the bullet says so. No behavior change.
- 2026-11-05, suite 0.1.0, M6a run 1 unit 2, ROADMAP §4 S-6 row (D3-57, D3-209, RULES B-1): R `hy()` raises `id_toid_pair_repeated` at ingest, as Python does. `hy()` stops on `duplicated_edge.gpkg`, so the duplicated-row Edge case no longer gives a value after `hy()`. No binding change.
