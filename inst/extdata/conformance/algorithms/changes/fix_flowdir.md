# fix_flowdir: Changes

The dated history of `fix_flowdir.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-09, suite 0.1.0, M6h run 1 unit 8: first description. R changes that land with it, with NEWS:
  - RULES B-1, B-3 (accidents: a plausible wrong answer no user could rely on): a flowline is an outlet when its `toid` is not an `id` of the network (I-4), where 1.3.0 asked of the one selected row and so checked every flowline's start against the flowlines upstream and reversed every headwater; an outlet's start is checked against every upstream flowline, where 1.3.0 read the first; a `MULTILINESTRING` is reversed parts and coordinates, where `sf::st_reverse()` kept the parts in order; an outlet with no flowline upstream, a neighbor with empty geometry, and an `fn_list` network with no rows stop with `fix_flowdir_no_neighbor`, where 1.3.0 reversed the flowline; an `fn_list` network with two or more features is read, where 1.3.0 stopped in `if`, and is no longer read through `hy()`. No ROADMAP §4 row: no user could rely on these.
  - RULES B-3, B-5: R keeps its `try()`, returning a `try-error` where a check fails, since pipelines collect those (the reference fabric's flowline targets test for `try-error`); the checks inside it carry keyed text, with four agent-drafted keys (`fix_flowdir_input_required`, `fix_flowdir_fn_list_invalid`, `fix_flowdir_id_invalid`, `fix_flowdir_no_neighbor`). Python raises. The raise cases are `supported_by: [python]` (bin 3 call, `.kiro/workflow-output/M6h-run-1/unit-8/builder.md`).
  - SPEC A-9: Python `fix_flowdir(network=None, id=None, *, fn_list=None)`, the table first.
  - SPEC S-4: a case arg may be a map of literals and fixture paths, for `fn_list`; the R harness writes a geometry list of lines as a geometry layer.
- 2026-12-09, suite 0.1.0, M6h run 1 end: the no-neighbor stop (`fix_flowdir_no_neighbor`, where 1.3.0 reversed the flowline) is a ROADMAP §4 row, not an accident, since a caller passing only flowlines it had flagged as reversed relied on the reversal (unit 8 hydro H-03; RULES B-3). No behavior change.
