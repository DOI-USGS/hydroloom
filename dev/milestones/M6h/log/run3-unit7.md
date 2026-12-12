### get_subpath text length_km off the axis (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `bf08e1f`..`1a0f1bf` · commits `1a0f1bf` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds no review (orchestrator.md Running: follow-up, lint and test pass, silent list empty, no binding sentence changed) · verdict APPROVED · reviewers none

A text length_km on a flowline with no aggregate_id raised a bare pandas ValueError through _floats in Python get_subpath, though get_subpath.md Preconditions says such a flowline is not read (M6h run 2 unit 7 spec S-02; A-10, B-1). The kernel now reads length_km with _numbers, as the axis does: off the axis a text value reads as missing and no piece uses it; on the axis it still stops with aggregate_flowpath_length_missing (1a0f1bf, with a Python test and a changelog fragment). No R or description change. The implementer notes that no manifest case shows the sentence; the case goes to the housekeeping commit if R gives the same answer, else to a BACKLOG row. Checks: test 6107 passed, 154 skipped; test-fn get_subpath 115; lint clean.

Second review: not required
