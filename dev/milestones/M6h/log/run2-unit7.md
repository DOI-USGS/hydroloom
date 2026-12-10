### Infinite or negative length_km stops the aggregate flowpath axis (follow-up) — 2026-12-10 — suite-v0.1.0

Diff `531f305`..`d9d6008` · commits `4bff6bb` `814515b` `7059bd3` `d3c8208` `2850180` `d9d6008` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `d3c8208`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run2-unit7.findings.md`: 0 blocker, 4 should, 3 verify (`record`), 6 description-silent notes

An infinite or negative length_km on a flowline with an aggregate_id now stops all four functions of the aggregate flowpath group with aggregate_flowpath_length_invalid, where 1.3.0 returned NaN or infinite km for get_confluences and the two distance functions. A ROADMAP section 4 row names it, with a BACKLOG M6 row for reading divergence labels across the package (4bff6bb); the get_confluences.md Definition sentence, the get_subpath.md Preconditions sentence on the once-rounded sum rewritten, and the stop in the other two descriptions (814515b); the R stop moved from get_subpath_impl into aggregate_flowpath_axis, naming the function called, with NEWS and raised_by (7059bd3); six raise cases on the get_subpath_length_infinite and _length_negative fixtures and get_confluences_node_divergence_text, a node table whose text divergence is not read (unit 4 spec S-01) (d3c8208); a BACKLOG Any time row for the length message, which speaks of pieces only get_subpath cuts (2850180); then Python: the stop in _aggregate_flowpath_axis, _stop_on_invalid_length removed from subpath.py, and _stop_on_text naming rows through _first_rows (unit 4 spec S-02) (d9d6008). Unit 4 hydro H-01: the labels none, main, and minor stay refused in get_confluences, with ? as the example of a text with no reading, a review file item since B-2 alone would read them. Both reviewers approved. Hydro H-02 joins that item; spec S-02 (a text length_km off the axis raises a bare pandas ValueError in get_subpath, as before) goes to a BACKLOG M6 row; hydro H-01 and spec S-01 (a case and a property for the stop) go to After parity. Checks: validate 68; r-test conformance 6493, remedies 2102; test 5898 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | SPEC P-3 | A case no wrong answer motivates: BACKLOG After parity at the end of the run. | backlog M6 |
| H-02 | should | SPEC B-2 | Joins the review file item on divergence labels, which proposes the Preconditions wording. | — |
| S-01 | should | description get_confluences §Postconditions (last bullet); harness rule "Property tests come from the description's Postconditions" | A property no wrong answer motivates: BACKLOG After parity at the end of the run. | backlog M6 |
| S-02 | should | description get_subpath §Preconditions (invalid-length bullet: "A flowline with no `aggregate_id` is not read"); SPEC A-10 | A stop with untyped text a user can hit: BACKLOG M6 row at the end of the run. | backlog M6 |

Second review: not required
