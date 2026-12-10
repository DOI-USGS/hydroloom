### Text divergence, id_measure, and distance_km stop (follow-up) — 2026-12-09 — suite-v0.1.0

Diff `6eae8c7`..`5b82673` · commits `386ef0b` `6f77510` `bf72a63` `bcb6a80` `6fc20b9` `5b82673` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `6fc20b9`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run2-unit4.findings.md`: 0 blocker, 3 should, 2 verify (`record`), 5 description-silent notes

A text divergence, id_measure, or distance_km with no number reading now stops in both languages (RULES B-1, B-2), and a text that reads as a number is that number (B-4). R get_confluences read a text divergence as not 2 and answered, so its stop lands under a ROADMAP section 4 row (386ef0b); the distance functions already stopped in base R on any text, so their keyed stop is an accident fix with NEWS only (B-3). A text id_measure on get_subpath from and to and on hydro_locations, outside the row, is a new BACKLOG M6 row (6f77510). Descriptions: Preconditions, Remedies, Edge cases of the three functions (bf72a63); R stops with NEWS, get_subpath dropped from raised_by of confluences_divergence_not_number since it reads no divergence (unit 1 hydro H-03) (bcb6a80); three raise cases and four number-text cases on six fixtures, three new layers, no other layer changed (6fc20b9); then Python in hydro_location_distance.py, the divergence half of the pinning test dropped and a test of the id_measure stop added (5b82673). Both reviewers approved. Hydro H-01 (the vocabulary maps the label minor to divergence 2, so B-2 would read it, where the fixture stops on it), spec S-01 (no case for a node table's divergence not being read), and S-02 (the dedupe helper repeats one in network.py) are recorded on APPROVED and listed in the unit 7 brief, which edits get_confluences. Checks: validate 68; r-test conformance 6439, remedies 2088; test 5866 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | SPEC B-2 | Recorded on APPROVED; listed in the unit 7 brief, which edits get_confluences. | record |
| S-01 | should | description get_confluences §Preconditions (binding sentence: "A `hy_node` table's `divergence` is not read and stops nothing") | Recorded on APPROVED; listed in the unit 7 brief. | record |
| S-02 | should | checklist Helper reuse | Recorded on APPROVED; listed in the unit 7 brief. | record |

Second review: not required
