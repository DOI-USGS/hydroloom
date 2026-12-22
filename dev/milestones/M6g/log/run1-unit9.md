### get_subpath (Python) — 2026-12-08 — suite-v0.1.0

Diff `bb6ffbc`..`bd40ae2` · commits `bd40ae2` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6g/log/run1-unit9.findings.md`: 0 blocker, 6 should, 0 verify (`record`), 6 description-silent notes

The first Python port (90fefc5, amended to bd40ae2 with hy_capabilities.gpkg staged by the orchestrator) exports get_subpath in src/hydroloom/subpath.py, calling the shared axis helper, cutting geometry with shapely.ops.substring, and returning pieces in walk order (RULES B-4). It applies unit 7 spec S-01 by giving _read_table and _on_axis an optional catalog key and using them, leaving unit 7's two repeated helpers; it applies the infinite or negative length_km stop (unit 7 spec S-02) in this function only, the shared-helper move waiting on the BACKLOG M6 row. The harness compares a reversed column of True, False, and None against the stored 1, 0, NaN, and the permutation test reorders to with from. The spec reviewer approved; its should rows (S-01 the Signature says int64 where SPEC I-9 and I-15 give int32 and the code follows them; S-02 reversed as an object column with None against I-9; S-03 the composer rewriting x in Details; S-04 no length-sum property; S-05 inline computed rows; S-06 _cut repeating measures.py) go to one BACKLOG M6 row. Checks: gate 34 cases; test-fn get_subpath 107 passed and 323 for the three functions sharing the helpers; full Python suite 5446 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | description §Signature; SPEC I-9, I-15 | Recorded on APPROVED; SPEC I-9 and I-15 decide int32 and the code follows them; the Signature sentence is a description-side change, so a BACKLOG M6 row holds it. | backlog M6 |
| S-02 | should | SPEC I-9; checklist I-9 | Recorded on APPROVED; SPEC I-9 decides a computed flag is never missing or is nullable boolean; BACKLOG M6 row with S-01, the description and the harness branch to change together. | backlog M6 |
| S-03 | should | checklist A-13; description §Signature | Recorded on APPROVED; BACKLOG M6 row with S-01 (the composer table, a Python change). | backlog M6 |
| S-04 | should | description §Postconditions (fourth bullet) | Recorded on APPROVED; BACKLOG M6 row with S-01. | backlog M6 |
| S-05 | should | checklist S-7 | Recorded on APPROVED; BACKLOG M6 row with S-01 (checklist S-7). | backlog M6 |
| S-06 | should | checklist Helper reuse | Recorded on APPROVED; BACKLOG M6 row with S-01 (helper reuse). | backlog M6 |

Second review: not required
