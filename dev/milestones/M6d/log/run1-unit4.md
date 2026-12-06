### make_attribute_topology (Python) — 2026-12-05 — suite-v0.1.0

Diff `f7eaeed`..`fca78d4` · commits `0eae2e6` `6666e5d` `3707ce3` `9f16906` `8e864bc` `fca78d4` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort medium (implementer), high (description-side follow-ups)
Rounds 1 review + 1 fix · verdict REVISE · reviewers `hl-style-reviewer`, `hl-spec-reviewer`
Findings `dev/milestones/M6d/log/run1-unit4.findings.md`: 1 blocker, 4 should, 3 verify (`record`), 13 description-silent notes

Python `make_attribute_topology(lines, *, min_distance)` is exported. The gate passes 32 cases. Of the 16 shared non-raising cases, 14 are r_only for the integer outlet and are tested in Python with R reading the outlet as `0` and Python as the empty string; the parity row is `r, python` (32 | 16 | 2). `pixi run lint` is clean and `pixi run test` reads 3975 passed, 122 skipped. The description-silent calls are: `inf` is accepted as `min_distance`, numpy numbers are accepted, a repeated (`id`, `toid`) pair raises `id_toid_pair_repeated` before `lines_id_repeated`, the kd-tree radius is padded and then the exact `<=` decides, a zero-row frame with no CRS raises `crs_missing`, and an engineering CRS with a length unit is admitted. The two reviewers have colliding ids, so the spec reviewer rows are written SP-01 to SP-03 here.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | blocker | checklist A-13 | applied in 8e864bc | accept |
| S-02 | should | SPEC S-7 | applied: deleted the three duplicate tests; kept the Z test, compared to the same lines without Z, docstring cites that the Definition does not bind; numpy test compares to `min_distance=0`; interface tests keep column names and index. No new manifest case asked for (orchestrator). | accept |
| S-03 | should | SPEC B-2 | applied: orchestrator's call, admit an engineering CRS whose axes carry a unit of length; factor from `axis_info`; `crs_missing` stays for no CRS or no length unit. Tests for meters, feet, angle units, undefined Cartesian CRS. | accept |
| SP-01 | should | RULES B-2 (a raise site raises the key whose condition describes the input); description §Preconditions, CRS bullets | applied: admitted (orchestrator's call), see style S-03; `LENGTHUNIT["metre",1]` case added, and the unknown-unit test now checks the `crs_missing` text. | accept |
| SP-02 | should | SPEC A-13 (every sentence not marked "In R," is true in both languages); description §Signature (Python has no `future` option, A-12) | applied in 8e864bc | accept |

Second review: not required: no kernel named (K-6)
