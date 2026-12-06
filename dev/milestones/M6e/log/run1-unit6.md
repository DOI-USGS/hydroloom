### disambiguate_indexes (Python) — 2026-12-06 — suite-v0.1.0

Diff `0a47d0e`..`3294bc6` · commits `e5ec55b` `3f3dc7a` `3294bc6` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6e/log/run1-unit6.findings.md`: 0 blocker, 3 should, 3 verify (`record`), 12 description-silent notes

Python `disambiguate_indexes` is exported from `src/hydroloom/disambiguate.py`, with the named kernel `string_score` in `src/hydroloom/_kernels/string.py` at the description's signature, a two-row unit-cost Wagner–Fischer loop over code points (G-16, K-6). Normalization reads `abbreviations.json` as unit 5 filled it, and the tie order carries the G-9 boundary rule at a shared vertex in both modes and the fallback. The gate passes 20 cases, and the parity row reads `r, python` (20 | 0 | 0) as written in unit 5; no layer under `inst/` changed, so the unit had no follow-up commit. Two harness commits (`e5ec55b`, `3f3dc7a`) read the identifier columns of this function's fixtures as text before the call, as the expectation layers store them; the spec reviewer found that this hides no ingest duty, since the pattern is `none` and Signature binds the column types unchanged (V-01). One substitution pair makes the composed docstring language-neutral (A-13). The spec reviewer approved with three `should` rows recorded: the kernel's typed `ValueError` text (A-10), inline row assertions (S-7), and four bound behaviors with no manifest case (a repeated (`point_id`, `id`) pair, a missing `id_measure`, a NaN difference); no later unit of the run edits the function, so they go to BACKLOG M6 at the end of the run. `pixi run lint` is clean and `pixi run test` reads 4434 passed, 128 skipped.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | SPEC A-10 | Recorded on APPROVED; no later unit of the run edits the function, so a BACKLOG M6 row holds it. | record |
| S-02 | should | checklist S-7 | Recorded on APPROVED; BACKLOG M6 row with S-01. | record |
| S-03 | should | description §Edge cases | Recorded on APPROVED; BACKLOG M6 row with S-01 (manifest cases, description-side). | record |

Second review: required: string_score is a named kernel (K-6, G-16; ROADMAP M6 Record)
