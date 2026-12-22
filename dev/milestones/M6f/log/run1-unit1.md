### disambiguate_indexes exact match first (follow-up) — 2026-12-06 — suite-v0.1.0

Diff `66d2cef`..`edecb10` · commits `c6692ca` `7dbcbf4` `a33f3f4` `74f3e11` `edecb10` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `74f3e11`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer`, `hl-spec-reviewer`
Findings `dev/milestones/M6f/log/run1-unit1.findings.md`: 0 blocker, 2 should, 4 verify (`record`), 2 description-silent notes

R 1.3.0 and the M6e run 1 port kept the closest candidate scoring 0.6 or more, so a Bear Creek gage went to Mill Creek a meter nearer (M6e run 1 unit 5 hydro H-03). Under the disposition reverse in REVIEW_12052026-M6e-run1 and SPEC G-16 as edited 2026-12-06, the description (c6692ca, which also opens M6f.md) makes an exact normalized match, string_score s = 1 compared exactly in float64, the first key, then s >= 0.6, then the rest, with the G-9 boundary tie group (point, class, rank) under RULES P-1; the ROADMAP section 4 G-16 row text follows (7dbcbf4); R match_class in R/disambiguate.R with NEWS, the @description sentence, man, docstrings.json, and the indexing article's rule sentence, its count 22 of 30 unchanged (a33f3f4); the case disambiguate_indexes_exact_match with one new R layer, no existing layer changed, parity 21 cases r, python, and the BACKLOG M6 row removed (74f3e11); Python from that head (edecb10). Both reviewers approved; the should rows (hydro H-01 the Signature docstring list omits the exact-match class; spec S-01 the name pool never draws the 0.6 class) go to a BACKLOG M6 row, since no later unit in the run edits the function; hydro H-02 (References bullet) goes to the housekeeping commit. Checks: validate 54 passed; r-test conformance 4475 passed; r-test disambiguate 23 passed; Python 4439 passed, 128 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description §Algorithm, Binding paragraph | Recorded on APPROVED; no later unit in the run edits the function, so a BACKLOG M6 row holds it. | backlog M6 |
| S-01 | should | description §Postconditions (by name, clause "none scores 1 and some scores at least 0.6") | Recorded on APPROVED; BACKLOG M6 row with H-01. | backlog M6 |

Second review: required: string_score is a named kernel (K-6, G-16; ROADMAP M6 Record)
