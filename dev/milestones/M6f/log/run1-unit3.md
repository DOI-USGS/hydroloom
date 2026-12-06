### rescale_measures description, cases, and R change — 2026-12-06 — suite-v0.1.0

Diff `cc83aaf`..`f6f26b8` · commits `d87c82d` `3c66ea9` `0bec37d` `f6f26b8` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · read `d87c82d`
Rounds 1 review · verdict APPROVED · reviewers `hl-hydro-reviewer`, `hl-diff-reviewer`
Findings `dev/milestones/M6f/log/run1-unit3.findings.md`: 0 blocker, 8 should, 6 verify (`record`), 4 description-silent notes

R 1.3.0 rescale_measures took scalars only, errored internally on vectors, NA, and empty input, and within 0.1 outside the range rounded all three values to one decimal and returned values such as -0.2, 100.2, or NaN, with typed text beyond. The description (first read at d87c82d) clamps a measure within 0.1 of the flowline's range to 0 or 100 and stops on from >= to (measure_range_invalid) and further outside (measure_outside_range) under RULES B-1 and a new ROADMAP section 4 row (3c66ea9); vectors with length-1 recycling, NA in NA out, empty in empty out, and the unequal-length stop (measure_lengths_differ) are accidents under B-3, NEWS only (0bec37d); eleven cases with exact comparison since the step 4 expression order binds, one value-column layer of 96 KiB (f6f26b8). It reads none of the four 3DHP fields and needs no A-4 row. Both reviewers approved; the should rows (hydro H-01 to H-06, diff D-01 and D-02) are recorded and listed in the unit 4 brief. Four builder calls go to the review file: Python from_ for the keyword from, numpy float64 reading of arguments, a 1-D ndarray result, and the 0.1 tolerance kept from R with no source. Checks: validate 55 passed; r-test conformance 4519 passed; r-test utils 21 passed; Python 1 failed (test_api, until unit 4), 4463 passed.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | SPEC G-9 | Recorded on APPROVED; listed in the unit 4 brief. | record |
| H-02 | should | SPEC D-13; RULES B-1 | Recorded on APPROVED; listed in the unit 4 brief. | record |
| H-03 | should | source usgs_hydrofabric_theme.md, Flowlines; prose Term, then gloss | Recorded on APPROVED; listed in the unit 4 brief. | record |
| H-04 | should | description § Postconditions | Recorded on APPROVED; listed in the unit 4 brief. | record |
| H-05 | should | description § Algorithm, tolerance paragraph | Recorded on APPROVED; listed in the unit 4 brief. | record |
| H-06 | should | prose Error messages | Recorded on APPROVED; listed in the unit 4 brief. | record |
| D-01 | should | description §Postconditions, §Edge cases | Recorded on APPROVED; listed in the unit 4 brief. | record |
| D-02 | should | prose Shape; ROADMAP §4 row | Recorded on APPROVED; listed in the unit 4 brief. | record |

Second review: not required
