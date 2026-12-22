### dissolve_polygons number arguments that are not numbers (follow-up) — 2026-12-12 — suite-v0.1.0

Diff `ba80dd4`..`2856524` · commits `78adca4` `8b2cf9d` `aea09c0` `2856524` · Assisted-by `general-task-execution (claude-opus-5.5); hl-implementer (claude-sonnet-5.5)` · effort high · read `aea09c0`
Rounds 1 (both APPROVED) · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5); hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run5-unit3.findings.md`: 0 blocker, 3 should, 3 verify (`record`), 11 description-silent notes

The BACKLOG M6 row of dissolve_polygons number arguments that are not numbers (M6h run 4 unit 2 spec description-silent note and S-01), the whole row. Description first (78adca4): R NULL or NA of any type, and Python None, NaN, or pd.NA, in max_hole_area or gap_tolerance stop with dissolve_number_missing, its texts widened to name them; a value that is not one number (text, logical, a vector; Python anything not int or float, bool included) stops with dissolve_number_invalid, agent-drafted (P-4), since the existing one-number keys name their own argument. Cases _hole_area_null, _hole_area_text, _gap_text, _gap_vector (8b2cf9d). R 1.3.0 compared a text max_hole_area as text and removed a 10,000 square meter hole, read TRUE as 1, and stopped inside R on NULL, a text gap_tolerance, and a vector; R now stops with the keys, an accident under B-1 and B-3 with NEWS (aea09c0). Python (2856524) checks both numbers in order, missing then invalid, and lands the two tests of run 4 unit 2 spec S-01. Hydro and spec APPROVED. Checks: validate 69; r-test dissolve 151, conformance 6819; test 6167 passed, 154 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | prose Term, then gloss | Key text proposal for dissolve_number_invalid, carried into the BACKLOG M6 row of keys drafted in M6h run 5 for the maintainer's read. Accepted and applied in the run 5 close-out (2026-12-12). | P-4 |
| H-02 | should | description §Edge cases | Edge cases rows dated R 1.3.0 like their neighbours, a sentence outside the binding sections, in the run's housekeeping commit. | P-2 |
| S-01 | should | description §Preconditions (a Python `int` is a number; "not otherwise checked"); SPEC A-10 | APPROVED; recorded. An int too large for a float (10**400) raises OverflowError from math.isnan; no later unit of this run edits dissolve_polygons. | record |

Second review: not required
