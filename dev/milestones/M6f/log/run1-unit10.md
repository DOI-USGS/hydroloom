### get_partial_length (Python) — 2026-12-06 — suite-v0.1.0

Diff `1d10a62`..`80a6bda` · commits `04439da` `80a6bda` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review + 1 fix · verdict REVISE · reviewers `hl-spec-reviewer`
Findings `dev/milestones/M6f/log/run1-unit10.findings.md`: 1 blocker, 2 should, 0 verify (`record`), 9 description-silent notes

get_partial_length ported to Python (04439da): src/hydroloom/measures.py, exported, align_names on both tables and never as_hy, a location with an id measured on the flowline that id names within rescale_measures' 0.1 tolerance and a row without one found by position, a pd.DataFrame of dn and up on the index of hydro_location, the docstring count of x recounted to 95. The orchestrator staged into the commit the regenerated hy_capabilities layer. The spec reviewer returned REVISE on S-01: a zero-row flowlines table with a location with no id raised a numpy TypeError from empty-list boolean masks. The fix round (80a6bda) builds the masks as bool, fills NaN where no flowline is chosen, adds a test for each path, and rewords the changelog fragment (S-03); S-02, the composed docstring's R list wording for a frame return, is roxygen beyond correctness and goes to a BACKLOG Any time row (P-4). All 27 shared cases pass. Checks: validate 58 passed; Python 4848 passed, 134 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | blocker | description §Algorithm step 3, §Postconditions | applied in 80a6bda. `_not_missing` in `measures.py` builds the not-missing mask as a bool array (`np.fromiter`, `count=len(values)`) and replaces both list masks (`_flowline_stops` and the by-position table). A second failure showed once the mask was fixed: with zero flowlines, `low[at]` indexed an empty array at step 4. The per-row lookup now fills NaN arrays and assigns only where a flowline was chosen. Tests added: `test_zero_flowlines_leave_a_present_position_not_found` (raises `partial_length_location_not_found`, row 1) and `test_zero_flowlines_give_missing_for_a_missing_position` (NaN, no stop). | accept |
| S-02 | should | checklist A-13 | not edited: the composed Returns and `hydro_location` text comes from roxygen, which is maintainer-authored (prose "Who writes"). The fix is either "In R," sentences with the Python shapes in the description's Docstring terms, or a substitution pair in a reviewed table item. | backlog Any time |
| S-03 | should | prose Avoid | applied in 80a6bda. "names" in "the flowline that `id` names" is now "identifies"; "naming the rows" is now "listing the rows". | accept |

Second review: not required
