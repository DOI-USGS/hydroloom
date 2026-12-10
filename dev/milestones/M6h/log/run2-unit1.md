### remedies.json drafted keys and the read by both readers — 2026-12-09 — suite-v0.1.0

Diff `7f84822`..`2b6523d` · commits `2b6523d` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high
Rounds 1 read (moment docs), record only · verdict APPROVED · reviewers `hl-hydro-reviewer (claude-opus-5.5)`, `hl-modeler-reader (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run2-unit1.findings.md`: 0 blocker, 46 should, 5 verify (`record`), 3 description-silent notes

Agent-drafted keys for units 3 and 4 (2b6523d): confluences_divergence_not_number and hydro_location_distance_number_invalid from the unit 19 drafts, rows named by id on indexes and hydro_location_id on positions (B-2), and the get_node id form as two keys beside the count keys, get_node_geometry_empty_ids and get_node_geometry_type_invalid_ids, so every r_text stays true until unit 3 (P-1); fix_flowdir is left out of the id keys because its fn_list form need not carry an id. Then the ROADMAP M6 read of the 124 keys added and 4 changed since 39cd61e, less the four accepted on 2026-12-05, by both readers, with the ten in-row proposals of the BACKLOG row and nine held M3 findings. Both readers say all ten in-row proposals hold but the partial_length note (the modeler closes the two partial_length items), and of the M3 findings only add_toids H-03 holds (add_divergence() replacing NHDPlus Divergence is in fix, not in message). New proposals: unglossed aggregate feature, aggregate flowpath, hydro location, flownetwork, fromnode and tonode; Python texts naming from and missing where Python has from_ and None; degrees wording on two warnings; zero-length flowlines and the measure range keys; end flowlines for outlet flowlines; long partial_length sentences. Every proposal on catalog text is the maintainer's (P-4) and its cell stays open for the review file. H-03 (the divergence key's raised_by against the descriptions) goes to unit 4, which writes the Remedies rows; H-08 (check_hy_graph.md names a second r_text of needs_topo that no longer exists) is a stale sentence outside the binding sections for the housekeeping commit. Checks: validate, r-test remedies, test_remedies, docstrings-check pass at 2b6523d.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| H-01 | should | description index_points_to_waterbodies §Preconditions (geographic: "returns `near_wb_dist` in degrees"); calibration G-2 units | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-02 | should | description add_measures §Algorithm step 5 (T of 0 gives 0 and 0) and key measures_line_zero_length; hydro_location_measure_range_invalid condition | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-03 | should | description get_confluences §Preconditions and §Remedies; description get_subpath §Preconditions ("and nothing else") and §Remedies | Unit 4 adds the key to the Remedies rows of the functions it is raised by, or drops get_subpath from raised_by where get_subpath cannot reach it. | see D3-146 |
| H-04 | should | prose Term, then gloss; calibration (users meet divergences) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-05 | should | description get_confluences §Definition, last paragraph (node form picks the flowline that passes through) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-06 | should | prose Term, then gloss; calibration I-4 (terminal, outlet) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-07 | should | description index_points_to_waterbodies §Edge cases (NHDPlusHR WBArea_Permanent_Identifier and 3DHP waterbodyid3dhp are not flowline aliases of wbid) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-08 | should | description check_hy_graph §Preconditions ("in R, the second of the key's r_text entries") | Stale sentence outside the binding sections; the run's housekeeping commit. | P-2 |
| H-09 | should | prose Shape (rarely past 50 words) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-10 | should | held in-row proposal (M6g run 1 unit 8 hydro H-03), holds; description get_subpath §Preconditions | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-11 | should | held in-row proposal (unit 2 hydro H-03), holds | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-12 | should | held in-row proposal (unit 5 hydro H-04), holds; description add_measures §Algorithm step 3 (links from geometry where there is no toid) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-13 | should | held in-row proposal (unit 3 hydro H-06), holds | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-14 | should | held in-row proposal (M6h run 1 unit 2 hydro H-04), holds | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-15 | should | held in-row proposal (unit 6 hydro H-03), holds | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-16 | should | held in-row proposal (unit 6 diff D-03), holds | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-17 | should | held in-row proposal (unit 8 hydro H-02), holds; description fix_flowdir §Edge cases (a flownetwork is read) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-18 | should | held in-row proposal (unit 8 diff D-02), holds; RULES B-2 | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-19 | should | held in-row proposal (unit 8 hydro H-05), holds; description fix_flowdir §Remedies | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| H-20 | should | held finding add_toids H-03 (M3.md line 906), holds; SPEC D-9 | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-01 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-02 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept, gloss only; one term for the two families declined |
| M-03 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-04 | should | brief (does the Python text name Python things) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-05 | should | brief (does the Python text name Python things) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-06 | should | prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-07 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-08 | should | prose Shape | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-09 | should | prose Shape | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-10 | should | prose Term, then gloss; prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-11 | should | prose Shape | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-12 | should | prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-13 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-14 | should | prose Term, then gloss | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-15 | should | prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-16 | should | held in-row (M6g run 1 unit 8 H-03); prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-17 | should | held in-row (unit 2 H-03) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-18 | should | held in-row (unit 5 H-04); prose Error messages | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-19 | should | held in-row (unit 3 H-06); prose Shape | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-20 | should | held in-row (M6h run 1 unit 2 H-04) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-21 | should | held in-row (unit 6 H-03) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-22 | should | held in-row (unit 6 D-03) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-23 | should | held in-row (unit 8 H-02) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-24 | should | held in-row (unit 8 H-05) | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-25 | should | held in-row (unit 8 D-02); RULES B-2 | Proposal for the maintainer's text (P-4); carried in the review file. | accept |
| M-26 | should | held M3 add_toids H-03 (M3.md line 906); SPEC D-9 | Proposal for the maintainer's text (P-4); carried in the review file. | accept |

Second review: not required
