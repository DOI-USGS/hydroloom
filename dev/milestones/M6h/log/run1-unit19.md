### hydro_location_distance helper reuse (Python follow-up) — 2026-12-09 — suite-v0.1.0

Diff `68106ae`..`d6b4a5a` · commits `d6b4a5a` · Assisted-by `hl-implementer (claude-sonnet-5.5)` · effort medium
Rounds 1 review · verdict APPROVED · reviewers `hl-spec-reviewer (claude-sonnet-5.5)`
Findings `dev/milestones/M6h/log/run1-unit19.findings.md`: 0 blocker, 3 should, 1 verify (`record`), 3 description-silent notes

The BACKLOG M6 row of Python helper reuse in src/hydroloom/hydro_location_distance.py (M6g run 1 unit 7 spec S-01; unit 3 spec S-05, S-06), the whole row (d6b4a5a): _align_placement is gone and _place_impl reads both tables through _read_table with the key distance_placement_columns_missing; _text_column is the one caller of _identifier_values; floats go through network._numbers, since _numbers_or_stop stops on any missing value where length_km is masked by aggregate_id; a non-numeric length_km or topo_sort now stops with an existing catalog key instead of a pandas ValueError (A-10), with two tests and a changelog fragment. The silent list named what non-numeric values do, so the spec reviewer ran; its shell was denied, so it read the working tree and did not run tests or lint. It approved with S-01 (a text divergence now reads as not 2, a plausible wrong answer under B-1), S-02 (a text id_measure or distance_km gives missing results with no stop, B-1), and S-03 (_place_impl re-reads hydro_location_id); the three go to the unit 20 brief, whose get_subpath reads this module. Checks: Python 5833 passed, 138 skipped; lint clean.

| id | severity | anchor | response | disposition |
|----|----|----|----|----|
| S-01 | should | RULES B-1 (a broken divergence coding raises) | Recorded on APPROVED; listed in the unit 20 brief (get_subpath reads this module). | record |
| S-02 | should | RULES B-1 (a missing value on a known row gives a missing result; the function does not return a plausible wrong answer) | As S-01. | record |
| S-03 | should | checklist Helper reuse | As S-01. | record |

Second review: not required
