# Findings — disambiguate_indexes exact match first (follow-up) — merged — 2026-12-06

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | description §Algorithm, Binding paragraph | disambiguate_indexes.md § Signature, Docstring (A-13) paragraph | The paragraph lists what the composed docstring must say as "the normalization, the 0.6 rule, and the byte-order tie" and adds the boundary rule, but leaves out the exact-match class that the Binding paragraph now lists ahead of the 0.6 rule. A docstring composed from this list can still describe the nearest flowline at 0.6 winning over a farther exact match, the behavior G-16 reversed. | Add the exact-match class (s = 1) to the list of rules the docstring states, and to the roxygen sentences the R change corrects if the `@description` or `@returns` text describes the 0.6 rule alone. |  |
| S-01 | should | description §Postconditions (by name, clause "none scores 1 and some scores at least 0.6") | tests/python/test_disambiguate_indexes.py `NAMES` and `test_by_name_the_kept_candidate_is_in_the_best_class` | By inspection, the names in `NAMES` normalize to forms that score 1 against themselves or well below 0.6 against each other ("big river", "mill creek", "elk fork"), so class 1 (at least 0.6, not exact) is never drawn. No property exercises the middle clause, the split of the boundary-rule tie group between the exact class and the 0.6 class, or exact-over-nearer-0.6. Only the manifest case `disambiguate_indexes_exact_match` covers it. The PR body's claim that the new property covers the Postconditions bullet holds for classes 0 and 2 only. | Add a name scoring 0.6 or more but below 1 against one already in `NAMES`, for example "Bear Creek" beside "Mill Creek" (0.6 per the description's Edge cases), so a draw can hold all three classes. |  |

## 2. Description

- (none for this diff; the exact-match class, its exact float64 test, the boundary rule keys, and the exact_match case agree with SPEC G-16 and G-9 as printed, and the case geometry gives offsets 20, 21, and 29 m with 191 interior, so the boundary rule does not enter)
- None new in this diff. The exact-match class, its exact float64 comparison, and the tie group (point, class, rank) are stated in Algorithm step 5 and Binding.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| H-02 | verify | source hydrolink, nhd_mr.py | disambiguate_indexes.md § References, hydrolink bullet | The bullet still gives `select_closest_flowline_w_name_match` as "the nearest flowline meeting similarity_cutoff, 0.6, else the nearest", which no longer matches §Definition's statement of hydrolink's rule with the exact match first. The line is unchanged text, so this is not a binding finding. | Add "an exact match first" to the bullet so References and §Definition give hydrolink's rule the same way. |
| H-03 | verify | — | fixtures/make/disambiguate_indexes.R, point 19 drainage area | Point 19 sits upstream of the Bear Creek and Mill Creek confluence on the upper Bear Creek side (191, 30 km² at its outlet) but carries 50 km² in `disambiguate_indexes_point_areas`, the drainage area of lower Bear Creek (193). No magnitude case reads it today, but a gage above a confluence cannot drain more than the flowline it sits on. | If a magnitude case is ever added for point 19, give it an area at or below 30 km², or leave it as is with a comment that the value is unused. |
| S-02 | verify | none | src/hydroloom/disambiguate.py:258 | The array `below` now holds three classes (0 exact, 1 at least 0.6, 2 the rest), so the name no longer says what it holds. | Rename to `match_class`. |
| S-03 | verify | none | tests/python/test_disambiguate_indexes.py `test_name_rule_is_the_cutoff_not_the_best_score` | The name and docstring present the 0.6 cutoff as the whole name rule, though both kept candidates are exact matches, and it asserts an inline computed row that `disambiguate_indexes_worked_example` covers (the S-02 item already on the BACKLOG M6 row). | Fold into that BACKLOG item; no change in this unit. |

VERDICT: APPROVED
