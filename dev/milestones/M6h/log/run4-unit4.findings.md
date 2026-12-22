# Findings — accumulate_downstream divergence with no number reading (follow-up) — merged — 2026-12-12

## 1. Implementation

| id | severity | anchor | location | claim | fix | response |
|----|----|----|----|----|----|----|
| H-01 | should | prose Error messages | remedies.json accumulate_divergence_not_number message, message_python, r_text | The message gives two fixes and then a closing sentence that restates the second, where the rule asks for what is wrong, which rows, and the one call that fixes it. | Proposed for the maintainer (P-4), not edited: end at "...or give the listed flowlines their number from the source data, then call again. add_divergence() recodes every divergence, NHDPlus Divergence included." and drop "to keep the source coding, give the listed flowlines their value from the source data instead." |  |
| H-02 | should | SPEC B-2 | algorithms/accumulate_downstream.md § Preconditions, new bullet, sentence "the missing-value stop above still covers divergence there" | The same sentence says `divergence` is not read where `divergence_fraction` is present (B-2: passes through untouched) and that a missing `divergence` still stops there, so a fraction-routed table with a blank Divergence on a flowline the fraction already apportions is refused for a column the routing ignores. | Either drop `divergence` from the missing-value stop where `divergence_fraction` is present and add a case beside `_not_number_fraction`, or state the reason the missing-value stop reads a column the routing does not, with its RULES source. |  |
| D-01 | blocker | kickoff M6h-run-4 unit 4 (B-2 correction); ROADMAP §4 | dev/plan/ROADMAP.md:214 | The row says the stop fires on `total = FALSE` where flow splits and lists only `total = TRUE` and one-row-per-flowline as not reading `divergence`. After `bba10dc` the stop does not fire where `divergence_fraction` is present, and the row does not name that or the case `accumulate_downstream_divergence_not_number_fraction`. The row was not updated before or with that R change. | Add a `plan:` commit that adds "with a `divergence_fraction` column, `divergence` is not read" and the `_divergence_not_number_fraction` case to the row. |  |
| D-02 | blocker | ROADMAP §4 (NEWS entry for a user-visible change) | NEWS.md:387 | The bullet says the function stops on a present, non-numeric `divergence` on a split network with `total = FALSE`. A table with `divergence_fraction` does not stop, so the bullet misstates the behavior it announces. | Add "and the table has no `divergence_fraction`" to the first sentence. |  |

## 2. Description

- Whether the not-number stop or `accumulate_value_inconsistent` comes first when the rows of one flowline hold "Minor" on one row and 2 on another; Algorithm step 3 orders not-number before disagreement but Preconditions' "which comes first" list does not place the new stop explicitly.
- none from this diff; the fraction-present rule is in `0aa6478`, and the two blockers are the plan and NEWS text that did not follow it.
- Rows of one flowline whose `divergence` differs only as text (such as "Main" and "Minor"), where `divergence_fraction` is present: the bullet lists `divergence` among the columns read for inconsistency, and the not-number bullet says it is not read. The code does not report them (S-01).
- Rows of one flowline with `divergence` "1" and "Main" (a number and text with no reading), with a fraction present: the same choice; the code does not report them.
- Text that is a number under `pd.to_numeric` but not a decimal ("Inf", " 2 ", "0x2"): the description says this does not bind; the code reads what `pd.to_numeric` reads, and text "NaN" or "nan" is refused as not a number, not stopped as missing.
- Missing-value stop before not-number stop before inconsistent-rows stop, across columns: the description gives the order in step 3 only; the code follows it.
- Text with no numeric reading in `var` or `divergence_fraction` stops as `accumulate_value_missing` (unchanged); the description says a value that is not a number reads as missing there, but names no case for it.

## 3. Idiom without anchor

| id | severity | anchor | location | claim | fix |
|----|----|----|----|----|----|
| D-03 | verify | prose Error messages (`remedies.json`) | inst/extdata/remedies.json, key accumulate_divergence_not_number, `message` and `r_text` | Proposal only (P-4). The message gives the remedy twice: "or give the listed flowlines their number from the source data" and, in the last sentence, "give the listed flowlines their value from the source data instead". It does not say that a `divergence_fraction` column lets the call run without reading `divergence`. | Cut the last sentence to "add_divergence() recodes every divergence, NHDPlus Divergence included." Consider adding "or add a divergence_fraction column" to the fix. Maintainer's choice; change `message`, `message_python`, `r_text`, and `stop_accumulate_divergence_not_number` together. |
| S-01 | verify | description §Preconditions (inconsistent-rows bullet, not-number bullet) | src/hydroloom/network.py:2358 | With `divergence_fraction` present and `total` false, `divergence` is in the columns read, but the inconsistency check compares its numeric reading, where text reads as NaN and `nunique()` drops NaN. Rows "Main" and "Minor" of one flowline, or "1" and "Main", are not reported, though the bullet says rows that hold different values in a column read stop. The not-number bullet says `divergence` is not read there (RULES B-2), which supports the code. | The maintainer decides in the description which bullet binds; if the inconsistency stop should cover text, compare the raw values for `divergence`. |

VERDICT: REVISE
