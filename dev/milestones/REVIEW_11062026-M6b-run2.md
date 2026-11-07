# Review 2026-11-06: M6b, run 2

Commits `32fa90e`..`59dacaa` on `python-port`, none pushed. `pixi run test` passes (2926 passed, 103 skipped), `pixi run lint` is clean, R conformance is green (714 conformance and vocabulary tests; testthat passes 4045), and `R CMD check --as-cran` gives the same 1 ERROR, 2 WARNINGs and 1 NOTE as run 1, all from the environment (LaTeX on the PDF manual and its leftover `hydroloom-manual.tex`, version 1.3.0 already on CRAN). All seven kickoff units landed. The five REVIEW_11062026-M6b-run1 dispositions are in RULES, SPEC D-11 and G-5 are edited, and the four citations are in the two descriptions. `add_pathlength` now stops on a missing `length_km` in both languages. `add_streamorder` (22 cases) and `add_streamlevel` (19 cases) are `r, python` in the parity table, and `add_pathlength` stays at 12. Every user-visible R change has a ROADMAP §4 row and NEWS. The two largest: `add_streamorder` on a node table gave 171 of 746 New Hope orders different from NHDPlus `StreamOrde` and now gives none, and `add_streamlevel` left 75 New Hope flowlines with no value and now gives every one NHDPlus `StreamLeve` less 1, because the table's outlet joins a larger river. Eight catalog keys are agent-drafted for the `remedies.json` read, which is still not done; that is the one Done-when item not met beyond the cells below. The done-check fails on the ten Log cells the items below hold and on ten BACKLOG M6 rows, none of them added this run; one Any time row was added, for the `plain` sentences of `stream_order` and `stream_calculator`. A correction to the kickoff: it says run 1's trailers showed the agent `model` field honored, but the run 1 review says they do not, and this run's trailers prove no more, since each is the text its brief dictates. Orchestrator slips: several calls went out in the same tool batch as the call they depended on, among them two Log commits batched with the agent writing the entry and three briefs. The unit 2 fix-round brief named findings before the reviewers had written them, the unit 3 Log brief stated the follow-up's result before the follow-up returned, and the unit 7 Python fix-round brief named `f5eb43b` before it existed. Each batch ran in order and every SHA, finding and entry matched, but the rule in orchestrator.md Running was broken each time.

## Rules proposed

### Stream order where a minor channel joins beside two main channels of the top order

On `add_streamorder_minor_tie`, two main channels of order 2 meet beside a minor channel, and R gives the flowline below order 2 because any upstream stream calculator of 0 blocks the increment; counting only flowlines with a stream calculator above 0 would give 3 (M6b.md lines 251, 286). No source in the repository settles which rule NHDPlus `StreamOrde` follows, and New Hope matches under either. Call taken: R's rule stays, §Definition states it, and one sentence says agreement with NHDPlus is unconfirmed. Reverse: step 6 increments when two or more of the orders with a stream calculator above 0 equal the largest, with the case regenerated, NEWS and a §4 row. Proposed line, under B-3: "Where no source settles whether an R rule matches the source product it imitates, the rule stays, its description says the agreement is unconfirmed, and the case is captured until a citation or a disposition decides it."

Disposition:

### SPEC I-9 starts stream level at 0

SPEC I-9 says stream level starts at 0, but the vocabulary, the User Guide (Appendix A, PDF p. 108), R 1.3.0 and R now start it at 1, and at 4 for an inland terminal (M6b.md line 349). Call taken: `add_streamlevel.md` cites the Appendix A start values for "at least 1" and I-9 only for "never missing"; SPEC is not edited. Reverse: if NHDPlus codes some feature 0, the description, R and the cases change to give it 0. Proposed line: none under RULES; a `plan:` edit of I-9 to read "stream level at 1".

Disposition:

### Which rows decide that a terminal level path is coastal

`add_streamlevel` counts a terminal level path as coastal when `coastal` is TRUE on any of its rows that reach the terminal, or on any of its rows when none does; R 1.3.0 read the one row that leaves the level path, and a level path naming only itself had no such row (M6b.md lines 368, 382). Nothing decides it, and B-2's refusal of a coding with several readings points toward stopping when the rows disagree. Call taken: any TRUE row makes the path coastal. Reverse: stop when the rows read disagree, or read only the outlet flowline found through `toid` or `levelpath_outlet_id`. Proposed line, under B-2: "A flag read for a level path comes from the rows that reach its terminal; where those rows disagree the call stops, naming the level path."

Disposition:

## Citations needed

- `add_streamorder.md` §Definition and §References: Pierson, Rosenbaum, McKay and Dewald (2008), or another source, for whether NHDPlus raises the order where two main channels of the top order meet beside a minor channel (the first item above); the reference was given from memory.
- `add_streamorder.md` §References: NHDPlusV2 User Guide pages for `StreamOrde`, `StreamCalc` and the stream-order rule, and the NHDPlus HR User's Guide (OFR 2019-1096) pages.
- `hy_vocab.json` 3DHP aliases `streamorder` and `streamcalculator`: the field names in the 3DHP data model, and whether 3DHP computes them with the NHDPlus divergence rule, since B-4 allows an alias only for the same quantity.
- `hy_vocab.json` 3DHP aliases `streamlevel` and `dnlevelpath`: the field names in the 3DHP data model.
- `add_streamlevel.md` §Edge cases: what level path 10000002 is in NHDPlusV2 VPU 16, and why NHDPlus gives `StreamLeve` 1 to the `walker` outlet (COMID 5329303), whose `DnLevelPat` names it.
