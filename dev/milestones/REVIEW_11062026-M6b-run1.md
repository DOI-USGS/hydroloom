# Review 2026-11-06: M6b, run 1

Commits `16b9594`..`a63fb78` on `python-port`, none pushed. `pixi run test` passes (2661 passed, 103 skipped), `pixi run lint` is clean, R conformance is green (673 conformance and vocabulary tests; the full testthat run passes 3758), and `R CMD check --as-cran` gives the same 1 ERROR, 2 WARNINGs and 1 NOTE as run 2, all from the environment (LaTeX on the PDF manual and its leftover `hydroloom-manual.tex`, version 1.3.0 already on CRAN). All six kickoff units landed: the REVIEW_11062026 dispositions in RULES with the seven M6a cells filled (the M6a done-check now fails only on BACKLOG rows), the two citations in References, and the `get_bridge_flowlines` `Index` named `id` in both the description and Python; then `add_levelpaths` and `add_pathlength`, each `r, python` in the parity table (17 and 12 cases, none R-only). `level_paths` is a named kernel (K-6), and both `add_levelpaths` Log entries are flagged for the co-maintainer's second review. The scale harness and asv are in: `pixi run scale` on New Hope compares 11 functions in 41 cases with every column equal, and `pixi run bench` results are committed; HU04 0204 waits for the `fixtures-v1` asset. R changes with NEWS: level-path ties fall to identifier byte order (§4 D-11), a missing weight stops with `weight_missing` (§4 S-6), and the B-3 accidents each Log entry lists. The done-check fails on the seven Log cells the items below hold and on ten BACKLOG M6 rows, three of them added this run (the `accumulate_downstream` missing-weight half, the `fixtures-v1` asset, a PR CI scale job); the `remedies.json` read by both readers is still among them. The `claude-sonnet-5.5` trailers do not show that dispatch honored the agent `model` field, because each trailer is the text its brief or prompt file dictates. Orchestrator slips: three briefs named a SHA in the same tool batch as the call that made it (each matched), and one Log commit ran before its entry was written and was redone.

## Rules proposed

### Level-path weight: one argument or two keys

SPEC D-11 reads "name match, then drainage area, then arbolate sum", but R `add_levelpaths` takes one `weight_attribute`, and no §4 row adds a second key (M6b.md unit 2 H-01, B-01). The hydrology reader agrees with one weight: NHDPlus leveling follows name and then arbolate sum, and drainage area is another weight a caller may pass. Call taken: name tier, then the one weight, then identifier byte order, with no case for a second key. Reverse: add a second weight argument in R and the description, with a §4 row, NEWS and a case. Proposed line, under B-3, with a `plan:` edit of D-11 to match: "A level path follows the name, then the one `weight_attribute` the caller passes, then identifier byte order; D-11's drainage area and arbolate sum are the two usual weights, not two keys."

Disposition: accept. Line under B-3 as proposed; `plan:` edit of D-11 to "Name match, then the one `weight_attribute` the caller passes; ties fall through to identifier byte order." The User Guide (Appendix A, PDF p. 108) has two tiers only: the flowline immediately upstream with the same name, else the one with the maximum ArbolateSum.

### `add_levelpaths` row order in R

R `add_levelpaths` returns its rows in ascending `topo_sort`, where D-14 keeps input row order (unit 2 B-02). Call taken: R stays as it is, Python keeps input order, and the 17 cases compare under `order: ignore` with no `key`. Reverse: a §4 row, R drops its `arrange()`, and the cases go to `order: exact`. Proposed line, under B-3: "Where R returns rows in an order D-14 does not give, the order changes in R only through a §4 row; until then its cases compare under `order: ignore` and Python keeps input order."

Disposition: accept. Line under B-3 as proposed. R stays, Python keeps input order, the 17 cases stay under `order: ignore`.

### CRS check on a function that reads a length column

SPEC G-5 lists `add_pathlength` among the functions whose CRS must pass G-4, but the function reads `length_km` and never measures geometry, so the description checks no CRS and does not cite G-5 (unit 5 H-01, unit 6 SP-01). The hydrology reader agrees with no check. Call taken: no CRS check in either language. Reverse: add the G-4 check and a case on geographic input. Proposed line, under B-3, with a `plan:` edit taking `add_pathlength` out of G-5: "G-4 and G-5 bind a function only where it measures geometry; a function that reads a length column checks no CRS."

Disposition: accept. Line under B-3 as proposed; `plan:` edit taking `add_pathlength` out of G-5.

### A missing `length_km` value in `add_pathlength`

A missing `length_km` value gives a missing path length for every flowline upstream of it, with no warning and no row named, where S-6 stops on a missing weight in `add_levelpaths` and `accumulate_downstream` (unit 5 H-02). The hydrology reader says the missing values are correct but should not be silent. Call taken: no R change, since no §4 row names one, and the Edge cases section states the behavior and how it departs from S-6. Reverse: a §4 row, a drafted catalog key, the stop or warning in both languages, and a case. Proposed line, under B-1 (accepting it reverses the call in the next description-side unit): "A missing value in a column a function adds up along the network stops the call, naming the flowlines by `id`, as S-6 does for a weight."

Disposition: accept. Line under B-1 as proposed; the call reverses in the next description-side unit: a §4 row, a drafted key for the missing `length_km` value, the stop naming the flowlines by `id` in both languages, and a case.

### `add_pathlength` on a node table

R 1.3.0 `add_pathlength` stopped on a node table with advice to add `toid`; the unit 5 builder made it convert with `add_toids()` and the `hy_node_to_topo()` message, following the code table's `via`, A-3 and A-5, and a TODO in the R source, with NEWS (unit 5 S-01). No §4 row or disposition names the change, and D3-45 calls `via` guidance, so `via` alone does not decide it. Call taken: the conversion stays. Reverse: restore `hy_dispatch_error(..., hy_guidance_topo)` in `add_pathlength.hy_node`, drop the conversion from the description, and make the `new_hope` case a raise case. Proposed line, under B-3: "A function whose code table gives `via: add_toids` for a node table converts it with the `hy_node_to_topo()` message, in place of stopping, and the change goes in NEWS as an accident."

Disposition: accept. Line under B-3 as proposed; the NEWS clause stays.

## Citations needed

- `add_levelpaths.md` §Definition (unit 2 H-07): resolved. The User Guide stream-leveling rule (Appendix A, PDF p. 108) has two tiers: "at any confluence, if there is an NHDFlowline feature immediately upstream with the same name, that feature is selected as the main path. If there is no matching name immediately upstream, the NHDFlowline feature with the maximum ArbolateSum value is selected"; stream-level assignment stops at a `Divergence` 2. The middle tier, a name over no name, is hydroloom's own and appears in no NHDPlus source. §Definition and §References say so in place of "its page is a citation needed"; the tier stays, as R behavior the walker test passes with.
- `add_levelpaths.md` §References (unit 2 H-08): resolved, PDF page numbers. PlusFlowlineVAA `LevelPathI` and `HydroSeq` p. 54, `ArbolateSu` p. 55 (not p. 53); Appendix A `ArbolateSum` and `StreamLevel` p. 108, `HydroSeq` p. 108 to 109, `LevelPathID` p. 109.
- `add_pathlength.md` §Remedies (unit 5 H-05): resolved. The length column is `lengthkm` in the 3DHP flowline specification (beside `pathlength` and `arbolatesum`), `lengthkm` in the ENHD v3 network attributes, and `LENGTHKM` in E2NHDPlusV2 and NHDPlusV2; list them as the aliases of `length_km`.
- `add_pathlength.md` §References (found in this review): the bullet says "page numbers of the PDF" but four are wrong. PDF pages: PlusFlowlineVAA `PathLength` and `LengthKm` p. 55; NHDFlowline `LengthKM` p. 160; QA Check 21 p. 105; the river profile p. 90. Appendix A p. 108 is right.
