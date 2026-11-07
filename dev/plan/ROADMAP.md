# hydroloom Python port — ROADMAP

Milestones in the order chosen so that each is useful if the next never happens. Each brief is what a person or agent starting that milestone reads, together with the SPEC anchors it names. Rules are in SPEC.md, reasoning in DESIGN.md, harness and gates in VERIFICATION.md, the maintainer's principles for what those leave open in RULES.md.

## Unit of work

Inside every milestone that touches a function, the unit of work and of review is one function in dependency order:

1. Its algorithm description (SPEC S-8) and conformance cases (S-4, S-5, S-6), written in a description-side session that may read `R/`.
2. The R-generated expectations (S-7); where the function carries an intended change (§4), the R edit, its new cases, and a NEWS entry in the same step (D-16). No R kernel extraction (K-10).
3. The Python function against the same cases and the same signature (A-16), written in a Python-side session that never opens `R/`, from the description and the SPEC anchors it cites alone, so the Python reads as Python rather than as a transliteration. Exemplar and named-kernel (K-6) changes are flagged in the Log for a second human review when a co-maintainer joins (§3).

One function is one logged review round and one commit set, committed directly to the `python-port` branch; there are no milestone branches and no per-milestone pull requests. `python-port` reaches `main` by a merge commit when the maintainer chooses. Each milestone starts with the maintainer reading its section of `BACKLOG.md` and ends when its done-check passes. Its record is `dev/milestones/M<n>.md`, created when the milestone starts: Summary (written at close), Plan (one line per run), Log (one entry per run with the reviewed diff's base and head SHAs, the findings table, the implementer's responses, and a disposition column holding the maintainer's decisions, filled by an agent only where a disposition, a §4 row, or a `RULES.md` principle fills it, AGENTS rule 8). There is no Decisions table from M4 on. Work a run finds outside its units is a `BACKLOG.md` row; a case nothing decides is an item in `dev/milestones/REVIEW_<date>.md`, written only when the done-check fails and the one file the maintainer reads, each item with a proposed `RULES.md` line (`.kiro/context/orchestrator.md`, `review-template.md`). The two sides are independent once the M5 exemplar slice has landed; no phase-2 description is written before it (RULES P-5). After it, phase-2 descriptions can be written while phase 1 is ported.

## 1. Milestones

A milestone closes when `Rscript dev/done_check.R M<n>` exits 0 (the conformance and vocabulary tests, no empty Log cell, no BACKLOG row under the milestone) and the Done-when items it cannot check are read once. Two gates hold inside every milestone from M3 on. The per-function gate, checked before any Python is written: the description passes the template validator; every case is in the manifest with `fixture`, `expected`, `compare`, `order`, `supported_by`, and `generator`; `expected/<function>.gpkg` has a layer per case; the last R conformance run on the function is green. The kernel gate, for a function whose description names a kernel (K-6): the description's Postconditions and Algorithm are drafted and the signature is stated before the implementer starts, since the signature binds.

### M1. Vocabulary out of the R package

- Deliverable: `inst/extdata/hy_vocab.json` and `abbreviations.json` with their JSON Schemas, `abbreviations.json` a schema-valid stub until G-16 fills it from hydrolink; the R package reads them at runtime (S-2, S-3); the hard-coded mapping in the `hy` layer removed, with the `outletID` alias lowercased so it matches; the exported `hydroloom_name_definitions` object (kept an object, assigned in `.onLoad`) and `hydroloom_names()` served from the file; the `tier` and `plain` fields filled for every term: 46 as of 1.3.0, the five added there (`hydro_location_id`, `distance_km`, `past_end_km`, `id_from_measure`, `id_to_measure`) included, each `plain` sentence agent-drafted and marked `DRAFT:` until the maintainer reviews it. jsonlite to Imports. R-only; lands on `python-port`.
- Done when: every existing testthat test passes unchanged; the vocabulary schema test (S-10; jsonvalidate in Suggests) passes; the `plain` and `definition` fields have a `review-description`-style read by the hydrology and modeler readers dispositioned in the Log (prose.md); no alias mapping or definition text remains in `R/` outside the vocabulary loader, and `good_names` comes from the file (the attribute-name constants in `00_hydroloom.R` and the literals inside function bodies stay, since they serve tidyselect and `.data` masking); `R CMD check --as-cran` is clean.
- Load: SPEC S-1, S-2, S-3, I-15.
- Do not touch: any test expectation, any function body beyond the name lookup, any Python file.
- Record: `dev/milestones/M1.md`, light form (one Log entry per change a reviewer looked at).
- Blockers: none.

### M2. Conformance manifest and R harness

- Deliverable: `manifest.yaml` with its schema, the fixture set (S-5), the R harness that writes expectations under `HYDROLOOM_WRITE_EXPECTED=1` and compares otherwise (VERIFICATION §2); existing testthat value assertions migrated into cases with generated expectations; the non-frame converters (graph, traversal, scalar) and the `returns` and `key` fields in the manifest (S-4, S-7), since the migration meets `make_index_ids` here; the CRAN-shipped collation and vocabulary tests (D-1, S-10); the manifest schema check and the description template validator (S-8: front matter and every heading present) as conformance tests in the same R harness, so M3 runs them with no Python tooling; `pixi run validate` wraps them from M4. `inst/extdata/new_hope_mainstems.csv` is the `aggregate_id` source for the New Hope fixture and `tests/testthat/helper-mainstems.R` the assembly to migrate. R-only; improves the R package's test discipline regardless of the port.
- Done when: every migrated assertion is a manifest case and its testthat original is deleted; `devtools::test()` from the checkout runs conformance and the tarball check skips it cleanly; the parity table generates from `supported_by` with every function `r` only.
- Load: SPEC S-4 to S-7, S-10, I (all), D-13, D-14.
- Do not touch: function bodies; the intended changes (that is M3).
- Record: `dev/milestones/M2.md`, light form.
- Blockers: none.

### M3. Descriptions, cases, and intended changes for the phase-1 functions

- Deliverable: for the phase-1 functions (§2), the algorithm description with its YAML `requires` front matter, the boundary and tie cases, and the R-generated expectations; `remedies.json` with the keys those descriptions cite (A-10); the intended changes that land on these functions (§4: sibling order, SCC cycle check, `hy_capabilities()` shape, identifier ingest, the one condition class, adjacency and traversal order, zero-row input, `add_toids` missing divergence and `tonode`) as edits to the existing bodies, new R code written to K-4 and K-6, with their NEWS entries and new expectations. Each description runs through `review-description` (the hydrology reader) before its expectations are generated. On `python-port`.
- Done when: every phase-1 function has a description passing the template validator (M2's R conformance test) and a `review-description` round dispositioned in the Log; every D rule the description cites has a fixture that exercises it, except D-15, which the D-7 hypothesis property holds (VERIFICATION §4); conformance passes before and after each intended change except where its NEWS entry says otherwise; `hy_capabilities()` returns the (function, available, via) frame from a code table that a testthat test checks against the manifest's `requires`.
- Load: SPEC K-1 to K-11, D (all), I (all), A-2 to A-4, A-10, S-6, S-8.
- Do not touch: functions outside phase 1; any Python file; existing R bodies beyond the intended changes.
- Record: `dev/milestones/M3.md`; one Log entry per description review and per intended change.
- Blockers: `sort_network` calls `check_hy_graph` first (D-8), so the SCC change to `check_hy_graph` lands here although the function is phase 2. The `.kiro/` files (hydrology reviewer and `review-description` at least) are in the tree.

### M3-2. Fixture architecture document

- Deliverable: `dev/FIXTURE_ARCHITECTURE.md`, a standalone document for a reader who has not read SPEC, DESIGN, or the descriptions: Python developers who will write or review a ported function, and readers interested in how agent sessions were used to port an existing R package. It explains the two-language arrangement through the conformance fixtures: what a fixture is, how a case becomes an R-generated expectation, what the boundary and tie fixtures force on a kernel below the K-1 boundary, which description sections bind the Python, and how the description-side and Python-side sessions are kept apart and reviewed. Terms and sentences come from hydroloom's README and overview vignette, framing from DESIGN §1, §4, §7 and SPEC K, S, D; diagrams in Mermaid; every count read from the suite at the commit described; entry points by reader at the top. Documentation only; on `python-port`.
- Done when: one review round by two independent readers, the hydrology reader (`hl-hydro-reviewer`, moment `docs`) and a Python reader (`hl-style-reviewer`, reading the document as a Python developer new to the project), merged by `hl-aggregator`, with one fix round and a Log entry; every count and path in the document matches the repository at the head commit; no `—` disposition cell in the Log, checked by hand since `dev/done_check.R` takes `M<n>` names only and M3-2 changes no file its conformance item reads; the maintainer has read the document.
- Load: DESIGN §1, §4, §7, §9; SPEC K-1 to K-6, K-9, S-1, S-4 to S-8, I-1, I-2, I-4, D-1, D-4 to D-8, D-13, D-14; VERIFICATION §2, §4; `fixtures/index.yaml`; the worked examples in `algorithms/sort_network.md`, `make_index_ids.md`, `navigate_network_dfs.md`; `.kiro/agents/` and `.kiro/workflows/` for the session arrangement.
- Do not touch: SPEC, DESIGN, VERIFICATION (the document cites them and adds no rule); anything under `inst/extdata/`; `R/`; README and articles (RULES P-4).
- Record: `dev/milestones/M3-2.md`, light form (one Log entry for the review round).
- Blockers: none. Independent of M4.

### M4. Python skeleton

- Deliverable: `pyproject.toml` with `[project]` and the pixi workspace (tasks `validate`, `lint`, `test` at least; `validate` wraps M2's R-side checks), `.pre-commit-config.yaml` with the schema validators (VERIFICATION §3), `.Rbuildignore` additions, `src/hydroloom/` with `_kernels/`, `index_ids.py`, `_hy.py`, `network.py` as empty modules with the import-linter contract, `_kernels/csr.py` as the one real module (language-local, oracled by `make_index_ids` cases) with its hypothesis properties, which is also the first `port-function` run; `tests/python/` with the conformance harness reading the manifest and the `test_api.py` assertion; `src/hydroloom/CLAUDE.md`, `tests/python/CLAUDE.md`, `.github/PULL_REQUEST_TEMPLATE.md`; the ruff rule set (VERIFICATION §6); the `docstrings.json` generator in `dev/` and its diff job; the path-filtered CI workflows that start and short-circuit. Release jobs, the PyPI name, accounts, and tokens are not M4 work: David sets them up when the first release is ready, before `py-v0.1.0` (§3).
- Done when: `R CMD check --as-cran` on the tarball is as clean as before M4; `pixi run r-check` reproduces it; `pixi run test` runs the harness against zero implemented functions and reports every case skipped; `csr.py`'s properties pass; `test_api.py` passes against `supported_by`; `docstrings.json` regenerates with no diff; the A-13 substitution table is its own Log entry, read against prose.md; a Windows, macOS, and Linux `py-test` job goes green on the empty package. (The PyPI stub moved to M5: REVIEW_11012026, RULES P-5.)
- Load: SPEC K-2, K-9, A-13, A-18; VERIFICATION §1, §3, §6, §7 (the L rules on layout, packaging, and dependencies live there).
- Do not touch: towncrier, Renovate, asv, pooch, the scheduled jobs. Each arrives in M5 or M6 with the first function that needs it. hypothesis arrives here, for `csr.py`.
- Record: `dev/milestones/M4.md`; the `csr.py` run is the first full `port-function` Log entry.
- Blockers: none; the `.gitignore` negations and the `AGENTS.md` merge closed 2026-10-25 (§3).

### M5. First Python functions, py-v0.1.0

- Deliverable, in this order of `port-function` runs: (1) the exemplar slice, one run and the first PR-sized commit set: `as_hy` at the A-16 scope (vocabulary-alias renaming, I-2, I-3, I-5, I-12, G-14, the private `_hy_reverse`), `representation`, `_route` and the `@requires` registry, `make_index_ids` returning `IndexIds` (with optional `main`, `edge_id`), `_kernels/csr.py` from M4 as its kernel; reviewed disproportionately because it sets the pattern everything else copies; flagged in the Log as an exemplar item. (2) The naming block: `hy_reverse`, `is_hy`, `register_names`, `name_definitions`, `align_names`, one run; the effort sweep (medium against high) runs here or on (3). (3) `add_toids`. (4) `sort_network` and `add_topo_sort`, with the SCC kernel in `_kernels/walk.py` (D-8; the public `check_hy_graph` wraps it in phase 2). (5) `navigate_network_dfs`, a named kernel (many-start DFS, K-6); flagged in the Log as a named-kernel item. Also `capabilities`, `is_dendritic`, `errors.py`, the first towncrier fragment, hatch-vcs, the permutation-invariance property (D-7) over every manifest function. Release setup is David's, done when this release is ready and outside the agent-based process (§3; the steps are in VERIFICATION §7): `.gitlab-ci.yml` release jobs, the PyPI and TestPyPI accounts, tokens, the protected tag. Then `rc/py-0.1.0` to TestPyPI and `py-v0.1.0` to PyPI.
- Done when: every phase-1 manifest case passes on all three platforms and both Python versions; `py-min-versions` passes at the floors; permutation invariance holds on every fixture; the `hydroloom` name is registered on PyPI and TestPyPI and the wheel installs clean and passes conformance in the release job; every phase-1 function is `r, python` in the parity table, which it is when it passes in Python every case not marked `r_only:` (RULES P-5), except cases whose `prepare` or conversion route is a phase-2 function, which move to M6 (P-5); every Log entry has its dispositions filled.
- Load: SPEC K (all), I (all), D-1, D-3 to D-8, D-13 to D-16, A (all), S-6, S-7; the phase-1 descriptions.
- Do not touch: phase-2 functions; the accessor (A-7, later); anything geometric; public `hy_reverse(source=)` beyond the private helper until the naming block.
- Record: `dev/milestones/M5.md`; items flagged for a later second review: the exemplar slice, `navigate_network_dfs`.
- Blockers: M3 and M4 complete; BACKLOG M5 read.

### M6. Port in dependency order

- Deliverable: phase 2 then phase 3 from §2, each function by the unit of work above. Arrivals with the function that first needs them: asv and the scale harness with `add_levelpaths` (the first sequential kernel, VERIFICATION §5); pooch and the domain fixture with the scale harness; the WBD benchmark before `dissolve_polygons`; the units conformance case with `navigate_hydro_network` (G-3); the state-plane case with `index_points_to_lines` (G-4). A `py-v0.x` release when a group lands. 1.0 is parity with hydroloom 1.3.0, phases 1 to 3 (DESIGN §9; 2026-10-25).
- Done when, per function: its description, cases, R-generated expectations, and Python function are one logged round on `python-port` and the parity table row reads `r, python`, and the phase-1 cases whose `prepare` or conversion route is that function go `[r, python]` with it (moved from M5, P-5); per release: `pixi run scale` and `pixi run bench` on record for that tag (VERIFICATION §5); `remedies.json` text has a read by both readers dispositioned in the Log (prose.md; moved from M3, D3-178).
- Load: per function, the SPEC anchors its description cites; for phase 3, G (all).
- Do not touch: a function whose upstream in the dependency order is not yet at parity.
- Record: `dev/milestones/M6<letter>.md`, one per function group; items flagged for a later second review: every named kernel (`add_levelpaths`, `add_pfafstetter`, `get_bridge_flowlines`, `navigate_hydro_network`, `index_points_to_lines`' `project_point_to_line`, `disambiguate_indexes`' Levenshtein).
- Blockers: the WBD benchmark result for the dissolve implementation (BACKLOG M6); the scale fixture is NHDPlus HR HU04 0204 (closed 2026-10-25).

### M7. Documentation with two tabs

- Deliverable: the pipeline article "From a file to a model-ready network" as the first page and the end-to-end test (VERIFICATION §5); the generated representation map; one existing vignette converted to a Quarto article with `{.panel-tabset}`; tabs added to the rest as functions reach parity, the indexing article with the indexing group (its R chunks read hydrogeofetch's `sample_data.R`, so its Python tab needs the same GeoPackage by path or pooch key, VERIFICATION §6); quartodoc reference under `python/`; the README first screen and the three orientation paragraphs (DESIGN §8). Started once M5 ships, grown through M6.
- Done when: every code tab runs at build time in the `docs` environment; the pipeline article passes as the end-to-end test in both languages; an article without a Python tab says so in one line.
- Load: DESIGN §8; SPEC A-13; VERIFICATION §6.
- Do not touch: the R API reference build (pkgdown as today).
- Record: `dev/milestones/M7.md`; the `milestone-docs` report dispositioned per page.
- Blockers: M5.

## 2. Function inventory

Every hydroloom 1.3.0 export and its treatment. Phase 1 is M5; phases 2 and 3 are M6 in dependency order; wrapper is a one-to-three-line shapely or geopandas call kept for name parity. The generated parity table replaces this once the manifest carries `supported_by`.

| R export | Group | Phase | Python | Note |
| --- | --- | --- | --- | --- |
| `hy`, `hy_reverse`, `is.hy` | naming | 1 | `as_hy`, `hy_reverse`, `is_hy` | I-14 |
| `hydroloom_names`, `hydroloom_name_definitions`, `align_names` | naming | 1 | `register_names`, `name_definitions`, `align_names` | read the vocabulary |
| `hy_network_type`, `hy_capabilities`, `is_dendritic` | representation | 1 | `representation`, `capabilities`, `is_dendritic` | A-2, A-4; as of 1.3.0 R's table has a `has_aggregate_flowpath` predicate (`aggregate_id` and `length_km` present, topo or node) gating the aggregate-flowpath group |
| `hy_topo`, `hy_leveled`, `hy_node`, `hy_flownetwork` | representation | 1 | pattern names from `representation()` | doc pages only in R |
| `add_toids` | topology | 1 | same | ingest normalization and I-5 fill live here |
| `make_index_ids` | topology | 1 | returns `IndexIds` | K-2, K-3; `IndexIds` carries optional `main` and `edge_id`; R already has `mode = "to" | "from" | "both"`; neighbor order by identifier is an intended change (§4, D-5) |
| `sort_network`, `add_topo_sort` | topology | 1 | same | D-4; output order is contract |
| `navigate_network_dfs` | navigation | 1 | same | frame or `IndexIds`; D-6 |
| `check_hy_graph` | validation | 2 (lands in M3) | same | D-8 |
| `make_node_topology` | topology | 2 | same | includes the non-dendritic case |
| `to_flownetwork`, `subset_network` | topology | 2 | same | |
| `get_bridge_flowlines` | topology | 2 | same | Tarjan-style sequential kernel |
| `add_levelpaths`, `add_pathlength`, `add_streamorder`, `add_streamlevel` | attributes | 2 | same | in that order; D-11, D-12 |
| `add_divergence`, `add_return_divergence` | attributes | 2 | same | need the node pattern; D-9 |
| `add_pfafstetter` | attributes | 2 | same | needs the leveled pattern; sequential kernel |
| `accumulate_downstream` | attributes | 2 | same | triangular solve on dendritic; bridge-aware on non-dendritic |
| `navigate_hydro_network` | navigation | 2 | same | UT / UM / DM / DD with distance limits; G-3 |
| `make_attribute_topology` | topology | 3 | same | endpoint kd-tree with the D-10 rule |
| `index_points_to_lines` | indexing | 3 | same | G-6 to G-8; `aggregate_ids` constrains each point to the flowlines carrying its `aggregate_id`, exclusive with `ids` (1.3.0); `id_measure` returned on every call |
| `index_points_to_waterbodies` | indexing | 3 | same | point-in-polygon: `STRtree` with a predicate; a multipart waterbody raises; the outlet flowline is the lowest `topo_sort` among flowlines carrying the waterbody's `wbid`; `near_wb_dist` is to the nearest boundary vertex in R (the indexing article calls it the nearest shoreline), and the description decides whether G-6's projection applies |
| `disambiguate_indexes` | indexing | 3 | same | G-16 |
| `get_hydro_location` | linear referencing | 3 | same | `line_interpolate_point` on the fraction from `frommeas`/`tomeas` |
| `add_measures`, `rescale_measures` | linear referencing | 3 | same | arithmetic over `frommeas`/`tomeas`; aggregate-id measures from lengths along a reachcode or mainstem |
| `get_partial_length`, `navigate_connected_paths` | linear referencing | 3 | same | one shapely primitive each; network distance between indexed points |
| `get_confluences`, `add_hydro_location_distance`, `index_hydro_location_distance` | aggregate-flowpath referencing | 3 | same | 1.3.0; the aggregate flowpath axis (cumulative `length_km` per `aggregate_id`, bottom first) plus one join each; no geometry; G-9 placement and sign rules, D-17 tie |
| `get_subpath` | aggregate-flowpath referencing | 3 | same | 1.3.0; same axis; `snap_m` in meters (G-2); optional geometry cut is `shapely.ops.substring` (G-11), R uses `lwgeom::st_linesubstring()` |
| `dissolve_polygons` | geometry | 3 | same | after the WBD benchmark; `coverage_union_all` with `union_all` fallback; `get_interiors` / `Polygon` rebuild for holes; `buffer(+d).buffer(−d)` for gaps; `get_parts` + `area` for largest part; `groupby` for summaries; G-5 |
| `check_valid` | geometry | wrapper | same | `make_valid`, `get_parts` filtered by type, `to_crs` |
| `fix_flowdir` | geometry | wrapper | same | `shapely.reverse` |
| `get_node` | geometry | wrapper | same | `get_point(0)` / `get_point(−1)` |
| `rename_geometry` | geometry | wrapper | same | `GeoDataFrame.rename_geometry`; exists for name parity only |
| `st_compatibalize` | geometry | wrapper | same | `to_crs` + `rename_geometry` |
| `format_index_ids`, `make_fromids` | deprecated | not ported | — | listed in the parity table as deprecated in R |

The linear-referencing family (`get_hydro_location`, `rescale_measures`, `add_measures`, `get_partial_length`, `navigate_connected_paths`) is ported as a group, since each is measure arithmetic plus one primitive and they share the G-9 conventions. The aggregate-flowpath family added in 1.3.0 (`get_confluences`, `add_hydro_location_distance`, `index_hydro_location_distance`, `get_subpath`) is a second group, ported together after the first: the four share the axis built from `length_km`, which does not use `frommeas`/`tomeas`, and the G-9 signed-distance and confluence-placement rules. They depend on `add_toids` or the node pattern and on `sort_network` when `topo_sort` is absent.

## 3. Open items

Work found during a run that lands outside the run is in `dev/plan/BACKLOG.md`, one row per item under the milestone it blocks; each milestone starts with the maintainer reading its section there. The rows this section held before 2026-10-30 are closed or moved; git history has them.

## 4. Intended changes to the R package

Each is a NEWS entry and new expectations, landed on `python-port` in the milestone shown (D-16); the next CRAN release collects whatever has landed, and none is scheduled against a milestone (1.3.0, CRAN the week of 2026-10-26, is the last release the plan assumes). None is captured first: each is either an accident no user could rely on or a named behavior change.

| Change | Rule | Milestone |
| --- | --- | --- |
| jsonlite to Imports; vocabulary read from `inst/extdata` at runtime | S-3 | M1 |
| Version floors on every Import; `dplyr (>= 1.1.0)`, `sf (>= 1.0-0)` | D-2 | M2 |
| Identifier ingest: whole-valued double or integer64 to `integer` when within 32-bit range, else `character`; a non-whole double raises (`identifier_not_whole`); a non-finite value (`Inf`) raises (I2-3) | I-2 | M3 |
| Sibling order in `sort_network` by identifier only; an outlet absent from the network raises (`outlet_not_in_network`); `add_topo_sort` replaces an input `topo_sort` column (no `.x`/`.y`) and writes it as `integer` | D-4 | M3 |
| `check_hy_graph`: SCC always; `loop_check` removed; `component` and `reciprocal` labels; `sort_network` and `make_index_ids` call it on the flownetwork route too; the divergence result drops `row` (D3-160) | D-8 | M3 |
| `hy_capabilities()` returns a frame (function, available, via) from a hand-written code table, checked by a testthat test against the manifest's `requires` | A-4 | M3 |
| One condition class, `hydroloom_representation_error` | A-10 | M3 |
| Neighbor order in `make_index_ids` and sibling order in `navigate_network_dfs` by identifier, not input row order; a `toid` outside the network is a terminal | D-5, D-6 | M3 |
| Zero-row input returns typed zero-row output in `make_index_ids`, `sort_network`, `add_topo_sort`, `navigate_network_dfs` | I-11 | M3 |
| `add_toids`: a missing `divergence` with `return_dendritic = TRUE` raises naming the rows (`divergence_missing`); a flowline with a missing `tonode` is a terminal and stays the target of its upstream flowlines; a broken divergence coding raises (`divergence_coding_invalid`, D3-72); flownetwork input raises (`toid_already_present`, D3-38) | I-9, I-5 | M3 |
| `hydroloom_names()` lowercases an alias on registration (D3-65); `clear = TRUE` resets the registry to the vocabulary aliases plus `x` in place of emptying it (hydroloom_names H-03, D3-20) | S-2 | M3 |
| Flag columns coded 1/0 become logical on ingest in `hy()` (M1 M-18) | S-2 | M3 |
| Tolerated codings warn, naming the rows by `id`: a flag column value other than 0, 1, or missing passes through (D3-152); in `add_toids`, a 0 at a split is read as the main path (D3-174), and a lone downstream flowline coded 2 is connected to in place of leaving the flowline above a terminal (D3-158) | S-2, I-6 | M3 |
| 3DHP `hydrosequence` becomes an alias of `topo_sort` in the vocabulary (add_topo_sort H-04); `dnhydrosequence` of `dn_topo_sort`, and `uphydrosequence` of `up_topo_sort` where 3DHP carries it (D3-184) | S-2 | M3 |
| `hy_reverse()` restores names on an `hy_flownetwork`; `is.hy()` accepts one carrying `orig_names` (D3-16, D3-64) | I-14 | M3 |
| `hydroloom_names()` stops when a value is not a hydroloom name (`register_name_unknown`) or an alias is a hydroloom name other than its value (`register_alias_is_name`), leaving the registry unchanged; in `align_names()` a registered alias wins over the vocabulary alias of another term (REVIEW_11032026 item 4, B-4) | S-2 | M5 |
| Divergence and level-path ties fall through to identifier byte order | D-9, D-11 | M6 |
| Missing `weight_attribute` raises naming the row | S-6 | M6 |
| `add_pathlength` stops on a missing `length_km` value, naming the flowlines by `id` (`length_missing`), in place of returning a missing path length for every flowline upstream of it (REVIEW_11062026-M6b-run1 item 4, RULES B-1) | S-6 | M6 |
| `no_id_column` raises in R `hy()` in place of warning (D3-147, D3-195) | A-10 | M6 |
| A repeated (`id`, `toid`) pair raises at ingest; `check_hy_graph` lists the rows as their own table, columns `id` and `toid`, one row per distinct pair, checked after the divergence check and before the cycle check (D3-209); `is_dendritic` no longer reads a repeat as a divergence | S-6 | M6 |
| `hy()` raises `flag_value_not_binary` on a flag column holding a missing value or a value other than 0, 1, `TRUE`, `FALSE`, naming the column and the rows by `id`, in place of the D3-152 warning; `hy_flag_missing` and `hy_flag_value_not_binary` become raise cases in both languages (RULES B-1, 2026-11-05) | S-2, I-9 | M6 |
| `hy()` raises `id_missing` on a missing `id` value, naming the rows by position, as Python `as_hy` does, in place of keeping the value (RULES B-1, D3-191, M5 run 2 unit 2 hydro H-03) | I-12 | M6 |
| `to_flownetwork` stops on a missing `divergence` it reads, naming the flowlines, in place of reading it as the main path (M6a run 1 unit 4 hydro H-01) | I-9 | M6 |
| `add_streamorder` reads a node table, and a `hy_topo` or flownetwork that carries `fromnode` and `tonode`, with every downstream connection, so a minor path keeps the order of the flowline above it, in place of converting with `add_toids()`'s dendritic default and making each minor path a headwater of order 1 (M6b run 2 unit 4, hydro H-03, H-05; RULES B-1) | I-6 | M6 |
| `add_streamorder` replaces an input `stream_order` and `stream_calculator` (NHDPlus `StreamOrde`, `StreamCalc`) in place of stopping on `stream_order` and suffixing `stream_calculator` `.x`/`.y`, as `add_topo_sort` replaces `topo_sort` (RULES B-4); both columns `integer` (M6b run 2 unit 4, hydro H-05, style S-04) | I-9 | M6 |
| `add_streamorder` stops, naming the flowlines by `id` where it has them: on a split with no `divergence` column (`stream_order_divergence_required`), a missing `divergence` on a flowline that leaves a split (`stream_order_divergence_missing`), a flowline whose rows disagree in `divergence` (`flownetwork_attribute_inconsistent`), a `divergence` value other than 0, 1, or 2 (`divergence_value_invalid`), and a split with no main path or more than one (`divergence_coding_invalid`), in place of returning orders (M6b run 2 unit 4, hydro H-05 to H-07, style S-05; RULES B-1, B-2) | I-6, I-9 | M6 |
| `add_streamorder` raises the order where two or more main-path flowlines (stream calculator above 0) of the top order meet, whatever flowlines with stream calculator 0 join beside them, as the NHDPlusV2 User Guide (Appendix A step 10) and E2NHDPlusV2 `StreamCalc` give, in place of any upstream stream calculator 0 blocking the increment (`add_streamorder_minor_tie`: 8 at order 3 where it was 2; `new_hope` unchanged) (REVIEW_11062026-M6b-run2 item 1; RULES B-1) | I-6, I-9 | M6 |
| 3DHP `dnlevelpath`, `uplevelpath`, `arbolatesum`, `terminalpath`, `streamorder`, `streamcalculator`, `terminalflag`, and `streamlevel` become `3dhp` aliases in the vocabulary, each when the description that reads it lands, as D3-70 does for the code table (D3-205) | S-2 | M6 |
| `add_streamlevel` reads a level path whose rows name only itself in `dn_levelpath` as terminal, stream level 1, in place of returning no stream level on its rows and making each of its tributaries a terminal (on `new_hope` 75 values missing; M6b run 2 unit 6; RULES B-1, B-3) | I-4 | M6 |
| `add_streamlevel` takes `dn_levelpath` from the `levelpath` of each flowline's `toid` on a table with one `toid` per flowline and no `dn_levelpath`, converts a node table carrying `levelpath` alone with `add_toids()`, and reads a flownetwork carrying `dn_levelpath` as it stands, or takes `dn_levelpath` on a flownetwork from the `levelpath` of each flowline's `downmain` `toid` (RULES B-1, hydro H-08 of the unit 6 fix round), in place of stopping on the first two and recursing on the third (M6b run 2 unit 6; RULES B-3) | I-6 | M6 |
| `add_streamlevel` replaces an input `stream_level` (NHDPlus `StreamLeve`) in place of suffixing it `.x`/`.y`, as `add_streamorder` replaces `stream_order` (RULES B-4); the column `integer`; `dn_levelpath` returned as given, in place of missing values returned as 0 (RULES B-2) (M6b run 2 unit 6) | I-9 | M6 |
| `add_streamlevel` stops, naming the flowlines by `id`: on a `coastal` value missing or not 0, 1, `TRUE`, `FALSE` (`flag_value_not_binary`), a missing `levelpath` (`stream_level_levelpath_missing`), and a level path given two downstream level paths (`dn_levelpath_inconsistent`); and on a flownetwork with neither `dn_levelpath` nor `downmain` (`dn_levelpath_required`) and a `coastal` naming no column (no key), in place of reading a missing flag as coastal, returning no value or repeated rows, recursing, and reading every terminal as coastal (M6b run 2 unit 6; RULES B-1, B-2, B-3) | I-9, A-10 | M6 |
| `add_streamlevel` aligns `coastal` to a hydroloom name before it reads the column (`align_name_char`), so a `coastal` given by a source name that `hy()` renames is read, in place of being ignored (M6b run 2 unit 6 fix round, style S-03; RULES B-4: every function aligns names before it reads them, as `add_levelpaths` aligns its arguments) | S-2 | M6 |
| `add_streamlevel` stops, naming the level paths by `levelpath` value, where the `coastal` flag is true on some and false on others of the rows read for one terminal level path, those that reach its terminal or, where none does, all its rows (`coastal_flag_inconsistent`), in place of counting it coastal where any of them is true (`add_streamlevel_coastal_disagree`; M6b run 3 unit 4; REVIEW_11062026-M6b-run2 item 3; RULES B-2) | I-9, A-10 | M6 |
| `is_dendritic` aligns names first (`align_names()`), as Python does, so a table in source names is read under hydroloom names, in place of being read as if those columns were absent; with no `divergence` column and `validate_data` true, a table with `fromnode` and `tonode` is not dendritic where two flowlines with different `id` share a `fromnode`, a missing `fromnode` being no node, in place of `TRUE` (`is_dendritic_divergence_no_attribute`, `is_dendritic_new_hope_source_names`, `is_dendritic_node_split`; M6b run 3 unit 6; BACKLOG M6, maintainer 2026-11-05; D3-34, D3-197; RULES B-1, B-4) | A-2, S-2 | M6 |
| `is_dendritic` stops on a missing `id` value, naming the rows by position (`id_missing`), before the repeated-pair check, as `hy()` does, in place of counting two missing values as a repeat (`is_dendritic_id_missing_two`; M6b run 3 unit 6; BACKLOG M6, M6a run 1 unit 2; RULES B-1) | I-12 | M6 |
| `add_divergence` stops on a terminal listed in both `coastal_outlet_ids` and `inland_outlet_ids` (`divergence_outlets_overlap`), in place of reading it as coastal, and lists by `id` the terminals in neither (`divergence_outlets_unlisted`); it returns the `name_attr` column as given, in place of names of white space only as missing values and numbers as text; `divergence` is `integer` (`add_divergence_outlets_overlap`, `add_divergence_name_blank`; M6b run 3 unit 8; RULES B-2; the internal errors, the flownetwork recursion, the order-dependent coastal walk, and the missing-name match it fixes are accidents, B-3, NEWS only) | I-9, A-10 | M6 |
| `add_divergence` follows the User Guide main-path rules: the first rule a downstream flowline matches decides, and among the flowlines that match it the first in identifier byte order is the main path, in place of passing a tie to the next test; the fifth rule reads an unnamed flowline of a major type that reaches the coast, in place of a guard on the whole split; the test that read the upstream name alone is dropped, so the guide's third rule, the diverted fraction, is not run; and the eighth reads a named flowline of a major type in place of the name alone, as the NHDPlusV2 User Guide (Appendix A, "Main path at a flow split") gives (`add_divergence_main_rules`: 33 main where 32 was, 63 where 62 was, 83 where 82 was; `new_hope` and `coastal_example` unchanged; M6b run 4 unit 2; REVIEW_11072026-M6b-run3 item 3; RULES B-1) | D-9 | M6 |
| `is_dendritic` reads two flowlines with different `id` sharing a `fromnode` as a divergence whenever no `divergence` value is 2, with `validate_data` true, so a table whose `divergence` column is all missing or holds only 0 and 1 beside such a split is not dendritic, in place of `TRUE` (`is_dendritic_node_split_divergence_missing`, `is_dendritic_node_split_divergence_zero_one`; M6b run 4 unit 4; BACKLOG M6, M6b run 3 unit 6 hydro H-02; RULES B-1) | A-2 | M6 |
| `is_dendritic` stops on the ingest conditions Python's `as_hy` raises: no `id` column (`no_id_column`, where `hy()` still warns), an identifier with a fractional part or an infinite value (`identifier_not_whole`, `identifier_not_finite`), and a flag value missing or other than 0 or 1 (`flag_value_not_binary`), as `hy()` does for the last three, in place of reading the table (`is_dendritic_no_id_column`, `is_dendritic_identifier_not_whole`, `is_dendritic_identifier_not_finite`, `is_dendritic_flag_value_not_binary`; M6b run 4 unit 4; BACKLOG M6, M6b run 3 unit 6 builder; RULES B-3) | I-2, S-2, A-10 | M6 |
| Zero-length geometry yields measure 0 with a warning | S-6 | M6 |
| Projection-based point indexing in place of nearest vertex | G-6 | M6 |
| Geographic input to distance functions: warn one minor release, then raise; 0.01° default dropped | G-4 | M6 |
| `work_crs` default in `dissolve_polygons` deprecated, then required | G-5 | M6 |
| Error text from the per-function `remedies` table | A-10 | M6, per function |

The G-4 and G-5 rows count minor releases that may be far apart. Whether each keeps its two steps or collapses into one is decided at the release that carries them.
