# M6a

## Summary

## Plan

Kickoff: dev/milestones/kickoffs/M6a-run-1.md.

## Log

### check_hy_graph repeated-pair table in R (unit 1) — 2026-11-05 — suite-v0.1.0

No reader round: `check_hy_graph.md` is frozen (P-4) and its binding text already stated this behavior.

Diff `309025e`..`09c47c0` · commits `a394915` `09c47c0` · Assisted-by `general-task-execution (claude-opus-5.5)` · effort high · builder `general-task-execution` (description-side unit)
Rounds 1 review + 1 fix round · verdict REVISE (round 1, S-01), applied · reviewers `hl-style-reviewer`
Findings `.kiro/workflow-output/M6a-run-1/unit-1/` (`style.md`; builder notes and fix round in `builder.md`; not committed; this table is the record)

| id | severity | anchor | claim | response | disposition |
|----|----------|--------|-------|----------|-------------|
| S-01 | should | RULES P-2; make_index_ids.md Preconditions and Algorithm step 3; sort_network.md Preconditions and Algorithm step 2 | The diff moves the four R stops from `check_hy_graph(x)` to `check_cycles_internal(x)`, and `check_hy_graph.md` now says those callers run the cycle check of steps 4 to 8 and not the repeated-pair check, but the two caller descriptions still say they run `check_hy_graph(x)`. make_index_ids.md step 3 also gives a reason the diff makes false (`check_hy_graph` avoids `make_index_ids()`, "which would call `check_hy_graph()` again"). The change made these sentences wrong, so P-2 puts the fix in this commit. | Applied. make_index_ids.md (Preconditions, Algorithm step 3) and sort_network.md (Preconditions, Algorithm step 2) name the cycle check of check_hy_graph (its steps 4 to 8, R internal `check_cycles_internal()`); make_index_ids.md step 3 now says the cycle check builds its own index and calls no exported index builder. The same correction, found by search, went into add_topo_sort.md (Preconditions cycle bullet, Algorithm step 2) and navigate_network_dfs.md (Preconditions cycle bullet, Algorithm step 1). Changes line 2026-11-05 in all four. Remedies rows telling the user to run check_hy_graph() stay. | accept |
| S-02 | verify | RULES P-2; remedies.json `network_cycle` | In R, a network holding both a repeated pair and a cycle stops in `sort_network()`/`make_index_ids()` with "Run check_hy_graph() to list them", and `check_hy_graph()` then returns the pair table, not the cycle. The user reaches the cycle after fixing the pairs. Once unit 2 raises `id_toid_pair_repeated` at R ingest this input stops earlier; recorded so the maintainer can confirm that ordering. | Not applied (recorded). | record |
| S-03 | verify | AGENTS.md Style (comments match the code they describe) | The `check_cycles_internal` header joins the reason for the private index to an unrelated fact with a colon, so it no longer states why the function builds its own index. | Applied. The header comment is two sentences: why it builds its own index, and that make_index_ids()/sort_network() call it directly so a repeated pair is not a cycle. Plain comment, so no document() or docstrings.json regeneration. | accept |
| S-04 | verify | AGENTS.md Style ("Minimal diffs") | NEWS.md line 63 is in the diff with identical text; the change is a line ending only. | Applied. Line 63 restored to its CRLF ending and leaves the diff against `309025e`. The three new lines after it (64 to 66) are LF-only in a CRLF file; left as is. | accept |
| S-05 | verify | RULES P-2 (fixture-index entry) | `fixtures/index.yaml` and `make_fixtures.R` describe `duplicated_edge` as "check_hy_graph lists the rows (D3-166)"; the result is now one row per distinct pair. The wording has been stale since D3-209, so it belongs in the end-of-run sweep; its "R in M6" ingest clause belongs to unit 2. | Not applied in this unit; goes to the run's housekeeping commit (P-2). | record |
| B-01 | verify | SPEC A-18 (`tests/python/test_api.py::test_all_matches_manifest`) | Builder's call: `supported_by` for `check_hy_graph_duplicated_edge` stays `[r]`. With `[r, python]`, A-18 fails because check_hy_graph is not in `hydroloom.__all__` until unit 3 exports it. The manifest comment says the case goes `[r, python]` with the other shared cases in unit 3. | Not as briefed; reverse by setting `[r, python]` in unit 3. | P-5 |

Second review: not required
