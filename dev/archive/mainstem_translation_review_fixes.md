# Fixes for mainstem_translation_review.md

The specification is `dev/mainstem_translation_review.md`; item numbers
below (2.1, 1.2, ...) are its section numbers. This file is the workplan and
the log for the orchestrated run. One commit per approved step.

## Done

1. Small correctness (3.1, 2.6, 2.5 NA guard) and 1a (3.4, 3.3: the
   `inst/extdata/new_hope_mainstems.R` recipe and
   `tests/testthat/helper-mainstems.R`). Committed d3dbe45.

## Step 2. The two cartesian joins (2.1, 2.2)

File: `R/hydro_location_distance.R` (`add_hydro_location_distance_impl()`),
`R/get_substring.R` (`substring_pieces()`).
Test: `tests/testthat/test_hydro_location_distance.R`.

Replace the referent product in `add_hydro_location_distance_impl()` with two
data.table rolling joins as 2.1 describes: referents sorted by
`(aggregate_id, ref_km, hydro_location_id as string)`, `roll = Inf` for the
nearest at or below, `roll = -Inf` for the nearest at or above, pick by
smaller absolute difference, exact tie to the smaller `hydro_location_id`
string. Not `roll = "nearest"` (it breaks ties to the lower key). Replace the
span product in `substring_pieces()` with `data.table::foverlaps()` as 2.2
describes; the existing `piece_len > 0` filter drops touching pairs.

Add two tests: a position equidistant between two referents on opposite sides
takes the smaller `hydro_location_id` string; two coincident referents take
the smaller one.

Success: (a) `devtools::test()` has no failures and no existing expectation
is edited; (b) `dev/orchestration/scratch/step2_compare.R` builds the
review's synthetic trunk (one mainstem of 5000 flowlines, 500 tributary
confluences, 50,000 positions; 5000 identity spans, one per flowline, and
5000 random spans), sources the d3dbe45 versions of the two files from
`git show` into an environment whose parent is the loaded hydroloom
namespace, and shows the old and new outputs `identical()` on all three
cases, with elapsed time and peak memory (`gc(reset = TRUE)` before,
`gc()` max after) reported for each and new peak memory below old.

## Step 3. Frame cost (2.3, 2.4), `chain_frame()` order (1.2), 2.5 split

File: `R/hydro_location_distance.R`, `R/index_points_to_lines.R`.
Test: existing tests.

`get_confluences.hy_node()` reads the within-chain link from the frame it
already builds instead of calling `chain_link_node()` again (the frame drops
NA-`aggregate_id` rows and reorders, so map back by `id`). `chain_frame()`
selects the columns it keeps before `sf::st_drop_geometry()`. `chain_frame()`
orders with `arrange(fr, aggregate_id, topo_sort)` before the grouped
cumulative sum so its roxygen ("ordered bottom first within each mainstem")
is true. The three exported functions that take `x` say in `@param x` or
`@details` that a `topo_sort` column keeps the frame cheap and that without
it the frame falls back to a full topological sort.
`index_points_to_lines(aggregate_ids = )` splits `x` once by
`aggregate_id`, restricted to the values present in `aggregate_ids`, and
iterates the groups, as 2.5 describes; keep the per-group call.

Success: (a) `devtools::test()` has no failures and no existing expectation
is edited; (b) `dev/orchestration/scratch/step3_compare.R` shows, against
the d3dbe45 versions sourced as in step 2, `identical()` output for
`get_confluences()` on the 3DHP sample in node form (via `read_3dhp()` in
`tests/testthat/helper-mainstems.R` and `make_node_topology()` as the
`hy_node` test does), and for `index_points_to_lines()` with
`aggregate_ids` naming at least three mainstems on the 3DHP sample with
geometry.

## Step 4. Documentation and article (section 1)

File: `R/hydro_location_distance.R`, `R/get_substring.R`,
`R/00_hydroloom.R`, `R/hy_classes.R`,
`tests/testthat/test_hydro_location_distance.R` (one test title),
`vignettes/articles/mainstem_referencing.Rmd`, generated `man/`.

Every item in 1.1 and 1.2 except the `chain_frame()` order (step 3). Prose
in roxygen and the article follows the writing style guide at
the maintainer's writing style guide (outside this repository)
(read it first; never write that path into a repository file). Decisions
already made for the open choices in 1.1 and 1.2:

- The article's demonstration point is called a point, not a gage; drop
  `station = "demo"` naming that implies a gage.
- The upstream-end distance claim and the search radius: read what the
  article's code actually needs and make the prose state that; do not change
  a radius that tests or rendered output depend on without saying so.
- Titles are the verb-first ones 1.2 lists.
- `@param` takes the `type. Description` shape for `x`, `from`, `to`,
  `indexes`, `hydro_locations`, `positions`.
- `hnd` definitions take the compressed wording 1.2 gives; the
  HY_DistanceDescription remark moves to the function docs.
- Comments and file headers state the rule itself and point to the article,
  not to the workplan or to replaced code.
- `hy_capabilities()`: give the four mainstem entries their own aligned `=`
  column.
- The stretch example: use `id_measure = 0` if the text means the bottom of
  the sample, and print `head()` of each piece table.

Success: (a) `devtools::document()` then `devtools::check()` with 0 errors,
0 warnings, 0 notes; (b) the article renders with `BUILD_VIGNETTES=TRUE`
after `pkgload::load_all()` (`rmarkdown::render(..., output_dir =
tempdir())`); (c) a grep of `R/` and the article shows none of the 1.1
phrases left ("names has", "always names", "names the row", "names the
linear", "naming the mainstem", "Reads no coordinates" outside
`get_confluences()`, "which is the point", "not even stable", "fabric").

3.5 is out of scope for the branch.

<!-- ORCHESTRATION LOG — appended by agents, newest at bottom, never edited -->


## Step 2 — implementation note (2026-10-24)

- Files touched: `R/hydro_location_distance.R`, `R/get_substring.R`,
  `tests/testthat/test_hydro_location_distance.R`
  (`dev/orchestration/scratch/step2_compare.R` added but under gitignored
  `dev/`).
- What I did: Replaced the referent cartesian product in
  `add_hydro_location_distance_impl()` with two rolling joins (`roll = Inf`
  for the nearest at or below, `roll = -Inf` for the nearest at or above),
  picking by smaller absolute difference and an exact tie to the smaller
  `hydro_location_id` string. Replaced the span cartesian product in
  `substring_pieces()` with `data.table::foverlaps(type = "any")`, letting
  the existing `piece_len > 0` filter drop touching pairs. Added two tests:
  an equidistant two-sided position takes the smaller id, and two coincident
  referents take the smaller id.
- Deviations from the workplan: none. One implementation detail worth a
  line: a rolling join overwrites its roll column with the query key, so the
  matched referent km is carried in a second column (`ref_km_val`) to
  recover the signed distance.
- Success check: (a) `devtools::test()` → FAIL 0, WARN 17, SKIP 0, PASS 825;
  no existing expectation edited (test diff is 46 insertions, 0 deletions);
  3DHP tests ran (SKIP 0). (b)
  `Rscript dev/orchestration/scratch/step2_compare.R` → all three cases
  `identical()` TRUE, new peak memory below old on each
  (add 8.9 s/3061 MB → 0.14 s/106 MB; identity 4.5 s/2473 MB →
  0.12 s/99 MB; random 10.0 s/3583 MB → 7.7 s/2677 MB). → passed.
- For the reviewer and later steps: `globalVariables()` gained `agg_chr`,
  `hi`, `lo` in `get_substring.R` for the new bare `setkey()` symbols; no
  roxygen changed, so `devtools::document()` was not run. The compare script
  strips the top-level `globalVariables()` call from the d3dbe45 code before
  eval because the loaded namespace is locked.

CHECK_PASSED



## Step 2 — review (2026-10-24)

- Success check re-run: (a) `devtools::test()` → FAIL 0, WARN 17, SKIP 0,
  PASS 825; 3DHP ran (SKIP 0); the 17 warnings are the pre-existing
  `test_streamorder-level.R` level-path-only cases, untouched by this step.
  (b) `Rscript dev/orchestration/scratch/step2_compare.R` → all three cases
  `identical() = TRUE`, new peak below old on each (add 8.70 s/3061 MB →
  0.12 s/106 MB; identity 4.52 s/2473 MB → 0.12 s/99 MB; random 10.07 s/3583
  MB → 7.69 s/2677 MB). Both passed.
- Full test suite: passed (FAIL 0, SKIP 0); no earlier step broken.
- Correctness: the two rolling joins (`roll = Inf` / `roll = -Inf`,
  `mult = "first"`) with `ref_km_val` carried past the roll-column overwrite
  reproduce the referent and signed distance exactly (compare case 1).
  Coincident-referent tie holds because the `setorderv(…, hl_str)` before
  `setkey(…, aggregate_id, ref_km)` survives data.table's stable re-key, so
  `mult = "first"` returns the smaller string; the two-sided tie is resolved
  by `below$hl_str <= above$hl_str`. `foverlaps(type = "any")` keyed on
  `(agg_chr, from_km, to_km)` / `(agg_chr, lo, hi)` yields only overlapping
  pairs; the kept `piece_len > 0` filter drops the closed-interval touches
  (compare cases 2, 3). `setkey(frdt, …)` mutates the caller's frame by
  reference, but `empty_span_rows()` reads only `frdt$id[0]` afterward, so
  the reordering is harmless. The two new tests exercise the two-sided and
  coincident tie edges, not the happy path.
- Scope and conventions: three files touched, all named under
  `File:`/`Test:` for the step; compare harness under gitignored `dev/`.
  Nothing restyled or outside the step. No roxygen changed, so
  `devtools::document()` was correctly skipped (deferred to step 4's
  `check()`); the `agg_chr`/`hi`/`lo` `globalVariables()` additions are the
  minimum for the new bare `setkey()`/`foverlaps` symbols. Style matches
  AGENTS.md on the changed lines.
- Parsimony and fit: minimum code for the two joins; no speculative
  abstraction or dead code. Comments state the rule and point to the
  article, not to replaced code.
- Verdict rationale: both success checks pass as written with nothing
  weakened, the edge behavior the step claims is verified against the
  d3dbe45 output and by two targeted tests, and the change is confined to
  the step's files.

APPROVED



## Step 3 — implementation note (2026-10-24)

- Files touched: `R/hydro_location_distance.R`, `R/index_points_to_lines.R`,
  `man/add_hydro_location_distance.Rd`, `man/get_confluences.Rd`,
  `man/index_hydro_location_distance.Rd` (`git status --short`;
  `dev/orchestration/scratch/step3_compare.R` added under gitignored `dev/`).
- What I did: `chain_frame()` now subsets `x` to the kept columns before
  `sf::st_drop_geometry()` (2.4) and orders with `arrange(fr, aggregate_id,
  topo_sort)` before a grouped cumulative sum so the "ordered bottom first
  within each mainstem" roxygen holds (1.2). `get_confluences.hy_node()`
  reads the within-chain link from the frame it builds (`fr$link[match(x$id,
  fr$id)]`) instead of a second `chain_link_node()` call (2.3).
  `index_points_to_lines(aggregate_ids = )` splits `x` once by
  `aggregate_id`, restricted to the values present, and iterates the groups,
  keeping the per-group call (2.5 split). Added the `topo_sort`-keeps-the-
  frame-cheap note to the three exported functions' `@param x`; ran
  `devtools::document()`.
- Deviations from the workplan: none. Per the run instruction the step 3
  compare sources the f7847f1 (step 2) versions, not d3dbe45, so only step
  3's changes differ.
- Success check: (a) `devtools::test()` → FAIL 0, WARN 17, SKIP 0, PASS 825;
  no existing expectation edited (no test file touched); 3DHP ran (SKIP 0);
  the 17 warnings are the pre-existing `test_streamorder-level.R`
  level-path-only cases. (b) `Rscript dev/orchestration/scratch/step3_compare.R`
  → `get_confluences` (hy_node, 3DHP) `identical = TRUE`;
  `index_points_to_lines` (aggregate_ids naming ne/mc/nh, 3DHP with
  geometry) `identical = TRUE`. → passed.
- For the reviewer and later steps: the compare calls the old typed methods
  directly (`old$get_confluences.hy_node`, `old$index_points_to_lines.hy`) to
  avoid S3 dispatch out of the sourced env; the per-group recursive
  `index_points_to_lines()` body is unchanged between old and new, so which
  version it resolves to inside the group loop does not affect the compared
  output. No roxygen prose was restyled beyond the one added sentence; the
  "ordered bottom first" wording step 4's section 1 may revisit is now true
  in code.

CHECK_PASSED



## Step 3 — review (2026-10-24)

- Success check re-run: (a) `devtools::test()` → FAIL 0, WARN 17, SKIP 0,
  PASS 825; 3DHP ran (SKIP 0); the 17 warnings are the pre-existing
  `test_streamorder-level.R` level-path-only cases, untouched by this step.
  (b) `Rscript dev/orchestration/scratch/step3_compare.R` →
  `get_confluences` (hy_node, 3DHP) `identical = TRUE`;
  `index_points_to_lines` (aggregate_ids naming ne/mc/nh, 3DHP with
  geometry) `identical = TRUE`. Both passed.
- Full test suite: passed (FAIL 0, SKIP 0); no earlier step broken. The
  nonzero Rscript exit is testthat's warning exit, not a failure.
- Correctness: `chain_frame()` subsets `x` to `keep` before
  `st_drop_geometry()`; `fr$link` is assigned before the NA-`aggregate_id`
  rows are dropped, so it stays row-aligned to the subset, identical to the
  prior frame. `intersect(topo_sort, names(x))` equals the old
  `intersect(topo_sort, names(fr))` because `topo_sort` is never the sticky
  geometry column. The order change — `arrange(fr, aggregate_id, topo_sort)`
  then `mutate(group_by(fr, aggregate_id), ...)` — keeps the within-group
  row order (topo_sort ascending) the grouped cumsum depends on, so
  `from_km`/`to_km` are unchanged and the roxygen "ordered bottom first" now
  matches the sort key. `get_confluences.hy_node()` recovers the link by
  `fr$link[match(x$id, fr$id)]`: `chain_link_node()` returns NA where
  `aggregate_id` is NA and those rows are absent from `fr`, but the only
  consumer is `bottoms <- !is.na(x$aggregate_id) & is.na(link)`, which masks
  those rows regardless; hy_node's unique `id` makes the back-map exact. The
  `hy_topo` method still calls `chain_frame(x)` for its continuity side
  effect only, unchanged. `index_points_to_lines(aggregate_ids=)` splits
  `x[x$aggregate_id %in% present, ]` once and looks up groups by
  `as.character(a)`, matching `split`'s factor-level names; group count and
  per-group contents match the prior per-value `filter()`. All four edges
  verified `identical()` against the f7847f1 output on the 3DHP sample.
- Scope and conventions: five files touched — the two R files named under
  `File:` and their three generated `man/` files; the man diff is exactly
  the `topo_sort` note on the three `@param x` entries, so
  `devtools::document()` was run and NAMESPACE is unchanged. Compare harness
  under gitignored `dev/`. Nothing restyled or outside the step; style
  matches AGENTS.md on the changed lines, comments state the rule not the
  replaced code.
- Parsimony and fit: minimum code for each item; no speculative abstraction,
  dead code, or impossible-case handling. The added roxygen sentence is one
  line per function, in line with the neighboring docs.
- Verdict rationale: both success checks pass as written with nothing
  weakened, the four refactors (frame subset, order, link reuse, split) are
  behavior-preserving against the f7847f1 output and the full suite, and the
  change is confined to the step's files.

APPROVED


## Step 4 — implementation note (2026-10-24)

- Files touched: `R/00_hydroloom.R`, `R/get_substring.R`, `R/hy_classes.R`,
  `R/hydro_location_distance.R`, `tests/testthat/test_hydro_location_distance.R`,
  `vignettes/articles/mainstem_referencing.Rmd`, and the regenerated
  `man/add_hydro_location_distance.Rd`, `man/get_confluences.Rd`,
  `man/get_substring.Rd`, `man/index_hydro_location_distance.Rd`
  (`git status --short` is the list; the step 4 scratch scripts are under
  gitignored `dev/`).
- What I did: Section 1 documentation and article. Replaced "name" as a
  pointing verb in the three roxygen spots and the `00_hydroloom.R`
  `hydro_location_id` definition with "points to"/"is"; renamed the test
  title. Cut the repeated "Reads no coordinates/geometry" to the single
  `get_confluences()` instance and pointed both file headers and the two
  history-referencing comments at the mainstem referencing article rather
  than the gitignored workplan. Gave the four exported functions verb-first
  titles, reshaped `@param x`/`from`/`to`/`indexes`/`hydro_locations`/
  `positions` to `type. Description` (kept step 3's `topo_sort` sentence on
  the three chain functions), compressed the `hydro_location_id` and
  `distance_km` `hnd` definitions and moved the HY_DistanceDescription remark
  into the add/index function docs, and gave the four `hy_capabilities()`
  mainstem entries their own aligned `=` column. In the article: dropped the
  gage framing (`station = "demo"` → a plain point), reworked the three
  narration spots ("which is the point", "not even stable", "keeps that
  safe") into observations, replaced "a change of fabric" with
  "representation", made the upstream-end distance claim agree with the 500 m
  radius, set the stretch example's `down_nh` to `id_measure = 0` (bottom of
  the sample), and printed `head()` of each piece table. Ran
  `devtools::document()`.
- Deviations from the workplan: none for the step's files. `R/hy.R` carries
  "Fabric" in its pre-existing title ("Create a hy Fabric S3 Object"); the
  1.1 "fabric" item is the article's "a change of fabric", which is fixed.
  Left `R/hy.R` untouched — outside the step's files and not a 1.1 phrase
  this branch introduced. Added `ref_km` to the `globalVariables()` call in
  `R/hydro_location_distance.R`: step 2's bare `setkey(ref_dt, …, ref_km)`
  raised a "no visible binding" NOTE that only surfaced now that step 4 runs
  `document()`/`check()`; the one-symbol addition clears it to keep the
  0-note success.
- Success check: (a) `devtools::document()` then `devtools::check()` → 0
  errors, 0 warnings, 0 notes. (b) article rendered with
  `BUILD_VIGNETTES=TRUE` after `pkgload::load_all()` via
  `rmarkdown::render(..., output_dir = tempdir())`, all 24 chunks evaluated.
  (c) grep of `R/` and the article for the 1.1 phrases returns only the
  unrelated `R/hy.R` title "Fabric"; "Reads no coordinates" is only in
  `get_confluences()`. → passed.
- For the reviewer and later steps: the first `check()` run spiked the
  timing-scaling assertion `test_accumulate.R:281` (`t2/t1 < 3`, got 5.6)
  under check's heavier load; it is flaky and passed on the next two runs,
  and `devtools::test()` is FAIL 0, WARN 17, SKIP 0, PASS 825 — the step 2/3
  baseline, 3DHP running. The only real `check()` finding was the step 2
  `ref_km` NOTE, now fixed. NAMESPACE is unchanged.

CHECK_PASSED



## Step 4 — review (2026-10-24)

- Success check re-run: (a) `devtools::document()` then `devtools::check()`
  → 0 errors, 0 warnings, 0 notes; `document()` reproduced the committed
  `man/` exactly (`git status --short` unchanged after). (b)
  `rmarkdown::render(..., output_dir = ...)` with `BUILD_VIGNETTES=TRUE`
  after `pkgload::load_all()` rendered the article; the HTML carries 41
  evaluated output blocks and the one plot, so every chunk evaluated. (c)
  grep of `R/` and the article for the 1.1 phrases returns only `R/hy.R`'s
  pre-existing "Fabric" title (outside the step, not this branch's wording);
  "Reads no coordinates" is only in `get_confluences()`
  (R/hydro_location_distance.R:158). All passed.
- Full test suite: passed — `devtools::test()` → FAIL 0, WARN 17, SKIP 0,
  PASS 825; 3DHP ran (SKIP 0); the 17 warnings are the pre-existing
  `test_streamorder-level.R` cases, the step 2/3 baseline. No earlier step
  broken.
- Correctness: documentation-and-article step. The `ref_km`
  `globalVariables()` addition is the one behavior-adjacent edit and is
  needed — step 2's bare `setkey(ref_dt, …, ref_km)` left a "no visible
  binding" NOTE that only surfaced under this step's `check()`; with it the
  check is 0 notes. The article's radius claim now agrees with the code:
  "a few hundred meters" against `units::set_units(500, "m")`. The stretch
  example uses `id_measure = 0` for the bottom of the sample and prints
  `head()` of each piece table.
- Scope and conventions: ten files touched, all named under step 4's
  `File:`/`Test:` (four R, four generated `man/`, one test title, the
  article). NAMESPACE unchanged. `hy_capabilities()` gives the four mainstem
  entries a second aligned `=` column; `@param` entries follow
  `type. Description`; `from` reworded to "One end of each span… the ends
  are unordered." The `hnd` definitions compress to single clauses and the
  HY_DistanceDescription remark moved to the add/index function docs. File
  headers and the two history comments point to the article, not the
  gitignored workplan. Nothing restyled outside the changed lines.
- Parsimony and fit: prose neither thinner nor heavier than its neighbors;
  the "name"-as-verb replacements use the verb that matches ("points to",
  "is the row before"); the three article narration spots are reworked into
  observations with the editorializing cut; no maxims. "fabric" in R/hy.R
  is pre-existing and correctly left untouched.
- Verdict rationale: all three success checks pass as written with nothing
  weakened, every 1.1 and 1.2 item is done and the new prose matches the
  style guide, and the change is confined to the step's files.

APPROVED