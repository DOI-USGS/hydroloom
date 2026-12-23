# Review of the mainstem translation branch

Oct 24, 2026 · covers the seven commits on `hydro-location-distance`
(0b14f52 through 146e132, steps 1 to 5 of the rev 4 workplan) against the
log in `dev/mainstem_translation_workplan.md` and the prompts in
`dev/orchestration/`.

## What the agents did, in one paragraph

The orchestration ran as the README describes: one implementer, one
reviewer, a reconciler when needed, append-only log, one commit per
approval. Step 3 took three cycles because the first implementation looped
in R and you escalated it twice (per-row, then per-mainstem); the final
code has no R loop except the lwgeom `mapply` in `attach_piece_geometry()`.
Step 4 escalated once on the tiling assertion, you took option (a), and the
test now asserts no-gap coverage and reports the overlap ratio. Step 5's
`devtools::check()` is clean after the stale hydrogeofetch 1.0.0 removal and
the `globalVariables()` declarations. The log matches the commits; nothing
in it was weakened to pass. Two things the workplan asked for are not in
the branch: the `Suggests` bump for hydrogeofetch (blocked on the
hydrogeofetch commit, correctly) and `hy_capabilities()` reporting the
three distance and substring functions on a `hy_node` (see item 2.6).

## Lead with what breaks

Two joins materialize a cartesian product and will not survive a national
run or a long mainstem with many positions. Measured on a synthetic trunk
of 5000 flowlines with 500 confluences (the Mississippi has more of both):

| case | current | with the join below | identical output |
| --- | --- | --- | --- |
| `add_hydro_location_distance()`, 50,000 positions | 8.1 s, 3.1 GB | 0.12 s, 0.10 GB | referent and distance |
| `get_substring()`, 5000 identity spans (6206 pieces) | 3.0 s, 2.5 GB | 0.11 s, 0.10 GB | ids and measures |
| `get_substring()`, 5000 random spans (8.4 M pieces) | 6.5 s, 3.6 GB | 2.7 s, 2.2 GB | ids |

Everything else scales as the workplan said it would: 1 M flowlines on
18,200 chains build the frame in 4 s and 340 MB with `topo_sort` present,
`get_confluences()` on the topo form in 4 s, `index_hydro_location_distance()`
over 1 M records in 4 s. The `sort_network_impl()` fallback when
`topo_sort` is absent is 34 s and 820 MB at that size; acceptable, since
every national product carries a hydrosequence, but worth a sentence in
the docs saying so.

One correctness defect found while probing: a bare `hy` (a table with
`aggregate_id` and `length_km` but neither `toid` nor nodes) passed to
`add_hydro_location_distance()`, `index_hydro_location_distance()` or
`get_substring()` recurses until R stops it ("evaluation nested too
deeply"). `get_confluences()` handles the same input with a guided error.
Item 3.1 is the fix and it is a reuse item.

## 1. Documentation

### 1.1 Against the style guide

"Name" as a verb for pointing or referring appears in the roxygen, the
`hnd` definitions and a test title: "toid where the row toid names has the
same aggregate_id" (R/hydro_location_distance.R:12), "which the link always
names" (:157), "the shift down one within aggregate_id names the row
before" (:140), "aggregate_id names the linear element" (R/00_hydroloom.R:152),
"a broken chain stops the frame naming the mainstem"
(test_hydro_location_distance.R:60). The guide reserves "name" for
assigning a name. "Identifies", "points to", "is", "lists" fit each of
these. The workplan body uses the same verb throughout, which is where the
agents picked it up.

"Reads no coordinates" or "reads no geometry" appears five times across
the two files (the header comment, `chain_frame()`, and all three exported
descriptions). Say it once where it matters to a user, in `get_confluences()`
whose contract is topological, and let the other three inherit nothing.
The guide's caution on "No thing has" claims applies loosely here; the
property is true and useful, it just does not need restating per function.

The article has three spots of narration the guide asks to cut: "which is
the point: the confluence is durable, the flowline is not" (restate as the
observation without "which is the point"), "is not even stable" (drop
"even"), and "placement constrained to the mainstem keeps that safe" (say
what it prevents: an end landing on a tributary flowline inside the
radius). "Fabric" appears once ("a change of fabric") where the article has
otherwise used "representation"; keep one term.

The article calls its demonstration point a gage (`station = "demo"`,
"The gage (black) sits on the New Hope River") when it is the centroid of a
flowline. Either call it a point or put a real gage there; USGS 02097314
New Hope Creek near Blands is on this mainstem, and a real gage would make
the "written once, resolved anywhere" argument concrete.

The article says NHDPlusV2 upstream ends "can sit a kilometer or more from
the 3DHP line" and then uses a 500 m radius. Make the two agree, or say why
500 m is enough for this flowline.

### 1.2 Against package style

Titles. The four new functions carry noun-phrase titles ("Confluences of
identified mainstems", "Distance from the nearest referent along a
mainstem") where the neighbors in the pkgdown reference group are
verb-first ("Index Points to Lines", "Get Hydro Location", "Rescale
Measures"). Sentence case is right per AGENTS.md; verb-first would match
the group: "Get confluences of identified mainstems", "Add distance from
the nearest referent", "Index a referent distance to a flowline", "Get the
substring between two positions".

`@param` shape. AGENTS.md's pattern is `@param type. Description`.
`snap_km` follows it; `x`, `from`, `to`, `indexes`, `hydro_locations` and
`positions` open with the type as part of the sentence instead. Small, but
the `.Rd` reads unevenly beside `index_points_to_lines()`. `from` is
documented as "data.frame of downstream-or-either positions", which needs
rewording: "data.frame. One end of each span, with `id` and `id_measure`;
the ends are unordered."

`hnd` definitions. The existing entries are one short lowercase clause
("indicates that a given network element is the primary upstream
connection at a confluence"). The three new ones are two or three sentences
pasted together and `hydroloom_name_definitions` prints them as a block.
Compress: `hydro_location_id` to "identifier of the feature linked to the
hydrolocation a distance is measured from (for a confluence, the tributary
mainstem)"; `distance_km` to "signed distance along the line from the
referent, negative toward the outlet, positive toward the head"; the
HY_DistanceDescription remark belongs in the function docs, not the
definition table.

Comments that reference history a reader cannot see. "the same `order()`
the per-row loop used" (R/hydro_location_distance.R, in
`add_hydro_location_distance_impl`) and "At an exact interval boundary the
original picked the lower interval" (in `km_to_position`) describe the
replaced code. Both file headers point to "the mainstem translation
workplan", which is under the gitignored `dev/` and will not be in the
package. State the rule itself (exact boundary resolves to the lower
interval, so a confluence at measure 100 stays on `t`) and point to the
article.

`chain_frame()` roxygen says the frame is "ordered bottom first within
each mainstem". `arrange(group_by(fr, aggregate_id), topo_sort)` sorts by
`topo_sort` alone (dplyr's `arrange()` ignores groups unless
`.by_group = TRUE`), so rows of different mainstems interleave (checked on
the synthetic network). Nothing downstream depends on the global order, so
this is a doc-versus-code mismatch, not a defect; either
`arrange(fr, aggregate_id, topo_sort)` or reword.

The `hy_capabilities()` block does not align `=` with its neighbors (the
step 5 reviewer's nit). Align or accept; the two long names cannot reach
the existing column, so a second column for the four is the honest fix.

The article's stretch example ends the New Hope piece at
`id_measure = 100` on the bottom flowline (`down_nh`), the top of that
flowline rather than its outlet. If the intent is "from the confluence to
the bottom of the sample", that is `id_measure = 0`. The example also
prints only `nrow()` of the two piece tables; the workplan asked for the
piece table, and `head()` of each shows the `segment_order` and measure
columns the text describes.

## 2. Implementation: time and memory

### 2.1 Nearest referent is a cartesian join (R/hydro_location_distance.R, `add_hydro_location_distance_impl`)

`ref_dt[pos_dt, on = "aggregate_id", allow.cartesian = TRUE]` joins every
position to every referent on its mainstem, then sorts the product on three
keys and keeps the first row per position. Rows scale as positions times
referents per chain. The workplan specified "a rolling join to nearest on
`(aggregate_id, km)`"; the step 3 reconciler chose the product because it
reproduced the loop's `order()` tie rule directly, and the re-reviewer
accepted it as behavior-preserving without a scale check.

Two rolling joins give the same answer in O((n + m) log) and no product:
sort the referent table by `(aggregate_id, ref_km, hydro_location_id)` so
coincident confluences put the smaller id first, then
`roll = Inf, mult = "first"` for the nearest referent at or below each
position and `roll = -Inf, mult = "first"` for the nearest at or above.
Pick per row by smaller absolute difference, and on an exact tie by the
smaller `hydro_location_id` string. A single `roll = "nearest"` does not
work: data.table resolves an equidistant tie to the lower key (checked), so
the tie rule would be silently different. Verified against the current
output on the 50,000 by 500 case: same referent and same distance on every
row, and the two-sided tie case returns the smaller id.

### 2.2 Substring pieces are a cartesian join (R/get_substring.R, `substring_pieces`)

`frdt[spans, on = c(agg_chr = "aggregate_id"), allow.cartesian = TRUE]`
joins every flowline of a mainstem to every span on it and then filters to
overlapping intervals. For the identity case the output is one piece per
span but the intermediate is spans times chain length: 25 M rows for 6206
pieces. The hydrogeofetch `translate_flowlines()` wrapper will call this
with every source flowline on a mainstem as a span, which is exactly this
shape.

`data.table::foverlaps()` is the interval join already in Imports. Key the
frame on `(agg_chr, from_km, to_km)`, join the spans on
`(aggregate_id, lo, hi)` with `type = "any"`, and the intermediate is the
overlapping pairs only. Intervals are closed, so a span touching a flowline
end produces a zero-length pair that the existing `piece_len > 0` filter
drops. Same ids and measures as the current code on both the identity and
the random case.

### 2.3 Frame built per call, and twice for node input

Every exported function builds `chain_frame()` from scratch, so the
natural sequence (`get_confluences()`, `add_hydro_location_distance()`,
`index_hydro_location_distance()`) builds it three times and
`get_confluences()` discards it after the continuity check.
`get_confluences.hy_node()` additionally calls `chain_link_node()` a second
time although the frame it just built carries `link`. At 4 s per million
rows this is tolerable; with the `sort_network_impl()` fallback it is 34 s
per build. I would not add caching, but the node method should read
`fr$link` instead of recomputing, and the docs should say that supplying
`topo_sort` is what makes the frame cheap.

### 2.4 `chain_frame()` copies every column

`as_tibble(sf::st_drop_geometry(x))` materializes the whole input before
selecting the five columns it keeps. On a national NHDPlusV2 table with
its attribute set that is a full copy for nothing. Select the columns from
`x` first, then drop geometry.

### 2.5 `index_points_to_lines(aggregate_ids = )` is quadratic in distinct mainstems

The `lapply` over `unique(aggregate_ids)` filters all of `x` for each
value, so the cost is distinct mainstems times rows of `x`, and each
iteration repeats the CRS match, linestring forcing and coordinate
extraction on its subset. One mainstem at a time (the wrapper's unit of
work) is fine; a batch of a few thousand mainstems against a regional table
is not. `split()` `x` once by `aggregate_id` restricted to the values
present, then iterate the groups. The existing `ids` branch shows the
other design, one `matcher_dt()` call with `max_matches` raised and a
filter afterward; that avoids the loop entirely but inherits the 50-match
cap, which is why the per-group form is the safer default.

An `NA` in `aggregate_ids` reaches `nn2` and fails with "NA/NaN/Inf in
foreign function call". A one-line check at the top, or dropping `NA`
points with a message the way unplaced points are dropped, would do.

### 2.6 `hy_capabilities()` undersells node input

`has_chain` requires `toid`, so a `hy_node` carrying `aggregate_id` and
`length_km` reports `FALSE` for the three distance and substring functions
that have working `.hy_node` methods (checked). The workplan's step 5 line
said `toid`, so the implementer followed it; the plan was inconsistent with
step 3. `has_chain <- all(c(aggregate_id, length_km) %in% names(x)) && (is_topo || is_node)`.

### 2.7 Things that are fine and I checked

`km_to_position()`'s `1e-9` nudge is a float-fragile way to make an exact
boundary resolve downward, but it is one line, documented, and tested by
the confluence-at-100 cases; leave it. `check_chain_continuity()` is one
grouped shift. `position_to_km()` is a `match()`. `snap_to_boundary()` is
a nearest roll over 2n boundaries. The `mapply` in
`attach_piece_geometry()` stays: `lwgeom::st_linesubstring()` 0.2.16 does
not accept vector `from`/`to` (checked), and geometry realization is per
piece by nature.

## 3. Code reuse

### 3.1 The three generics skip the package's dispatch helper

`get_confluences()` has a `.hy` method built on
`hy_classify_and_redispatch()`, which is why a bare `hy` gets a guided
error. The other three have no `.hy` method; their `.data.frame` method
calls `hy(x)` and re-dispatches, and when `hy(x)` returns a bare `hy` that
lands back in `.data.frame`. Adding the three `.hy` methods through the
same helper is the fix and it is the AGENTS.md pattern. (Their generics
dispatch on the third argument, so the helper's `x` is still the network.)

### 3.2 `data.table::foverlaps()` for 2.2 and rolling joins for 2.1

Covered above. Both are in a package already imported; no new dependency.

### 3.3 Four near-identical test readers

`read_v2_mainstems()` and `read_3dhp_mainstems()` in
test_hydro_location_distance.R and `read_v2_sf()` and `read_3dhp_sf()` in
test_get_substring.R differ only in whether geometry is kept. testthat
sources `tests/testthat/helper-*.R` before every test file; `setup.R`
already exists there. One helper file with two readers taking a
`keep_geometry` argument, and the three URI constants, replaces the four
copies and the duplicated `try(source(...))` skip logic.

### 3.4 The example setup appears seven times

The eight-line "read gpkg, read CSV, join on COMID, drop REACHCODE, set
mainstemid, `add_toids(hy())`" recipe is in all four `@examples`, the
article, and both test files. That is the package's existing habit (every
example reloads `new_hope.gpkg`), so I would not fight it in the examples.
A small `inst/extdata/new_hope_mainstems.R` that sources to a ready `sf`
object, on the hydrogeofetch recipe pattern, would cut the article and the
test helper to one `source()` each and give users a copy-paste start. Your
call; it is a convenience, not a correction.

### 3.5 `chain_frame()` and `add_measures()` compute the same thing

`add_measures()` walks each aggregate's vertices with `pbapply` to produce
`aggregate_id_from_measure` and `aggregate_id_to_measure`. The chain frame
produces `from_km` and `to_km` per flowline from attributes in one pass;
dividing by the chain total gives the same percents without touching
coordinates. Not for this branch, but `add_measures()` could become a thin
wrapper over `chain_frame()` later and lose its per-aggregate loop. Noting
it so the two do not drift apart.

### 3.6 The step 1 `id_measure` change reuses `add_len()` correctly

Moving `add_len()` out of the aggregate branch so `id_measure` is always
returned is the right reuse; nothing to change.

## Suggested order

1. 3.1 (`.hy` methods; a recursion crash on plausible input), 2.6
   (capabilities on node tables), and the `NA` guard in 2.5. Small, one
   commit, tests for each.
2. 2.1 and 2.2 (the two cartesian joins). Behavior-preserving; the
   existing tests plus the prototype comparisons are the check. One
   commit.
3. 2.3, 2.4 (frame copy and the duplicate link call). One commit.
4. Section 1, documentation and article, one commit, with
   `devtools::document()` and the article render as the check.

The decision you need to make is whether 3.4's shared sample recipe is
worth a file in `inst/extdata`; everything else I would just do.


## Progress

Oct 24, 2026. Fix plan in `dev/mainstem_translation_review_fixes.md`.

Step 1 done in d3dbe45, together with 3.4 and 3.3, which you approved
after step 1. Item 3.1: `add_hydro_location_distance()`,
`index_hydro_location_distance()` and `get_substring()` now have `.hy`
methods through `hy_classify_and_redispatch()`, so a bare `hy` gets a
guided error. Item 2.6: `has_chain` is `aggregate_id` + `length_km` on a
`hy_topo` or `hy_node`. Item 2.5, the NA part only: `index_points_to_lines()`
stops on `NA` in `aggregate_ids`; the per-mainstem `split()` is not done.
Item 3.4: `inst/extdata/new_hope_mainstems.R` sources to
`new_hope_mainstems`, and the article uses it; `@examples` are unchanged.
Item 3.3: `tests/testthat/helper-mainstems.R` replaces the four readers.
`devtools::test()` has no failures, and the article renders.

Still open after d3dbe45: 2.1 and 2.2 (the two cartesian joins), 2.3 and 2.4 (frame
copy and the duplicate link call), the 2.5 `split()`, and section 1
(documentation). 3.5 is out of scope for this branch.

Oct 24, 2026, later. The rest ran as an orchestrated implement-review cycle
logged in `dev/mainstem_translation_review_fixes.md`; each step was
approved on its first review.

Step 2 is f7847f1. Items 2.1 and 2.2: two rolling joins and
`foverlaps()` replace the two cartesian joins. Output is `identical()` to
d3dbe45 on the synthetic trunk. Peak memory went from 3061 MB to 106 MB
(50,000 positions), 2473 MB to 99 MB (identity spans) and 3583 MB to
2677 MB (random spans, where the 8.4 M output pieces dominate). New tests
cover the two-sided tie and the coincident-referent tie.

Step 3 is 1e5b3f5. Items 2.3, 2.4, the 2.5 `split()`, and the
`chain_frame()` order from 1.2. Output is `identical()` to f7847f1 for
`get_confluences()` on 3DHP in node form and for `index_points_to_lines()`
with `aggregate_ids` on three mainstems. The `@param x` of the three chain
functions now says that `topo_sort` keeps the frame cheap.

Step 4 is 5fa01ba. Section 1 is done, with the article's point called a
point rather than a gage. `devtools::check()` gives 0 errors, 0 warnings
and 0 notes, after adding `ref_km` to `globalVariables()` for a note step
2 left. The article renders with every chunk evaluated. `R/hy.R`'s
existing title "Create a hy Fabric S3 Object" still uses "fabric"; it
predates this branch and is left alone.

Open: the `Suggests` bump for hydrogeofetch, which waits on the
hydrogeofetch commit. 3.5 remains out of scope.
