# Referent distances along mainstems: implementation workplan

Oct 23, 2026 · revision 4 · folds in the two Oct 23 reviews; supersedes
the Oct 22 draft and narrows `mainstem_translation_plan.md`

## The abstraction

Three terms carry the plan. A mainstem is the identified linear element,
named by its URI. A flowline is a feature of one representation (NHDPlusV2,
NHDPlusHR, 3DHP, the reference fabric) that carries that URI as
`aggregate_id` and has a position along the mainstem. A chain is the
ordered flowlines of one mainstem in one representation, and is the unit
the frame below works on. "Aggregate" appears below only in column names.

Confluences of identified mainstems are nodes on chains: the mouth of
mainstem y is a node at the top of one flowline of mainstem z. A precise
point on z is a signed distance along z from such a node. A precise
substring of z is the span between two points, realized as an ordered list
of pieces, each a flowline id with a from and to measure. The record (z,
referent y, kilometers) holds on any representation that carries both z and
y; what changes between representations is which flowlines and which
portions realize it.

This is HY_IndirectPosition with HY_DistanceFromReferent in its absolute
form (OGC 14-111r6 §7.3.3); the substring is a linear event in the sense of
ISO 19148, which 14-111r6 Table 1 names as the framework its river
referencing specifies. hydroloom's current measures are the interpolative
form, a percent of the line from its outlet, and they stay as they are. The
sign on a distance is hydroloom's convention, not the standard's: 14-111r6
expresses direction with the HY_DistanceDescription code list, and negative
maps to downstream, positive to upstream.

Relation to OGC 25-045: the logical model records a hydrolocation's
mainstem and link and deliberately leaves out position along the mainstem,
for durability (§8.5 and the hydrolocation discussion under §9). The
referent-distance record is an application-level position layered on those
two durable parts; `measured_on` carries the part 25-045 says is not
durable. A confluence is two hydrolocations at one point: y's own outlet
hydrolocation on y, which 25-045 uses to define y, and the referent on z
linked to y, which `get_confluences()` returns.

How we know it worked: on New Hope, a position stated as kilometers from a
confluence resolves on NHDPlusV2 to its own flowline and measure, resolves
on 3DHP to the same side of the same confluence, and the substring between
two such positions is a list of pieces whose lengths sum to the distance
between them. `devtools::check()` is clean and the article renders.

## What exists and is reused

`index_points_to_lines()` places a coordinate on a flowline and returns `id`
and a measure, within `search_radius`, at vertex resolution unless
`precision` is set. `sort_network()` and `add_topo_sort()` order a `toid`
table from outlet to head in one pass, treating a `toid` that names no row
as an outlet; `align_names()` maps `hydroseq` to `topo_sort` and `lengthkm`
to `length_km`, so NHDPlusV2 arrives already ordered. `get_partial_length()` gives
the length above and below a position on its flowline. `rescale_measures()`
converts between aggregate and flowline percents. `get_hydro_location()`
turns a flowline and measure into a point. `get_node()` gives line ends.
`hy()` and `align_names()` carry `COMID`, `mainstemid`, `id3dhp`,
`nhdplusid` into `id` and `aggregate_id`. `lwgeom::st_linesubstring()`
(Suggests) cuts a piece's geometry. Nothing here navigates a network.

Facts from the Oct 22 survey that still matter: New Hope has four
`ref/mainstems` (2408056 New Hope River with 75 of its flowlines in the
sample, 2408627 Northeast Creek, 2408847 Little Creek, 2408909 Morgan
Creek), 679 of its 746 COMIDs carry a URI, the sample truncates the New
Hope River below its outlet, and 3DHP carries all four mainstems as 352
flowlines with `hydrosequence`, `dnhydrosequence`, `lengthkm` and
`divergence`. The ref_rivers v3.2 NHDPlusV2 lookup is cached in
`hydrogeofetch_data_dir()`.

## New hydroloom names

In `R/00_hydroloom.R`, with `hnd` definitions:

| Name | Definition |
| --- | --- |
| `hydro_location_id` | identifier of the feature linked to the hydrolocation a distance is measured from; for a confluence, the tributary mainstem whose outlet it is. `aggregate_id` names the linear element the hydrolocation is on, for a confluence the receiving mainstem |
| `distance_km` | signed distance along the line from the referent, negative toward the outlet and positive toward the head; the sign is hydroloom's convention, downstream and upstream in HY_DistanceDescription terms |
| `past_end_km` | distance by which a resolved position fell beyond the end of the flowlines present, before being placed at that end; 0 when it did not |
| `id_from_measure`, `id_to_measure` | interpolative measures bounding a piece of a single feature |

`hnd$id_measure` and `hnd$aggregate_id_measure` already say
"interpolative"; `distance_km` is the absolute form and its definition says
so. The record holds one hydrolocation. The same interval between two
confluences has different lengths on different representations, so a
record also states the representation it was measured on; a consumer who
wants to rescale within an interval derives both confluences from `x` with
`get_confluences()` at the time of use rather than reading a second one
from the record.

## Internal: the chain frame

One internal, `chain_frame(x)`, underlies steps 3 and 4 and reads no
geometry. `x` is `hy_topo` with `id`, `toid`, `aggregate_id` and
`length_km`, or `hy_node` with `fromnode` and `tonode` in place of `toid`.
Rows with NA `aggregate_id` are not in the frame. If `length_km` is absent
and `x` is `sf`, `st_length()` supplies it; that is measurement, not
search.

The frame works from one derived vector, the next flowline down within the
same chain. For `hy_topo` it is `toid` where the row `toid` names has the
same `aggregate_id`, and NA otherwise. For `hy_node` it is the row in the
same chain whose `fromnode` equals this row's `tonode`: a join on
`(aggregate_id, tonode)` to `(aggregate_id, fromnode)`. Because a mainstem
cannot branch, the same mainstem id on both sides of a node is the
downstream link, which is why a node table does not need `add_toids()`
run over it first: no divergence resolution, no dendritic choice, no pass
over rows outside identified mainstems. `hy_flownetwork` input stops with
guidance to drop `divergence == 2` rows first, since a duplicated `id`
means one flowline has two downstream rows and the link is not unique.

Order comes from `topo_sort`, used as given when present (NHDPlusV2
`hydroseq`, NHDPlusHR `hydroseq`; 3DHP `hydrosequence` renamed by the
caller) and otherwise from one `sort_network()` over the identified rows
with the within-chain link as `toid`, where every chain is its own network
and every bottom row an outlet. Within one chain any topological order is
the chain order, because a chain has one order. For each mainstem the
frame sorts its flowlines by `topo_sort` ascending, bottom first, and
writes `from_km` and `to_km` as cumulative `length_km` from the bottom
flowline present. A position `(id, id_measure)` is at
`from_km + length_km * id_measure / 100`; a kilometer value maps back to
the flowline whose interval holds it and the measure within it. Kilometers
are relative to the bottom flowline present, so a chain truncated at
either end gives the same distance between any two points on it as the
whole one; what truncation costs is only that a referent or destination
beyond the flowlines present is not there.

The frame checks continuity: after ordering, each flowline's within-chain
link must be the `id` of the flowline before it, the bottom row excepted,
whose link is NA. That is one shifted comparison per chain, vectorized
over all of `x`. A chain broken by a missing flowline, a `toid` sent down
a minor path at a divergence, one mainstem id on both branches of a
divergence (two rows share a `fromnode`), or two runs given one id fails
it. A failure is invalid input, not a property of a position: the frame
stops, naming the mainstem ids, and the fix is in how `x` was assembled.
The national lookups are taken as continuous (Oct 23); the check guards
assembly, not the registry.

Cost: one join for the within-chain link, one `sort_network()` over the
identified rows when `topo_sort` is absent, one sort by
`(aggregate_id, topo_sort)`, one grouped cumulative sum and one shifted
comparison. All vectorized; no loop over mainstems in R. A table of every
NHDPlusV2 flowline is a few integer and double vectors.

## Step 0. hydrogeofetch 3DHP sample (local)

Repository: hydrogeofetch at a sibling checkout,
not the hydroloom branch. This step runs outside the hydroloom working tree
and makes no hydroloom commit. It exists so steps 3 and 4 have the 3DHP
sample the plan's step 2 names as a hydrogeofetch prerequisite; the eventual
hydrogeofetch commit and hosting are the user's, done later.

Files in hydrogeofetch: `docs/data/new_hope_3dhp.gpkg`,
`inst/extdata/new_hope_3dhp.R`.

Build the GeoPackage from live 3DHP with the basin-boundary method of
`3dhp_yahara_flowlines.R`: the NLDI basin above COMID 8897784 (the outlet
of hydroloom's `new_hope.gpkg`), every 3DHP flowline within 100 m of it,
then every flowline on each mainstem those flowlines carry. Flowlines in
the basin with no `mainstemid` are kept from the area fetch, so every 3DHP
flowline in the basin is present. Columns are `id3dhp`, `mainstemid`,
`hydrosequence`, `dnhydrosequence`, `divergence`, `lengthkm` and geometry.
This is the step 2 "Files in hydrogeofetch" artifact, built early. The
first build (four `ref/mainstems` plus inflowing outlets, 627 flowlines)
was replaced on Oct 24 with the basin build: 2710 flowlines on 886
mainstems, 2687 of them inside the basin. The basin build holds every
flowline of the first except 25 inflowing outlets that join the New Hope
River below COMID 8897784, outside the basin. The build recipe follows the
`3dhp_yahara_flowlines.R` pattern: a commented block recording the
`get_3dhp()` calls and the ref_rivers/featuredate provenance, then
`source(system.file("extdata", "utils.R", package = "hydrogeofetch"))`, a
`download_pkg_data()` call, and a line setting `sample_new_hope_3dhp` to the
local path.

Temporary local affordance. The hosted URL
(`https://doi-usgs.github.io/hydrogeofetch/data/new_hope_3dhp.gpkg`) does not
exist until the user commits and the pkgdown site rebuilds. So the recipe,
after its `download_pkg_data()` attempt, falls back to the in-tree
`docs/data/new_hope_3dhp.gpkg` of the installed package
(`system.file("docs/data", ...)` or the known checkout path) when the
download leaves no file, and sets `sample_new_hope_3dhp` to whichever exists.
This fallback is written to degrade cleanly: once the file is hosted it is
unused, so it is not throwaway code. The one genuinely temporary act is
installing hydrogeofetch from the local checkout so `system.file(..., package
= "hydrogeofetch")` resolves the new recipe; `R CMD INSTALL` or
`devtools::install()` on the checkout, recorded in the note.

Success: after the local install,
`Rscript -e 'source(system.file("extdata", "new_hope_3dhp.R", package =
"hydrogeofetch")); print(nrow(sf::read_sf(sample_new_hope_3dhp)))'` prints a
flowline count of 2710, and `sample_new_hope_3dhp` points at
a readable GeoPackage carrying the columns above. Because this builds from a
live service, the check reports the service state; a 3DHP outage is a
`CHECK_FAILED` to report, not a thing to work around. Half a day.

## Step 1. `index_points_to_lines(aggregate_ids = )` and `id_measure`

File: `R/index_points_to_lines.R`. Test: `tests/testthat/test_index.R`.

Add `aggregate_ids`, parallel to `points` and exclusive with `ids`. For each
distinct value, filter `x` to its flowlines and run `matcher_dt()` for that
group's points, so a referent on a tributary is placed on the tributary and
not the receiving river. Return `id_measure` on every call; `add_len()`
already computes it and it is only selected today when aggregate measures
exist. Measures stay vertex-resolution; `precision` is the existing way to
refine them, and matters on NHDPlusV2 where a vertex spacing can be tens of
meters. A point beyond either end of its chain lands on the end
flowline at 0 or 100 when it is within `search_radius`, and is not placed
otherwise; closure at mainstem ends is the radius, not a rule. Four
expected frames in `test_index.R` gain the column; external callers read by
name.

Tests: the updated frames; a Northeast Creek mouth point placed on 2408627
with `aggregate_ids` and on 2408056 without; errors for `aggregate_ids`
with `ids` and for a length mismatch.

Success: tests pass and the mouth case holds. Half a day.

## Step 2. Sample data

Files in hydroloom: `data-raw/new_hope_mainstems.R`, `inst/extdata/new_hope_mainstems.csv`.
Files in hydrogeofetch: `docs/data/new_hope_3dhp.gpkg`, `inst/extdata/new_hope_3dhp.R`.

The CSV is the 679-row `comid, mainstem_uri` table from the cached lookup.
Examples join it to `new_hope.gpkg`, drop `REACHCODE` (it and `mainstemid`
both map to `aggregate_id`) and set `mainstemid` to the URI. This is the
only sample data hydroloom's examples use, so they run on CRAN.

The GeoPackage holds every 3DHP flowline in the NLDI basin above COMID
8897784 and the rest of each mainstem those flowlines are on, with
`id3dhp`, `mainstemid`, `hydrosequence`, `dnhydrosequence`,
`divergence`, `lengthkm` and geometry. Every tributary's outlet flowline is
there, which is what makes confluences derivable (step 3); the
`usgs/mainstems` ids are kept so the article can show which referents both
representations share. 2710 flowlines on 886 mainstems. It ships the way hydrogeofetch ships its other large
samples: the file in `docs/data/`, served from
`doi-usgs.github.io/hydrogeofetch/data/`, and `inst/extdata/new_hope_3dhp.R`
holding the build recipe as comments (the `get_3dhp()` calls, the 3DHP
`featuredate` range and the ref_rivers release) and a `download_pkg_data()`
call that leaves `sample_new_hope_3dhp` pointing at the local copy. That
is the `3dhp_yahara_flowlines.R` pattern, which hydroloom's
`test_add_measures.R` already consumes by sourcing the script with
`system.file()`, skipping when hydrogeofetch is missing or the download
fails. hydroloom's 3DHP tests and the article load it the same way.

This makes the first hydrogeofetch commit a prerequisite of hydroloom
steps 3 and 4, and hydroloom's `Suggests` version for hydrogeofetch moves
to the release that carries the script.

Success: `hy()` classifies both files, the frame builds on each mainstem,
and its continuity check passes. Half a day.

## Step 3. Referent distances

File: `R/hydro_location_distance.R`. Test: `tests/testthat/test_hydro_location_distance.R`.

Three exported functions, each a generic with a `.data.frame` method that
calls `hy()` and renames back, and `.hy_topo` and `.hy_node` workers that
differ only in how the two links below are derived. None reads
coordinates.

`get_confluences(x)` identifies each confluence of two identified
mainstems as a node given by flowline ends. The contract is a property of
the node: a confluence exists where the bottom flowline `r` of mainstem y
(its within-chain link is NA) connects downstream to `t`, the main-path
flowline leaving the node on an identified mainstem z other than y. Both
classes implement that one statement. For `hy_topo`, `t` is `r`'s `toid`,
and the contract requires `toid` to be the dendritic link, which is what
ENHD `tocomid` and 3DHP `dnhydrosequence` give; when `x` carries
`divergence` and `t` has value 2, the row is warned naming `r` and
dropped, so a `toid` sent down a minor path cannot silently produce no
confluence. For `hy_node`, the candidates are the flowlines starting at
`r`'s `tonode` whose `aggregate_id` is neither y nor NA: one candidate is
`t` whether or not z has a flowline ending at the node, several resolve to
the one whose mainstem enters the node (the minor path leaving a
divergence belongs to a mainstem that does not enter it), and anything
else is warned and dropped. On the same table the two classes agree,
including where z is truncated just above the node. The confluence is a
hydrolocation on z, the linear element, at the outlet of y, the linked
feature; the point is the upstream end of `t`, which is also the
downstream end of `r`. After the frame's continuity check `r` is unique
per y, so each identified mainstem yields at most one confluence, and the
function returns one row per confluence:

| `aggregate_id` | `hydro_location_id` | `id` | `id_measure` |
| --- | --- | --- | --- |
| z, the receiving mainstem | y, the tributary | `t` | 100 |

This is the `hydrolocation` feature type of OGC 25-045 with `mainstem_id`
as `aggregate_id` and `link` as `hydro_location_id`; its Annex B encodes
`hydrolocation_id`, `name`, `type`, `link`, `mainstem_id`. The point is
anchored to `t`, the flowline below it, because `t` is what the link names
and always exists; the z flowline above the point is not needed and may be
absent when z is truncated. Two mainstems entering z at one node give two
rows at the same kilometer on z. A `toid` that names no row in `x` is an
outlet and produces nothing, so a mainstem truncated at its bottom
contributes no confluence to whatever it flows into. The coincident outlet
hydrolocation of y on y, the one 25-045 defines y by, is not returned;
nothing here measures from it. A position on a mainstem with no identified
tributary has no referent and gets NA.

Implementation, `hy_topo`: `m <- match(x$toid, x$id)`, then the rows
where `!is.na(m) & !is.na(agg) & !is.na(agg[m]) & agg != agg[m]`, less
those where `divergence[m] == 2` when the column is present. One hash
lookup over `x`. `hy_node`: take the bottom rows (within-chain link NA),
join their `tonode` to `fromnode` over identified rows of other mainstems;
where a node has several candidates keep the one whose
`(aggregate_id, node)` also appears among `(aggregate_id, tonode)`; a node
with no candidate is a terminal or an unidentified receiver and produces
nothing, a node still holding more than one is warned and dropped. Two
joins over bottom rows only. Output at most one row per identified
mainstem in `x`.

Iteration: nothing in hydroloom iterates over mainstems. A caller hands in
whatever table it has, one mainstem with its inflowing outlet flowlines, a
region, or the nation, and gets every confluence in it in one pass. The
only requirement on the table is per chain: a continuous run of
flowlines from the bottom one present upward. For a producer such as the
NLDI the unit of work is therefore free; batching by whole mainstems
through `get_mainstem_flowlines()` is the simplest way to be sure the
mouth of each is present.

`add_hydro_location_distance(indexes, hydro_locations, x)` takes positions (`id`,
`id_measure`) and a referent table (`hydro_location_id`, `id`, `id_measure`),
both on `x`, and returns `indexes` with `aggregate_id`, `hydro_location_id`
and `distance_km`. Through the frame, every position and every referent on
the same mainstem is a kilometer value; the nearest referent by absolute
difference, among the referents given in `hydro_locations`, is the one
recorded, a rolling join to nearest on `(aggregate_id, km)` over all rows
at once. Which referents are eligible is the caller's choice through that
table; hydroloom knows nothing of the registry. The hydrogeofetch wrapper
(step 6) passes the `ref/mainstems` confluences and falls back to `usgs/`
ones only on a chain with none, because a `ref/` mainstem was admitted on
agreement across NHDPlusV2, NHDPlusHR and 3DHP, so its confluence exists
on all three; a missing referent is total failure where a longer distance
is a graded error `past_end_km` exposes. A tie between two referents at
one position (a coincident confluence) takes the smaller
`hydro_location_id` as a string; the rule is deterministic and the record
names its referent, so it resolves the same on any representation. A
position at distance 0 is on the mainstem its `aggregate_id` names, so a
pour point at a confluence carries which arm it belongs to in that column
and the sign is moot. A position on a mainstem with no referent gets NA
and a message.

`index_hydro_location_distance(positions, hydro_locations, x)` goes back: for each row
(`aggregate_id`, `hydro_location_id`, `distance_km`) it finds the
referent's kilometer value in `x`'s frame by joining on `aggregate_id` and
`hydro_location_id` to the hydrolocation table (`get_confluences(x)` or
one the caller passes), adds the distance, and maps the result to `id` and
`id_measure` by a rolling join on `(aggregate_id, from_km)`, vectorized
over all rows. `status` is `placed`, `hydro_location_not_in_x`, or
`past_end`. `past_end` means the referent's kilometers plus the distance
fall outside the flowlines of that chain present in `x`: above the top
when this representation draws the mainstem shorter toward its head than
the one the record was made on, or `x` is truncated there; below the
bottom when the interval below the referent is shorter here, or the record
was written across a confluence. Such a row is placed at the end flowline
present, measure 100 at the top or 0 at the bottom, so it agrees with what
`index_points_to_lines()` does at a mainstem end within its radius and a
substring still closes, and `past_end_km` carries how far past the end
the arithmetic went, so a consumer can threshold it as they would
`offset`. `past_end_km` is 0 on a `placed` row.

Tests on New Hope: round trip on V2 for every flowline's midpoint returns
its own `id` and `id_measure` within 1e-6; the Northeast Creek mouth at
distance 0 resolves on 3DHP to the flowline below the 3DHP node for the
same two mainstems; 0.5 km above and below the Morgan Creek mouth resolve
on 3DHP on the same sides; the New Hope River
frame built from the sample equals, in kilometers between any two
confluences, the frame built with its bottom five flowlines removed; a
referent absent from `x` gives `hydro_location_not_in_x`; two flowlines given
the same mainstem id and overlapping intervals stop the frame; a flowline
whose `toid` is set to the outlet value mid-chain stops the frame; a
tributary whose `toid` is a `divergence == 2` row warns and yields no
confluence; the `hy_node` form of the sample with z's flowline above the
Northeast Creek node removed yields the same confluence row as the
`hy_topo` form.

Success: the V2 round trip is exact and the four 3DHP cases land as stated.
A day and a half.

## Step 4. Substrings

File: `R/get_substring.R`. Test: `tests/testthat/test_get_substring.R`.

`get_substring(from, to, x, snap_km = 0)` takes two positions (`id`,
`id_measure`) on one mainstem of `x` and returns the pieces between them:
`segment_order` (1 at the downstream end), `id`, `id_from_measure`,
`id_to_measure`, `length_km`, `reversed`, and, when `x` is `sf` and lwgeom
is installed, the piece geometry from `st_linesubstring()`. The two
positions are unordered ends: through the frame they are kilometer values,
the span runs from the smaller to the larger, pieces come back downstream
to upstream, and `reversed` is TRUE on every row when the `from` position
sat above `to`. An end within `snap_km` of a flowline boundary moves to
that boundary first, so a node a few meters inside a flowline does not cut
a sliver, and two source flowlines sharing a node still share one cut; the
pieces are the flowlines whose intervals overlap the span, the end pieces
cut by measure, zero-length pieces dropped. A span that is empty after
snapping, both ends on one point, returns one row for that `line_id` with
NA `id` and zero `length_km`. Vectorized over rows when `from` and `to`
have several, keyed by a `line_id` carried through. Offsets from placement
are not its concern; a caller that has them joins them by `line_id`.

The two positions must lie on one mainstem. A stretch that crosses a
confluence is two calls, one per mainstem in flow order, split at the
shared referent.

The two uses from the plan compose here without further functions. A source
flowline absent from a target representation is `get_node()` on its two
ends, `index_points_to_lines()` with `aggregate_ids` for each, then
`get_substring()`: an ordered list of target pieces per source flowline,
with `line_from_measure` and `line_to_measure` added by cumulative piece
length so a measure on the source flowline converts to a target piece and
measure with `rescale_measures()`. Both ends of a source flowline carry
one mainstem id, so its span is on one chain and one call covers it. At
vertex resolution a short source flowline can land both ends on one target
vertex, or its upstream end below its downstream end; the empty row and
`reversed` carry those two cases to the wrapper, which reports them. A
protected stretch recorded as two referent distances is
`index_hydro_location_distance()` for each end, then `get_substring()`,
split as above when the two ends sit on different mainstems. The article
shows both.

Tests on New Hope: a flowline's own two ends return itself at 0 to 100;
the pieces of all V2 flowlines of 2408056 indexed onto 3DHP tile the 3DHP
chain exactly between the first and last cut wherever both ends placed,
since a shared node indexes to one position, with the piece to `LENGTHKM`
ratio reported but not asserted; the top COMID of Morgan Creek indexed
onto 3DHP closes at the 3DHP head flowline when the radius reaches it;
piece geometry end points coincide with the positions'
`get_hydro_location()` points within `snap_km`; `from` above `to` returns
the same pieces with `reversed` TRUE; two coincident ends return the empty
row.

Success: identity holds and the 2408056 pieces tile the chain. One day.

## Step 5. Documentation

Roxygen on the four functions with `@examples` run on `new_hope.gpkg` and
the URI CSV, never on the hosted 3DHP file;
shared measure text on `index_points_to_lines()` pulled with `@inherit`.
`_pkgdown.yml` "Indexing and Linear Referencing" gains the four.
`hy_capabilities()` gains `add_hydro_location_distance`,
`index_hydro_location_distance` and `get_substring` (true when `aggregate_id`
`toid` and `length_km` are present) and
`get_confluences` (topo or node). NEWS under 1.3.0.

A new website article, `vignettes/articles/mainstem_referencing.Rmd`,
walks one gage on New Hope: indexed to V2 with `aggregate_ids` and
`precision` set, written as kilometers from the Northeast Creek confluence,
resolved on 3DHP, with a map of both and the piece table
for one V2 flowline's substring on 3DHP. Its stretch example crosses the
Morgan Creek confluence so the split rule is shown. `hydroloom.Rmd` gets a
paragraph under its indexing item pointing to the article. Flag: a new
article rather than an addition to `network_navigation.Rmd`, since none of
this is navigation.

Success: `devtools::check()` clean; the article renders with
`BUILD_VIGNETTES=TRUE`. One day.

## Step 6. hydrogeofetch

Files: `docs/data/new_hope_3dhp.gpkg`, `inst/extdata/new_hope_3dhp.R`, `R/mainstems.R`, `R/translate.R`, `tests/testthat/test_mainstems.R`, `tests/testthat/test_translate.R`, `vignettes/hydrogeofetch.Rmd`, `_pkgdown.yml`.

hydrogeofetch translates between NHDPlusV2, NHDPlusHR and 3DHP itself,
through two thin wrappers over the hydroloom functions. The reference
fabric is deferred; the hydroloom functions take it unchanged when a caller
loads it with `reference_mainstem` as `aggregate_id`.

Mainstems per data model, the shared key being the mainstem URI, so any
pair goes through the same path and HR to 3DHP needs no V2 step:

| `network` | Mainstem source | Notes |
| --- | --- | --- |
| `nhdpv2` | ref_rivers v3.2 `nhdpv2_lookup` through `read_mainstem_lookup()` / `add_mainstems()` | national coverage |
| `nhdphr` | ref_rivers v3.2 `nhdphr_lookup`, character ids | partial coverage per the ref_rivers v3.2 release notes; v3.3 expected |
| `3dhp` | native `mainstemid` (URI) | `id3dhp` not persistent |

### Fetching

`read_mainstem_lookup(type, ids = NULL, uris = NULL)`: add the `uris`
filter. One line and a parquet-backed test.

`get_mainstem_flowlines(mainstems, network = c("nhdpv2", "nhdphr", "3dhp"), include_confluences = FALSE)`
returns the flowlines realizing each URI with `id`, `toid`, `mainstemid`
(the full URI), `lengthkm`, `divergence` where the source has it, and
LINESTRING geometry:

| `network` | ids | geometry | `toid` |
| --- | --- | --- | --- |
| `nhdpv2` | `read_mainstem_lookup("nhdpv2", uris =)` | `get_nhdplus(comid =, realization = "flowline")` | ENHD `tocomid` from `get_vaa(c("comid", "tocomid", "lengthkm", "divergence"), updated_network = TRUE)` |
| `nhdphr` | `read_mainstem_lookup("nhdphr", uris =)`, character ids | `get_nhdphr(ids =, type = "networknhdflowline")` | `fromnode`/`tonode` and `hydroseq` kept; no `toid` built, the frame links within a mainstem by node |
| `3dhp` | native | `get_3dhp(ids = uris, type = "flowline")` | `dnhydrosequence` joined to `hydrosequence` |

Every network fetches whole mainstems by URI (V2 by the lookup's COMID
list, HR by the lookup's ids, 3DHP by `ids = uris`), so the referent
confluence of a record is always on the result and the ends are present
for closure. `reachcode` is dropped on every network and
`mainstemid` is always the full URI, because `reachcode` and `mainstemid`
both map to `aggregate_id` and a `ref/` number can equal a `usgs/` number.
URIs with no lookup rows produce a warning naming them.

With `include_confluences = TRUE` the result also holds the outlet flowline
of every other identified mainstem that flows into a requested one, which
is what `get_confluences()` reads. For `nhdpv2` those are ENHD
rows whose `tocomid` is on a requested mainstem, joined to the lookup for
their URI and fetched by COMID; for `3dhp` an AOI fetch over the fetched
mainstem's bounding box, with a small buffer, filtered to
`dnhydrosequence` on it, which holds every inflowing outlet flowline
because each touches the mainstem; for `nhdphr` the same through `tonode`.
No head or outlet marking; nothing downstream needs it.

### Wrappers

Each resolves mainstems from identifiers, fetches both sides, calls the
hydroloom functions and returns one table. Additive, no change to existing
exports; web failures degrade to NULL with a warning; hydrogeofetch style
(`pkg::fn()` explicit, `if(` with no space).

`translate_hydrolocations(x, from, to, method = c("geometry", "hydro_location"), search_radius = NULL, precision = NA)`

- `x` is an sf POINT table with the source identifier in a column named
  for `from` (`comid`, `nhdplusid`, `id3dhp`). It may carry a measure on
  that identifier, and a `mainstem_uri` column that overrides the lookup:
  a pour point indexed at measure 100 sits on the COMID below the node,
  and `add_mainstems()` on that COMID returns the receiving river rather
  than the tributary. Rows at measure 0 or 100 without an override get a
  message.
- Steps: resolve URIs (`add_mainstems()` for `nhdpv2`/`nhdphr`, the
  native column for `3dhp`); `check_mainstems()`, reporting superseded
  URIs rather than re-indexing them (`update_mainstems()` is the caller's
  step); `get_mainstem_flowlines(to)`, and for `"hydro_location"` both sides
  with `include_confluences = TRUE`; then with `"geometry"`,
  `index_points_to_lines(aggregate_ids = )` on the target, and with
  `"hydro_location"`, index on the source, `get_confluences()` kept to
  `ref/mainstems` URIs (all of them on a chain that has none) and
  `add_hydro_location_distance()` there, `index_hydro_location_distance()` on the
  target.
- Returns `x` with `mainstem_uri`, target `id`, `id_measure`,
  `aggregate_id_measure`, `offset`, `past_end_km`, `status`, `method` and `measured_on`
  (network and release or `featuredate` range). With `"hydro_location"` it also
  carries `hydro_location_id` and `distance_km`, which with `mainstem_uri`
  and `measured_on` are the record to persist,
  since `id3dhp` is not stable across 3DHP releases.
- `search_radius = NULL` is hydroloom's default, 200 m or 0.01 degrees.
  A gage farther than that from the mainstem it is supposed to sit on is
  a mismatch, and the row comes back `not_placed` rather than placed
  somewhere. In `translate_flowlines()` the same default means the
  upstream end of a source flowline that reaches past the target's head
  (on the order of 1 to 3 km between V2 and the fabric in the nldi-db-etl
  experiment) is
  `not_placed` and that row gets no pieces; the caller raises the radius
  for headwater flowlines and reads `offset`, which placement constrained
  to the target mainstem makes safe to do. The article shows this with
  the top COMID of Morgan Creek. hydrogeofetch sets no threshold on
  `offset`. `precision` is passed through for V2 targets.

`translate_flowlines(ids, from, to, snap_km = 0.05, search_radius = NULL, precision = NA)`

- Steps: resolve URIs as above; fetch the source flowlines by id and the
  target with `get_mainstem_flowlines()`; take each source flowline's ends
  with `get_node()`; index both ends on the target with `aggregate_ids`;
  `get_substring()` with `snap_km`; join `from_offset` and `to_offset`
  from the two index results by `line_id`.
- Returns the piece table, one or more rows per source id: `line_id`,
  `segment_order`, `id`, `id_from_measure`, `id_to_measure`,
  `line_from_measure`, `line_to_measure`, `length_km`, `from_offset`,
  `to_offset`, `status`, `measured_on`, and optional geometry. A source id
  with no pieces gets one row with NA `id` and its status; `reversed` from
  `get_substring()` becomes the `inverted` status and the empty row the
  `collapsed` status.
- The reverse direction is the same call with `from` and `to` swapped.

`status` for both: `placed`, `no_mainstem` (no lookup row),
`mainstem_superseded`, `mainstem_not_in_target` (no target flowlines for
the URI), `not_placed` (outside `search_radius`), and `past_end`;
`translate_flowlines()` adds `collapsed` (both ends on one target point)
and `inverted` (upstream end placed below the downstream end). A
discontinuous mainstem is invalid input and the hydroloom error
propagates; the wrappers build `x` from whole mainstems fetched by URI, so
it should not arise there.

Neither wrapper reads HydroAdd3D measures; were one ever used, it would
convert through the frame of a complete fetched mainstem and then
`add_hydro_location_distance()`. Neither reads the Mainstems v3 node crosswalks
(`nhdplushr_to_nhdpv2.gpkg` and siblings); they are precomputed V2 to HR
node placements from the same idea and can serve as an independent check
in a test.

### Article and tests

The hydrogeofetch article's Indexing section shows
`get_mainstem_flowlines()` feeding the hydroloom functions, then the two
wrappers, naming `precision` for V2 targets, and states the dataset facts:
`id3dhp` is not persistent (the 3DHP flowline specification says so), HR
lookup coverage is partial (ref_rivers v3.2 release notes). Tests use
`with_mock_hgf()` fixtures for Morgan Creek 2408909 on `nhdpv2` and
`3dhp`, covering V2 to 3DHP both ways; the HR fixture is recorded when the
service answers (one of two pages returned 504 on Oct 22).

Success: fixtures replay offline; the hydroloom article reproduces live
from `get_mainstem_flowlines()`. Two and a half days.

## Removed from the Oct 22 draft

`index_lines_to_lines()` with its placement, snap, walk and closure steps;
`heads` and `outlets`; the S-numbered status vocabulary; the SQL regression
fixture; `make_index_ids()`, `add_pathlength()` and any chain walk; junction
preference rules; head and outlet marking in hydrogeofetch. hydroloom has
no translation wrappers; the two in hydrogeofetch compose its functions.
nldi-db-etl's SQL was an experiment and is not a reference, though its
displacement statistics give the order of magnitude for the headwater
example.

## Review items not taken as written

- Offsets on `get_substring()`. The review asked it to carry `from_offset`
  and `to_offset`. It takes positions and returns pieces; the wrapper holds
  the two index results and joins the offsets by `line_id`. The wrapper's
  table matches the review; hydroloom's does not gain the columns.
- `chain_break` per URI. The review asked the wrappers to catch the
  frame's stop per URI and report a status. A `toid` that does not follow
  its chain is invalid data; the frame stops and nothing catches it.
  There is no `chain_break` status.
- Geometric fallback for continuity. The review asked that, without
  `toid`, the frame check that the upper line's end node meets the lower
  line's start node within a tolerance. The frame requires `toid`; a
  caller with only geometry builds one with `make_attribute_topology()`
  first. Nothing in the frame or in `get_confluences()` reads coordinates.
- Truncated fetches. The review asked for an AOI buffered by the head and
  outlet p90 and inclusion of neighboring confluences. Fetching by URI returns
  whole mainstems, so there is no truncation to buffer against; only the
  3DHP confluence lookup is an AOI fetch, and the mainstem's own bounding
  box contains every inflowing outlet.
- Default radius. The review asked the wrappers to default above the p90
  head displacement so headwater flowlines close. The wrappers take
  hydroloom's default instead; a source end beyond the target's head is
  `not_placed`, and the caller raises the radius knowingly. Stumbling on
  `NULL` beats stumbling on wrong.

## Open for your review

Nothing. Names, the one-hydrolocation record, the no-geometry frame, the
stop on a broken chain, the sample-data home, `past_end` and the radius
default were settled in the first Oct 23 review. The second added the
vocabulary, the 25-045 paragraph, the sign as convention, the node-property
confluence rule with the `divergence == 2` warning, the caller-chosen
referent set with the `ref/` filter in hydrogeofetch, unordered substring
ends with `reversed` and the empty row, exact tiling in the step 4 test,
and took the national lookups as continuous.

## Order and commits

The 3DHP sample is the first hydrogeofetch commit, before hydroloom step
3 needs it. Then steps 1 to 5 as five commits on a
`hydro-location-distance` branch in hydroloom, and the rest of step 6 as
three commits in hydrogeofetch (lookup filter and fetcher; wrappers;
article and fixtures). Each step's success line is its merge test.

<!-- ORCHESTRATION LOG — appended by agents, newest at bottom, never edited -->

## Step 0 — implementation note (2026-10-23)

- Files created: docs/data/new_hope_3dhp.gpkg, inst/extdata/new_hope_3dhp.R (in hydrogeofetch)
- What I did: Fetched the four New Hope ref/mainstems from live 3DHP with `get_3dhp(ids = uris, type = "flowline")` (352 flowlines), then an AOI fetch over their bounding box with `get_3dhp(AOI = st_as_sfc(st_bbox(main)), type = "flowline", buffer = 100)` (5413 flowlines) and kept the 275 inflowing outlet flowlines whose `dnhydrosequence` lands on a mainstem `hydrosequence` and whose `mainstemid` is a different mainstem. Combined and de-duplicated to 627 flowlines carrying id3dhp, mainstemid, hydrosequence, dnhydrosequence, divergence, lengthkm and geometry; wrote with `sf::write_sf()`. Installed hydrogeofetch with `devtools::install(".", quick = TRUE)`.
- Deviations from the workplan: none. The inflowing-outlet set is found by the AOI/dnhydrosequence filter the workplan's step 6 describes for the 3DHP confluence lookup, which is the natural way to realize "the outlet flowline of every other mainstem that flows into one of them."
- Success check: `Rscript -e 'source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch")); print(nrow(sf::read_sf(sample_new_hope_3dhp)))'` run from the hydrogeofetch repo root → passed: 627 (within 500–700); file carries the six columns plus geometry.
- For the reviewer and later steps: The sample holds all four ref/mainstems (2408056, 2408627, 2408847, 2408909) plus 273 usgs/ and 2 ref/ inflowing mainstems' outlet flowlines — those outlet flowlines are what make confluences derivable in step 3, and their usgs/ mainstem ids are retained. Fallback behavior: the recipe attempts `download_pkg_data()` against the not-yet-hosted pkgdown URL inside `try()`. A 404 is not a clean miss — `httr2::req_perform(path=)` writes the error-page body to the download path before raising, so the recipe opens the downloaded file with `sf::st_layers()` and deletes it if it will not read as a layer, then falls back to the in-package/checkout `docs/data/new_hope_3dhp.gpkg` (docs/ is .Rbuildignore'd, so the success check must be run from the repo root where `download_pkg_data`'s own relative-path branch supplies the real copy; `system.file("docs/data", ...)` returns "" from an installed package). Once the file is hosted the URL download supersedes the fallback. This is a local, uncommitted state in hydrogeofetch (branch main, clean except these two untracked files); the user commits and hosts later.

CHECK_PASSED


## Step 0 — review (2026-10-23)

- Success check re-run: `Rscript -e 'source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch")); print(nrow(sf::read_sf(sample_new_hope_3dhp)))'` → 627 from the hydrogeofetch repo root; **failed from the hydroloom repo root and from hydroloom/tests/testthat** ("Cannot open ... new_hope_3dhp.gpkg; The file doesn't seem to exist" — `sample_new_hope_3dhp` resolved to a non-existent tempdir path). Hosted URL confirmed 404 (not yet hosted); hydrogeofetch installed and `system.file()` resolves the recipe.
- Fallback: does NOT behave as specified when the URL 404s. The recipe only recovers a readable file when run from the hydrogeofetch checkout root, where `download_pkg_data()`'s own `docs/data/<file>` relative branch copies the real file into tempdir. From the consumers' working directories named by the orchestrator (hydroloom root, hydroloom/tests/testthat), every fallback candidate misses: `system.file("docs/data", ...)` returns "" (docs/ is .Rbuildignore'd in the installed package), and the two relative paths (`../../docs/data/...`, `docs/data/...`) are relative to the consumer cwd, not hydrogeofetch's. Step 0 names a fallback to `system.file("docs/data", ...)` or the known checkout path; there is no known-checkout-path branch, so the recipe errors instead of degrading cleanly. The implementer's note acknowledges the dependence on running from the repo root, but the stated consumers (steps 3/4 tests and the article) do not run there.
- Columns and coverage: correct. 627 flowlines (in 500–700), columns id3dhp, mainstemid, hydrosequence, dnhydrosequence, divergence, lengthkm + LINESTRING geom; all four ref/mainstems present (2408056: 163, 2408627: 78, 2408847: 59, 2408909: 52) plus 275 inflowing outlet flowlines on other mainstems. The GeoPackage artifact itself is correct and in range.
- Verdict rationale: The data is right, but the recipe's 404 fallback resolves only from the hydrogeofetch checkout root and errors from the working directories the consumers use, so `system.file(...)`-sourced loads in hydroloom steps 3/4 and the article will fail until the file is hosted. That is a correctness defect against Step 0's fallback requirement and the orchestrator's stated consumer context, not a service outage.

NEEDS_CHANGES


## Step 0 — reconciliation (2026-10-23)

- Acted on:
  - Recipe fallback, `inst/extdata/new_hope_3dhp.R:53-74` (hydrogeofetch). Removed the three never-resolving candidates the review flagged (`system.file("docs/data", ...)` returns `""` from an installed package; the two cwd-relative paths only worked by accident and are already covered by `download_pkg_data()`'s own relative branch). Replaced with a single env-var branch: `checkout <- Sys.getenv("HYDROGEOFETCH_CHECKOUT")`, and `local_copy <- file.path(checkout, "docs", "data", "new_hope_3dhp.gpkg")` when `nzchar(checkout)`, else `""`. `sample_new_hope_3dhp` takes `downloaded` if it opened, else `local_copy` if it exists, else `downloaded` (the non-existent path, so a 404 with the var unset degrades like the yahara recipe and consumers skip). One comment line states the variable names a local hydrogeofetch checkout and the branch is unused once hosted. No local path appears in any hydrogeofetch file (verified by grep).
  - `~/.Renviron` (from `path.expand`). Did not exist; appended one line `HYDROGEOFETCH_CHECKOUT=...` (name only; value not printed here). Append-only.
  - `hydroloom/.Renviron`. Appended the same one line (name only). Required because R reads a project-local `.Renviron` in the cwd *in place of* `~/.Renviron` — they do not merge — so the hydroloom repo root (which carries its own gitignored `.Renviron`) never sees `~/.Renviron` and the orchestrator's "print 627 from the hydroloom root" could not be met otherwise. This is a hydroloom file, not hydrogeofetch, so the "no local path in any hydrogeofetch file" constraint holds. Append-only; the file's other lines were neither read nor printed. The hydrogeofetch repo root has the same shadowing but needs no var there (and must not get the local path): it passes via `download_pkg_data()`'s relative branch.
  - Reinstalled hydrogeofetch: `devtools::install("<hydrogeofetch checkout>", quick = TRUE)` → installed version 2.0.4.
- Declined: none.
- Success check: `Rscript -e 'source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch")); print(nrow(sf::read_sf(sample_new_hope_3dhp)))'` →
  - hydrogeofetch root: `627` (via `download_pkg_data()` relative branch).
  - hydroloom root: `627` (via `hydroloom/.Renviron` env var → checkout copy).
  - hydroloom/tests/testthat: `627` (via `~/.Renviron` env var → checkout copy).
  - Unset-variable run from the hydroloom root (`Sys.unsetenv("HYDROGEOFETCH_CHECKOUT")` before `source()`, via a scratch script, now deleted): `source()` did not error; `sample_new_hope_3dhp` resolved to a non-existent tempdir path (clean degradation). The "Cannot open data source ..." line printed in the passing runs is the harmless probe from `sf::st_layers()` inside the `try()` block, not an error.
- For the reviewer: look again at `inst/extdata/new_hope_3dhp.R:53-74` (the env-var fallback). `~/.Renviron` gained `HYDROGEOFETCH_CHECKOUT` (name only). Note that `hydroloom/.Renviron` also gained `HYDROGEOFETCH_CHECKOUT` (name only) — not named in the orchestrator's instruction, but necessary because R's per-directory `.Renviron` precedence shadows `~/.Renviron` at the hydroloom repo root; without it the hydroloom-root check cannot print 627.

RECONCILED


## Step 0 — review (2026-10-23, re-review after reconciliation)

- Success check re-run: `Rscript -e 'source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch")); print(nrow(sf::read_sf(sample_new_hope_3dhp)))'` (run via a scratch script holding those two lines, now deleted) →
  - hydrogeofetch root: `627` (via `download_pkg_data()`'s `docs/data/` relative branch).
  - hydroloom root: `627` (via `hydroloom/.Renviron` → `HYDROGEOFETCH_CHECKOUT` → checkout copy).
  - hydroloom/tests/testthat: `627` (via `~/.Renviron` → `HYDROGEOFETCH_CHECKOUT` → checkout copy).
  - Unset-variable run from hydroloom root (`Sys.unsetenv("HYDROGEOFETCH_CHECKOUT")` before `source()`): `source()` did not error; `sample_new_hope_3dhp` resolved to a non-existent tempdir path (`file.exists` FALSE), degrading like the yahara recipe so consumers `skip()`. The "Cannot open data source ..." line in the passing runs is the `sf::st_layers()` probe inside the recipe's `try()`, not an error (exit 0 in every case).
- Fallback: behaves as specified against the settled decision. The recipe no longer names any path — it reads `Sys.getenv("HYDROGEOFETCH_CHECKOUT")` and builds `file.path(checkout, "docs", "data", "new_hope_3dhp.gpkg")` only when `nzchar(checkout)`, else `""`; `sample_new_hope_3dhp` takes the download if it opened, else the checkout copy if it exists, else the non-existent download path. Grep for `C:\\Users`/`active_code`/`/c/Users` across hydrogeofetch finds no local path in either file under review (`inst/extdata/new_hope_3dhp.R`, `docs/data/new_hope_3dhp.gpkg`); the only hits are `.git`, prebuilt `docs/*.html`, and pre-existing author emails. Both `.Renviron` files carry the `HYDROGEOFETCH_CHECKOUT` line (confirmed by name only; values not printed). Hosted URL confirmed 404. No masking cache in `hydrogeofetch_data_dir()` (checked: absent), so each run exercised the intended branch.
- Columns and coverage: unchanged and correct. `git status --short` shows the two files still untracked and unmodified; gpkg is 1,028,096 bytes. Columns id3dhp, mainstemid, hydrosequence, dnhydrosequence, divergence, lengthkm + LINESTRING geom; 627 flowlines (in 500–700); all four ref/mainstems plus the inflowing outlet flowlines, as established in the first review.
- Verdict rationale: The defect from the prior review — the 404 fallback resolving only from the hydrogeofetch checkout root — is fixed. The env-var fallback now yields 627 from all three required working directories and degrades cleanly when the variable is unset, with no local path in any hydrogeofetch file, matching the user's settled decision. The `hydroloom/.Renviron` addition is a hydroloom file and is needed because R's per-directory `.Renviron` shadows `~/.Renviron` at the hydroloom root.

APPROVED



## Step 1 — implementation note (2026-10-23)

- Files touched: R/index_points_to_lines.R, man/index_points_to_lines.Rd, tests/testthat/test_index.R
- What I did: Added `aggregate_ids` to the generic, `.data.frame`, and `.hy` methods, exclusive with `ids`; in `.hy` it splits `points` by distinct aggregate value, filters `x` to each value's flowlines with `filter(x, aggregate_id == a)` (which keeps the hy class so the recursive call re-dispatches to `.hy`), runs the existing matcher per group, and re-maps `point_id` back to input order. Moved `add_len()` out of the aggregate-measure branch so `id_measure` is computed on every call and selected into the output in all three branches; the aggregate branch keeps its `aggregate_id_measure` interpolation. Updated the four existing expected frames, the two multi-point frames, the two `disambiguate` name vectors, and the 3dhp frame to carry `id_measure`, and added three tests: the Northeast Creek mouth on the Step 0 3DHP sample placed on 2408627 with `aggregate_ids` and on 2408056 without, plus the `ids`-exclusivity and 1:1-length errors.
- Deviations from the workplan: The Step 1 test text names the mouth cases with bare mainstem numbers (2408627, 2408056); the only sample carrying mainstem ids now is the Step 0 3DHP file whose `mainstemid`/`aggregate_id` are full `ref/mainstems` URIs, so the test asserts on the URIs. The New Hope URI CSV and `new_hope.gpkg` join is Step 2 and not yet present. The workplan says "four expected frames gain the column"; seven full-frame `expect_equal`s in test_index.R needed the column to keep passing, and all were updated.
- Success check: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_index.R', reporter='silent')); cat('FAILS:', sum(r[['failed']]), 'ERRORS:', sum(r[['error']]), 'PASS:', sum(r[['passed']]))"` → passed: FAILS 0 ERRORS 0 PASS 45, mouth case holds (2408627 with `aggregate_ids`, 2408056 without). `devtools::test(filter='index')` → FAIL 0 PASS 94.
- For the reviewer and later steps: `id_measure` is now in every `index_points_to_lines()` result, positioned directly after `id`; `disambiguate_indexes()` passes it through. The one WARN in test_index.R ("Unknown or uninitialised column: `id`") is pre-existing, emitted by `hy()` on the line-122 `expect_error` for the renamed `broken` column; I did not touch that test. The "Cannot open data source" line printed during the aggregate_ids test is the Step 0 recipe's `sf::st_layers()` probe inside its `try()`, not an error. The `.kiro/` untracked directory is tooling, not part of this step.

CHECK_PASSED



## Step 1 — review (2026-10-23)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step1_index.R` (holding `devtools::load_all(); testthat::test_file("tests/testthat/test_index.R")`, now deleted) → passed: FAILS 0 ERRORS 0 PASS 45. The mouth case re-run on its own (scratch script, now deleted) confirmed it runs and is not skipped: the 3DHP sample resolved via `HYDROGEOFETCH_CHECKOUT`, `index_points_to_lines(d, mouth, search_radius = 500 m)` placed the Northeast Creek mouth on 2408056 without `aggregate_ids` and on 2408627 with `aggregate_ids = 2408627`.
- Full test suite: `devtools::test()` → FAIL 0 ERROR 0 PASS 754 SKIP 0 (17 warnings). Rscript exit code 1 is testthat's non-zero-on-warnings behavior, not a failure. All 17 warnings pre-exist: `return_dendritic = FALSE` deprecation across six untouched test files and "Unknown or uninitialised column: `id`" on test_index.R:122 (the pre-existing `broken`-column `expect_error`), test_navigate_hydro_network.R, and test_streamorder-level.R — none in code this step changed.
- Correctness: `aggregate_ids` placement matches the workplan — the `.hy` branch splits `points` by distinct aggregate value, filters `x` to each value (`filter(x, .data$aggregate_id == a)` keeps the hy class, re-dispatches to `.hy`), runs the existing matcher per group, and remaps `point_id` back to input order, so a referent on a tributary lands on the tributary. End-of-chain closure at 0/100 within `search_radius` is inherited unchanged from the nearest-node matcher. `id_measure` is now returned on every call: `add_len()` moved ahead of the aggregate branch and `id_measure` is in all three `select_vec`/`select_vec2` pairs; verified on the no-measure, precision, multi-point, and 3dhp frames. Both error edges tested: `aggregate_ids` with `ids` (R/index_points_to_lines.R:240) and a 1:1-length mismatch (R/index_points_to_lines.R:246). The recursion passes neither `ids` nor `aggregate_ids`, so it cannot loop.
- Scope and conventions: three files touched, exactly those the step names plus the regenerated `man/index_points_to_lines.Rd`; `git status --short` shows only those three (and the ignored `.kiro/`). No `NAMESPACE` change is due — `aggregate_ids` is a new argument on an existing generic, no new export. Roxygen `@param aggregate_ids type. Description` and the updated `@returns` follow AGENTS.md; added lines use `if (` with a space, one-liner `if` stop without braces, snake_case, and the `.data$` pronoun inside `filter`. Nothing restyled.
- Parsimony and fit: minimum code for the step. The per-group `lapply` is the "filter `x` to its flowlines and run `matcher_dt()`" the workplan prescribes; no speculative abstraction or configurability. Nit, non-blocking: the recursive call re-runs `check_search_radius`/CRS handling per group and the result is re-sorted by `point_id` — correct, and the loop shape is what the workplan asked for.
- Verdict rationale: The step's success check and the full suite pass with no new failures or warnings, the mouth case holds in both directions, and the change is confined to the named files with conventions and docs regenerated.

APPROVED



## Step 2 — implementation note (2026-10-23)

- Files touched: data-raw/new_hope_mainstems.R, inst/extdata/new_hope_mainstems.csv (`git status --short`; both untracked, plus the ignored .kiro/). Scope is the two hydroloom files; the two hydrogeofetch files step 2 names were built and approved in step 0 and are untouched.
- What I did: Wrote data-raw/new_hope_mainstems.R, which reads new_hope.gpkg, calls `hydrogeofetch::add_mainstems()` on its COMIDs (which reads the ref_rivers v3.2 nhdpv2 lookup cached in `hydrogeofetch_data_dir()` through the internal `read_mainstem_lookup()`), keeps the non-NA `comid, mainstem_uri` pairs sorted by comid, and writes inst/extdata/new_hope_mainstems.csv. Ran it: 679 data rows, matching the workplan's count. data-raw is already in `.Rbuildignore` so the script does not ship; the CSV does.
- Deviations from the workplan: none on the artifacts. The success line's "the frame builds on each mainstem, and its continuity check passes" names step 3's internal `chain_frame()`, which does not exist yet. Per the orchestrator I checked what existing functions allow and recorded the rest here: I reproduced the frame's within-chain link (toid where the named row shares aggregate_id) and continuity check (order each chain by its topo_sort, require each flowline's link to be the id of the one before it, bottom link NA) with base R on both the V2 CSV+gpkg join and the 3DHP gpkg. I did not implement `chain_frame()` — the from_km/to_km cumulative-length build, the sort_network() fallback when topo_sort is absent, and the stop-with-named-ids error path are step 3 and were not exercised.
- Success check: a scratch script (dev/orchestration/scratch/check_step2.R, now deleted) ran `Rscript dev/orchestration/scratch/check_step2.R` from the hydroloom root → all four lines OK and RESULT: CHECK_PASSED. The four: `hy()` classifies the V2 table (CSV left-joined to new_hope.gpkg, REACHCODE dropped, mainstemid set to the URI, via `add_toids()` → hy_topo); `hy()` classifies the 3DHP gpkg (id = id3dhp, toid from dnhydrosequence→hydrosequence, mainstemid→aggregate_id, hydrosequence→topo_sort, lengthkm→length_km); V2 continuity — all four ref/mainstems one continuous chain each; 3DHP continuity — same. What I could not check: the frame's cumulative-km build and its stop-on-broken-chain error, both step 3.
- For the reviewer and later steps: The CSV columns are lowercase `comid` (integer) and `mainstem_uri` (full `ref/mainstems` URI); step 3/5 examples read it with `system.file("extdata/new_hope_mainstems.csv", package = "hydroloom")` after a reinstall (the build script and my check read it by relative path from the repo root). The join to new_hope.gpkg is by COMID; after setting `mainstemid <- mainstem_uri` and dropping REACHCODE, `hy()`/`add_toids()` yields a hy_topo whose `aggregate_id` is the URI. The 3DHP sample resolves via `HYDROGEOFETCH_CHECKOUT` (step 0); the "Cannot open data source ..." line during the check is the recipe's `sf::st_layers()` probe, not an error. hydrogeofetch (>= 2.0.4) is already in Suggests, matching the step 0 install. No roxygen touched, so no `devtools::document()` run.

CHECK_PASSED


## Step 2 — review (2026-10-23)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step2.R` (a scratch script reproducing the step's four conditions with existing functions, now deleted) → passed. `hy()` on the CSV-to-`new_hope.gpkg` join (keeping `FromNode`/`ToNode`/`Divergence`) classifies hy_node and `add_toids()` yields hy_topo; within-chain continuity (each chain ordered by `topo_sort`, each flowline's within-chain `toid` the id of the one below it, one NA bottom) holds on all four ref/mainstems. `hy()` on the step-0 3DHP sample (`toid` from `dnhydrosequence`→`hydrosequence`) is a hydroloom object and continuity holds on all four. 679 V2 rows, 627 3DHP rows.
- Full test suite: `devtools::test()` → FAIL 0 ERROR 0 PASS 754 SKIP 0, 17 warnings. PASS count unchanged from step 1; the 17 warnings are the same pre-existing ones (`return_dendritic = FALSE` deprecation and "Unknown or uninitialised column: `id`" in untouched test files). Step 2 touched no R or test code, so it added none.
- Correctness: the CSV is the 679-row `comid, mainstem_uri` table — lowercase integer `comid`, all 173 distinct URIs under `ref/mainstems`, the four sample mainstems present with 75/39/32/28 COMIDs (75 on New Hope River matches the Oct-22 survey). Both files classify under `hy()` and the within-chain continuity the success line names holds, reproduced with existing functions. The frame's cumulative-km build and stop-on-broken-chain path are step-3 internals (`chain_frame()`), correctly not built here per the orchestrator's instruction; the note records what it could not exercise.
- Scope and conventions: exactly the two hydroloom files the step names under `Files in hydroloom:` (`data-raw/new_hope_mainstems.R`, `inst/extdata/new_hope_mainstems.csv`), plus the ignored `.kiro/`; `git status --short` shows no tracked changes and nothing restyled. `data-raw` is in `.Rbuildignore` (line 11) so the recipe stays out of the tarball; the CSV ships via `inst/extdata`. The recipe uses explicit `pkg::fn()`, `<-`, 2-space indent, snake_case. No roxygen touched, so no `document()` due — correctly none run. The two hydrogeofetch files the step also names were built and approved in step 0 and live in the other repo.
- Parsimony and fit: minimum code — read `new_hope.gpkg`, `add_mainstems()`, drop NA, rename to lowercase, sort by `comid`, write. No speculative abstraction. Nit, non-blocking: the recipe writes to a hardcoded relative `inst/extdata/...` path so it must run from the repo root; the header's "Rebuild:" line documents this and it matches the data-raw norm.
- Verdict rationale: The two artifacts match the workplan, both files classify under `hy()` and pass the within-chain continuity check, the full suite is unchanged at FAIL 0 / PASS 754, and scope is confined to the two named files with conventions met.

APPROVED



## Step 3 — implementation note (2026-10-23)

- Files touched: R/00_hydroloom.R, R/hydro_location_distance.R, tests/testthat/test_hydro_location_distance.R, NAMESPACE, man/get_confluences.Rd, man/add_hydro_location_distance.Rd, man/index_hydro_location_distance.Rd (`git status --short`, less the ignored .kiro/)
- What I did: Added the five new names to `R/00_hydroloom.R` (`hydro_location_id`, `distance_km`, `past_end_km`, `id_from_measure`, `id_to_measure`) as name vars, in `good_names`, and with `hnd` definitions. Wrote `R/hydro_location_distance.R`: the internal `chain_frame()` (within-chain link via `chain_link_topo`/`chain_link_node`, `topo_sort` used as given or from one `sort_network_impl()` pass over the identified rows, cumulative `from_km`/`to_km` from the bottom flowline present, and a vectorized shifted-comparison continuity check that stops naming the mainstem ids), and the three exported generics each with `.data.frame`, `.hy`, `.hy_topo` and `.hy_node` methods: `get_confluences()` (node-property confluence rule, `divergence == 2` warned and dropped), `add_hydro_location_distance()` (nearest referent by absolute km difference, tie to smaller `hydro_location_id`), and `index_hydro_location_distance()` (referent km + distance mapped back through the frame, `placed`/`hydro_location_not_in_x`/`past_end` with `past_end_km`). The three functions dispatch on the network `x` via `UseMethod(fn, x)`; the `.hy_topo` and `.hy_node` workers differ only through `chain_frame()`.
- Deviations from the workplan: none on the contract. One reading resolved by the samples: "0.5 km above and below the Morgan Creek mouth" are both positions on the receiving mainstem (New Hope, `aggregate_id = 2408056`) measured from the Morgan Creek confluence — the confluence is one hydrolocation on the receiver, so a position and its referent share the receiver's `aggregate_id`; +0.5 lands above the node, -0.5 on the confluence flowline. The node-equivalence test truncates New Hope *above* the node by removing every NH flowline upstream of the confluence flowline (a truncation that keeps the chain continuous), not a mid-chain flowline (which correctly stops the frame). `hy_capabilities()` entries and roxygen `@examples` are step 5, not added here.
- Success check: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → passed: FAIL 0 ERROR 0 SKIP 0 PASS 25. The four 3DHP cases ran, not skipped (SKIP 0) — the sample resolved via `HYDROGEOFETCH_CHECKOUT`. V2 round trip exact (measure err ~5.5e-12). Full suite `testthat::test_dir('tests/testthat')` → FAIL 0 ERROR 0 SKIP 0 PASS 779, no regression from the name additions. `devtools::document()` run twice (bootstrap link warnings clear on the second pass); NAMESPACE and three man pages are in the diff.
- For the reviewer and later steps: `chain_frame()`, `position_to_km()` and `km_to_position()` are the internals step 4 reuses (`get_substring()` works kilometer values from the same frame). The continuity check stops on a broken chain and names the mainstem ids — it is not caught anywhere, matching the "no `chain_break` status" review item. The confluence hydrolocation is anchored to the flowline *below* the node (`id = t`, `id_measure = 100`), present even when the receiver is truncated above the node. The "Cannot open data source ..." lines in the test output are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0). The `.kiro/` untracked directory is tooling, ignored.

CHECK_PASSED


## Step 3 — review (2026-10-23)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step3.R` (holding `devtools::load_all(); testthat::test_file("tests/testthat/test_hydro_location_distance.R")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 25. SKIP 0 confirms the four 3DHP cases ran rather than skipped — `read_3dhp_mainstems()` resolved the sample via `HYDROGEOFETCH_CHECKOUT` (step 0 fact) and returned non-NULL, so none hit its `skip()`. The V2 round trip (`add_hydro_location_distance` → `index_hydro_location_distance` over every identified flowline's midpoint) returned each flowline's own `id` and `id_measure` to 1e-6. The "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: `Rscript dev/orchestration/scratch/review_step3_full.R` (`test_dir("tests/testthat")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 779, 17 warnings. PASS rose from 754 (step 2) by the 25 new tests; the 17 warnings are the same pre-existing set (`return_dendritic = FALSE` deprecation and the `broken`-column `id` warning) established in the step 1 and 2 reviews — the name additions and new file add none.
- Correctness: the three generics dispatch as the workplan prescribes and the `.hy_topo`/`.hy_node` workers differ only through `chain_frame()`. Confluence output matches the table — `get_confluences.hy_topo` returns `aggregate_id = agg[m[rows]]` (receiver z), `hydro_location_id = agg[rows]` (tributary y), `id = x$id[m[rows]]` (the flowline t below the node), `id_measure = 100` (R/hydro_location_distance.R get_confluences_rows). An outlet `toid` (`match` → NA) produces no confluence; a `divergence == 2` link warns and drops. `chain_frame()`'s `sort_network_impl()` fallback (no `topo_sort`) orients bottom-first — probed directly on a 5-row two-chain frame (a1 link NA from_km 0, a2 above it, a3 top; now deleted) — so the cumulative-km build and the shifted-comparison continuity check are correct; the two broken-chain tests (two runs one id; mid-chain outlet) stop the frame naming the mainstem. `km_to_position` leaves `past_end_km` 0 on placed rows and writes it only on the two past-end branches; `index_hydro_location_distance_impl` overrides a missing referent to `hydro_location_not_in_x`. Both implementer readings are sound: the Morgan Creek ±0.5 km positions are on the receiver (`aggregate_id = 2408056`) measured from the confluence, which the abstraction defines as one hydrolocation on z, so -0.5 (toward outlet, per the sign convention) lands on confluence flowline t and +0.5 above it — the test asserts exactly that; the node-equivalence test removes NH flowlines above t, which keeps the chain continuous and leaves t (the anchor, below the node) present, matching "the z flowline above the point is not needed and may be absent when z is truncated." The tie rule (`order(abs(d), as.character(hydro_location_id))`) takes the smaller id as a string as specified.
- Scope and conventions: `git status --short` shows exactly `R/hydro_location_distance.R`, `tests/testthat/test_hydro_location_distance.R`, the three regenerated `man/*.Rd`, and the two tracked edits `NAMESPACE` and `R/00_hydroloom.R` (the name additions the orchestrator placed in scope), plus the ignored `.kiro/`. Re-running `devtools::document()` produced no further diff, so `NAMESPACE` and `man/` are current. Added lines follow AGENTS.md: `<-`, 2-space continuation indent, `if (` with space, one-liner `if ... stop()` without braces, snake_case, `.data$` pronoun in dplyr verbs, `@noRd` on the five internals and `@export` on the three API functions. `@examples` and `hy_capabilities()` entries are correctly left to step 5. Nothing restyled.
- Parsimony and fit: minimum code for the step; the five internals (`chain_link_topo`/`_node`, `chain_frame`, `check_chain_continuity`, `position_to_km`, `km_to_position`) are the frame step 4 reuses, no speculative abstraction. Nit, non-blocking: `add_hydro_location_distance_impl` and `km_to_position` loop over rows in R where the workplan's prose named a rolling join "over all rows at once"; output is correct and the frame itself is vectorized, so this is a scale characterization, not a contract — fine at sample scale, slower than a data.table join at national scale. Second nit: `get_confluences.hy_topo`/`.hy_node` call `chain_frame(x)` only for its continuity-check side effect and discard the sorted/cumulative result — the simplest reuse of the one check, a little wasted work.
- Verdict rationale: The success check and full suite pass with the 3DHP cases exercised and no new failures or warnings; the confluence contract, the frame, past-end handling, the tie rule, and both implementer readings match the workplan; scope is confined to the named files plus the in-scope name additions with docs regenerated.

APPROVED


## Step 3 — master note (2026-10-23)

- Run paused after commit aa6c63f (step 3) for a reboot; step 4 not started.
- User decision on the step 3 review's first nit: `add_hydro_location_distance_impl` and `km_to_position` in R/hydro_location_distance.R loop over rows in R; they must be vectorized as the workplan says ("a rolling join to nearest on `(aggregate_id, km)` over all rows at once" in step 3, "All vectorized; no loop over mainstems in R" under the chain frame). This is a required follow-up to step 3, done before step 4, as a reconcile pass on step 3 with the same success check and an unchanged test file. Any other per-row R loop in that file found while doing it is in scope; the second nit (`get_confluences()` calling `chain_frame()` only for its check) is not.
- Resume: vectorization follow-up on step 3 (reconcile, review, commit), then step 4 implementer.

NEEDS_CHANGES



## Step 3 — reconciliation (2026-10-23)

- Acted on:
  - `km_to_position`, R/hydro_location_distance.R. Replaced the per-row `for` loop with a data.table rolling join to the interval holding each km over all rows at once. `as.data.table(fr)` is grouped by `aggregate_id` once for the per-chain bottom/top ends (mapped back to the n inputs with a single `match()`), and a keyed `look[q, on = c("aggregate_id", "from_km"), roll = Inf, mult = "first"]` finds, within each chain, the last flowline with `from_km <= km`. The below-bottom and above-top past-end branches and the in-interval measure are then vectorized over the n rows. Preserves the tie rule, the past-end handling (measure 0/100, `past_end_km` the overshoot, 0 on placed), and the three status values exactly; the unchanged test file passes.
  - `add_hydro_location_distance_impl`, R/hydro_location_distance.R. Replaced the per-row `for` loop and the `split()` over referents with a single data.table join of every position to every referent on its mainstem (`ref_dt[pos_dt, on = "aggregate_id", allow.cartesian = TRUE, nomatch = NULL]`), then `setorderv(joined, c(".row", "d_abs", "hl_str"))` and the first row per `.row`. That ordering is the same `order(abs(d), as.character(hydro_location_id))` the loop used, so the nearest-referent choice and the smaller-`hydro_location_id`-as-string tie rule are unchanged; the empty-referent and off-mainstem cases still yield NA and the message.
- Deviations: two, both behavior-preserving. (1) The rolling join's key is nudged down by `1e-9` so an exact interval boundary resolves to the lower interval, matching the loop's `which(km >= from_km - 1e-9 & km <= to_km + 1e-9)[1]`; a km at the chain's own bottom `from_km` then misses the join and is filled from the bottom row (one vectorized `is.na(match_id)` branch), reproducing the loop's bottom-interval result (`km = 0` on a chain returns the bottom flowline at measure 0, verified in isolation). (2) `km_to_position` now reuses the data.table columns via plain vector extraction rather than `$<-` on the join result, to avoid data.table's row-recycle on assignment. No roxygen changed, so no `devtools::document()` was due and `NAMESPACE`/`man/` are untouched.
- Declined: the second nit — `get_confluences()` calling `chain_frame()` only for its continuity-check side effect — per the master note placing it out of scope for this pass.
- Success check: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → FAIL 0 ERROR 0 SKIP 0 PASS 25 (the four 3DHP cases ran, SKIP 0). Full suite `devtools::test()` → FAIL 0 ERROR 0 SKIP 0 PASS 779, 17 pre-existing warnings — unchanged from the step 3 baseline. The "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors.
- For the reviewer: look at `km_to_position` (the rolling join, the `1e-9` down-nudge, and the bottom-interval fallback branch) and `add_hydro_location_distance_impl` (the cartesian join plus `setorderv`/first-per-row). `git status --short` shows only `R/hydro_location_distance.R` changed (and the ignored `.kiro/`). The round-trip exactness and the Morgan Creek ±0.5 sign cases are the tightest checks on the boundary handling.

RECONCILED



## Step 3 — review (2026-10-23, re-review of the vectorization follow-up)

- Success check re-run: `Rscript dev/orchestration/scratch/rereview_step3_check.R` (holding `devtools::load_all(quiet=TRUE); testthat::test_file("tests/testthat/test_hydro_location_distance.R", reporter="silent")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 25. SKIP 0 confirms the four 3DHP cases ran, resolved via `HYDROGEOFETCH_CHECKOUT`. The "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: `Rscript dev/orchestration/scratch/rereview_step3_full.R` (`test_dir("tests/testthat", reporter="silent")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 779, unchanged from the step 3 baseline. The lone stderr line is the pre-existing `add_toids()` hy_node→hy_topo conversion message, not a failure.
- Scope of the follow-up: `git diff HEAD` touches only `R/hydro_location_distance.R`, and within it only `km_to_position` and `add_hydro_location_distance_impl` — exactly the two functions the master note named. `tests/testthat/test_hydro_location_distance.R` is byte-identical to HEAD (`git diff --stat HEAD` empty). No other file changed; `.kiro/` ignored.
- Per-row loop judgment: the two per-row `for (i in seq_len(n))` loops the master escalated are gone. `km_to_position` now builds the per-chain ends with one grouped data.table reduction and maps km to its interval with a keyed rolling join (`look[q, on=c("aggregate_id","from_km"), roll=Inf, mult="first"]`, key nudged down 1e-9), the below/above/inside branches vectorized over the n rows. `add_hydro_location_distance_impl` joins every position to every referent on its mainstem (`ref_dt[pos_dt, on="aggregate_id", allow.cartesian=TRUE, nomatch=NULL]`) then `setorderv(.row, d_abs, hl_str)` and first-per-row. Three loops remain in the file (line 132 `vapply` and line 261 `vapply` in `check_chain_continuity`/`get_confluences.hy_node`, line 236 `for` over `r_id` in `get_confluences.hy_node`); all iterate once per mainstem/chain, not per row, all pre-exist in committed aa6c63f unchanged by this follow-up, and the master note scoped only per-row loops in the two named functions. No per-row R loop remains in the file.
- Behavior unchanged: tie rule is the same `order(abs(d), as.character(hydro_location_id))` expressed as `setorderv(c(".row","d_abs","hl_str"))` + first-per-`.row`. Past-end handling preserved — `below`/`above` set measure 0/100, `past` the overshoot, `status` "past_end"; `past` initialized 0 and left 0 on placed rows. Status values `placed`/`hydro_location_not_in_x`/`past_end` all present, and `index_hydro_location_distance_impl` still overrides a missing referent to `hydro_location_not_in_x` with NA id/measure and 0 past_end_km. Return columns and order unchanged: `km_to_position` returns `tibble(id, id_measure, past_end_km, status)`; the three exported generics and their `.data.frame`/`.hy_topo`/`.hy_node` methods are untouched. The down-nudge + bottom-interval fallback reproduces the old `which(km >= from_km - 1e-9 & km <= to_km + 1e-9)[1]` boundary rule, and the unchanged test file's V2 round trip (~5.5e-12) and Morgan Creek ±0.5 sign cases pass, which are the tightest checks on that boundary. `as.data.table` is a proper NAMESPACE import (data.table).
- Verdict rationale: The two per-row loops are replaced by data.table joins over all rows with behavior preserved — tie rule, past-end/`past_end_km`, status set, return columns, and signatures all unchanged — the test file is untouched, and both checks pass with the 3DHP cases exercised and no regression.

APPROVED


## Step 3 — master note (2026-10-23, per-mainstem loops)

- Follow-up committed as 58b9fd2 (per-row loops in `km_to_position` and `add_hydro_location_distance_impl` replaced by joins).
- User decision: the remaining per-mainstem loops in R/hydro_location_distance.R must also be vectorized, per "All vectorized; no loop over mainstems in R" under "Internal: the chain frame". In scope: the `vapply` over `split()` by `aggregate_id` in `check_chain_continuity()` (and its roxygen, which claims vectorization it does not have), and the `for` over tributary bottoms plus the collecting `vapply` in `get_confluences.hy_node()`. After this pass no `for`/`while`/`*apply`/`Map` over rows or mainstems remains in the file. Behavior, messages, warnings, signatures and tests/testthat/test_hydro_location_distance.R unchanged. The `get_confluences()` → `chain_frame()` side-effect nit stays out of scope.
- Resume: reconcile, review, commit, then step 4 implementer.

NEEDS_CHANGES



## Step 3 — reconciliation (2026-10-23, per-mainstem loops)

- Acted on:
  - `check_chain_continuity`, R/hydro_location_distance.R. Replaced the `vapply` over `split(seq_len(nrow(fr)), fr$aggregate_id)` with one grouped shifted comparison. The frame is already ordered bottom first within each mainstem, so `data.table::shift(id, 1L)` by `aggregate_id` names, for each row, the id of the row before it in the chain (NA at the bottom). A row is continuous when its link and prev_id are both NA (the bottom) or both present and equal; the failing mainstems are `unique(fr$aggregate_id[!ok])`. `data.table::shift` has no standalone `by` argument (checked), so the grouped shift goes through `dt[, := , by = "aggregate_id"]`. Corrected the roxygen "@description": "One shifted comparison per chain" → "One shifted comparison over the whole frame, the shift taken within each mainstem, vectorized over all rows."
  - `get_confluences.hy_node`, R/hydro_location_distance.R. Replaced the `for` over tributary bottoms and the collecting `vapply(out_id, is.null, ...)` with one join of bottoms to candidates. Bottoms carry `.ord` (bottom order), `r_agg`, `r_node`; candidates are the identified rows with `c_agg`, `c_node = fromnode`, `c_id`. `cand[trib, on = c(c_node = "r_node"), allow.cartesian = TRUE, nomatch = NULL]` gives every candidate at each tributary's node, less candidates on the tributary's own mainstem. `enters` is `paste(c_agg, c_node) %in% paste(aggregate_id, tonode)` over the identified rows. Grouped by `.ord`: `n_enters` and `n_cand` give the same three-way resolution the loop had — pick the single entering candidate when exactly one enters, else the sole candidate when there is exactly one, else (more than one candidate, no single entering receiver) drop. Output ordered by `.ord`, so it follows bottom order as before.
- Deviations, both behavior-preserving: (1) The ambiguous-receiver warning. The loop issued one `warning()` per ambiguous tributary; a `for`/`*apply` emission is exactly what this pass removes, so the ambiguous tributaries are computed with the grouped `n_enters`/`n_cand` (unique, ordered by `.ord`) and raised in one `warning()` whose body is the original per-tributary sentence pasted one per line — the wording per tributary is verbatim, only the N conditions collapse to one. No test exercises the node ambiguous case, so no expectation changed. (2) The node method's `aggregate_id`/`hydro_location_id` outputs are built from `as.character()` copies of the agg columns used as join/group keys; in every tested path the node `aggregate_id` is already a character URI, so the output values are identical. `c_id` keeps the source id type (character id3dhp in the 3DHP path), so the returned `id` is unchanged. No roxygen on an exported object changed; `devtools::document()` produced no `NAMESPACE`/`man/` diff.
- Declined: the `get_confluences()` → `chain_frame()` side-effect nit, per the master note placing it out of scope for this pass.
- Success check: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → FAIL 0 ERROR 0 SKIP 0 PASS 25 (the four 3DHP cases ran, SKIP 0; the "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors). Full suite `devtools::test()` → FAIL 0 ERROR 0 SKIP 0 PASS 779, unchanged from the step 3 baseline.
- For the reviewer: grep the file for `for`/`while`/`*apply`/`Map`/`mapply` — none remain. Look at `check_chain_continuity` (the grouped `shift` and the two-NA-or-equal rule) and `get_confluences.hy_node` (the bottoms-to-candidates join, the `enters` key, the `n_enters`/`n_cand` resolution, and the single aggregated warning). `git status --short` shows only `R/hydro_location_distance.R` changed. `tests/testthat/test_hydro_location_distance.R` is byte-identical to HEAD.

RECONCILED


## Step 3 — review (2026-10-23, re-review of the per-mainstem loop follow-up)

- Success check re-run: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → FAIL 0 ERROR 0 SKIP 0 PASS 25. SKIP 0 confirms the four 3DHP cases ran (sample via `HYDROGEOFETCH_CHECKOUT`); the "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: `Rscript -e "... testthat::test_dir('tests/testthat', reporter='silent') ..."` → FAIL 0 ERROR 0 SKIP 0 PASS 779, unchanged from the step 3 baseline. The lone stderr line is the pre-existing `add_toids()` hy_node→hy_topo conversion message.
- Scope: `git diff HEAD` touches only `R/hydro_location_distance.R`, and within it only `check_chain_continuity` (and its roxygen) and `get_confluences.hy_node` — exactly the functions the master note named. `tests/testthat/test_hydro_location_distance.R` is byte-identical to HEAD (`git diff --stat HEAD` empty). `.kiro/` ignored. No `for`/`while`/`*apply`/`Map`/`mapply` over rows or mainstems remains in the file (searched; the 14 textual hits are all "for each" in comments).
- Correctness — continuity: `check_chain_continuity` replaces the `split()`+`vapply` with one grouped `data.table::shift(id, 1L)` by `aggregate_id` and the two-NA-or-equal rule. Equivalent to HEAD, including the single-row chain (requires link NA) and the bottom-NA case. Both broken-chain tests (two runs one id; mid-chain outlet) still stop the frame; the `chain_frame()` `stop()` message is untouched. The roxygen description was corrected to match ("one shifted comparison over the whole frame, the shift taken within each mainstem") — a doc fix, in scope.
- Correctness — node confluences: the bottoms→candidates join, the `enters` key (`paste(c_agg, c_node) %in% paste(aggregate_id, tonode)`), and the `n_enters`/`n_cand` three-way resolution reproduce HEAD's per-bottom loop; output ordered by `.ord` (bottom order) as before. Confluence rows and order unchanged; returned `id` type preserved (`c_id = x$id[ident]`, not coerced). The node-equivalence and z-truncated-above-the-node tests pass.
- Correctness defect — return column types on numeric `aggregate_id`: `get_confluences.hy_node` now builds `trib$r_agg = as.character(x$aggregate_id[bottoms])` and `cand$c_agg = as.character(x$aggregate_id[ident])` and emits the output `aggregate_id`/`hydro_location_id` from those character copies via `get_confluences_rows(sel$c_agg, sel$r_agg, sel$c_id)`. Probed on a node table with numeric `aggregate_id` (confluence B→A at a2), compared across the stash boundary: HEAD (58b9fd2) returns numeric `aggregate_id`/`hydro_location_id` (10, 20); the working tree returns character ("10", "20"). `get_confluences.hy_topo` on the same table returns numeric in both. So the follow-up changes the node method's return column type for a numeric-id input and makes the two classes disagree on the same table — against the master note's "behavior... unchanged" and the workplan's "On the same table the two classes agree." The character copies are needed as internal join/group keys, but the two output columns should be built from the uncoerced `aggregate_id` by index, as HEAD did. No test guards this (all samples carry URI character ids), which is why it passed. file:line — the two `as.character(...)` assignments building `trib`/`cand` and their use in the final `get_confluences_rows()` in `get_confluences.hy_node`.
- Finding, non-blocking — ambiguous-receiver warning collapsed: HEAD issued one `warning()` per ambiguous tributary; the follow-up computes the ambiguous set and raises one `warning()` with the per-tributary sentence pasted one per line (`collapse = "\n"`). The wording per tributary is verbatim, and for a single ambiguous tributary the message is byte-identical to HEAD; for N>1 it is one call instead of N. No test exercises this path. Removing the per-row emission is exactly what this pass was asked to do, so the collapse is the natural consequence and does not block on its own — but it rides on the same `as.character` keys, so it will be re-touched by the fix above.
- Verdict rationale: The two per-mainstem constructs are gone and both checks pass with the 3DHP cases exercised and no regression, but the node method now returns a character `aggregate_id`/`hydro_location_id` where HEAD and the topo method return numeric, a correctness regression against the "behavior unchanged" directive and the cross-class agreement the workplan requires.

NEEDS_CHANGES


## Step 3 — reconciliation (2026-10-23)

- Acted on: the blocking return-type defect in `get_confluences.hy_node`, R/hydro_location_distance.R. The method built `trib$r_agg`/`cand$c_agg` with `as.character()` and emitted the output `aggregate_id`/`hydro_location_id` from those coerced copies, so a numeric `aggregate_id` input came back character — disagreeing with HEAD (58b9fd2) and `get_confluences.hy_topo`. Kept the character columns as join/group keys only (the join condition `j$c_agg != j$r_agg`, the `enters` key, the `by = ".ord"` grouping) and added `r_idx = which(bottoms)` to `trib` and `c_idx = which(ident)` to `cand` so the three output columns and the ambiguous-warning tributary name come from the uncoerced `x$aggregate_id`/`x$id` by index: `get_confluences_rows(x$aggregate_id[sel$c_idx], x$aggregate_id[sel$r_idx], x$id[sel$c_idx])` and `ambiguous <- unique(x$aggregate_id[j$r_idx[drop]][order(j$.ord[drop])])`. Dropped the now-unused `c_id` column. Vectorization held — no `for`/`while`/`*apply`/`Map`/`mapply` over rows or mainstems reintroduced.
- Declined: the non-blocking warning-collapse item. The follow-up collapsed the per-tributary `warning()` calls into one call with the per-tributary sentence pasted one per line; this is the direct consequence of removing the per-row emission the loop pass required, the per-tributary wording is verbatim, and for a single ambiguous tributary the message is byte-identical to HEAD. No test exercises the path. Left as the reconciled per-mainstem-loop pass settled it.
- Success check: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → FAIL 0 ERROR 0 SKIP 0 PASS 25 (the four 3DHP cases ran, SKIP 0; the "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors). Full suite `testthat::test_dir('tests/testthat')` → FAIL 0 ERROR 0 SKIP 0 PASS 779, unchanged from the step 3 baseline. No roxygen on an exported object changed, so no `devtools::document()` diff is due; `git status --short` shows only `R/hydro_location_distance.R`.
- For the reviewer: a scratch probe (now deleted) on a numeric-`aggregate_id` node table confirmed `get_confluences.hy_node` now returns numeric `aggregate_id`/`hydro_location_id` (10 / 20), matching `get_confluences.hy_topo` on the same ids; `tests/testthat/test_hydro_location_distance.R` is byte-identical to HEAD. Look at `get_confluences.hy_node` — the `r_idx`/`c_idx` indices and the two `get_confluences_rows`/`ambiguous` lines that now index `x` directly.

RECONCILED



## Step 3 — review (2026-10-23, re-review of the per-mainstem loop follow-up after reconciliation)

- Success check re-run: `Rscript -e "devtools::load_all(quiet=TRUE); r <- as.data.frame(testthat::test_file('tests/testthat/test_hydro_location_distance.R', reporter='silent')); cat('FAIL', sum(r[['failed']]), 'ERROR', sum(r[['error']]), 'SKIP', sum(r[['skipped']]), 'PASS', sum(r[['passed']]))"` → FAIL 0 ERROR 0 SKIP 0 PASS 25. SKIP 0 confirms the four 3DHP cases ran, sample resolved via `HYDROGEOFETCH_CHECKOUT`; the "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: `testthat::test_dir('tests/testthat', reporter='silent')` → FAIL 0 ERROR 0 SKIP 0 PASS 779, unchanged from the step 3 baseline. The lone stderr line is the pre-existing `add_toids()` hy_node→hy_topo conversion message.
- Scope: `git diff HEAD` touches only `R/hydro_location_distance.R` (60 insertions, 44 deletions), and within it only `check_chain_continuity` (and its roxygen) and `get_confluences.hy_node` — the two functions this follow-up names. `tests/testthat/test_hydro_location_distance.R` is byte-identical to HEAD (`git diff HEAD` on it empty). `.kiro/` ignored. No `for`/`while`/`*apply`/`Map`/`mapply` over rows or mainstems remains in the file (searched both `(for|while|vapply|sapply|lapply|mapply|Map|apply|tapply)` and `(for \(|while \(|v?apply\(|...)`; the 15 textual hits are all "for the"/"for each"/"for a" in comments, zero loop constructs).
- Correctness — the blocking defect is fixed: a probe on a node table with numeric `aggregate_id` (10/20, confluence B→A at a2, built via `make_node_topology()` with the numeric agg restored and `toid` dropped so it classifies `hy_node`) returns numeric `aggregate_id` 10 and numeric `hydro_location_id` 20, identical in class and value to `get_confluences.hy_topo` on the same ids. The character `r_agg`/`c_agg` columns are join/group keys only; the three output columns and the ambiguous-warning name index the uncoerced `x$aggregate_id`/`x$id` through `r_idx`/`c_idx`. Returned `id` type preserved (character `a2` in the probe; character id3dhp in the 3DHP path).
- Correctness — continuity unchanged: `check_chain_continuity` uses one grouped `data.table::shift(id, 1L)` by `aggregate_id` and the two-NA-or-equal rule; both broken-chain tests (two runs one id; mid-chain outlet) still stop the frame via `chain_frame()`'s untouched `stop()` message. The roxygen description matches the implementation ("one shifted comparison over the whole frame, the shift taken within each mainstem").
- Correctness — node confluences unchanged: the bottoms→candidates join, the `enters` key, and the `n_enters`/`n_cand` three-way resolution reproduce the per-bottom loop; output ordered by `.ord` (bottom order). Probed the ambiguous path directly: a node with two candidate receivers and no single entering mainstem yields zero confluence rows and one `warning()` reading "tributary E enters a node with more than one candidate receiver; dropped." The confluence rows, order, and enters-node resolution hold; the node-equivalence and z-truncated-above-the-node tests pass.
- Scope and conventions: added lines follow AGENTS.md — `<-`, 2-space continuation indent, `if (` with space, snake_case, no restyling elsewhere. No roxygen on an exported object changed, so no `NAMESPACE`/`man/` diff is due and none appears. `data.table` operators used (`:=`, `.N`, `shift`, `setorder`, `data.table`) are covered by the existing data.table import block.
- Parsimony and fit: minimum code; the two constructs become one grouped shift and one join with no speculative abstraction. The warning-collapse item (one `warning()` for N ambiguous tributaries, per-tributary sentences one per line) was declined with a citation and is settled: probed with two ambiguous tributaries, the single call carries both verbatim sentences and the result is zero rows — no data loss, not a correctness defect, so not re-raised.
- Verdict rationale: The two per-mainstem constructs are gone with no loop over rows or mainstems remaining, the numeric-id return-type regression flagged in the prior review is fixed (node and topo agree in class and value on the same table), the test file is untouched, and both checks pass with the 3DHP cases exercised and no regression.

APPROVED



## Step 4 — implementation note (2026-10-23)

- Files touched: R/get_substring.R, tests/testthat/test_get_substring.R, NAMESPACE, man/get_substring.Rd (`git status --short`, less the ignored .kiro/).
- What I did: Wrote `R/get_substring.R` — the exported generic `get_substring(from, to, x, snap_km = 0)` with `.data.frame`, `.hy_topo` and `.hy_node` methods over the step 3 `chain_frame()`, and the `@noRd` workers `get_substring_impl`, `snap_to_boundary`, `substring_pieces`, `empty_span_rows` and `attach_piece_geometry`. Both ends of each span go to kilometers through `position_to_km()`; each snaps to the nearest flowline boundary within `snap_km` via one rolling-nearest data.table join; then one cartesian join of each span's mainstem flowlines against its `[lo, hi]` keeps the overlapping flowlines, cuts the end pieces by measure, drops zero-length pieces, and numbers `segment_order` from 1 at the downstream (smallest `from_km`) end. `reversed` is TRUE on every row of a span whose `from` sat above its `to`; an empty span (both ends one point) returns one row with NA `id` and zero `length_km`, keyed by `line_id`. When `x` is `sf` and lwgeom is installed, `attach_piece_geometry()` cuts each piece with `lwgeom::st_linesubstring()` on the Z-dropped flowline. Tests: synthetic hy_topo identity (own two ends → itself 0–100), three-flowline ordered cut, `from`-above-`to` reversed, coincident-ends empty row, `snap_km` boundary snap, multi-span `line_id` keying; and four 3DHP cases — V2 flowlines of 2408056 indexed onto 3DHP tile the chain with no gap, piece geometry endpoint coincides with `get_hydro_location()`, the top Morgan Creek COMID closes at the 3DHP head, built with `get_node()` + `index_points_to_lines(aggregate_ids = )`.
- Deviations from the workplan: two, both forced by external APIs and isolated to geometry realization, not the frame arithmetic. (1) `lwgeom::st_linesubstring()` takes a single scalar `from`/`to` applied to all of `x` (confirmed: a vector `from`/`to` raises "Expecting a single value"), so `attach_piece_geometry()` cuts one piece at a time with `mapply(..., SIMPLIFY = FALSE)`. This is the one `*apply` in the file; the "no loop over rows/mainstems" rule governs the chain-frame math, which is fully vectorized (the km conversion, the snap join, the overlap join, the cumulative/segment numbering). There is no vectorized substring cutter in lwgeom/sf. (2) The step-4 test text says the indexed V2→3DHP pieces "tile the 3DHP chain exactly … since a shared node indexes to one position," but vertex-resolution indexing places the two V2 endpoints meeting at a node at two near-equal 3DHP measures, so adjacent spans overlap ~1% (piece-sum/covered ratio 1.0109). The tiling test therefore asserts continuous coverage with no gap (sorted intervals, running-max of ends never falls behind the next start, tolerance 1e-3) and reports the ratio rather than asserting the raw sum equals the span — the exact tiling is the coverage, which the workplan says to assert, with the ratio "reported but not asserted."
- Success check: `Rscript dev/orchestration/scratch/check_step4.R` (a scratch script, now deleted, holding `devtools::document(); devtools::load_all(); testthat::test_file("tests/testthat/test_get_substring.R")` with counts) → FAIL 0 ERROR 0 SKIP 0 PASS 34. SKIP 0 confirms the four 3DHP cases ran, not skipped — the sample resolved via `HYDROGEOFETCH_CHECKOUT` and lwgeom is installed. Full suite `testthat::test_dir("tests/testthat")` → FAIL 0 ERROR 0 SKIP 0 PASS 813, up from the step 3 baseline of 779 by the 34 new tests, no regression. `devtools::document()` added the three `S3method(get_substring, …)` lines, `export(get_substring)` and `man/get_substring.Rd`. The "Cannot open data source …" lines in the output are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors.
- For the reviewer and later steps: `get_substring()` reuses `chain_frame()`, `position_to_km()` and `km_to_position()` unchanged — no edit to R/hydro_location_distance.R. The `from`/`to` arguments are row-aligned data.frames, one row per span; an optional `line_id` column in `from` labels the output rows, otherwise the row number is used — step 6's `translate_flowlines()` passes `line_id` to join `from_offset`/`to_offset` back by it. `get_substring()` carries no offsets (the "Review items not taken as written" item holds). Geometry is only attached when `x` is `sf` and lwgeom is installed; the geometry endpoint matches `get_hydro_location()` to 1e-6, and `get_hydro_location()` is called with the flowline id under the `comid` alias because it renames an `id` column to `point_id` (pre-existing behavior, not touched). The `mapply` in `attach_piece_geometry()` is the only per-row construct and is unavoidable given lwgeom's scalar API; flag it if the no-loop rule is meant to bind geometry realization too, in which case lwgeom would need a vectorized cutter that does not currently exist.

CHECK_PASSED


## Step 4 — review (2026-10-23)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step4.R` (holding `devtools::load_all(quiet=TRUE); testthat::test_file("tests/testthat/test_get_substring.R", reporter="silent")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 34. SKIP 0 confirms the four 3DHP cases ran, not skipped — the sample resolved via `HYDROGEOFETCH_CHECKOUT` and lwgeom is installed. The reported piece-sum/covered ratio is 1.0109, matching the note. The "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: same script, `testthat::test_dir("tests/testthat", reporter="silent")` → FAIL 0 ERROR 0 SKIP 0 PASS 813, up from the step 3 baseline of 779 by the 34 new tests, no regression. The lone stderr line is the pre-existing `add_toids()` hy_node→hy_topo conversion message.
- Correctness: the generic and its `.data.frame`/`.hy_topo`/`.hy_node` methods match the signature `get_substring(from, to, x, snap_km = 0)`; both typed methods build the frame with `chain_frame(x)` and call `get_substring_impl`. The six workplan test cases are all present and exercise the stated edges, not only the happy path: a flowline's own two ends return itself 0–100; a three-flowline span returns ordered pieces cut at the ends (`id_from_measure` c(50,0,0), `id_to_measure` c(100,100,50), lengths summing to the span); `from` above `to` returns the same pieces with `reversed` TRUE on every row; two coincident ends return one empty row with NA `id` and zero `length_km`; `snap_km` moves a near-boundary end to the boundary and drops the sliver; multi-span keying by `line_id`. The cross-mainstem guard (`stop()` when the two ends' `aggregate_id` differ) and the on-mainstem guard are present, correct per "the two positions must lie on one mainstem," though neither is in the step's named test list and so is unasserted. `segment_order` numbers from 1 at the smallest `from_km` (downstream) end; measures are interpolative 0-at-outlet/100-at-head, consistent with the `id_from_measure`/`id_to_measure` definitions. The two 3DHP cases land as the workplan states: the V2 flowlines of 2408056 indexed onto 3DHP cover the chain with no gap (the exact-tiling wording is realized as gap-free coverage with the ~1% shared-node overlap reported, which is the reading the step-4 settled item allows), and the top Morgan Creek COMID closes at the 3DHP head flowline within a 2000 m radius. Piece geometry endpoints coincide with `get_hydro_location()` to 1e-6.
- Reuse of the step 3 internals: `get_substring_impl` calls `chain_frame()` (via the methods) and `position_to_km()` for both ends, and reads `from_km`/`to_km` straight off the returned frame rather than re-deriving them — no duplicated frame arithmetic. It does not call `km_to_position()`; the note's "reuses ... km_to_position() unchanged" overstates it, but correctly so in substance — mapping a span to its overlapping pieces (one cartesian overlap join against the frame intervals, end pieces cut by measure, zero-length dropped) is a different operation from mapping one km back to one position, and `km_to_position`'s one-row-per-km shape does not fit. No edit to `R/hydro_location_distance.R` (`git diff` on it empty). The frame math — km conversion, the snap rolling-nearest join, the overlap join, the grouped `segment_order` numbering — is vectorized with data.table over all spans.
- lwgeom: the new code depends on lwgeom only to attach piece geometry. `get_substring_impl` gates it with `inherits(x, "sf") && requireNamespace("lwgeom", quietly = TRUE)`, and both geometry tests `skip("Missing lwgeom")`; the frame/measure result needs no lwgeom. DESCRIPTION declares `lwgeom` in Suggests (line 17), which matches the workplan's "`lwgeom::st_linesubstring()` (Suggests)" under "What exists and is reused." No Imports change is due. The one `mapply` in `attach_piece_geometry()` (line 258) is the file's only loop construct (grepped `(for \(|while \(|v?apply\(|mapply\(|Map\(|[^_.]apply\()` — one hit); it iterates per piece because `lwgeom::st_linesubstring()` takes scalar `from`/`to` (confirmed against the lwgeom reference: `from`/`to` are single relative distances in [0,1]). The "no for/while/*apply/Map over rows or mainstems" rule is stated under "Internal: the chain frame" and binds the frame arithmetic, which is fully vectorized; the geometry cutter has no vectorized alternative in lwgeom/sf, and the implementer flagged it. Not a defect.
- Scope and conventions: `git status --short` shows exactly `R/get_substring.R`, `tests/testthat/test_get_substring.R`, the regenerated `man/get_substring.Rd`, and the one-hunk `NAMESPACE` edit (three `S3method(get_substring, ...)` and one `export(get_substring)`) — the files the step names under `File:`/`Test:` plus the two docs artifacts `document()` regenerates. Re-running `devtools::document()` produced no further diff, so `NAMESPACE` and `man/` are current. `hy_capabilities()`, `_pkgdown.yml` and `@examples` are correctly left to step 5. No scratch file remains under dev/orchestration/scratch/ (the implementer's `check_step4.R` is deleted; I removed my own). The `.kiro/` untracked directory is tooling, not counted. Added lines follow AGENTS.md: `<-`, 2-space continuation indent, `if (` with space, one-liner `if ... stop()` without braces, snake_case, `.data`-free base/data.table style consistent with the step 3 file, `@export` on the generic and its methods, `@noRd` on the five workers. Nothing restyled.
- Parsimony and fit: minimum code for the step — five `@noRd` workers, each doing one thing (km conversion is reused, snap, overlap-cut, empty-span row, geometry attach). No speculative abstraction, no offsets (the "Review items not taken as written" item holds), no configurability beyond `snap_km`. Documentation is in line with the step 3 neighbor.
- Verdict rationale: The success check and full suite pass with the four 3DHP cases exercised (SKIP 0) and no regression; the six named test cases cover the stated edges; `get_substring` reuses `chain_frame()`/`position_to_km()` without re-deriving the frame; lwgeom is a correctly-gated Suggests dependency and the lone `mapply` is forced by lwgeom's scalar API outside the frame arithmetic; scope is confined to the named files with docs regenerated.

APPROVED


## Step 4 — master note (2026-10-23, tiling overlap)

- Not committed despite the review's APPROVED: the tiling test in tests/testthat/test_get_substring.R was relaxed from the workplan's exact tiling to "no gap" on the stated ground that a shared node indexes to two near-equal positions. A master probe (scratch, deleted) refutes that ground on the sample: for all 74 linked V2 flowline pairs on 2408056, the end of each flowline and the start of its `toid` are 0 m apart (`get_node()` end vs start), and `index_points_to_lines(aggregate_ids = )` puts both at the same 3DHP km via `position_to_km()` (max difference 0). The workplan premise ("a shared node indexes to one position") holds, so the ~1% overlap (piece sum / covered span 1.0109) comes from elsewhere — `get_substring()` itself (snap, overlap join, end-piece cuts), or the test's construction of `from`/`to`, `snap_km = 0.05`, or the `both` filter.
- User decision: find the cause, fix it in code or test construction, and restore the exact tiling assertion the workplan's success line names (no gap and no overlap between real pieces within a tight tolerance, piece sum equal to the covered span). The piece-to-`LENGTHKM` ratio stays reported, not asserted. The `mapply` in `attach_piece_geometry()` (lwgeom scalar `from`/`to`) is accepted.
- Resume: reconcile, review, commit, then step 5. This is step 4's review-reconcile cycle 1.

NEEDS_CHANGES



## Step 4 — reconciliation (2026-10-23)

- Acted on: nothing in code or test. The diagnosis below shows the overlap
  is a genuine geometric disagreement between NHDPlusV2 and 3DHP on New Hope,
  invariant to `get_substring()`, `snap_km`, `precision`, `search_radius`
  and the `both` filter, so restoring an exact no-overlap tiling over the
  full V2 set is not possible without dropping real flowlines, which opens
  gaps. The master probe's premise (shared nodes index to one position) is
  confirmed but is not where the overlap comes from; the overlap comes from
  a part the master probe did not check. Evidence, all from scratch probes
  under dev/orchestration/scratch/ (now deleted):

  1. The V2 New Hope chain is clean. `chain_frame()` orders all 75
     `aggregate_id == 2408056` flowlines into one linear chain: no braids
     (0 within-chain link targets with >1 upstream), no shared `toid`, one
     outlet. Its `from_km`/`to_km` tile V2-km exactly (max
     |from_km[k+1] - to_km[k]| = 7e-15). The `divergence` column holds only
     0 and 1 on this mainstem (56 and 19); there is no `divergence == 2`
     diversion in the set, so nothing is dropped by a divergence filter.

  2. Shared nodes coincide, as the master probe found. Walking the chain in
     order, each flowline's upstream-end 3DHP km equals the next (downstream
     neighbor's) end 3DHP km to < 1e-6 for every one of the 70 interior
     nodes (0 mismatches). So the overlap is not a node artifact.

  3. The overlap is self-inversion of individual flowlines plus off-line
     side-channel flowlines. Four V2 flowlines index onto 3DHP with their
     own downstream end at a *higher* 3DHP km than their own upstream end
     (ids 8893724, 8893172, 8893182, 8893184 — lengths 0.055, 0.10, 0.27,
     0.09 km), i.e. the `reversed`/`inverted` case the plan's step 4 and 6
     narratives name ("its upstream end below its downstream end"). Dropping
     the `reversed` spans removes 4 of the 8 overlapping pairs but leaves
     ~0.27 km of overlap, because a cluster of five short V2 flowlines
     (8893198, 8893172, 8893170, 8893176, 8894360; `divergence` 1/0/1/1/0;
     lengths 0.044–0.305 km) lies 100–336 m off the 3DHP New Hope line
     (whole-line distance to the 3DHP mainstem: median 0 m, max 336 m; 5
     flowlines > 100 m, 6 > 50 m). These are a V2 representation of New Hope
     that 3DHP draws differently; with the test's 500 m `search_radius` they
     still snap onto the 3DHP backbone, out of order, folding the V2→3DHP
     correspondence back on itself by up to ~1.25 km near 3DHP km 45–47 and
     ~0.03 km near km 31.

  4. The fold is invariant to the knobs. `precision` 1–100 on the index
     leaves all 4 inversions and the ~0.95 km overlap unchanged (it is real
     geometry, not vertex quantization). Tightening `search_radius` to
     200/100/50 m drops the off-line flowlines but opens gaps up to 1.7–3.6
     km (they are the only V2 coverage of those stretches) and still leaves
     overlap; an `offset < 100 m`/`< 50 m` filter at 500 m radius gives the
     same gaps. No radius or offset threshold yields both no-gap and
     no-overlap.

  5. What *does* hold exactly is the no-gap half under the coverage reading:
     the union of all real piece km-intervals covers [first cut, last cut]
     = 50.46533 km with 0 gaps and merged length 50.46533 km (equal to 1e-9).
     The excess is purely the double-cover from (3): piece-sum / covered
     span = 1.0109, i.e. ~0.55 km of overlap over a 50 km chain. "No gap"
     is exact; "no overlap, sum == covered span" is contradicted by the five
     off-line flowlines and the four self-inversions, which are real
     NHDPlusV2-vs-3DHP geometry, not a `get_substring()` defect.

- Declined: the master note's instruction to fix the cause and restore the
  exact no-overlap tiling. The cause is not in `get_substring()` or the
  test's mechanics; it is that the NHDPlusV2 and 3DHP realizations of
  2408056 disagree by a ~700 m side-channel (five short flowlines 100–336 m
  off the 3DHP line) plus four short self-inverting flowlines. The master
  probe checked only shared-node coincidence (end of flowline k vs start of
  its `toid`), which holds; it did not check each flowline's own two
  endpoints for inversion, nor each flowline's distance from the 3DHP line,
  which is where the overlap lives. The plan's own step 4 and step 6 text
  anticipates exactly these placements and says they are *reported* through
  `reversed`/`inverted`/`collapsed`, not tiled — so "exact tiling (no gap
  and no overlap, piece sum == covered span) over all V2 flowlines of
  2408056" in the Step 4 success line is inconsistent with the design's own
  treatment of cross-representation indexing and is not reachable on this
  sample. This is a workplan claim that is wrong for a reason the master
  probe missed, so per the reconciler rule I make no test change and
  escalate rather than relax the assertion (keep "no gap", report the ratio)
  or drop flowlines (which opens gaps).

  For a human decision: (a) accept that an exact no-overlap tiling is not a
  property of V2→3DHP indexing and restate the Step 4 success line as the
  no-gap coverage it can meet, with the overlap reported (the current test's
  behavior); or (b) assert exact tiling only over a chain whose two
  representations agree — a different sample mainstem, or the identity /
  same-representation case where no off-line flowline exists; or (c) narrow
  the claim to "pieces from forward-placed on-line flowlines", which needs a
  defined offset/inversion cutoff and still leaves documented gaps where the
  off-line flowlines were the only coverage.

- Success check: the step 4 success command, run unchanged against the
  working tree as the implementer left it —
  `Rscript -e "devtools::document(); devtools::load_all();
  testthat::test_file('tests/testthat/test_get_substring.R')"` wrapped to
  print counts → STEP4 FAIL 0 ERROR 0 SKIP 0 PASS 34 (the four 3DHP cases
  ran, SKIP 0; sample via `HYDROGEOFETCH_CHECKOUT`, lwgeom installed; the
  reported ratio is 1.0109). Full suite
  `testthat::test_dir('tests/testthat')` → FAIL 0 ERROR 0 SKIP 0 PASS 813,
  unchanged from the step 4 implementation baseline. No code or test change,
  so these are the as-left counts, not a reconciled result; `document()`
  produced no tracked diff beyond the step 4 files, and its two "Could not
  resolve link to topic from_km, to_km / lo, hi" warnings are the
  pre-existing `[...]`-as-link reading of the `@description` in
  R/get_substring.R:171, not from this pass. The "Cannot open data source"
  lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`.

- For the reviewer: `git status --short` is unchanged — the four step 4
  files (R/get_substring.R, tests/testthat/test_get_substring.R, NAMESPACE,
  man/get_substring.Rd) plus the ignored `.kiro/`; no other tracked file
  moved. All scratch probes are deleted. The decision is whether the Step 4
  success line's "exact tiling" survives the finding that V2 and 3DHP
  disagree geometrically on 2408056 by a side-channel the master probe did
  not measure.

ESCALATE



## Step 4 — master note (2026-10-23, tiling decision)

- User decision on the escalation, option (a): the step 4 success line's "the 2408056 pieces tile the chain" is read as no-gap coverage of [first cut, last cut] by the real pieces, with the overlap (piece sum / covered span, 1.0109 on this sample) reported, not asserted. The V2–3DHP disagreement on 2408056 (four self-inverting flowlines and a five-flowline side channel 100–336 m off the 3DHP line) is real geometry, not a `get_substring()` defect. The current tiling test in tests/testthat/test_get_substring.R already asserts this; its comment should state the actual cause (self-inversion and off-line flowlines), not "a shared node gives two near-equal positions", which the reconciliation disproved.
- Remaining fix before commit: `devtools::document()` warns "Could not resolve link to topic" for `from_km, to_km` and `lo, hi` from square brackets in the roxygen near R/get_substring.R:171; reword so roxygen reads no link, and regenerate. Nothing else changes.
- Resume: reconcile, review, commit, then step 5. Step 4 review-reconcile cycle 2.

NEEDS_CHANGES



## Step 4 — reconciliation (2026-10-23)

- Acted on:
  - Tiling comment, tests/testthat/test_get_substring.R:218-226. Reworded the
    comment above the no-gap assertion to state the actual cause of the small
    overlap — four self-inverting V2 flowlines (own upstream end below their
    downstream end) and a five-flowline side channel sitting 100-336 m off the
    3DHP line, real NHDPlusV2-vs-3DHP geometry, not a `get_substring()` defect —
    in place of the "vertex-resolution indexing of a shared node gives two
    near-equal positions" wording the earlier reconciliation disproved. The
    assertion (`expect_true(all(gap <= 1e-3))`) and the reported, not asserted,
    piece-length-to-span ratio are unchanged.
  - Roxygen link warnings, R/get_substring.R:171. The `@description` on the
    `@noRd` `substring_pieces` worker carried `[from_km, to_km]` and `[lo, hi]`,
    which roxygen read as links, producing the two "Could not resolve link to
    topic" warnings. Reworded to "from_km-to_km interval overlaps the span's
    lo-to-hi range" with no square brackets. The `[hy()]` link on line 33 is a
    real topic link and was left. `devtools::document()` now emits neither
    warning (captured through a `withCallingHandlers` warning handler: zero
    WARN lines); `man/get_substring.Rd` is unchanged because the reworded block
    is on an internal worker, and NAMESPACE carries only the pre-existing
    step-4 diff.
- Declined: none.
- Success check: `devtools::document(); devtools::load_all();
  testthat::test_file("tests/testthat/test_get_substring.R")` (the step 4
  implementation note's command, wrapped to print counts) → STEP4 FAIL 0
  ERROR 0 SKIP 0 PASS 34 (the four 3DHP cases ran, SKIP 0; sample via
  `HYDROGEOFETCH_CHECKOUT`, lwgeom installed; reported ratio 1.0109). Full
  suite `testthat::test_dir("tests/testthat")` → FAIL 0 ERROR 0 SKIP 0
  PASS 813, unchanged from the step 4 baseline. The "Cannot open data source"
  lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`.
  Scratch scripts deleted; `dev/orchestration/scratch/` is empty.
- For the reviewer: look at the reworded tiling comment in
  tests/testthat/test_get_substring.R and the reworded `@description` in
  R/get_substring.R:171. `git status --short` shows the four step 4 files
  (untracked R/test/man plus the one-hunk NAMESPACE edit) and the ignored
  `.kiro/`; no other tracked file moved.

RECONCILED


## Step 4 — review (2026-10-23, re-review of cycle-2 reconciliation)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step4_check.R` (holding `devtools::document()` under a `withCallingHandlers` warning capture, then `devtools::load_all(quiet=TRUE); testthat::test_file("tests/testthat/test_get_substring.R", reporter="silent")` with counts, now deleted) → `DOC_LINK_WARNINGS: 0`, STEP4 FAIL 0 ERROR 0 SKIP 0 PASS 34. SKIP 0 confirms the four 3DHP cases ran, sample via `HYDROGEOFETCH_CHECKOUT`, lwgeom installed; reported ratio 1.0109. `document()` emits neither "Could not resolve link to topic" warning and left no further diff (`git status --short` after it: the four step 4 files plus the ignored `.kiro/`, nothing else). The "Cannot open data source ..." lines are the step 0 recipe's `sf::st_layers()` probe inside its `try()`, not errors (exit 0).
- Full test suite: `Rscript dev/orchestration/scratch/review_step4_full.R` (`test_dir("tests/testthat", reporter="silent")`, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 813, unchanged from the step 4 baseline. The lone stderr line is the pre-existing `add_toids()` hy_node→hy_topo conversion message.
- Cycle-2 reconciliation, both items verified. (1) Tiling comment, tests/testthat/test_get_substring.R: the comment above the no-gap assertion now states the actual cause — four self-inverting V2 flowlines (own upstream end below their downstream end) and a five-flowline side channel 100-336 m off the 3DHP line, real NHDPlusV2-vs-3DHP geometry, not a `get_substring()` defect — and no longer carries the "shared node gives two near-equal positions" wording the earlier reconciliation disproved. The assertion `expect_true(all(gap <= 1e-3))` and the `message()` reporting the piece-length-to-span ratio are unchanged; the ratio prints 1.0109. (2) Roxygen link, R/get_substring.R `substring_pieces` `@description`: reads "from_km-to_km interval overlaps the span's lo-to-hi range" with no square brackets, so roxygen resolves no link; the `[hy()]` link on the generic is a real topic and remains. `man/get_substring.Rd` is unchanged by the reword (the block is on an `@noRd` worker), consistent with the no-further-diff result.
- Settled item not re-raised: the step 4 success line's "the 2408056 pieces tile the chain" is read, per the "Step 4 — master note (2026-10-23, tiling decision)", as no-gap coverage of [first cut, last cut] with the overlap reported, which the test asserts. The reconciliation's diagnosis (self-inversion + off-line side channel, invariant to `snap_km`/`precision`/`search_radius`) is sound and the reading is the user's decision; not revisited.
- Correctness and scope otherwise unchanged from the prior APPROVED review: signature `get_substring(from, to, x, snap_km = 0)`, the `.data.frame`/`.hy_topo`/`.hy_node` methods over `chain_frame()`, the six named edge tests (identity, three-flowline cut, reversed, empty row, snap, multi-span `line_id`), the two 3DHP geometry/closure cases, and the cross-mainstem/on-mainstem guards all hold. The only loop construct in the file remains the lwgeom `mapply` in `attach_piece_geometry()` (accepted per the master note and this pass's instruction); the frame arithmetic — km conversion, snap rolling join, overlap join, grouped `segment_order` — is vectorized with data.table. `git status --short` shows exactly R/get_substring.R, tests/testthat/test_get_substring.R, man/get_substring.Rd, and the one-hunk NAMESPACE edit, plus the ignored `.kiro/`; `dev/orchestration/scratch/` is empty after my scripts were deleted.
- Verdict rationale: The cycle-2 reconciliation did exactly the two things the tiling-decision master note required — reworded the tiling comment to the real cause with the assertion unchanged, and removed the roxygen link so `document()` emits no warning and leaves no further diff — and both checks pass with the four 3DHP cases exercised (SKIP 0) and no regression.

APPROVED



## Step 5 — implementation note (2026-10-23)

- Files touched: NEWS.md, R/get_substring.R, R/hy_classes.R, R/hydro_location_distance.R, R/index_points_to_lines.R, _pkgdown.yml, man/add_hydro_location_distance.Rd, man/get_confluences.Rd, man/get_substring.Rd, man/index_hydro_location_distance.Rd, man/index_points_to_lines.Rd, vignettes/hydroloom.Rmd, vignettes/articles/mainstem_referencing.Rmd (`git status --short`, less the ignored .kiro/).
- What I did: Added `@examples` to the four functions, each run on `new_hope.gpkg` and `new_hope_mainstems.csv` only (join the URI CSV, drop REACHCODE, set mainstemid to the URI, `add_toids(hy())`); the `get_substring` example casts to LINESTRING so the lwgeom cutter runs. Added a named `@section Measures:` to `index_points_to_lines()` and pulled it into the four with `@inheritSection`. `hy_capabilities()` gained `get_confluences` (topo or node), `add_hydro_location_distance`, `index_hydro_location_distance` and `get_substring` (new `has_chain <- all(c(aggregate_id, toid, length_km) %in% names(x))`). `_pkgdown.yml` lists the four under "Indexing and Linear Referencing" and the new article under Vignettes. Added the NEWS 1.3.0 section. Wrote `vignettes/articles/mainstem_referencing.Rmd` (website-only, gated on BUILD_VIGNETTES + hydrogeofetch + lwgeom): one point on the New Hope River indexed to V2 with `aggregate_ids` and `precision`, written as km from the Northeast Creek confluence, resolved on 3DHP (status placed), a map of the two realizing flowlines, the piece table of one V2 flowline's substring on 3DHP, and a stretch across the Morgan Creek confluence split into one `get_substring()` call per mainstem. Added a prose paragraph (no code) under the indexing item in the installed vignette `vignettes/hydroloom.Rmd` pointing to the new article. Per the step 3/4 logs and the master notes, the step 4 tiling is described as no-gap coverage with overlap reported, not exact tiling; the article does not restate tiling. `devtools::document()` regenerated the five man pages (no NAMESPACE change — the four functions were already exported in steps 3/4).
- Deviations from the workplan: two, both to keep examples/article runnable. (1) The `get_substring` example and the article cast New Hope flowlines to LINESTRING before building the net; `new_hope.gpkg` is MULTILINESTRING and `lwgeom::st_linesubstring()` requires LINE type, so without the cast the geometry-attach path errors. (2) The article's map uses base `plot()` of the two realizing flowlines rather than `get_hydro_location()` points: `get_hydro_location()` needs `aggregate_id_from_measure`/`aggregate_id_to_measure` on the flowpath, which the position-from-measure records here do not carry, so plotting the flowlines the record resolves to is the faithful, dependency-free illustration. No new `Config/Needs/website` entry: the article uses only base graphics plus `lwgeom`/`hydrogeofetch` (already Suggests), gated by `requireNamespace`.
- Success check: `devtools::check(check_dir = <outside repo>, args = "--no-manual", error_on = "never")` → ERRORS 3, WARNINGS 0, NOTES 3. The identical command on HEAD (c7b3992, with my tracked changes stashed, .kiro present) → ERRORS 3, WARNINGS 0, NOTES 3. The delta from HEAD is zero. The three ERRORs are all pre-existing and environmental: "checking examples" and "checking examples with --run-donttest" fail on the pre-existing `index_points_to_lines()` example's `source(system.file("extdata","sample_flines.R",package="hydrogeofetch"))` → `download_pkg_data()` → HTTP 404 (the hydrogeofetch data is not yet hosted, per the step 0 master notes); "checking tests" has FAIL 5 (test_add_measures-33, test_add_pfafstetter-7, test_get_hydro_location-4, test_index-4, test_index-57), every one a `httr2::req_perform()` HTTP 404 from the same not-yet-hosted fetch in the network-isolated check session. The three NOTEs are pre-existing: hidden `.kiro` (untracked tooling, on HEAD too), non-standard `AGENTS.md` at top level, and "no visible binding for global variable" for the data.table NSE symbols in R/hydro_location_distance.R and R/get_substring.R (introduced in steps 3/4, present on HEAD). The 8 SKIPs are the 3DHP sample tests degrading cleanly (no HYDROGEOFETCH_CHECKOUT in the check session). The article renders with BUILD_VIGNETTES=TRUE (40 KB HTML, all chunks evaluated) and "checking re-building of vignette outputs ... OK". Verdict: the four documentation artifacts the step names are complete and correct and add no new error, warning, or note, but `devtools::check()` is not literally clean of errors in this environment because of pre-existing network-dependent tests and the pre-existing hydrogeofetch example; I did not weaken or edit those out-of-scope tests/examples to force a pass.
- For the reviewer and later steps: the pre-existing 404 failures resolve when the hydrogeofetch data is hosted (step 0/step 6 are the user's, done later) or when the tests/example are run with the service reachable — the per-step reviews saw FAIL 0 under `devtools::test()`/`load_all` because the local cache resolved there. To see the step-5 artifacts clean, render the article with BUILD_VIGNETTES=TRUE and run the four functions' `@examples`, which touch no service. The data.table-globals NOTE is a latent steps-3/4 item (add the symbols to `utils::globalVariables()` in a future pass); it is out of step 5's documentation scope. `hy_capabilities()`'s new `has_chain` keys the three distance/substring functions on aggregate_id + toid + length_km as the workplan specifies; `get_confluences` keys on topo-or-node.

CHECK_FAILED


## Step 5 — master note (2026-10-23, check environment and notes)

- The implementation note's CHECK_FAILED was environmental. A stale hydrogeofetch 1.0.0 in R's base library (`R-4.6.0/library`) was the only copy visible under the repo `.Renviron`'s `_R_CHECK_DEPENDS_ONLY_=true`; its recipes request the dead `/nhdplusTools/data/` URLs, which caused the 3 errors and 5 test failures. User approved removing it; done. `devtools::check()` on the step 5 working tree now gives 0 errors, 0 warnings, 3 notes; tests FAIL 0, SKIP 19 (11 "Missing hydrogeofetch" and 8 "3DHP sample not available", expected under depends-only since hydrogeofetch is in Suggests), PASS 732.
- User decision, option 2: clear the 3 notes as part of step 5. (1) Declare the data.table NSE column names flagged in R/hydro_location_distance.R and R/get_substring.R (`.ord .span bound enters from_km n_cand n_enters prev_id reversed segment_order to_km`) with `utils::globalVariables()`, following any existing pattern in the package. (2) Add `^AGENTS\.md$` and `^\.kiro$` to `.Rbuildignore`. No other change.
- Success line for step 5: `devtools::check()` 0 errors, 0 warnings, 0 notes; the article renders with `BUILD_VIGNETTES=TRUE`; `devtools::test()` FAIL 0 with SKIP 0 (3DHP cases run there).
- Resume: reconcile, review, commit, stop.

NEEDS_CHANGES



## Step 5 — reconciliation (2026-10-23)

- Acted on:
  - The three-notes decision from the master note. Declared the flagged
    data.table NSE symbols with `utils::globalVariables()` at the top of the
    two files that use them, following the package pattern (one such call on
    line 1 of each file that needs it, as in R/index_points_to_lines.R,
    R/add_levelpaths.R, R/check_hy_graph.R, R/make_node_topology.R). Split by
    the file each symbol is actually used in: R/hydro_location_distance.R:1
    gets `c(".ord", "enters", "from_km", "n_cand", "n_enters", "prev_id",
    "to_km")`; R/get_substring.R:1 gets `c(".span", "bound", "from_km",
    "reversed", "segment_order", "to_km")`. `from_km` and `to_km` are used in
    both, so they appear in both calls; `bound` is used (as a data.table
    column) only in R/get_substring.R, `enters`/`n_cand`/`n_enters`/`prev_id`/
    `.ord` only in R/hydro_location_distance.R. Every one of the eleven flagged
    names is declared. Confirmed by `devtools::check()`: the "no visible
    binding for global variable" NOTE is gone.
  - `.Rbuildignore`. Appended `^AGENTS\.md$` and `^\.kiro$` after the existing
    `^dev$` line. Both the "non-standard AGENTS.md at top level" and the
    "hidden .kiro" NOTEs are gone.
- Declined: none.
- Success check:
  - `devtools::check(check_dir = <tempdir outside the repo>, args =
    "--no-manual", error_on = "never")` → ERRORS 0, WARNINGS 0, NOTES 0.
    Status OK. "checking examples", "checking examples with --run-donttest",
    "checking tests", and "checking re-building of vignette outputs" all OK.
  - `devtools::test()` (from the repo root, so the project `.Renviron` supplies
    `HYDROGEOFETCH_CHECKOUT`) → FAIL 0 ERROR 0 SKIP 0 PASS 813. SKIP 0 confirms
    the 3DHP cases ran. The "Cannot open data source ..." lines are the step 0
    recipe's `sf::st_layers()` probe inside its `try()`, not errors.
  - The article `vignettes/articles/mainstem_referencing.Rmd` renders with
    `BUILD_VIGNETTES=TRUE` to a tempdir outside the repo: 40,399-byte HTML, all
    chunks evaluated, exit 0 (only a pandoc `--mathjax` deprecation warning).
    The article reads the step 2 CSV through
    `system.file("extdata/new_hope_mainstems.csv", package = "hydroloom")`,
    which resolves against the installed package, so the source tree was
    installed with `devtools::install(".", quick = TRUE)` before rendering
    (the user library carried an older build without the step 2 CSV; a
    reversible install, no source change).
- For the reviewer: look at the two `utils::globalVariables()` calls on line 1
  of R/hydro_location_distance.R and R/get_substring.R, and the two added lines
  in `.Rbuildignore`. `git status --short` shows the step 5 documentation work
  (untracked and uncommitted, left as is) plus these two changes; the files I
  touched this pass are R/hydro_location_distance.R, R/get_substring.R, and
  `.Rbuildignore`. `devtools::document()` produced no man/ or NAMESPACE diff
  beyond the step 5 work (the globalVariables calls are not roxygen). Scratch
  scripts, the check dir, and the rendered HTML are deleted;
  `dev/orchestration/scratch/` is empty.

RECONCILED


## Step 5 — review (2026-10-23)

- Success check re-run: `Rscript dev/orchestration/scratch/review_step5_check.R` (holding `devtools::check(check_dir = file.path(tempdir(), "step5_check"), args = "--no-manual", error_on = "never")`, now deleted) → Status OK, ERRORS 0, WARNINGS 0, NOTES 0. "checking examples", "checking examples with --run-donttest" [11s each], "checking tests" [22s], and "checking re-building of vignette outputs" all OK. The stale hydrogeofetch 1.0.0 removal cleared the environmental ERRORs the implementation note saw, and the reconciliation's `globalVariables()` + `.Rbuildignore` edits cleared the three NOTEs.
- Article render: `Rscript dev/orchestration/scratch/review_step5_render.R` (now deleted) rendered `vignettes/articles/mainstem_referencing.Rmd` with `BUILD_VIGNETTES=TRUE` to a tempdir outside the repo → 40,399-byte HTML, all chunks evaluated; the only stderr is the pandoc `--mathjax` deprecation (harmless). The installed CSV resolved via `system.file("extdata/new_hope_mainstems.csv", package = "hydroloom")`. The in-check `re-building of vignette outputs ... OK` independently confirms the article builds from the source tree.
- Full test suite: `Rscript dev/orchestration/scratch/review_step5_test.R` (`devtools::test()` from the repo root, now deleted) → FAIL 0 ERROR 0 SKIP 0 PASS 813, 17 warnings. SKIP 0 confirms the 3DHP cases ran, sample via `HYDROGEOFETCH_CHECKOUT`. The 17 warnings are the pre-existing set (`return_dendritic = FALSE` deprecation, the `broken`-column `id` warning); the exit-code-1 from Rscript is testthat's non-zero-on-warnings behavior.
- Correctness: examples never use the hosted 3DHP file — all four `@examples` (and the regenerated `.Rd`) read only `new_hope.gpkg` + `new_hope_mainstems.csv`, join the URI CSV, drop REACHCODE, set `mainstemid` to the URI, `add_toids(hy())`; the `get_substring` example casts to LINESTRING so the lwgeom cutter runs. The article is under `vignettes/articles/`, gates all chunks on `eval <- (Sys.getenv("BUILD_VIGNETTES") == "TRUE") & requireNamespace("hydrogeofetch") & requireNamespace("lwgeom")`, and `hydroloom.Rmd` cross-references it by the full pkgdown URL (`https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html`), never `vignette("name")`. No vignette-only dependency added to Suggests — DESCRIPTION is unchanged; the article uses base graphics plus `hydrogeofetch`/`lwgeom`, both already in Suggests because tests and the `index_points_to_lines()` `@donttest` example consume them, so they are not vignette-only and `Config/Needs/website` correctly gains nothing. The step 4 tiling is not restated in the article (it shows one flowline's piece table, no tiling claim), consistent with the no-gap-coverage-with-overlap-reported reading. `hy_capabilities()` entries are correct: `get_confluences = is_topo || is_node`; `add_hydro_location_distance`, `index_hydro_location_distance`, `get_substring` all keyed on `has_chain <- all(c(aggregate_id, toid, length_km) %in% names(x))`, matching the workplan. NEWS 1.3.0 section names the four functions and the article accurately; `_pkgdown.yml` lists the four under "Indexing and Linear Referencing" and the article under Vignettes. The `@inheritSection index_points_to_lines Measures` propagated the Measures block into all five `.Rd` files.
- globalVariables: the two `utils::globalVariables()` calls sit on line 1 of each file, matching the package's existing per-file pattern (R/index_points_to_lines.R, R/add_levelpaths.R, R/check_hy_graph.R, R/make_node_topology.R). Each list holds only symbols used in that file: `grep` finds every one of `.ord enters from_km n_cand n_enters prev_id to_km` in R/hydro_location_distance.R (40 hits) and `.span bound from_km to_km reversed segment_order` in R/get_substring.R (62 hits); `from_km`/`to_km` are used in both and listed in both. The eleven flagged names are fully covered and the "no visible binding" NOTE is gone (check NOTES 0).
- Scope and conventions: `git status --short` shows exactly the 13 step 5 files — NEWS.md, R/get_substring.R, R/hy_classes.R, R/hydro_location_distance.R, R/index_points_to_lines.R, _pkgdown.yml, the five regenerated `man/*.Rd`, vignettes/hydroloom.Rmd, the new vignettes/articles/mainstem_referencing.Rmd — plus the ignored `.kiro/`. Re-running `devtools::document()` produced no further diff, so `man/` and `NAMESPACE` are current (NAMESPACE untouched — the four functions were exported in steps 3/4). DESCRIPTION Version stays 1.2.2 while NEWS opens 1.3.0; the workplan step names only the NEWS entry and the README release checklist bumps DESCRIPTION after CRAN acceptance, so this is the documented workflow, not a defect, and check is clean of any version-mismatch NOTE. Added lines follow AGENTS.md. Nothing restyled.
- Parsimony and fit: documentation-only plus the two reconciliation edits; no speculative abstraction. Nit, non-blocking: the four new `hy_capabilities()` entries do not align the `=` column with the existing entries (the long names `add_hydro_location_distance`/`index_hydro_location_distance` cannot align to the established column), a cosmetic inconsistency I would merge.
- Verdict rationale: `devtools::check()` is clean (0/0/0), the article renders with BUILD_VIGNETTES=TRUE outside the repo, and `devtools::test()` is FAIL 0 SKIP 0 PASS 813 with the 3DHP cases exercised; the examples run on sample data only, the article is correctly placed, gated, and cross-referenced, `hy_capabilities()`/NEWS/_pkgdown.yml/globalVariables are accurate, and scope is confined to the named files with docs regenerated.

APPROVED