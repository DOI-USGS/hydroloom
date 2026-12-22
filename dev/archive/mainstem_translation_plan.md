# Translating points and lines between representations of a mainstem

Oct 22, 2026 · draft

## Purpose

This note proposes a change to one hydroloom function, a new hydroloom function for lines, a second form of hydroloom measure with two functions that convert to and from it, and a hydrogeofetch fetcher. Together they find, on one hydrography, the equivalent of a point or a stretch known on another, when all we know is that both lie along the same mainstem. basin_boundaries, mainstems and nldi-db-etl each solved part of this for particular datasets, and `_nldi/confluence-referenced-positions-along-mainstems.md` proposes a record of such a position that holds on any of them. The proposal moves the dataset-independent algorithm and that record into hydroloom, where they run on networks held in memory, and leaves in hydrogeofetch the knowledge of how each dataset realizes a mainstem.

## What exists

| Project, code | Translates | Placement on the target | Output |
| --- | --- | --- | --- |
| mainstems, `make_mainstem_cross_reference()` in `R/10_build_mainstems_table.R` | start and end node of every flowline of one representation of a mainstem | nearest vertex on the other representation's flowlines of that mainstem, within 3 km; a start node prefers a flowline top, and an end node a flowline bottom, within 100 m times a drainage-area size class | Mainstems v3 node crosswalks such as `nhdplushr_to_nhdpv2.gpkg`: node, target id, 0–100 measure, offset |
| basin_boundaries, `place_ref_hr_points()` in `R/basins.R` | gages and HUC12 pour points, each a V2 COMID and measure | in turn: arithmetic on the node crosswalk, the nearest HR catchment on the point's mainstem, the HR catchment the COMID's outlet fell in (pour points start with the second) | one HR flowline per point |
| nldi-db-etl, `sql/hydrofabric_segment.sql` | V2 COMIDs the reference fabric dropped: 197,051 to pieces, 62,735 null | each end node on the nearest non-V2 fabric flowline carrying the COMID's mainstem, within 0.01°, moved to the flowline end within 50 m; a `toid` walk between the two that stays on the mainstem; a registry head or outlet with that end unplaced closes on the fabric mainstem's end | ordered pieces: fabric id, 0–100 from and to measures |

Four results from that work shape the proposal.

Placement restricted to flowlines carrying the location's own mainstem stayed off the wrong river at confluences, where the other routes crossed. Run first for pour points in basin_boundaries, the node crosswalk put 41% of domain 09's on a different flowline from the v1 HR build, some on the receiving river (HUC12 090100030604 drained 22,754 km² against 324), and the mainstem snap, which agreed with v1 far better, now runs first. In nldi-db-etl's S6, the catchment at a COMID's outlet node, the rule behind `hr_replaced_comids.csv`, lay across the confluence for 93,082 COMIDs, on the flowline below or on a tributary entering it. The segment walk cannot do that, since every piece carries the COMID's mainstem (S3).

A measure means something only on the line it was taken on, and basin_boundaries lessons 6, 27 and 29 each record a defect that came from reading one against the wrong line. A gage on a COMID should land inside that COMID's translation, and the D6 conversion in `_nldi/nldi-api-migration-contract.md` arranges that by laying the measure along the COMID's pieces by length.

The segment build places each node once per mainstem, so consecutive COMIDs share a cut, and S5 found none overlapping the COMID it flows into. Its 50 m snap moved 145,153 of 271,039 placed nodes to a flowline end (S8). Without it, a node that lands a few meters inside a flowline leaves a sliver piece.

Closing a line that has only one end placed has been kept only at mainstem ends. basin_boundaries guessed the missing node at the COMID's own end, was wrong for more than half of 48, and reverted (lesson 29). nldi-db-etl closes such a line only when it is its mainstem's registry head or outlet, and closes it on the fabric's head or outlet: 3,284 heads and 545 outlets, 450 of the outlets ending at the confluence with the registry's downstream mainstem. The 739 one-node COMIDs inside a mainstem stay null.

## The common operation

Each hydrography realizes a mainstem as a chain of flowlines that carry its identifier, connected head to outlet by `toid`. A location on the mainstem in one network has an equivalent on the chain in another, and translation never leaves the chain. A location with coordinates goes to the nearest point on the chain. An end of the mainstem that does not place goes to the same end of the target chain: the outlet is the confluence with the receiving mainstem, the referent of `_nldi/confluence-referenced-positions-along-mainstems.md`, and the head is wherever the target puts it. A stretch is its two end positions and the walk down the target chain between them, and a point with a position on a source line goes through that line's translation. In HY_Features terms, a translated point is an indirect position on a target flowline measured from its outflow, and a translated stretch is the ISO 19148 linear event the convention reaches for in its stretch case.

The use cases met so far map onto four functions:

| Use case | Example | Function |
| --- | --- | --- |
| point with coordinates and a mainstem | geoconnex dam with `mainstem_uri`, HUC12 pour point | 1 |
| point with an id and measure on the source | gage at a reachcode measure on a V2 COMID | 2 on its flowline, then `rescale_measures()`, or 3 on the source and 4 on the target |
| position recorded once for every representation | gage, dam or protected stretch tied to reference mainstems | 3, on the representation it was indexed on |
| source flowline | V2 COMID absent from the fabric | 2 |
| stretch between two coordinates on one mainstem | protected reach | 2, as a two-vertex line |
| target position back to the source | `/comid/position` in the HR domain (contract D2) | 2's pieces read in reverse |
| stretch stated as confluence-referenced positions | the convention's linear event | 4 at the ends of each piece, then 2 between them |

## hydroloom

### 1. A mainstem constraint on `index_points_to_lines()`

Add `aggregate_ids`, a vector parallel to `points`, beside the existing `ids`. When it is given, each point matches only flowlines of `x` whose `aggregate_id` equals its own. The search should run over each mainstem's vertices on their own, as `snap_to_mainstem_hr()` does with catchments. The `ids` route filters `x` to every flowline in `ids` and searches their vertices together, keeping at most the 1,000 nearest per point; done that way for mainstems, a receiving river's vertices could crowd out a tributary's near their confluence.

The function should also return `id_measure`, the 0–100 position along the matched flowline with 0 at its outflow, on every call. Today a measure comes back only as `aggregate_id_measure`, and only when `x` carries from and to measures; `make_mainstem_cross_reference()` gets one by setting `aggregate_id` to `id` with measures of 0 and 100. When `x` does carry mainstem measures from `add_measures()`, the same call returns a measure along the mainstem, the local counterpart of the `m` that HydroAdd3D returns through `get_3dhp_index()`.

### 2. New: `index_lines_to_lines()` (working name)

```r
index_lines_to_lines(x, lines, heads = NULL, outlets = NULL,
  search_radius = NULL, snap = NULL)
```

`x` is the target network: `id`, a dendritic `toid`, `aggregate_id` holding the mainstem, `total_da_sqkm` for step 3, and linestrings digitized in flow direction. `lines` holds the source features, each with `id`, `aggregate_id` and a linestring in flow direction. `heads` and `outlets` list the `lines$id` values that are the head and the outlet of their mainstem in the source. The steps are those of the SQL:

1. Take each line's top and bottom node with `get_node()` and place each once per mainstem with function 1, within `search_radius`. The measure needs sub-vertex precision; `geos::geos_project_normalized()` does what `ST_LineLocatePoint()` does in the SQL.
2. Move a placement within `snap` of its flowline's end to that end.
3. If only the bottom node of a line in `heads` placed, its top is the top of the uppermost flowline of the mainstem above the bottom placement, taking the larger `total_da_sqkm` where two on the mainstem join. If only the top node of a line in `outlets` placed, its bottom is the bottom of the lowest flowline below the top placement.
4. Walk `toid` from the top placement to the bottom one, and stop if the walk leaves the mainstem.
5. The top piece runs from 0 up to the top measure, the bottom piece from the bottom measure up to 100, and the flowlines between are whole. Zero-length pieces are dropped.

The result has a row per piece: `line_id`, `segment_order` (1 at the bottom), `id`, `id_from_measure`, `id_to_measure`, a `status`, and two columns the SQL lacks, `line_from_measure` and `line_to_measure`, the share of the source line each piece covers by cumulative piece length from the bottom. A line with no pieces gets one row with a null `id`. The status values follow S7's reasons: `pieces`, `pieces_to_head`, `pieces_to_outlet`, `no_mainstem`, `mainstem_not_in_x`, `not_placed`, `top_not_placed`, `bottom_not_placed`, `walk_failed` and `zero_length`.

The `line_*_measure` columns make the table a crosswalk that runs both ways. A gage's reachcode measure first becomes a COMID measure with `rescale_measures()` on the COMID's `frommeas` and `tomeas`, as basin_boundaries' `comid_measure()` does. That measure m lies in the piece whose line range covers it, and `rescale_measures(m, line_from_measure, line_to_measure)` gives its share of that piece between `id_from_measure` and `id_to_measure`, which is the D6 conversion. Read the other way, the table answers D2. A piece's geometry is `lwgeom::st_linesubstring()` from `1 - id_to_measure / 100` to `1 - id_from_measure / 100`, the cut the `hydrofabric.comid` view makes; geos and lwgeom are already in Suggests.

The function reads only the two end nodes of a source line, so a stretch between two coordinates on one mainstem goes in as a two-vertex line.

nldi-db-etl keeps its SQL for the national build. The R function becomes the reference that SQL is checked against, and what per-study work and hydrogeofetch call.

### 3 and 4. Signed distances from a confluence

The positions above are all stated against one network's flowlines. A gage, a dam or a protected stretch that should hold on every representation needs a record that refers only to mainstems, and the confluence doc proposes one: a distance along mainstem z from its confluence with mainstem y. Carrying that record in hydroloom means relaxing what hydroloom takes a measure to be. Every hydroloom linear reference is interpolative today (`hnd` defines `id_measure` and `aggregate_id_measure` that way), a percent of the feature's length from its outlet, 0 to 100, so it needs the whole feature, and `add_measures()` documents that its measures are wrong for a truncated aggregate. The relaxed convention adds an absolute measure: a signed distance in km from a confluence along a line, either a flowline (`id`) or an aggregate (`aggregate_id`), negative in the direction the line is digitized and positive against it. hydroloom's lines are digitized in flow direction, so positive is upstream, the direction in which hydroloom's measures and `pathlength_km` already increase. HY_Features gives a distance from a located referent these two forms, `absolute` and `interpolative` in HY_DistanceFromReferent (14-111r6, Table 15), and today's measure is the interpolative one with its referent fixed at the outlet. The existing names and functions keep their meaning.

The confluence is recorded as the other aggregate's id, which with the line's aggregate gives the doc's referent pair. The doc's example gage, 450 m downstream of the confluence with 2002 along 1001, becomes `aggregate_id` 1001, `referent_id` 2002 and −0.45 km, with `bracket_id` 3003 at 2.31 km. The definition needs nothing about the line's ends, so a flowline and an aggregate take it the same way, and along any line that holds both the confluence and the position the distance is the same number. The sign records which side of the confluence a position is on. In the 0–100 form a point on a confluence node reads as 100 on the reach below or 0 on either arm above it. basin_boundaries found 34% of its WBD pour points at `REACH_meas` 100 on the reach below, and reindexed 13,202 whose two arms lie in different HUC12s (lesson 20). A position recorded a meter upstream of the confluence, along the arm's mainstem, has one reading on every representation that carries both mainstems. A distance of 0 has no sign. The doc keeps a direction there only so that every position has the same shape, and a producer that means one side writes a small distance instead.

| Name | Definition |
| --- | --- |
| `referent_id` | `aggregate_id` of the other aggregate at the confluence a distance is measured from |
| `referent_distance_km` | signed distance from that confluence along the line, negative in the direction the line is digitized, positive against it |
| `bracket_id`, `bracket_distance_km` | the other confluence bounding the interval and the signed distance from it, which with the referent's distance give the interval's length on the network it was measured on |

The doc's `direction` and `distance_m` become one signed number, in km to match `length_km`. Its `measured_on` stays with the caller, since hydroloom does not know what release `x` came from.

```r
add_confluence_positions(indexes, x)
index_confluence_positions(positions, x)
```

Function 3, `add_confluence_positions()` (working name), takes rows with `id` and `id_measure` on `x` and adds the four columns, choosing the nearest confluence in either direction as the doc does. `x` needs `id`, a dendritic `toid`, `aggregate_id` and `length_km`. The function reads no geometry and takes the digitized direction from `toid`, which agrees with the geometry once `fix_flowdir()` has run. A confluence shows in `x` only where a `toid` crosses from one non-NA `aggregate_id` to another, so `x` must also hold the bottom flowline of each aggregate that joins one in question and the flowline each flows into. With mainstem URIs in `aggregate_id`, that is the doc's restriction of referents to junctions of two identified mainstems. Above the uppermost confluence the distance runs up from it with no bracket, since the doc excludes headwater sources. An aggregate whose chain breaks, as 1,565 HR `toid` edges did in nldi-db-etl's H6, gets `walk_failed` rather than a referent at the break. The function reads only the chain between a position and its bracketing confluences, so a partial network gives the same record as a whole one, and the fabric's mainstem heads, a median 1.7 km from V2's in the segment build, do not enter it.

Function 4, `index_confluence_positions()` (working name), goes the other way. It finds the confluence of `referent_id` with `aggregate_id` in `x`, walks the distance up or down the chain, and returns `id` and `id_measure`, plus `aggregate_id_measure` where `x` carries from and to measures, which is what `get_hydro_location()` reads. When the record carries a bracket and `x` holds both confluences, the distance is scaled by the ratio of the interval's length in `x` to its length in the record. Without a bracket the distance is used as is and stops at the end of `x`'s chain. Each row gets a status: `placed`, `rescaled`, `referent_not_in_x`, `past_end` or `walk_failed`. A row stated along a flowline of `x` rather than an aggregate takes its aggregate from that flowline.

A stretch in this form resolves through function 4 at the two ends of each piece, `get_hydro_location()` for their points, and function 2 on the two-vertex line between them. Its record comes from function 3 at the two ends of each mainstem's run of pieces. Function 2 can also take a node's placement from functions 3 and 4 where the node is itself a confluence of two identified mainstems, at distance 0 from its referent. The node then lands on the target's node for the same confluence rather than on the nearest flowline within `search_radius`, and the 50 m snap has nothing to move (decision 3).

### Left out of this step

Four things stay out: catchment-based placement, which `snap_to_mainstem_hr()` uses; drainage-area disambiguation, which `disambiguate_indexes()` already does; diverted paths, since functions 2 to 4 walk a dendritic `toid` as contract D4 and D5 keep navigation and basins, which also keeps diversion takeoffs and returns, one of the doc's open cases, out of the referents; and flowlines with no mainstem, 54,339 V2 COMIDs in S7.

The doc's other open case, a terminal referent ID for a mainstem that ends at a coast or a closed sink, stays open. Until one exists, a position on a terminal mainstem below its lowest confluence runs down from that confluence with no bracket, and a terminal mainstem with no identified tributary has no referent and keeps the 0–100 form.

### How we'll know it worked

Function 2, run on the V2 COMIDs the fabric dropped in one HR-covered HU4, against the fabric's non-V2 flowlines and with the registry's heads and outlets, returns the pieces of `hydrofabric.nhdpv2_segment` for every COMID in the same order, the same S7 counts, and measures that agree within a tolerance set in the test. Function 1 places the same nodes on the same flowlines as `stage.v2_place`. A fixture of a few mainstems from that HU4 keeps the SQL's output as the expected result.

Functions 3 and 4, run on V2 alone, return every position in the fixture to its own `id` and `id_measure`. Run from V2 onto the fabric, a position at distance 0 lands on the fabric's node for the same confluence, and a nonzero one on the same side of it. Function 4's flowline for each of the HU4's gages, set beside function 1's, shows where scaling within an interval and geometry disagree, which is a figure to report rather than a test.

## hydrogeofetch

### `get_mainstem_flowlines(mainstems, network)` (working name)

How each network realizes a mainstem is the dataset-specific part. This function returns, for each mainstem URI, its flowlines in `network` in the form the hydroloom functions take: `id`, `toid`, `aggregate_id` holding the URI, `total_da_sqkm`, and linestrings in flow direction, with the head and outlet marked.

| `network` | Mainstem to flowlines | Geometry and `toid` |
| --- | --- | --- |
| `nhdpv2` | ref_rivers v3.2 nhdpv2 lookup, `uri` to `comid` | `get_nhdplus(comid = )`; ENHD `tocomid` from `get_vaa(updated_network = TRUE)` |
| `nhdphr` | ref_rivers v3.2 nhdphr lookup, `uri` to `nhdplushr_id`, kept as character | `get_nhdphr(ids = , type = "networknhdflowline")`; `add_toids(return_dendritic = TRUE)` on its nodes, as basin_boundaries does (lesson 18); the service's fields are not checked |
| `3dhp` | native `mainstemid`: `get_3dhp(ids = uri, type = "flowline")` | `dnhydrosequence` joined to `hydrosequence` |
| reference fabric | native `reference_mainstem` | carries `toid`; hydrogeofetch has no reader for the release GeoPackages |

`aggregate_id` should hold the full URI for every network, so that `ref/mainstems` and `usgs/mainstems` ids sharing a number stay apart, as `check_mainstems()` already keeps them. `add_mainstems()` writes the integer to `mainstemid`, which hydroloom reads as `aggregate_id`, while 3DHP's `mainstemid` is the URI. V2's `reachcode` also maps to `aggregate_id`, so it has to be dropped or renamed. `read_mainstem_lookup()` filters only by dataset id and needs a filter by `uri`.

For V2 and HR, the registry's `head_*` and `outlet_*` columns in ref_rivers `mainstems.gpkg`, which nldi-db-etl loads as `hydrofabric.mainstem`, give the head and outlet. They are also what a wrapper passes to function 2 as `heads` and `outlets` when it translates only part of a mainstem. For 3DHP, whose `id3dhp` is not among the registry columns nldi-db-etl loads, the head and outlet are the ends of the fetched chain.

Functions 3 and 4 read no geometry, so for V2 everything they need, including the bottom flowline of each identified mainstem that joins a requested one and the flowline each requested one flows into, comes from the cached ENHD and lookup tables. For HR, the registry's `downstream_mainstem_id` and `outlet_nhdplushr_id` give the joining flowlines, whose `toid` comes from node topology with the requested chain, and the flowline below each mouth needs a small fetch on the receiving mainstem. For 3DHP, with no 3DHP ids in the registry, both come from a fetch around each confluence.

The function is the client-side counterpart of the mainstem API's `/flowlines?source=&release=` route (`_nldi/mainstem-api-design-draft.md`). Once that route serves a network, the function can call it instead of assembling the answer from lookups.

### Translation wrappers (optional)

`translate_flowlines(x, network)` and `translate_points(x, network)` would take features carrying a COMID or NHDPlusID, with the mainstem attached by `add_mainstems()`, or a mainstem column; fetch the target with `get_mainstem_flowlines()`; call the matching hydroloom function; and cut piece geometry for lines. Each is little more than that composition. What they add is a fixed order in which the mainstem comes from the source identifier and never from geometry.

Their documentation needs three dataset facts. 3DHP's `id3dhp` is not persistent, so a translation onto 3DHP holds only for the features it was made against. Function 3's output, mainstem URIs and signed distances, is what persists, and the wrapper should add `measured_on` with the network and its release date. `get_3dhp_index()` returns HydroAdd3D's `m`, a measure from the outlet of the whole 3DHP mainstem, which the doc argues does not hold across representations, so the wrapper converts it to function 3's form on the fetched chain. And for a long mainstem a wrapper would fetch only the flowlines near the source features, and that extent needs a buffer, because function 2's head and outlet rule reaches the target's mainstem end, which sat a median 1.5–1.7 km from V2's in the segment build (p90 3.2–3.5 km).

National-scale translation stays in pipelines. These wrappers serve a study area or a short list of mainstems through web services.

## Decisions

1. Extend `index_points_to_lines()` with `aggregate_ids` and an always-present `id_measure`, or add a separate point function and leave the existing output alone. The extension adds a column for current callers, among them hydrogeofetch's `update_mainstems()`, basin_boundaries and the mainstems pipeline.
2. How function 2 learns which source lines are mainstem heads and outlets: `heads` and `outlets` supplied by the caller, from the registry or the ends of a fetched chain, as proposed, or derived from `toid` when `lines` holds whole mainstems, which is wrong for a subset such as the COMIDs the fabric dropped.
3. Whether function 2 places a source node that is a confluence of two identified mainstems through functions 3 and 4 rather than geometry. That would close every source outlet that flows into an identified mainstem on the target outlet, where the segment build does so only for an unplaced end, and it would change the pieces of outlet COMIDs whose bottom node placed by geometry, a count the segment build has not reported.
4. What function 4 does with a distance that has no bracket, above the uppermost confluence or below the lowest on a terminal mainstem: use it as is and stop at the end of `x`'s chain, as proposed, or bound it by the mainstem's length on the representation it was measured on, the doc's open headwater case.
5. Names and timing: `index_lines_to_lines()`, `add_confluence_positions()`, `index_confluence_positions()` and `get_mainstem_flowlines()`, the four measure names, km rather than the doc's m, and whether the translation wrappers come now or after the first uses.
