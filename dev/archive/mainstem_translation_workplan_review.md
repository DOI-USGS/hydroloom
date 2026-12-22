# Review of `mainstem_translation_workplan.md` (revision 2)

Oct 23, 2026 · for reconciliation into the workplan

The workplan keeps both original use cases in hydroloom: points placed on
their own mainstem (basin_boundaries) and an equivalent line for a source
flowline (nldi-db-etl), plus the confluence-referenced record. This review
covers two scope changes David has settled, and edge cases from the
basin_boundaries and nldi-db-etl evidence that the workplan doesn't yet
handle. Each item ends with the change it asks for.

## Settled scope

### Reference fabric

Out of scope for now. Step 6's `network` argument stays
`c("nhdpv2", "nhdphr", "3dhp")`. Add one sentence saying the reference
fabric is deferred, and that the hydroloom functions take it unchanged when
a caller loads it with `reference_mainstem` as `aggregate_id`.

### hydrogeofetch translates between fabrics directly

David expects hydrogeofetch to translate between NHDPlusV2, NHDPlusHR and
3DHP itself, through light wrappers, using the lookup tables already
available. A fetcher plus an article showing how to combine the functions
is not enough. The wrappers below replace "translation wrappers" in the
workplan's removed list. They stay thin: each resolves mainstems from
identifiers, fetches both sides, calls the hydroloom functions, and returns
one table.

Mainstems per data model:

| Data model | Mainstem source | Notes |
| --- | --- | --- |
| `nhdpv2` | ref_rivers v3.2 `nhdpv2_lookup` through `read_mainstem_lookup()` / `add_mainstems()` | national coverage |
| `nhdphr` | ref_rivers v3.2 `nhdphr_lookup`, character ids | partial coverage (item 4) |
| `3dhp` | native `mainstemid` (URI) | `id3dhp` not persistent (item 10) |

Any pair of the three goes through the same path, because the shared key is
always the mainstem URI. HR ↔ 3DHP needs no V2 step.

`translate_hydrolocations(x, from, to, method = c("geometry", "referent"), search_radius = NULL)`

- `x` is an sf POINT table with the source identifier in a column named
  for `from` (`comid`, `nhdplusid`, `id3dhp`). It may also carry a measure
  on that identifier, or a `mainstem_uri` column that overrides the lookup
  (item 8).
- Steps:
  1. Resolve URIs: `add_mainstems()` for `nhdpv2`/`nhdphr`, the native
     column for `3dhp`.
  2. Run `check_mainstems()` and warn about superseded URIs (item 9).
  3. Fetch the target with `get_mainstem_flowlines(to)`; with
     `method = "referent"`, fetch both sides with
     `include_confluences = TRUE`.
  4. With `method = "geometry"`, call
     `index_points_to_lines(aggregate_ids = )` on the target. With
     `method = "referent"`, index on the source, call
     `get_confluence_referents()` and `add_referent_distance()` there,
     then `index_referent_distance()` on the target.
- Returns `x` with `mainstem_uri`, target `id`, `id_measure`,
  `aggregate_id_measure`, `offset`, `status`, `method` and `measured_on`
  (network and release or `featuredate` range). With `"referent"` it also
  carries the four referent columns, which are the record that persists.

`translate_flowlines(ids, from, to, snap_km = 0.05, search_radius = NULL)`

- Steps: resolve URIs, then fetch the source flowlines by id and the
  target with `get_mainstem_flowlines()`. Take each source flowline's ends
  with `get_node()`, index both ends on the target with `aggregate_ids`,
  then call `get_substring()`.
- Returns the piece table, one or more rows per source id:
  `line_id`, `segment_order`, `id`, `id_from_measure`, `id_to_measure`,
  `line_from_measure`, `line_to_measure`, `length_km`, `from_offset`,
  `to_offset`, `status`, and optional geometry. A source id with no pieces
  gets one row with NA `id` and its status.
- The reverse direction (contract D2) is the same call with `from` and `to`
  swapped, or the `line_*_measure` columns read backward. No third
  function.

The status values for both wrappers are `placed`, `rescaled`,
`no_mainstem` (no lookup row), `mainstem_superseded`,
`mainstem_not_in_target` (the URI has no target flowlines),
`not_placed` (outside `search_radius`), `past_end`, and `chain_break`
(item 5).

Conventions:

- Additive, with no change to existing exports.
- Web failures degrade to NULL with a warning.
- `pkg::fn()` explicit and `if(` with no space.
- Tests replay `with_mock_hgf()` fixtures. Morgan Creek 2408909 covers
  V2 ↔ 3DHP; the HR fixture waits on the service.

The Mainstems v3 node crosswalks (`nhdplushr_to_nhdpv2.gpkg` and its
siblings) are precomputed V2 ↔ HR node placements from the same idea. Per
contract D2 they are a check, not a lookup path, so the wrappers shouldn't
read them. They could serve as an independent check in a test.

## Edge cases

1. **Head closure depends on `search_radius`.** With placement restricted
   to the target mainstem, a source node beyond the target's head lands on
   the target's top flowline at measure 100, but only if it falls within
   the radius. In the segment build, fabric heads sat a median 1.7 km from
   V2's (p90 3.2–3.5 km), and outlets a median 1.5 km. Change: document
   that closure at mainstem ends now comes from the radius and not from a
   rule, give the wrappers a default radius above the p90, and test the top
   COMID of Morgan Creek onto 3DHP.

2. **A larger radius places nodes that should not place.** nldi-db-etl
   nulled 739 one-node COMIDs in mainstem interiors, and its notes record
   headwater cases where the two representations follow different
   branches. Raising the radius to close heads also lets those nodes place
   on the nearest point of a different alignment. Change: `get_substring()`
   carries `from_offset` and `to_offset` from the two placements, and the
   wrappers return them. Callers filter on offset; hydroloom doesn't pick a
   threshold.

3. **Slivers.** Without the 50 m snap to flowline ends, a node a few
   meters inside a target flowline cuts a piece a few meters long. The snap
   moved 145,153 of 271,039 placements in the segment build. Dropping only
   zero-length pieces won't catch these. Change: add
   `get_substring(from, to, x, snap_km = 0)`, which moves an end within
   `snap_km` of a flowline end to that end before cutting. Both COMIDs that
   share a node get the same snapped position, so they still share a cut.
   The wrapper default is 0.05.

4. **HR lookup coverage.** The published v3.2 HR lookup covers about 51 of
   about 300 HR domains (basin_boundaries lesson 7), and v3.3 is expected.
   An `nhdphr` request outside coverage returns nothing. Change:
   `get_mainstem_flowlines()` warns with the URIs that have no lookup rows,
   and the wrappers report them as `no_mainstem`. Step 6's dataset facts
   state the coverage.

5. **The frame checks overlaps, not gaps.** The workplan drops every chain
   walk, but the frame still orders flowlines through `add_measures()`,
   which follows `toid`. A mainstem whose `toid` chain breaks, as 1,565
   NHDPlusHR edges did in nldi-db-etl's H6, can be mis-ordered without any
   overlapping intervals. A dendritic `toid` built with
   `add_toids(return_dendritic = TRUE)` can send a mainstem down the minor
   path at a divergence. Change: the frame also checks that each
   flowline's `toid`, where present, is the next flowline down the
   aggregate. Otherwise it checks that the upper line's end node meets the
   lower line's start node within a tolerance. Failures stop with the
   aggregate id, and the wrappers report `chain_break` per URI rather than
   stopping the whole call.

6. **Stretches that cross a confluence.** `get_substring()` takes two
   positions on one aggregate. A source flowline never crosses one, so
   `translate_flowlines()` is unaffected. The convention's protected
   stretch spans two mainstems. Change: state that the caller splits such a
   stretch at the shared referent, one `get_substring()` call per mainstem
   in flow order. The article's stretch example should be one that crosses.

7. **Vertex-resolution measures.** Step 1 keeps `index_points_to_lines()`
   at vertex resolution. On a dense target (HR, 3DHP) the error is small.
   On a V2 target, half a vertex spacing can be tens of meters, which also
   sets where pieces are cut. Change: name `precision` (the existing
   segmentize argument) in the wrappers and the article for V2 targets, or
   project to the segment in `get_substring()`. The V2 round-trip test
   passes either way because it is arithmetic.

8. **A point on a confluence node gets the wrong mainstem from its
   identifier.** A pour point at `REACH_meas` 100 is indexed to the COMID
   below the node (34% of WBD pour points, basin_boundaries lesson 20).
   `add_mainstems()` on that COMID returns the receiving mainstem, and
   constrained placement then puts a tributary's pour point on the
   receiving river, the error step 1 exists to prevent. Change:
   `translate_hydrolocations()` accepts a caller-supplied `mainstem_uri`
   that overrides the lookup. It flags rows at measure 0 or 100 with a
   message and leaves the choice to the caller. With `method = "referent"`,
   such a point is distance 0 from a confluence, and its sign should come
   from the arm it belongs to.

9. **Superseded mainstems.** ref_rivers carries superseded URIs, and
   hydrogeofetch has `check_mainstems()` and `update_mainstems()`. A
   superseded URI on the source side won't match the target. Change: the
   wrappers call `check_mainstems()` and report `mainstem_superseded`.
   They don't re-index; `update_mainstems()` is the caller's step.

10. **3DHP identifiers.** `id3dhp` is not persistent, so a translation onto
    3DHP holds only for the features it was made against. Change: the
    wrappers return `measured_on`, and the `"referent"` output is the form
    to store.

11. **HydroAdd3D `m`.** `get_3dhp_index()` returns a percent along the
    whole 3DHP mainstem, which the confluence doc argues does not carry
    across representations. Converting it to kilometers needs the whole
    chain. Change: the wrappers don't read `m`. If it is ever used, convert
    it through the frame of a complete fetched mainstem, then go through
    `add_referent_distance()`.

12. **Truncated fetches.** The frame tolerates truncation for order, but
    `index_referent_distance()` needs the referent and bracket confluences
    in `x`, and item 1 needs the target's mainstem ends. Change: when a
    wrapper fetches part of a long mainstem by AOI, buffer the AOI by the
    head/outlet p90 and include the bracket confluences.

13. **`aggregate_id` collisions.** `reachcode` and `mainstemid` both map to
    `aggregate_id`. `add_mainstems()` writes the integer `mainstemid`;
    3DHP's `mainstemid` is the URI. `ref/` and `usgs/` ids can share a
    number. Change: `get_mainstem_flowlines()` always drops `reachcode` and
    writes the full URI, as the workplan's table already does for V2. The
    wrappers do the same for the source side.

14. **The length test is weak.** Summing piece lengths against each
    COMID's `LENGTHKM`, with a tolerance taken from the first run, accepts
    whatever the first run produces. In the segment build, piece/V2 length
    ratios had a median of 1.02 with p5–p95 0.78–1.21, so a per-COMID
    tolerance can't separate a wrong piece from sinuosity. Change: test
    that the pieces of all COMIDs on 2408056 tile the 3DHP chain between
    the first and last cut with no gap or overlap beyond `snap_km`. Keep
    the length ratio as a reported figure.

15. **Coincident-confluence tie.** Choosing the smaller `referent_id` as a
    string is deterministic, and each record names its referent, so it
    resolves on any representation. No change; note it in the docs.

## Workplan items unchanged

Steps 1 to 5, the names table, the signed-distance definition (negative
toward the outlet, positive toward the head), New Hope as the sample, and
the commit order still stand. Item 3 adds an argument to `get_substring()`,
item 5 adds a check to the frame, and item 2 adds two columns to the piece
table. Step 6 grows by the two wrappers and their fixtures, about a day
more.
