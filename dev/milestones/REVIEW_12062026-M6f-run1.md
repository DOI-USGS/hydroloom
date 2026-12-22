# Review 2026-12-06: M6f, run 1

Commits `66d2cef`..this file, none pushed. `pixi run test` passes (4964 passed, 134 skipped), `pixi run lint` is clean, and R conformance is green (5248 passed). All twelve kickoff units landed. `disambiguate_indexes` now takes an exact normalized match first, and `index_points_to_waterbodies` aligns the waterbodies through a waterbody alias map. Each follow-up landed its description, R, case, and Python in one unit. `rescale_measures`, `add_measures`, `get_hydro_location`, `get_partial_length` and `navigate_connected_paths` each have a description, cases, R-generated expectations, an R change under a ROADMAP §4 row, and a Python port at parity (`r, python`; 11, 30, 26, 27 and 19 cases). Units 7 and 9 had a fix round on a hydro blocker, and unit 10 on a spec blocker. `Rscript dev/done_check.R M6f` passes its three checks. These Done-when items are not met:

- The `remedies.json` read by both readers is not in this run; the 35 keys this run drafted joined the BACKLOG M6 `remedies.json` row.
- The `py-v0.x` release for the indexing and linear-referencing groups is not in this run.
- `pixi run r-check` gives 1 ERROR, 3 WARNINGs and 4 NOTEs:
  - The ERROR and one WARNING are the PDF manual, since this machine has no pdflatex.
  - One WARNING is CRAN incoming feasibility: "Insufficient package version (submitted: 1.3.0, existing: 1.3.0)". `python-port` has not bumped the R version since the release.
  - The third WARNING did not appear in the filtered output.
  - The NOTEs come from the environment: missing suggests, an unverifiable clock, no `tidy`, and the manual `.tex` left behind.
  - The unexplained tests-step ERROR of M6e run 1 did not recur. The tests step reports `[ FAIL 0 | WARN 13 | SKIP 19 | PASS 7009 ]`.

The run added 5 BACKLOG rows under M6 and 5 under Any time. It closed 3 M6 rows: the exact-match row, the waterbody alias-map row, and the `add_measures` own-start row.

Workflow steps that failed or needed a hand fix:

- Unit 2 builder: the first `general-task-execution` session aborted on a network drop before it did anything. A second session did the unit.
- Unit 1 `hl-implementer`: `pixi run validate` is outside its shell allow list, so the orchestrator ran it.
- `hl-diff-reviewer` (units 9 and 11) and `hl-spec-reviewer` (units 6 and 10): the shell denied `Select-String`, `grep`, `Get-ChildItem`, and in unit 11 `pixi run gate`, so a caller search for a removed R helper and one gate rest on full suite runs.
- No sub-agent session had `send_message`, though every profile asks for it.
- The orchestrator's record helper first passed a single findings path as a string, and `record` failed with `PermissionError: '.'`. It was fixed in the helper, and unit 4 was recorded again.
- Kickoff, units 9 and 11: the kickoff says `navigate_connected_paths` calls `get_partial_length`. It does not. The indexing article adds the two results.
- `pixi run r-check`: the run's temporary check directory is deleted, so the third WARNING could not be read back from `00check.log`.

## Rules proposed

### Two waterbody columns that align to `wbid`

A waterbody table with two columns the waterbody map aliases to `wbid` (for example `COMID` and `wbid`) has two identifiers. Before unit 2 the function read `wbid` over `COMID`. Call taken (unit 2): stop with the drafted key `waterbodies_wbid_conflict`, as `align_names` stops on a name conflict. Reverse: read the hydroloom name first, then the first alias, and drop the key and the `_wbid_conflict` case. Proposed line, under B-4: "A table aligned by its own alias map stops when two of its columns align to one term, as a network does."

Disposition: accept (2026-12-07). The stop and `waterbodies_wbid_conflict` stay. The line is added to RULES B-4. Done in this run's close-out in Claude Code, outside the orchestrator.

### The waterbody alias map is a second top-level key

`hy_vocab.json` gained `waterbody_aliases: {wbid: [...]}` beside `terms`, with no table scope on the term's own aliases. Putting the entries in `terms.wbid.aliases` would have made the current Python loader read `COMID` as `wbid` on flowline tables. Call taken (unit 2): a second map that each loader reads for the waterbodies only. Reverse: move the entries into `terms.wbid.aliases` with a `table: waterbody` field and teach both loaders to leave scoped aliases out of the flowline map. Proposed line, under B-4: "An alias that holds for one kind of table only lives in that table's alias map in the vocabulary, never among the term's network aliases."

Disposition: accept (2026-12-07). `waterbody_aliases` stays a second top-level key, read for waterbody tables only; a points table would get its own key the same way. The line is added to RULES B-4. Done in this run's close-out in Claude Code, outside the orchestrator.

### Python return types for the linear-referencing group

B-4 gives return types for an id set and a per-flowline value only. Calls taken:

- `rescale_measures` returns a 1-D `float64` ndarray, length 1 for scalars (unit 3).
- `get_hydro_location` returns a GeoSeries on the index of `indexes`, with `None` where a row has no position (unit 7).
- `get_partial_length` returns a DataFrame of `dn` and `up` on the index of `hydro_location` (unit 9).
- `add_measures` keeps the index of its input (unit 5).

Reverse: edit each Signature return line and the Python harness converter. Proposed line, under B-4: "A function whose answer is one value or one row per input row returns a Series or DataFrame on the input's index; an array return is for inputs with no index."

Disposition: accept (2026-12-07). The four Signatures stand. The line is added to RULES B-4. Done in this run's close-out in Claude Code, outside the orchestrator.

### Python reading of plain arguments

`rescale_measures` spells R's `from` as `from_`, since `from` is a Python keyword. It reads its arguments with `numpy.asarray(dtype=float64)`, so `None` becomes NaN and `"40"` reads as 40 where R raises. `navigate_connected_paths` reads a scalar `outlets` as one outlet and refuses a mapping. Call taken (units 3 and 11): those readings, with no catalog key for a non-numeric measure. Reverse: rename to `from_measure` in the description and the `message_python` texts, and require a numeric dtype with a key. Proposed line, under A-9 in SPEC: "An R argument whose name is a Python keyword takes a trailing underscore; a numeric argument given as text raises."

Disposition: accept the call, half the line (2026-12-07). `from_` stays, and the numpy reading stays: `"40"` read as 40 is not a wrong answer, and `None` to NaN is R's `NA` arithmetic. SPEC A-9 gains "An R argument whose name is a Python keyword takes a trailing underscore" and not the raise. No key is drafted. Done in this run's close-out in Claude Code, outside the orchestrator.

### Internal links in `add_measures` keep exact ties

`add_measures` links flowline ends to starts within 0.0001 m when there is no `toid`. It ranks the unrounded distances and keeps exact ties, as R calls `attribute_topology(meters = NA)`, rather than taking `make_attribute_topology`'s D-10 rule with `tie_tol` 1 m. Call taken (unit 5): the unrounded ranking, which Python reaches through `match_endpoints(tie_tol=None)`. Reverse: rank under D-10 in Algorithm step 3 and in R's call. Proposed line, under P-1: "A function that reuses another's matching step inside a radius far below `tie_tol` ranks unrounded distances; D-10 rounding applies where the radius can hold two candidates a meter apart."

Disposition: accept the call, not the line (2026-12-07). Inside a 0.0001 m radius every candidate rounds to one rank under D-10, so there is nothing for it to decide; the description already says the ranking is unrounded, and that is one function's detail, not a principle (P-1). Done in this run's close-out in Claude Code, outside the orchestrator.

### Expectation layers for points and list columns

A layer holds attributes only (P-3), and two functions return shapes a layer cannot store as they are. Calls taken:

- `get_hydro_location` points are stored as `x` and `y` columns compared at atol 1e-6 m (unit 7).
- The `navigate_connected_paths` `path` list column is stored as `,`-joined text (unit 11).
- The manifest schema now accepts nested sequences as case arguments (unit 11).

Each language's harness gained a converter for these. Reverse: a geometry layer with a tolerance-aware geometry comparison, and a long traversal-style layer for paths, which loses the empty-path rows. Proposed line, under P-3: "A point result is stored as `x` and `y` columns, and a list of identifiers as text joined by commas; both harnesses convert, and the description's Signature names the stored form."

Disposition: accept (2026-12-07). Layers stay attributes only; the two converters and the schema change stand. The line is added to RULES P-3. Done in this run's close-out in Claude Code, outside the orchestrator.

### `get_hydro_location` without `aggregate_id_measure`

An index without `aggregate_id_measure` stops. 1.3.0 failed on it with an internal error, and hydrogeofetch builds indexes with the aggregate measure alone. Call taken (unit 7): the stop, with no fallback to `id_measure` and its 0 to 100 range. Reverse: read `id_measure` with measures 0 and 100 when the aggregate measure is absent, under a §4 row. Proposed line, under B-1: "Where two inputs describe one position and the function reads one of them, it stops when that one is absent rather than reading the other."

Disposition: reverse, no line (2026-12-07). `index_points_to_lines` returns `id_measure` on every call and `aggregate_id_measure` only on a network with aggregate measures, so the stop refuses that function's own output on every other network, and G-9 gives `id_measure` the range 0 to 100 that places the point. `get_hydro_location` reads `id_measure` with measures 0 and 100 where `aggregate_id_measure` is absent, under a §4 row; a BACKLOG M6 row holds the follow-up unit, and the stop stays until it lands. The proposed sentence is not added to RULES. Done in this run's close-out in Claude Code, outside the orchestrator.

### An index `id` the flowlines do not carry

In `get_hydro_location`, an index whose `id` no flowline carries stops. A missing measure on the same index gives an empty point. The hydro reader (unit 7 H-02) asked why one is a stop and the other a value. Call taken (fix round): stop, since an unknown `id` says `flowpath` is not the network the index came from, so no row's point can be trusted. Reverse: return an empty point with a warning and turn the raise case into a result case. Proposed line, under B-1: "A function stops when an input refers to an identifier the other input does not carry; a missing value on a known row gives a missing result."

Disposition: accept (2026-12-07). The stop stays; the two cases differ in kind, a mismatched pair of tables against a known row with no data, as `navigate_hydro_network`'s `start_not_in_network` already does. The line is added to RULES B-1. Done in this run's close-out in Claude Code, outside the orchestrator.

### `get_partial_length` flowlines must carry `id` when the locations do

The unit 9 fix round measures a location that carries an `id` on the flowline that `id` identifies (hydro blocker H-01). So the flowlines must carry `id` whenever the locations do, and a flowlines table with no `id` now stops on `index_points_to_lines` output. Call taken: that requirement. Reverse: fall back to search by position when the flowlines have no `id`. Proposed line, under B-1: "A function that can find a row by identifier or by position uses the identifier when both tables carry it and stops when only one does."

Disposition: accept (2026-12-07). The flowlines carry `id` whenever the locations do; a search by position would place a location on the wrong flowline silently. The line is added to RULES B-1. Done in this run's close-out in Claude Code, outside the orchestrator.

### `navigate_connected_paths` path order

1.3.0's `path` held index positions, both outlets' downstream chains concatenated. Call taken (unit 11): `path` holds identifiers in walk order from `id_1` to `id_2`. The part below `id_2` is reversed, so the list reads as one walk along the river. Reverse: Algorithm step 4 concatenates the two chains, as 1.3.0 did, and the layers are regenerated. Proposed line, under B-4: "A path between two flowlines lists their identifiers in walk order from the first to the second."

Disposition: accept (2026-12-07). `path` holds identifiers in walk order from `id_1` to `id_2`. The line is added to RULES B-4. Done in this run's close-out in Claude Code, outside the orchestrator.

## Citations needed

- `rescale_measures` tolerance: R reads a measure within 0.1 outside a flowline's range as its end. No source gives the 0.1 width or ties it to NHDPlus's measure precision (unit 3 builder; hydro H-02).
- `get_partial_length`: NHDPlus measures are proportional to `LENGTHKM` "by construction" (unit 9 hydro H-06).
