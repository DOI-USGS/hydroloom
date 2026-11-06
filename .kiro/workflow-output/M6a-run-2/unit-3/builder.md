# M6a run 2 unit 3 follow-up: builder notes

Base: `python-port` at 9c3fe94 (hl-implementer's `make_node_topology` port).

## Step 1: the two unstaged inst/ files

`probe_layers.py` compares `hy_capabilities.gpkg` at HEAD (`hy_capabilities_HEAD.gpkg`,
from `git show`) with the working tree, layer by layer. No layer added or removed. 15
layers changed, all `hy_capabilities_*_python`; each goes from 14 to 15 rows, gains one
`make_node_topology` row (`via` `""`), and loses none. No R layer changed. `available` is
`TRUE` on the topo and flownetwork cases (all_terminals, duplicated_id,
empty_network_no_conversions, leveled, missing_weight, new_hope_3dhp, single_flowline,
sort_network_dups, zero_length) and `FALSE` on the node cases (divergence_no_attribute,
new_hope_node, new_hope_node_shuffled, node_aggregate, node_bare, return_divergence).

`probe_manifest.py` compares `manifest.yaml` at HEAD (`manifest_HEAD.yaml`) with the
working tree: same case ids; 48 cases changed, all `make_node_topology`, only in
`supported_by` (`[r]` to `[r, python]`); every `make_node_topology` case now reads
`[r, python]`.

Neither file was edited.

## Step 2: parity

`regen_parity.R` (copy of M6a run 1 unit 5's) runs `conformance-parity` with
`HYDROLOOM_WRITE_EXPECTED=1`; log `regen_parity.log`, 23 passed. `parity.md` changes one
line:

`| make_node_topology | make_node_topology | r, python | 48 | 0 | 0 |`

After the run `git status` shows only `manifest.yaml`, `hy_capabilities.gpkg`, and
`parity.md` modified, and `probe_layers.py` re-run gives the same 15 layers and no
problems, so no other expectation layer changed.

## Step 3: tests

- R `devtools::test(filter = "conformance")`: FAIL 0, WARN 0, SKIP 0, PASS 2126
  (`r_conformance.log`; `r-conformance.log` is the implementer's).
- `pixi run test`: 2182 passed, 102 skipped (`pixi_test.log`, overwritten from the
  implementer's run with the same counts).

## Step 4: SP-08

Not false; `hy_capabilities.md` unchanged. The `hy_flownetwork` Postcondition already
names `make_node_topology` among the six rows available on a flownetwork; it was restated
in M6a run 2 unit 2 (Changes entry dated 2026-11-06, unit 2). `probe_flownetwork_rows.py`
prints the `hy_capabilities_duplicated_id` and `_python` layers: R has the six rows
available, Python has `add_topo_sort`, `check_hy_graph`, `make_index_ids`,
`make_node_topology`, `navigate_network_dfs`, `sort_network` plus its pattern-`any`
helpers, and `to_flownetwork` and `add_toids` unavailable. Both agree with the bullet's
`available` clause. The implementer's note counted five rows, which matches the text
before unit 2.

One imprecision in the same bullet, not caused by `make_node_topology` and so left for
the maintainer (binding section): "`via` is `make_node_topology` on the `hy_node` rows"
reads as covering `add_toids`, which is a `hy_node` row whose `via` is `""` on a
flownetwork in both layers. The Divergence Edge case says "the three `hy_node` rows",
which is exact.

## Step 5: commit

1a637f4, one commit of the three inst/ files, not pushed. `.kiro/workflow-output/` is gitignored, so these
notes and probes are not in it.

## Fix round, description side (style S-01, spec SP-04)

S-01 (A-13, P-4). R/make_node_topology.R roxygen: `add_div` now opens "A table, or TRUE. A table of diverted paths to add;" and closes with the R-only sentence "In R, the table is a data.frame."; `add` reads "logical if TRUE, node topology will be added to the network in return." `devtools::document()` rewrote man/make_node_topology.Rd; `dev/docstrings.R` rewrote the six make_node_topology aliases in inst/extdata/docstrings.json. After `pixi run install`, the composed `add_div` reads "A table, or `True`. ..." and `add` reads "If `True`, node topology will be added to the network in return."; the docstring holds neither "logical" nor "x in return". The drafted wording is appended to the BACKLOG Any time roxygen row (M5 run 1 unit 4 modeler row).

SP-04 (P-3). Three fixtures in make_fixtures.R and fixtures/index.yaml: `make_node_topology_add_div_upstream_outside` (add_div 99 -> 3), `make_node_topology_add_div_downstream_outside` (add_div 1 -> 99), `make_node_topology_no_connections` (id 1:3, toid 0). Three manifest cases of the same ids, `supported_by: [r, python]`, `generator: [r]`, after `make_node_topology_worked_example_add_div_false`. R write mode added only these three layers to expected/make_node_topology.gpkg and reported no changed layer: upstream_outside gives the worked example's nodes with divergence 2 on 3; downstream_outside the same nodes with divergence 1 on 2; no_connections fromnode 1 to 3, tonode 4 to 6. parity.md: make_node_topology 48 -> 51 cases. The description's Edge cases bullets do not yet cite these case ids; the description is frozen, so that edit is left to the maintainer.

Checks: `pixi run validate` exit 0 (validate_fix.log). `devtools::test()` FAIL 0, WARN 13, PASS 3327 (devtools_test_fix.log). `pixi run test` 1 failed, 2193 passed, 102 skipped (pixi_test_fix.log); the failure is `test_table_fires_as_counted` only. All three new cases pass in Python (conformance, harness round trip, permutation invariance).

### For hl-implementer (fix round)

Set these EXPECTED_FIRES counts in tests/python/test_docstrings.py (fires_diff.py prints them):

- `r" In R,[^\n]*?[.?!](?=\s|\Z)"`: 145 -> 151
- `r"data\.frame"`: 134 -> 122
- `r"(?<!= )\bTRUE\b"`: 38 -> 44

No new case fails in Python.
