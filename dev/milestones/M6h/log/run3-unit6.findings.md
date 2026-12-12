# Findings — get_node (M6h run 3 unit 6) — hl-hydro-reviewer — 2026-10-13

| id | severity | anchor | location | claim | fix |
|----|----------|--------|----------|-------|-----|
| H-01 | should | description §Preconditions | tests/python/test_get_node.py:249 | The new binding sentences on alias pairs have no Python test: `COMID` with `featureid` naming the features by `featureid`, and `COMID`, `featureid`, `nhdplusid` giving the count form. `test_utils.R` asserts both (`first or last point: 3.` and `Lines with empty geometry in x: 1, so`), and the Python tests cover only the two-`id` stop, its success path, and `fix_flowdir`. | Add one Python test beside `test_id_is_read_under_a_source_alias` with an empty feature: two aliases name it by `featureid`, three give `get_node_geometry_empty`. |
| H-02 | verify | source remedies.json column_name_duplicate | remedies.json § column_name_duplicate message | For two columns named `id`, the text reads "Columns id, id have the same name ignoring case", which is true but leads a reader to look for a case difference that is not there. Message text is the maintainer's (P-4). | Maintainer may consider wording that covers equal names as well as names equal ignoring case. |

## Description silent on

VERDICT: APPROVED
