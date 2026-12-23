<!-- Generated from manifest.yaml `supported_by` by
     tests/testthat/helper-conformance-parity.R. Do not edit by hand.
     Regenerate: HYDROLOOM_WRITE_EXPECTED=1, then
     devtools::test(filter = "conformance-parity"). -->

# Parity table

Suite version 0.1.0. A function's `supported_by` lists the languages that support every one of its cases that carries no `r_only` and is not Python-only. A case with `r_only` is R-only by design and counts apart, in the `r_only` column (SPEC S-4, RULES P-5); a case with `supported_by: [python]` is Python-only by design and counts apart, in the `python_only` column (SPEC S-4, RULES B-5). A function whose every case counts apart, all `r_only` or with cases on both sides, reads `r, python` when its Python name is in `hydroloom.__all__`, and `r` otherwise (SPEC S-4, RULES P-3, B-4).

| function | Python | supported_by | cases | r_only | python_only |
| --- | --- | --- | --- | --- | --- |
| `hy` | `as_hy` | r, python | 44 | 11 | 0 |
| `hy_reverse` | `hy_reverse` | r, python | 10 | 8 | 0 |
| `is.hy` | `is_hy` | r, python | 15 | 2 | 0 |
| `align_names` | `align_names` | r, python | 26 | 2 | 0 |
| `hydroloom_name_definitions` | `name_definitions` | r, python | 1 | 0 | 0 |
| `hydroloom_names` | `register_names` | r, python | 2 | 2 | 0 |
| `hy_network_type` | `representation` | r, python | 20 | 6 | 0 |
| `hy_capabilities` | `capabilities` | r, python | 40 | 25 | 15 |
| `is_dendritic` | `is_dendritic` | r, python | 41 | 0 | 1 |
| `add_toids` | `add_toids` | r, python | 38 | 20 | 1 |
| `make_index_ids` | `make_index_ids` | r, python | 33 | 0 | 0 |
| `check_hy_graph` | `check_hy_graph` | r, python | 48 | 0 | 0 |
| `sort_network` | `sort_network` | r, python | 72 | 13 | 0 |
| `add_topo_sort` | `add_topo_sort` | r, python | 37 | 7 | 0 |
| `navigate_network_dfs` | `navigate_network_dfs` | r, python | 67 | 0 | 0 |
| `to_flownetwork` | `to_flownetwork` | r, python | 26 | 8 | 0 |
| `make_node_topology` | `make_node_topology` | r, python | 51 | 0 | 0 |
| `subset_network` | `subset_network` | r, python | 41 | 1 | 1 |
| `get_bridge_flowlines` | `get_bridge_flowlines` | r, python | 28 | 0 | 0 |
| `add_levelpaths` | `add_levelpaths` | r, python | 18 | 0 | 0 |
| `add_pathlength` | `add_pathlength` | r, python | 12 | 0 | 0 |
| `add_streamorder` | `add_streamorder` | r, python | 23 | 0 | 0 |
| `add_streamlevel` | `add_streamlevel` | r, python | 21 | 0 | 0 |
| `add_divergence` | `add_divergence` | r, python | 27 | 0 | 0 |
| `add_return_divergence` | `add_return_divergence` | r, python | 32 | 0 | 0 |
| `add_pfafstetter` | `add_pfafstetter` | r, python | 23 | 0 | 0 |
| `accumulate_downstream` | `accumulate_downstream` | r, python | 45 | 0 | 0 |
| `navigate_hydro_network` | `navigate_hydro_network` | r, python | 61 | 2 | 1 |
| `make_attribute_topology` | `make_attribute_topology` | r, python | 35 | 19 | 2 |
| `index_points_to_lines` | `index_points_to_lines` | r, python | 46 | 6 | 2 |
| `index_points_to_waterbodies` | `index_points_to_waterbodies` | r, python | 30 | 6 | 2 |
| `disambiguate_indexes` | `disambiguate_indexes` | r, python | 21 | 0 | 0 |
| `rescale_measures` | `rescale_measures` | r, python | 11 | 0 | 0 |
| `add_measures` | `add_measures` | r, python | 31 | 4 | 3 |
| `get_hydro_location` | `get_hydro_location` | r, python | 28 | 4 | 2 |
| `get_partial_length` | `get_partial_length` | r, python | 27 | 0 | 0 |
| `navigate_connected_paths` | `navigate_connected_paths` | r, python | 20 | 0 | 0 |
| `get_confluences` | `get_confluences` | r, python | 38 | 1 | 1 |
| `add_hydro_location_distance` | `add_hydro_location_distance` | r, python | 41 | 1 | 1 |
| `index_hydro_location_distance` | `index_hydro_location_distance` | r, python | 40 | 1 | 1 |
| `get_subpath` | `get_subpath` | r, python | 37 | 1 | 1 |
| `rename_geometry` | `rename_geometry` | r, python | 11 | 0 | 0 |
| `st_compatibalize` | `st_compatibalize` | r, python | 9 | 0 | 0 |
| `get_node` | `get_node` | r, python | 22 | 0 | 0 |
| `fix_flowdir` | `fix_flowdir` | r, python | 32 | 0 | 15 |
| `check_valid` | `check_valid` | r, python | 16 | 0 | 0 |
| `dissolve_polygons` | `dissolve_polygons` | r, python | 34 | 3 | 3 |
| `clean_coverage` | `clean_coverage` | r, python | 58 | 0 | 0 |
| `coverage_log` | `coverage_log` | r, python | 22 | 0 | 0 |
| `coverage_gaps` | `coverage_gaps` | r, python | 7 | 0 | 0 |
