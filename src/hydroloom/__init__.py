"""Utilities to weave hydrologic fabrics."""

from importlib.metadata import version as _version

from hydroloom._hy import (
    align_names,
    as_hy,
    capabilities,
    hy_reverse,
    is_dendritic,
    is_hy,
    name_definitions,
    register_names,
    representation,
)
from hydroloom.coverage import clean_coverage, coverage_gaps, coverage_log
from hydroloom.disambiguate import disambiguate_indexes
from hydroloom.dissolve import dissolve_polygons
from hydroloom.geometry import (
    index_points_to_lines,
    index_points_to_waterbodies,
    make_attribute_topology,
)
from hydroloom.hydro_location_distance import (
    add_hydro_location_distance,
    get_confluences,
    index_hydro_location_distance,
)
from hydroloom.measures import (
    add_measures,
    get_hydro_location,
    get_partial_length,
    rescale_measures,
)
from hydroloom.network import (
    accumulate_downstream,
    add_divergence,
    add_levelpaths,
    add_pathlength,
    add_pfafstetter,
    add_return_divergence,
    add_streamlevel,
    add_streamorder,
    add_toids,
    add_topo_sort,
    check_hy_graph,
    get_bridge_flowlines,
    make_index_ids,
    make_node_topology,
    navigate_connected_paths,
    navigate_hydro_network,
    navigate_network_dfs,
    sort_network,
    subset_network,
    to_flownetwork,
)
from hydroloom.subpath import get_subpath
from hydroloom.utils import (
    check_valid,
    fix_flowdir,
    get_node,
    rename_geometry,
    st_compatibalize,
)

__version__ = _version("hydroloom")

__all__ = [
    "accumulate_downstream",
    "add_divergence",
    "add_hydro_location_distance",
    "add_levelpaths",
    "add_measures",
    "add_pathlength",
    "add_pfafstetter",
    "add_return_divergence",
    "add_streamlevel",
    "add_streamorder",
    "add_toids",
    "add_topo_sort",
    "align_names",
    "as_hy",
    "capabilities",
    "check_hy_graph",
    "check_valid",
    "clean_coverage",
    "coverage_gaps",
    "coverage_log",
    "disambiguate_indexes",
    "dissolve_polygons",
    "fix_flowdir",
    "get_bridge_flowlines",
    "get_confluences",
    "get_hydro_location",
    "get_node",
    "get_partial_length",
    "get_subpath",
    "hy_reverse",
    "index_hydro_location_distance",
    "index_points_to_lines",
    "index_points_to_waterbodies",
    "is_dendritic",
    "is_hy",
    "make_attribute_topology",
    "make_index_ids",
    "make_node_topology",
    "name_definitions",
    "navigate_connected_paths",
    "navigate_hydro_network",
    "navigate_network_dfs",
    "register_names",
    "representation",
    "rename_geometry",
    "rescale_measures",
    "sort_network",
    "st_compatibalize",
    "subset_network",
    "to_flownetwork",
]
