# Function fixtures: navigate_hydro_network (algorithms/navigate_hydro_network.md).
# Sourced by make_fixtures.R with fixture() and build() in scope. Every
# fixture is aspatial and carries NHDPlus-style attributes under hydroloom
# names: topo_sort increases upstream, levelpath is the topo_sort of its level
# path's outlet, dn_topo_sort and dn_levelpath name the main downstream
# flowline (0 at an outlet), dn_minor_topo_sort the minor one (0 where the
# flowline does not divide), pathlength_km the distance from the downstream
# end to the outlet, all in km.

# The worked example. Network A drains to 1: the main river 5 -> 4 -> 3 -> 2
# -> 1 (level path 1); 5 divides into 4 (main) and 9 (minor), and 9 -> 10
# rejoins at 1 (level path 5); the tributary 7 -> 8 joins at 3 (level path 8);
# 14 (level path 10) joins at 2. Network B drains to 13: 15 -> 12 -> 13 (level
# path 11); 12 divides into 13 (main) and 14 (minor), so 12 and 15 reach A
# only through a minor connection. Rows run upstream to downstream along each
# path, so input row order is not identifier order.
nhn_worked <- data.frame(
  id = c(5L, 4L, 3L, 2L, 1L, 7L, 8L, 9L, 10L, 14L, 15L, 12L, 13L),
  toid = c(4L, 3L, 2L, 1L, 0L, 8L, 3L, 10L, 1L, 2L, 12L, 13L, 0L),
  topo_sort = c(7L, 4L, 3L, 2L, 1L, 9L, 8L, 6L, 5L, 10L, 13L, 12L, 11L),
  levelpath = c(1L, 1L, 1L, 1L, 1L, 8L, 8L, 5L, 5L, 10L, 11L, 11L, 11L),
  dn_topo_sort = c(4L, 3L, 2L, 1L, 0L, 8L, 3L, 5L, 1L, 2L, 12L, 11L, 0L),
  dn_levelpath = c(1L, 1L, 1L, 1L, 0L, 8L, 1L, 5L, 1L, 1L, 11L, 11L, 0L),
  dn_minor_topo_sort = c(6L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 10L, 0L),
  length_km = c(2, 1, 1.5, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1),
  pathlength_km = c(5.5, 4.5, 3, 1, 0, 5.5, 4.5, 2, 1, 3, 2, 1, 0))

fixture(nhn_worked, "navigate_hydro_network_worked_example",
  "synthetic; the worked example in algorithms/navigate_hydro_network.md",
  "two networks: a main river with a tributary, a minor path that rejoins it, and a second network whose minor path joins the first; every mode, with and without distance",
  c("D-6", "D-14", "G-3"))

# A fixed permutation, no seed: the rows reversed.
fixture(nhn_worked[rev(seq_len(nrow(nhn_worked))), ], "navigate_hydro_network_worked_example_shuffled",
  "navigate_hydro_network_worked_example with its rows reversed",
  "the same network in another row order: the same identifiers, in the new input order",
  c("D-7", "D-14"))

# The worked example as a node table: fromnode and tonode in place of toid,
# the walk reads the same attributes.
fixture(cbind(nhn_worked[, setdiff(names(nhn_worked), "toid")],
  fromnode = c(105L, 104L, 103L, 102L, 101L, 107L, 108L, 104L, 109L, 112L, 116L, 115L, 112L),
  tonode = c(104L, 103L, 102L, 101L, 100L, 108L, 103L, 109L, 101L, 102L, 115L, 112L, 113L),
  divergence = c(0L, 1L, 0L, 0L, 0L, 0L, 0L, 2L, 0L, 2L, 0L, 0L, 1L)),
  "navigate_hydro_network_node",
  "navigate_hydro_network_worked_example with fromnode, tonode, and divergence in place of toid",
  "a node table carrying the navigation attributes: read as it stands, no conversion")

# The worked example with neither toid nor fromnode/tonode: a plain hy table.
fixture(nhn_worked[, setdiff(names(nhn_worked), "toid")], "navigate_hydro_network_attributes_only",
  "navigate_hydro_network_worked_example without toid",
  "a table with the navigation attributes and no toid or fromnode/tonode: the plain hy representation runs")

fixture(nhn_worked[, setdiff(names(nhn_worked), "dn_minor_topo_sort")],
  "navigate_hydro_network_no_minor",
  "navigate_hydro_network_worked_example without dn_minor_topo_sort",
  "no dn_minor_topo_sort: UT follows main connections only in R, with a warning; Python and DD stop")

fixture(nhn_worked[, c("id", "toid", "topo_sort", "length_km")],
  "navigate_hydro_network_no_levelpath",
  "navigate_hydro_network_worked_example with id, toid, topo_sort, and length_km only",
  "no levelpath: raises needs_leveled")

fixture(transform(nhn_worked, dn_topo_sort = replace(dn_topo_sort, id == 9L, NA)),
  "navigate_hydro_network_missing_dn_topo_sort",
  "navigate_hydro_network_worked_example with no dn_topo_sort on 9",
  "S-6 a missing dn_topo_sort on a flowline the DM walk from 5 does not reach: raises naming 9",
  "S-6")

fixture(transform(nhn_worked, pathlength_km = replace(pathlength_km, id == 15L, NA)),
  "navigate_hydro_network_missing_pathlength",
  "navigate_hydro_network_worked_example with no pathlength_km on 15",
  "S-6 a missing pathlength_km: read only with a distance, where it raises naming 15",
  "S-6")

# 5 divides into 4 and 9 as an edge list with every downstream connection: 5
# has two rows, so hy() reads a flownetwork.
fixture(rbind(nhn_worked, transform(nhn_worked[1, ], toid = 9L)),
  "navigate_hydro_network_flownetwork",
  "navigate_hydro_network_worked_example with a second row for 5, toid 9",
  "a flownetwork carrying the navigation attributes: raises needs_leveled",
  "I-6")

fixture(nhn_worked[0, ], "navigate_hydro_network_zero_rows",
  "synthetic",
  "I-11 zero rows: no start is in the network, so every start raises",
  "I-11")

fixture(data.frame(id = 1L, toid = 0L, topo_sort = 1L, levelpath = 1L,
  dn_topo_sort = 0L, dn_levelpath = 0L, dn_minor_topo_sort = 0L,
  length_km = 1, pathlength_km = 0),
  "navigate_hydro_network_single_flowline",
  "synthetic",
  "S-6 single-row network: every mode returns the one flowline",
  "S-6")
