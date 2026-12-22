# Function fixtures: navigate_connected_paths
# (algorithms/navigate_connected_paths.md). Sourced by make_fixtures.R with
# fixture() and build() in scope. Each case reads a network fixture, an
# attribute table; the outlets are the case's `outlets` argument, or, for the
# table form, a two-column fixture named there. No fixture carries geometry:
# the function reads id, toid, and length_km.
#
# The worked example: 1 and 2 join at the top of 3, 3 and 4 at the top of 5, a
# terminal; 6 is a terminal of its own.
#
#   id  toid  length_km
#   1   3     1
#   2   3     2
#   3   5     3
#   4   5     4
#   5   0     5
#   6   0     6
#
# Outlets 5, 1, 4, 2, 6 give (5, 1) 8 km over 5, 3; (5, 4) 5 over 5;
# (5, 2) 8 over 5, 3; (1, 4) 3 over 3; (1, 2) 0, empty; (4, 2) 3 over 3; the
# four pairs with 6 have no row.

ncp_net <- function() {
  data.frame(id = 1:6, toid = c(3L, 3L, 5L, 5L, 0L, 0L), length_km = c(1, 2, 3, 4, 5, 6))
}

# worked example and its permutation ------------------------------------------

fixture(ncp_net(), "navigate_connected_paths_worked_example",
  "synthetic; the worked example in algorithms/navigate_connected_paths.md",
  "two confluences above one terminal and a second terminal: walks down and up, siblings at 0 km, unconnected pairs left out",
  c("D-7"))

fixture(ncp_net()[6:1, ], "navigate_connected_paths_permuted",
  "synthetic; navigate_connected_paths_worked_example with its rows reversed",
  "the same result, row and path order included, for permuted rows",
  c("D-7"))

# outlets as a table ----------------------------------------------------------

fixture(data.frame(from = c(1L, 5L, 6L, 3L), to = c(4L, 2L, 1L, 3L)),
  "navigate_connected_paths_table_outlets",
  "synthetic; outlets for navigate_connected_paths_worked_example, one pair per row",
  "the table form of outlets: (1, 4), (5, 2), (6, 1) unconnected, (3, 3) itself")

# zero rows ---------------------------------------------------------------------

fixture(ncp_net()[0, ], "navigate_connected_paths_zero_rows",
  "synthetic; navigate_connected_paths_worked_example with no rows",
  "a network with no rows (I-11)",
  c("I-11"))

fixture(data.frame(from = integer(0), to = integer(0)),
  "navigate_connected_paths_zero_rows_outlets",
  "synthetic; a two-column outlets table with no rows",
  "no pair of outlets (I-11)",
  c("I-11"))

# terminals and codings ----------------------------------------------------------

fixture(data.frame(id = 1:4, toid = c(3L, 3L, 99L, 99L), length_km = c(1, 2, 3, 4)),
  "navigate_connected_paths_outside_toid",
  "synthetic; 1 and 2 join at the top of 3; 3 and 4 name 99, outside the table",
  "a toid outside the table makes a terminal; two terminals naming one outside flowline are not connected (I-4)",
  c("I-4"))

fixture(data.frame(id = 1:4, toid = c(2L, 4L, 4L, 0L), divergence = c(0L, 1L, 2L, 0L),
  length_km = c(1, 2, 3, 4)),
  "navigate_connected_paths_divergence",
  "synthetic; one row per id, 3 a minor path (divergence 2) joining 2 at the top of 4",
  "a table of one row per id whose minor path carries divergence 2 is walked along toid")

fixture(data.frame(id = 1:6, fromnode = c(10L, 20L, 30L, 40L, 50L, 70L),
  tonode = c(30L, 30L, 50L, 50L, 60L, 80L), divergence = 0L,
  length_km = c(1, 2, 3, 4, 5, 6)),
  "navigate_connected_paths_node",
  "synthetic; navigate_connected_paths_worked_example as a node table (fromnode, tonode, divergence)",
  "a node table converted with add_toids()")

fixture(data.frame(COMID = 1:6, toCOMID = c(3L, 3L, 5L, 5L, 0L, 0L),
  LENGTHKM = c(1, 2, 3, 4, 5, 6)),
  "navigate_connected_paths_nhdplus_names",
  "synthetic, NHDPlus column names (COMID, toCOMID, LENGTHKM); navigate_connected_paths_worked_example",
  "NHDPlus names read as id, toid, length_km")

# real network ------------------------------------------------------------------

if (build("navigate_connected_paths_walker")) {
  w <- sf::st_drop_geometry(sf::read_sf(system.file("extdata", "walker.gpkg",
    package = "hydroloom")))
  fixture(as.data.frame(w[, c("COMID", "FromNode", "ToNode", "Divergence", "LENGTHKM")]),
    "navigate_connected_paths_walker",
    "inst/extdata/walker.gpkg, columns COMID, FromNode, ToNode, Divergence, LENGTHKM, attributes only",
    "the roxygen example on a real network, a node table converted with add_toids()")
}

# stops -------------------------------------------------------------------------

fixture(data.frame(id = c(1L, 1L, 2L, 3L), toid = c(2L, 3L, 0L, 0L), length_km = 1),
  "navigate_connected_paths_not_dendritic",
  "synthetic; 1 has a row for each of two downstream flowlines, 2 and 3",
  "an id on more than one row (a flownetwork) stops")

fixture(transform(ncp_net(), length_km = c(1, 2, NA, 4, 5, 6)),
  "navigate_connected_paths_length_missing",
  "synthetic; navigate_connected_paths_worked_example with no length_km on 3",
  "a missing length_km stops, naming the flowline (RULES B-1)")

fixture(ncp_net()[, c("id", "toid")],
  "navigate_connected_paths_length_required",
  "synthetic; navigate_connected_paths_worked_example without length_km",
  "a network without length_km stops")

fixture(data.frame(id = 1:4, toid = c(2L, 3L, 1L, 0L), length_km = 1),
  "navigate_connected_paths_cycle",
  "synthetic; 1, 2, and 3 drain into each other; 4 a terminal",
  "a cycle stops, from make_index_ids (D-8)",
  c("D-8"))

fixture(ncp_net()[, c("id", "length_km")],
  "navigate_connected_paths_no_toid",
  "synthetic; navigate_connected_paths_worked_example without toid",
  "a network with no toid and no fromnode and tonode stops (needs_topo)")
