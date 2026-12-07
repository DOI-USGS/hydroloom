# Function fixtures: get_partial_length
# (algorithms/get_partial_length.md). Sourced by make_fixtures.R with
# fixture() and build() in scope. Each case reads a locations fixture, an
# attribute table, as the first argument (hydro_location) and a flowline
# fixture, an attribute table, named in the case's `network` or `flowpath`
# argument. No fixture carries geometry: the function reads length_km.
#
# The worked example: reachcode A is 1 above 2, B is 3.
#
#   id  aggregate  from  to   length_km
#   1   A          50    100  2
#   2   A          0     50   1
#   3   B          0     100  0.5
#
#   location  measure  flowline  m    dn    up
#   A         75       1         50   1     1
#   A         87.5     1         75   1.5   0.5
#   A         25       2         50   0.5   0.5
#   B         30       3         30   0.15  0.35
#
# At A 50, the end 1 and 2 share, the position is on 2 at 100 (SPEC G-9).

gpl_net <- function(names = c("COMID", "REACHCODE", "FromMeas", "ToMeas", "LENGTHKM")) {
  x <- data.frame(1:3, c("A", "A", "B"), c(50, 0, 0), c(100, 50, 100), c(2, 1, 0.5))
  names(x) <- names
  x
}

gpl_hy_names <- c("id", "aggregate_id", "aggregate_id_from_measure",
  "aggregate_id_to_measure", "length_km")

gpl_locations <- function(aggregate, measure) {
  data.frame(aggregate_id = aggregate, aggregate_id_measure = measure)
}

# worked example, NHDPlus names ----------------------------------------------

fixture(gpl_net(), "get_partial_length_worked_example",
  "synthetic, NHDPlus column names (COMID, REACHCODE, FromMeas, ToMeas, LENGTHKM); the worked example in algorithms/get_partial_length.md",
  "a two-flowline reachcode and a one-flowline reachcode, attributes only",
  c("G-9"))

fixture(data.frame(REACHCODE = c("A", "A", "A", "B"),
  REACHCODE_measure = c(75, 87.5, 25, 30)),
  "get_partial_length_worked_example_locations",
  "synthetic, NHDPlus column names (REACHCODE, REACHCODE_measure)",
  "four locations, one inside each flowline's range and two on flowline 1",
  c("G-9"))

# hydroloom names, with the other columns index_points_to_lines returns --------

fixture(gpl_net(gpl_hy_names), "get_partial_length_hy_names",
  "get_partial_length_worked_example in hydroloom names",
  "the worked example network under id, aggregate_id, the two aggregate measures, and length_km",
  c("G-9"))

fixture(data.frame(point_id = 1:2, id = c(1L, 3L), id_measure = c(25, 30),
  aggregate_id = c("A", "B"), aggregate_id_measure = c(62.5, 30), offset = c(10, 10)),
  "get_partial_length_hy_names_locations",
  "synthetic, the columns index_points_to_lines() returns on an hy network with aggregate measures",
  "locations whose id names the flowline each is measured on; point_id, id_measure, and offset are not read",
  c("G-9"))

# G-9: the shared end of 1 and 2, and each feature's ends --------------------

fixture(gpl_locations(c("A", "A", "A", "B", "B"), c(50, 0, 100, 0, 100)),
  "get_partial_length_boundary_locations",
  "synthetic, hydroloom names",
  "the boundary of flowlines 1 and 2 (A 50), and the downstream and upstream ends of A and B",
  c("G-9"))

# a flowline of no extent at the boundary ------------------------------------

fixture(rbind(gpl_net(gpl_hy_names),
  data.frame(id = 4L, aggregate_id = "A", aggregate_id_from_measure = 50,
    aggregate_id_to_measure = 50, length_km = 0)),
  "get_partial_length_zero_extent",
  "get_partial_length_hy_names with flowline 4, of no extent at A 50, as add_measures gives a zero-length flowline",
  "a flowline whose from-measure equals its to-measure, which holds no position",
  c("G-9"))

fixture(gpl_locations(c("A", "A"), c(50, 60)),
  "get_partial_length_zero_extent_locations",
  "synthetic, hydroloom names",
  "the position of the flowline of no extent and one above it",
  c("G-9"))

# rows that agree, as a flownetwork repeats a flowline ------------------------

fixture(gpl_net(gpl_hy_names)[c(1, 1, 2, 3), ],
  "get_partial_length_repeated_rows",
  "get_partial_length_hy_names with flowline 1 on two identical rows",
  "a flowline on two rows that agree, read as one",
  c("G-9", "D-7"))

# flowpath, read in place of network ------------------------------------------

fixture(data.frame(aggregate_id = "A", aggregate_id_from_measure = 50,
  aggregate_id_to_measure = 100, length_km = 4),
  "get_partial_length_flowpath",
  "synthetic, one flowline of A from 50 to 100 with length_km 4 and no id column",
  "a one-row flowpath, which differs from the network's flowline 1 in length_km",
  c("G-9"))

fixture(gpl_locations(c("A", "A"), c(75, 62.5)),
  "get_partial_length_flowpath_locations",
  "synthetic, hydroloom names",
  "two positions on the flowpath",
  c("G-9"))

fixture(gpl_locations("A", 49.95),
  "get_partial_length_flowpath_outside_locations",
  "synthetic, hydroloom names",
  "a position 0.05 below the range of the one-row flowpath",
  c("G-9"))

# missing values --------------------------------------------------------------

fixture(within(gpl_net(gpl_hy_names), length_km[3] <- NA),
  "get_partial_length_missing_length",
  "get_partial_length_hy_names with length_km missing on flowline 3",
  "a missing length_km",
  c("I-7"))

fixture(gpl_locations(c("A", NA, "B", "A"), c(NA, 30, 30, 75)),
  "get_partial_length_missing_locations",
  "synthetic, hydroloom names",
  "a missing measure, a missing aggregate_id, a location on a flowline with no length_km, and a complete one",
  c("I-7"))

fixture(gpl_locations(character(), numeric()),
  "get_partial_length_zero_rows_locations",
  "synthetic, hydroloom names, no rows",
  "zero locations: an empty result",
  c("I-11"))

# stops -----------------------------------------------------------------------

fixture(gpl_locations(c("A", "C", "A"), c(75, 30, 100.5)),
  "get_partial_length_not_found_locations",
  "synthetic, hydroloom names",
  "a location on a reachcode the flowlines lack (C) and one above every range (A 100.5)",
  c("G-9"))

fixture(rbind(gpl_net(gpl_hy_names),
  data.frame(id = 5L, aggregate_id = "A", aggregate_id_from_measure = 50,
    aggregate_id_to_measure = 80, length_km = 1)),
  "get_partial_length_ambiguous",
  "get_partial_length_hy_names with flowline 5 of A from 50 to 80, overlapping flowline 1",
  "two flowlines of one aggregate_id whose ranges overlap",
  c("G-9"))

fixture(within(gpl_net(gpl_hy_names), aggregate_id_from_measure[2] <- NA),
  "get_partial_length_measures_invalid",
  "get_partial_length_hy_names with the from-measure of flowline 2 missing",
  "a candidate flowline with a missing measure",
  c("G-9"))

fixture(data.frame(REACHCODE = "A"),
  "get_partial_length_no_measure_locations",
  "synthetic, a REACHCODE column and no measure",
  "a location without aggregate_id_measure",
  character())

fixture(gpl_net(gpl_hy_names)[, setdiff(gpl_hy_names, "length_km")],
  "get_partial_length_no_length",
  "get_partial_length_hy_names without length_km",
  "flowlines without length_km",
  character())

# a location's id names its flowline (hydro H-01 of the unit 9 fix round) -----

fixture(data.frame(id = c(1L, 2L, 1L, NA), aggregate_id = "A",
  aggregate_id_measure = c(50, 50.00004, 49.95, 50)),
  "get_partial_length_id_locations",
  "synthetic, hydroloom names, an id on three of four locations",
  "locations near the shared end of flowlines 1 and 2: id 1 at 50, id 2 at a rounded 50.00004 just past its end, id 1 at 49.95 just below its range, and a missing id at 50",
  c("G-9"))

fixture(data.frame(id = c(2L, 3L), aggregate_id = "A", aggregate_id_measure = c(50.2, 30)),
  "get_partial_length_id_outside_locations",
  "synthetic, hydroloom names",
  "an id whose flowline's range the position lies 0.2 outside, and an id whose flowline has another aggregate_id",
  c("G-9"))

fixture(data.frame(id = 9L, aggregate_id = "A", aggregate_id_measure = 75),
  "get_partial_length_id_unknown_locations",
  "synthetic, hydroloom names",
  "an id no flowline carries",
  character())

fixture(rbind(gpl_net(gpl_hy_names),
  data.frame(id = 1L, aggregate_id = "A", aggregate_id_from_measure = 50,
    aggregate_id_to_measure = 100, length_km = 3)),
  "get_partial_length_id_repeated",
  "get_partial_length_hy_names with a second row of id 1 whose length_km is 3",
  "an id on two rows that differ in length_km",
  character())

fixture(data.frame(id = 4L, aggregate_id = "A", aggregate_id_measure = 50),
  "get_partial_length_id_zero_extent_locations",
  "synthetic, hydroloom names",
  "an id that names flowline 4 of get_partial_length_zero_extent, of no extent",
  c("G-9"))

# step 3 rules for locations found by position (diff D-02) ---------------------

fixture(rbind(gpl_net(gpl_hy_names),
  data.frame(id = 6L, aggregate_id = "A", aggregate_id_from_measure = 50,
    aggregate_id_to_measure = 100, length_km = 3)),
  "get_partial_length_ambiguous_length",
  "get_partial_length_hy_names with flowline 6, the measures of flowline 1 and length_km 3",
  "two flowlines that agree on both measures and differ in length_km",
  c("G-9"))

fixture(within(gpl_net(gpl_hy_names), length_km[3] <- NA)[c(1, 2, 3, 3), ],
  "get_partial_length_missing_repeated",
  "get_partial_length_missing_length with flowline 3 on two identical rows",
  "two rows that agree, each with a missing length_km",
  c("I-7", "G-9"))

fixture(within(gpl_net(gpl_hy_names), {
  aggregate_id_from_measure[2] <- 50
  aggregate_id_to_measure[2] <- 0
}),
  "get_partial_length_measures_reversed",
  "get_partial_length_hy_names with the measures of flowline 2 reversed, from 50 to 0",
  "a candidate flowline with a from-measure greater than its to-measure",
  c("G-9"))

fixture(rbind(gpl_net(gpl_hy_names),
  data.frame(id = 7L, aggregate_id = "C", aggregate_id_from_measure = NA,
    aggregate_id_to_measure = 100, length_km = 1)),
  "get_partial_length_measures_other",
  "get_partial_length_hy_names with flowline 7 of C, whose from-measure is missing",
  "a bad flowline of an aggregate_id no location names, which is not read",
  c("G-9"))

# real network: the roxygen example on walker.gpkg ------------------------------

if (build("get_partial_length_walker") || build("get_partial_length_walker_locations")) {
  gpl_walker <- sf::st_drop_geometry(sf::read_sf("inst/extdata/walker.gpkg"))
  gpl_walker <- as.data.frame(gpl_walker[, c("COMID", "REACHCODE", "FromMeas", "ToMeas", "LENGTHKM")])
  gpl_lower <- gpl_walker[gpl_walker$COMID == 5329327, ]
}

fixture(gpl_walker, "get_partial_length_walker",
  "inst/extdata/walker.gpkg, columns COMID, REACHCODE, FromMeas, ToMeas, LENGTHKM, attributes only",
  "a real network whose aggregate_id, REACHCODE, is the one FromMeas and ToMeas measure along",
  c("G-9"))

fixture(data.frame(comid = c(5329339, 5329327),
  reachcode = c("18050005000078", "18050005000094"),
  reach_meas = c(30, gpl_lower$ToMeas)),
  "get_partial_length_walker_locations",
  "the roxygen example's location (comid, reachcode, reach_meas) and the boundary of the two flowlines of reachcode 18050005000094, ToMeas of 5329327",
  "the roxygen example, and an interior boundary on a real reachcode",
  c("G-9"))
