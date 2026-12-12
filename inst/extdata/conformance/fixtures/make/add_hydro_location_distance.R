# Function fixtures: add_hydro_location_distance
# (algorithms/add_hydro_location_distance.md). Sourced by make_fixtures.R with
# fixture() and build() in scope. Each case reads a table of positions (the
# fixture), a table of hydro locations, and a network; the networks of the
# worked example and the stops are get_confluences' fixtures
# (make/get_confluences.R), and the real network is new_hope (make_fixtures.R).
#
# The worked example (algorithms/add_hydro_location_distance.md Worked
# example): get_confluences' worked example network, A a3 -> a2 -> a1 with
# from_km 0, 1, 3, B b2 -> b1 with from_km 0, 2; its confluences (A, G, a1),
# (A, F, a2), (A, B, a2), (B, C, b2), all at id_measure 100, at 1 and 3 km on
# A and 3 km on B. The positions:
#
#   point_id  id  id_measure  km   result
#   1         a1  0           0    (A, G, -1)
#   2         a1  50          0.5  (A, G, -0.5)
#   3         a2  50          2    (A, B, -1)   G below and F, B above, 1 km each
#   4         a2  100         3    (A, B, 0)
#   5         a3  50          4.5  (A, B, 1.5)  F, B at one km below
#   6         a3  100         6    (A, B, 3)
#   7         b1  0           0    (B, C, -3)
#   8         b2  100         3    (B, C, 0)
#   9         u1  50               (NA, NA, NA)  u1 has no aggregate_id
#   10        h1  50          0.5  (H, NA, NA)   H has no hydro location

pkgload::load_all(".", quiet = TRUE, export_all = FALSE)

ahld_net <- function() {
  data.frame(
    id = c("a1", "a2", "a3", "g1", "f1", "b1", "b2", "c1", "u1", "e1", "u2", "h1"),
    toid = c("", "a1", "a2", "a1", "a2", "a2", "b1", "b2", "a3", "u2", "a1", ""),
    aggregate_id = c("A", "A", "A", "G", "F", "B", "B", "C", NA, "E", NA, "H"),
    length_km = c(1, 2, 3, 1, 1, 2, 1, 1, 1, 1, 1, 1))
}

ahld_conf <- function() as.data.frame(get_confluences(ahld_net()))

# positions as index_points_to_lines() returns them for an hy network
ahld_indexes <- function() {
  id <- c("a1", "a1", "a2", "a2", "a3", "a3", "b1", "b2", "u1", "h1")
  data.frame(
    point_id = seq_along(id),
    id = id,
    aggregate_id = ahld_net()$aggregate_id[match(id, ahld_net()$id)],
    id_measure = c(0, 50, 50, 100, 50, 100, 0, 100, 50, 50),
    offset = 10)
}

# t5 -> t4 -> t3 -> t2 -> t1, each 1 km, one aggregate flowpath T: t(i) from
# km i - 1 to i
ahld_chain <- function() {
  data.frame(id = paste0("t", 1:5), toid = c("", paste0("t", 1:4)),
    aggregate_id = "T", length_km = 1)
}

# worked example ------------------------------------------------------------------

fixture(ahld_indexes(), "add_hydro_location_distance_worked_example_indexes",
  "synthetic; ten positions on get_confluences_worked_example, typed as index_points_to_lines() returns them for an hy network",
  "negative, zero, and positive distances; a tie of three; hydro locations at one km; a position with no aggregate_id and one on an aggregate flowpath with no hydro location",
  c("G-9", "D-14", "D-17"))

fixture(ahld_conf(), "add_hydro_location_distance_worked_example_confluences",
  "get_confluences() on get_confluences_worked_example",
  "confluences as hydro locations, two of them at one km")

fixture(ahld_conf()[4:1, ], "add_hydro_location_distance_confluences_permuted",
  "add_hydro_location_distance_worked_example_confluences with its rows reversed",
  "permuting the hydro locations, with the network permuted (get_confluences_permuted), leaves the result unchanged",
  c("D-7"))

# ties (D-17, D-1) -------------------------------------------------------------------

fixture(ahld_chain(), "add_hydro_location_distance_chain",
  "synthetic; t5 -> t4 -> t3 -> t2 -> t1, each 1 km, aggregate_id T",
  "one aggregate flowpath for the tie cases")

fixture(data.frame(point_id = 1:3, id = "t3", id_measure = c(50, 0, 100)),
  "add_hydro_location_distance_tie_indexes",
  "synthetic; t3 at its middle (2.5 km), its downstream end (2 km), and its upstream end (3 km)",
  "a position equidistant from two hydro locations and two on either side of it")

fixture(data.frame(hydro_location_id = c("a", "B"), id = c("t4", "t2"), id_measure = 50),
  "add_hydro_location_distance_tie_hydro_locations",
  "synthetic; a at the middle of t4 (3.5 km) and B at the middle of t2 (1.5 km)",
  "equally near hydro locations above and below, B before a in byte order and after it in a collation that ignores case",
  c("D-1", "D-17"))

fixture(data.frame(hydro_location_id = c(10L, 9L), id = c("t4", "t2"), id_measure = 50),
  "add_hydro_location_distance_tie_integer_hydro_locations",
  "synthetic; integer hydro_location_id 10 at the middle of t4 (3.5 km) and 9 at the middle of t2 (1.5 km)",
  "an integer hydro_location_id compared as text: 10 before 9",
  c("D-1", "D-17", "I-1"))

fixture(data.frame(point_id = 1:4, id = c("t2", "t4", "t1", "t3"),
  id_measure = c(0, 0, 50, 50)),
  "add_hydro_location_distance_coincident_indexes",
  "synthetic; positions at 1, 3, 0.5, and 2.5 km on add_hydro_location_distance_chain",
  "positions above, below, at, and between two sets of hydro locations at one km")

fixture(data.frame(hydro_location_id = c("b", "B", "y", "Y"),
  id = c("t1", "t1", "t5", "t5"), id_measure = 50),
  "add_hydro_location_distance_coincident_hydro_locations",
  "synthetic; b and B at the middle of t1 (0.5 km), y and Y at the middle of t5 (4.5 km)",
  "hydro locations at one km below and above a position: the smallest in byte order",
  c("D-1", "D-17"))

# missing values, an off-axis hydro location, no rows --------------------------------

fixture(data.frame(point_id = 1:3, id = c(NA, "a1", "a2"), id_measure = c(50, NA, 50)),
  "add_hydro_location_distance_missing_indexes",
  "synthetic; positions on get_confluences_worked_example with a missing id, a missing id_measure, and neither",
  "a missing id or id_measure on a position gives missing values on its row and stops nothing",
  c("B-1"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = NA, hydro_location_id = "U", id = "u1", id_measure = 50)),
  "add_hydro_location_distance_off_axis_confluences",
  "add_hydro_location_distance_worked_example_confluences with a hydro location U at the middle of u1, which has no aggregate_id",
  "a hydro location on a flowline with no aggregate_id measures no position")

fixture(ahld_conf()[0, ], "add_hydro_location_distance_no_hydro_locations",
  "add_hydro_location_distance_worked_example_confluences with no rows",
  "no hydro locations: every hydro_location_id and distance_km missing; with zero-row indexes, the tables of the network stop cases",
  c("I-11"))

fixture(ahld_indexes()[0, ], "add_hydro_location_distance_zero_rows",
  "add_hydro_location_distance_worked_example_indexes with no rows",
  "zero positions: zero rows with the three columns typed",
  c("I-11"))

# stops on the two tables ---------------------------------------------------------------

fixture(ahld_indexes()[, c("point_id", "id")],
  "add_hydro_location_distance_indexes_no_measure",
  "add_hydro_location_distance_worked_example_indexes without id_measure",
  "indexes without a column read stops", c("B-1"))

fixture(ahld_conf()[, c("aggregate_id", "hydro_location_id", "id")],
  "add_hydro_location_distance_hydro_locations_no_measure",
  "add_hydro_location_distance_worked_example_confluences without id_measure",
  "hydro_locations without a column read stops", c("B-1"))

fixture(transform(ahld_indexes(), id = ifelse(point_id == 3, "zz", id)),
  "add_hydro_location_distance_indexes_id_unknown",
  "add_hydro_location_distance_worked_example_indexes with point 3 on zz, a flowline not in the network",
  "an index id not in the network stops", c("B-1"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = "Q", id = "zz", id_measure = 100)),
  "add_hydro_location_distance_hydro_locations_id_unknown",
  "add_hydro_location_distance_worked_example_confluences with a hydro location Q on zz, a flowline not in the network",
  "a hydro location id not in the network stops", c("B-1"))

fixture(transform(ahld_indexes(), id_measure = ifelse(point_id == 2, 150, id_measure)),
  "add_hydro_location_distance_indexes_measure_outside",
  "add_hydro_location_distance_worked_example_indexes with point 2 at id_measure 150; points at 0 and 100 kept",
  "an id_measure above 100 stops; 0 and 100 are on the flowline", c("B-1", "G-9"))

# the worked example indexes with id_measure as text: points 1 and 2 (a1)
# and 5 (a3) have no numeric reading; the others read as numbers
fixture(transform(ahld_indexes(),
  id_measure = ifelse(point_id %in% c(1, 2, 5), c("start", "half", "mid")[match(point_id, c(1, 2, 5))],
    as.character(id_measure))),
  "add_hydro_location_distance_indexes_number_invalid",
  "add_hydro_location_distance_worked_example_indexes with id_measure as text, points 1, 2, and 5 not numbers",
  "an id_measure with no numeric reading stops, naming the rows by id, each once", c("B-1", "B-2"))

fixture(transform(ahld_indexes(), id_measure = as.character(id_measure)),
  "add_hydro_location_distance_indexes_text_number",
  "add_hydro_location_distance_worked_example_indexes with id_measure as text that reads as numbers",
  "a text id_measure that reads as a decimal number is that number: the worked example's distances",
  c("B-2", "B-4"))

# the worked example confluences with id_measure as text: G and B have no
# numeric reading; F and C read as 100
fixture(transform(ahld_conf(),
  id_measure = ifelse(hydro_location_id %in% c("G", "B"),
    c("top", "end")[match(hydro_location_id, c("G", "B"))], as.character(id_measure))),
  "add_hydro_location_distance_hydro_locations_number_invalid",
  "add_hydro_location_distance_worked_example_confluences with id_measure as text, G and B not numbers",
  "a hydro location id_measure with no numeric reading stops, naming the rows by hydro_location_id",
  c("B-1", "B-2"))

fixture(transform(ahld_conf(), id_measure = as.character(id_measure)),
  "add_hydro_location_distance_hydro_locations_text_number",
  "add_hydro_location_distance_worked_example_confluences with id_measure as text that reads as numbers",
  "a text hydro location id_measure that reads as a decimal number is that number: the worked example's answer",
  c("B-2", "B-4"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = "Q", id = "a1", id_measure = -5)),
  "add_hydro_location_distance_hydro_locations_measure_outside",
  "add_hydro_location_distance_worked_example_confluences with a hydro location Q at id_measure -5 on a1",
  "a hydro location id_measure below 0 stops", c("B-1", "G-9"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = "Q", id = "a1", id_measure = NA)),
  "add_hydro_location_distance_hydro_locations_value_missing",
  "add_hydro_location_distance_worked_example_confluences with a hydro location Q on a1 with no id_measure",
  "a hydro location with a missing value stops (RULES B-1: a candidate with a missing attribute)",
  c("B-1"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = "Q", id = NA, id_measure = 50)),
  "add_hydro_location_distance_hydro_locations_id_missing",
  "add_hydro_location_distance_worked_example_confluences with a hydro location Q with no id",
  "a hydro location with no id stops (RULES B-1: a candidate with a missing attribute)",
  c("B-1"))

fixture(rbind(ahld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = NA, id = "a1", id_measure = 50)),
  "add_hydro_location_distance_hydro_locations_hydro_location_id_missing",
  "add_hydro_location_distance_worked_example_confluences with a hydro location on a1 with no hydro_location_id",
  "a hydro location with no hydro_location_id stops (RULES B-1: a candidate with a missing attribute)",
  c("B-1"))

fixture(transform(ahld_indexes(), id_measure = ifelse(point_id == 6, 100.2, id_measure)),
  "add_hydro_location_distance_indexes_measure_near",
  "add_hydro_location_distance_worked_example_indexes with point 6 at id_measure 100.2",
  "an id_measure 0.1 or more above 100, past the rescale_measures tolerance, stops",
  c("B-1", "B-4", "G-9"))

# fix round: the tolerance, a headwater, a flowline boundary --------------------------

fixture(data.frame(point_id = 1:3, id = c("a1", "a3", "a3"),
  id_measure = c(-0.05, 100.05, 100.1)),
  "add_hydro_location_distance_tolerance_indexes",
  "synthetic; a1 at id_measure -0.05 and a3 at 100.05 and 100.1 on get_confluences_worked_example",
  "an id_measure less than 0.1 outside 0 to 100 reads as the nearer end, the rescale_measures tolerance",
  c("B-4", "G-9"))

fixture(data.frame(point_id = 1:2, id = c("c1", "g1"), id_measure = 50),
  "add_hydro_location_distance_headwater_indexes",
  "synthetic; the middles of c1 and g1 on get_confluences_worked_example",
  "a headwater mainstem no other mainstem joins has no confluence: missing hydro_location_id and distance_km",
  c("G-9"))

fixture(data.frame(point_id = 1:4, id = c("a2", "a3", "a1", "a2"),
  id_measure = c(100, 0, 100, 0)),
  "add_hydro_location_distance_boundary_indexes",
  "synthetic; a2 at 100 and a3 at 0 (3 km), a1 at 100 and a2 at 0 (1 km) on get_confluences_worked_example",
  "a flowline boundary named from the flowline below and from the one above gives one result",
  c("G-9"))

# M6h run 1 unit 1: the axis arithmetic -----------------------------------------------
# r4 -> r3 -> r2 -> r1 of 0.4, 0.3, 0.2, 0.1 km: from_km of r4 is
# (0 + 0.1 + 0.2) + 0.3 = 0.6000000000000001 in float64, where the exact sum
# of the three lengths rounds to 0.6 (get_confluences.md Definition)

fixture(data.frame(id = paste0("r", 1:4), toid = c("", paste0("r", 1:3)),
  aggregate_id = "R", length_km = c(0.1, 0.2, 0.3, 0.4)),
  "add_hydro_location_distance_recurrence",
  "synthetic; r4 -> r3 -> r2 -> r1 of 0.4, 0.3, 0.2, 0.1 km, aggregate_id R",
  "lengths not exact in binary, where the float64 recurrence of the axis and the exact sum rounded once differ in from_km",
  c("G-9"))

fixture(data.frame(point_id = 1:2, id = "r4", id_measure = c(0, 100)),
  "add_hydro_location_distance_recurrence_indexes",
  "synthetic; the downstream (0.6000000000000001 km) and upstream (1 km) ends of r4",
  "a position at a from_km the float64 recurrence gives and the exact sum rounded once does not",
  c("G-9"))

fixture(data.frame(hydro_location_id = "O", id = "r1", id_measure = 0),
  "add_hydro_location_distance_recurrence_hydro_locations",
  "synthetic; O at the downstream end of r1 (0 km)",
  "a hydro location at the bottom of the axis, so distance_km is the position's km")

# real network ----------------------------------------------------------------------------

# new_hope (make_fixtures.R), its confluences, and the thirteen points of
# index_points_to_lines_new_hope_points indexed on it, read from their
# fixture files; all three in NHDPlus names (COMID, mainstemid).
if (build("add_hydro_location_distance_new_hope_confluences") ||
  build("add_hydro_location_distance_new_hope_indexes") ||
  build("add_hydro_location_distance_new_hope_midpoints")) {

  ahld_nh <- sf::read_sf(file.path(out_dir, "new_hope.gpkg"))

  fixture(as.data.frame(get_confluences(ahld_nh)),
    "add_hydro_location_distance_new_hope_confluences",
    "get_confluences() on new_hope; columns mainstemid, hydro_location_id, COMID, id_measure",
    "172 confluences of a real network as hydro locations, two of them at the top of 8893218")

  fixture(index_points_to_lines(ahld_nh,
    sf::st_geometry(sf::read_sf(file.path(out_dir, "index_points_to_lines_new_hope_points.gpkg")))),
    "add_hydro_location_distance_new_hope_indexes",
    "index_points_to_lines() on new_hope for the thirteen points of index_points_to_lines_new_hope_points",
    "positions of points beside a real network, in NHDPlus names, read through align_names",
    c("G-9", "B-4"))

  fixture(data.frame(COMID = ahld_nh$COMID, id_measure = 50),
    "add_hydro_location_distance_new_hope_midpoints",
    "the midpoint of each new_hope flowline, in new_hope row order",
    "every flowline of a real network, those with no aggregate_id and those past two confluences at one km among them",
    c("D-17"))
}
