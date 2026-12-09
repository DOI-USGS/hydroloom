# Function fixtures: index_hydro_location_distance
# (algorithms/index_hydro_location_distance.md). Sourced by make_fixtures.R
# with fixture() and build() in scope. Each case reads a table of records (the
# fixture: aggregate_id, hydro_location_id, distance_km), a table of hydro
# locations, and a network; the networks are get_confluences' fixtures
# (make/get_confluences.R) and new_hope (make_fixtures.R), and most hydro
# location tables are add_hydro_location_distance's
# (make/add_hydro_location_distance.R).
#
# The worked example (algorithms/index_hydro_location_distance.md Worked
# example): get_confluences' worked example network, A a3 -> a2 -> a1 with
# from_km 0, 1, 3 and to_km 1, 3, 6, B b2 -> b1 with from_km 0, 2 and to_km
# 2, 3; its confluences G at 1 km on A, F and B at 3 km on A, C at 3 km on B.
#
#   record  aggregate_id  hydro_location_id  distance_km  km    result
#   1       A             G                  -1           0     a1 0, placed
#   2       A             G                  -0.5         0.5   a1 50
#   3       A             G                  0            1     a1 100 (boundary)
#   4       A             G                  0.5          1.5   a2 25
#   5       A             B                  -1           2     a2 50
#   6       A             F                  0            3     a2 100 (boundary)
#   7       A             B                  1.5          4.5   a3 50
#   8       A             B                  3            6     a3 100, placed
#   9       A             B                  4            7     a3 100, past_end 1
#   10      A             G                  -1.5         -0.5  a1 0, past_end 0.5
#   11      B             C                  -1           2     b1 100 (boundary)
#   12      B             C                  0.5          3.5   b2 100, past_end 0.5
#   13      A             Z                  0                  hydro_location_not_in_x
#   14      B             G                  0                  hydro_location_not_in_x
#   15      NA            G                  0                  hydro_location_not_in_x
#   16      A             B                  NA                 status NA
#
# Records 13 to 16 have no placement: id, id_measure, and past_end_km NA.

pkgload::load_all(".", quiet = TRUE, export_all = FALSE)

ihld_net <- function() {
  data.frame(
    id = c("a1", "a2", "a3", "g1", "f1", "b1", "b2", "c1", "u1", "e1", "u2", "h1"),
    toid = c("", "a1", "a2", "a1", "a2", "a2", "b1", "b2", "a3", "u2", "a1", ""),
    aggregate_id = c("A", "A", "A", "G", "F", "B", "B", "C", NA, "E", NA, "H"),
    length_km = c(1, 2, 3, 1, 1, 2, 1, 1, 1, 1, 1, 1))
}

ihld_conf <- function() as.data.frame(get_confluences(ihld_net()))

ihld_records <- function() {
  data.frame(
    record = 1:16,
    aggregate_id = c(rep("A", 10), "B", "B", "A", "B", NA, "A"),
    hydro_location_id = c("G", "G", "G", "G", "B", "F", "B", "B", "B", "G", "C", "C",
      "Z", "G", "G", "B"),
    distance_km = c(-1, -0.5, 0, 0.5, -1, 0, 1.5, 3, 4, -1.5, -1, 0.5, 0, 0, 0, NA))
}

# worked example ------------------------------------------------------------------

fixture(ihld_records(), "index_hydro_location_distance_worked_example_positions",
  "synthetic; sixteen records on get_confluences_worked_example's confluences",
  "placed inside a flowline, at the bottom and top of an aggregate flowpath, on a flowline boundary, past either end, a pair not in hydro_locations, a pair on another aggregate flowpath, a missing aggregate_id, a missing distance_km",
  c("G-9", "D-14", "B-1"))

# the worked example records with distance_km as text: records 2 and 4 (G)
# and 6 (F) have no numeric reading; the others read as numbers
fixture(transform(ihld_records(),
  distance_km = ifelse(record %in% c(2, 4, 6), c("near", "up", "far")[match(record, c(2, 4, 6))],
    as.character(distance_km))),
  "index_hydro_location_distance_positions_number_invalid",
  "index_hydro_location_distance_worked_example_positions with distance_km as text, records 2, 4, and 6 not numbers",
  "a distance_km with no numeric reading stops, naming the records by hydro_location_id, each once",
  c("B-1", "B-2"))

fixture(transform(ihld_records(), distance_km = as.character(distance_km)),
  "index_hydro_location_distance_positions_text_number",
  "index_hydro_location_distance_worked_example_positions with distance_km as text that reads as numbers",
  "a text distance_km that reads as a decimal number is that number: the worked example's placements",
  c("B-2", "B-4"))

fixture(transform(ihld_conf(), aggregate_id = "X"),
  "index_hydro_location_distance_confluences_aggregate_id_other",
  "add_hydro_location_distance_worked_example_confluences with every aggregate_id set to X",
  "an aggregate_id column of hydro_locations is not read: each hydro location's aggregate flowpath is its flowline's on x")

fixture(transform(ihld_conf(), id_measure = ifelse(hydro_location_id == "G", 100.05, id_measure)),
  "index_hydro_location_distance_confluences_tolerance",
  "add_hydro_location_distance_worked_example_confluences with G at id_measure 100.05",
  "a hydro location id_measure less than 0.1 above 100 reads as 100, the rescale_measures tolerance",
  c("B-4", "G-9"))

fixture(rbind(ihld_conf(),
  data.frame(aggregate_id = "A", hydro_location_id = "G", id = "a3", id_measure = 50)),
  "index_hydro_location_distance_confluences_pair_repeated",
  "add_hydro_location_distance_worked_example_confluences with a second G on A, at the middle of a3",
  "one aggregate_id and hydro_location_id pair on two rows of hydro_locations stops",
  c("B-1", "D-7"))

fixture(data.frame(record = 1:3, aggregate_id = c("A", "A", NA),
  hydro_location_id = c("U", "G", "U"), distance_km = 0),
  "index_hydro_location_distance_off_axis_positions",
  "synthetic; records naming U, a hydro location on u1, which has no aggregate_id, and G",
  "a hydro location on a flowline with no aggregate_id is named by no record")

fixture(data.frame(record = 1:4, aggregate_id = "A", hydro_location_id = "G",
  distance_km = c(5e-10, 2e-9, -5e-10, -2e-9)),
  "index_hydro_location_distance_boundary_tolerance_positions",
  "synthetic; records within 2e-9 km of G at 1 km on A, the boundary of a1 and a2",
  "a km less than 1e-9 above a flowline boundary goes to the lower flowline, at id_measure just above 100",
  c("G-9"))

fixture(data.frame(record = 1:3, aggregate_id = "T", hydro_location_id = c("10", "9", "9"),
  distance_km = c(-1, 0.5, -2)),
  "index_hydro_location_distance_integer_positions",
  "synthetic; records naming the integer hydro locations 10 (3.5 km) and 9 (1.5 km) of add_hydro_location_distance_tie_integer_hydro_locations as text",
  "an integer hydro_location_id matched as text; a boundary and the bottom of a chain",
  c("I-1", "G-9"))

fixture(ihld_records()[0, ], "index_hydro_location_distance_zero_rows",
  "index_hydro_location_distance_worked_example_positions with no rows",
  "zero records: zero rows with the four columns typed; with zero-row hydro locations, the network stop cases",
  c("I-11"))

fixture(ihld_records()[, c("record", "aggregate_id", "hydro_location_id")],
  "index_hydro_location_distance_positions_no_distance",
  "index_hydro_location_distance_worked_example_positions without distance_km",
  "positions without a column read stops", c("B-1"))

# M6g run 1 unit 6 fix round ------------------------------------------------------

fixture(transform(ihld_conf(), id_measure = ifelse(hydro_location_id == "G", 100.1, id_measure)),
  "index_hydro_location_distance_confluences_tolerance_edge",
  "add_hydro_location_distance_worked_example_confluences with G at id_measure 100.1",
  "a hydro location id_measure 100.1, 0.09999999999999432 above 100 in float64, reads as 100",
  c("B-4", "G-9"))

fixture(transform(ihld_conf(), id_measure = ifelse(hydro_location_id == "G", -0.1, id_measure)),
  "index_hydro_location_distance_confluences_measure_edge",
  "add_hydro_location_distance_worked_example_confluences with G at id_measure -0.1",
  "a hydro location id_measure exactly 0.1 below 0 stops: the comparison is 0.1 or more",
  c("B-4", "G-9"))

fixture(rbind(as.data.frame(sf::read_sf(file.path(out_dir,
  "add_hydro_location_distance_off_axis_confluences.gpkg"))),
  data.frame(aggregate_id = NA, hydro_location_id = "U", id = "u2", id_measure = 50)),
  "index_hydro_location_distance_confluences_pair_off_axis",
  "add_hydro_location_distance_off_axis_confluences with a second U, on u2, which also has no aggregate_id",
  "one hydro_location_id on two flowlines with no aggregate_id is on no aggregate flowpath and does not stop",
  c("B-1", "D-7"))

# chain Z, z4 -> z3 -> z2 -> z1, with zero-length flowlines in the middle (z2)
# and at the top (z4): from_km 0, 1, 1, 3 and to_km 1, 1, 3, 3. H at the
# bottom of z1 (0 km).
#
#   record  distance_km  result
#   1       0.5          z1 50
#   2       1            z1 100 (the z1/z2 boundary)
#   3       2            z3 50: z2 and z3 share from_km 1, the last in chain order
#   4       3            z3 100, the top: z4's from_km 3 is above 3 - 1e-9
#   5       4            z3 100, past_end 1: z3 and z4 share to_km 3, the first
#   6       -1           z1 0, past_end 1
fixture(data.frame(id = c("z1", "z2", "z3", "z4"), toid = c("", "z1", "z2", "z3"),
  aggregate_id = "Z", length_km = c(1, 0, 2, 0)),
  "index_hydro_location_distance_zero_length",
  "synthetic; chain Z of four flowlines, z2 and z4 of length_km 0",
  "the tie among flowlines with one from_km (the last in chain order) and the top flowline among those with the largest to_km (the first in chain order)",
  c("G-9", "D-7"))

fixture(data.frame(hydro_location_id = "H", id = "z1", id_measure = 0),
  "index_hydro_location_distance_zero_length_hydro_locations",
  "synthetic; one hydro location H at the bottom of z1 on index_hydro_location_distance_zero_length",
  "a hydro location at 0 km on chain Z")

fixture(data.frame(record = 1:6, aggregate_id = "Z", hydro_location_id = "H",
  distance_km = c(0.5, 1, 2, 3, 4, -1)),
  "index_hydro_location_distance_zero_length_positions",
  "synthetic; six records from H on chain Z",
  "targets on and past zero-length flowlines in the middle and at the top of an aggregate flowpath",
  c("G-9"))
