# Function fixtures: add_measures (algorithms/add_measures.md). Sourced by
# make_fixtures.R with fixture(), build(), and lines_5070() in scope. Every
# fixture holds id, aggregate_id, and a line per flowline in EPSG:5070 with
# integer coordinates in meters, so every length is known exactly; the CRS,
# own-start, and source-name fixtures are the exceptions their names give.

am_sf <- function(id, aggregate_id, coords, ...) {
  sf::st_sf(id = id, aggregate_id = aggregate_id, ..., geom = lines_5070(coords))
}

# The worked example: aggregate a is 1 (100 m), 2 (150 m, a bend through
# (0, 200)), and 3 (150 m), top to bottom, 400 m; b is 4, a 70 m tributary
# entering at the start of 3; c is 5, 10 m below 3. Rows out of flow order.
am_worked <- am_sf(c(2L, 4L, 1L, 3L, 5L), c("a", "b", "a", "a", "c"), list(
  c(0, 300, 0, 200, 30, 160),
  c(100, 160, 30, 160),
  c(0, 400, 0, 300),
  c(30, 160, 30, 10),
  c(30, 10, 30, 0)))

fixture(am_worked, "add_measures_worked_example",
  "synthetic; the worked example in algorithms/add_measures.md",
  "an aggregate of three flowlines in rows out of flow order, a one-flowline tributary aggregate entering it, and a one-flowline aggregate below it; no toid",
  c("G-9", "D-14"))

fixture(dplyr::mutate(am_worked, toid = c(3L, 3L, 2L, 5L, 0L)), "add_measures_worked_example_toid",
  "add_measures_worked_example with toid",
  "the worked example with its toid given: the same measures",
  c("G-9", "I-5"))

fixture(am_worked[rev(seq_len(nrow(am_worked))), ], "add_measures_worked_example_shuffled",
  "add_measures_worked_example with its rows reversed",
  "the same flowlines in another row order: the same measures, in the new input order",
  c("D-7", "D-14"))

fixture(dplyr::mutate(am_worked, id = c("b2", "d4", "a1", "c3", "e5")),
  "add_measures_character",
  "add_measures_worked_example with character ids",
  "character identifiers: the worked example's measures",
  "I-1")

# toid links 1 to 2 across a 10 m gap the geometry does not close: the gap is
# not length (1 is 100 m, 2 is 190 m).
fixture(am_sf(1:2, c("a", "a"), list(c(0, 300, 0, 200), c(0, 190, 0, 0)), toid = c(2L, 0L)),
  "add_measures_toid_gap",
  "synthetic",
  "toid links two flowlines of one aggregate whose geometry leaves a 10 m gap; only the lines are measured",
  "G-9")

# a is 1 then 2, 100 m each; 2 ends at a split into 3 (b) and 4 (c).
fixture(am_sf(1:4, c("a", "a", "b", "c"), list(
  c(0, 300, 0, 200), c(0, 200, 0, 100), c(0, 100, 60, 20), c(0, 100, -60, 20))),
  "add_measures_split_below",
  "synthetic",
  "an aggregate whose bottom flowline ends at a split into two other aggregates",
  "G-9")

# Aggregates that are not one line of flowlines (RULES B-1).
fixture(am_sf(1:4, c("a", "a", "a", "z"), list(
  c(0, 200, 0, 100), c(0, 100, 60, 20), c(0, 100, -60, 20), c(500, 0, 500, 100))),
  "add_measures_not_linear_split",
  "synthetic",
  "a split inside aggregate a: 1 drains to 2 and 3, all a",
  "G-9")

fixture(am_sf(1:3, c("a", "a", "a"), list(
  c(60, 180, 0, 100), c(-60, 180, 0, 100), c(0, 100, 0, 0))),
  "add_measures_not_linear_confluence",
  "synthetic",
  "a confluence inside aggregate a: 1 and 2 drain to 3, all a",
  "G-9")

fixture(am_sf(1:5, c("a", "b", "a", "d", "d"), list(
  c(0, 300, 0, 200), c(0, 200, 0, 100), c(0, 100, 0, 0),
  c(500, 300, 500, 200), c(500, 190, 500, 0))),
  "add_measures_not_linear_gap",
  "synthetic",
  "two aggregates in two pieces: a interrupted by b, and d with a 10 m gap between its flowlines; no toid",
  "G-9")

fixture(am_sf(1:2, c("a", "a"), list(c(0, 200, 0, 100), c(0, 100, 0, 0)), toid = c(2L, 1L)),
  "add_measures_not_linear_cycle",
  "synthetic",
  "toid makes a cycle inside aggregate a: 1 drains to 2 and 2 to 1",
  "G-9")

# Zero-length flowlines (SPEC S-6): 2 inside aggregate a, linked by toid, and
# 4, the whole of aggregate b.
am_zero <- am_sf(1:4, c("a", "a", "a", "b"), list(
  c(0, 100, 0, 50), c(0, 50, 0, 50), c(0, 50, 0, 0), c(200, 0, 200, 0)),
  toid = c(2L, 3L, 0L, 0L))

fixture(am_zero, "add_measures_zero_length",
  "synthetic",
  "a zero-length flowline inside an aggregate, linked by toid, and an aggregate of one zero-length flowline",
  "S-6")

fixture(dplyr::select(am_zero, -toid), "add_measures_zero_length_no_toid",
  "add_measures_zero_length without toid",
  "with no toid the end of 1 meets the starts of the zero-length 2 and of 3, a split inside aggregate a",
  c("S-6", "G-9"))

# Multipart flowlines (SPEC G-10): 1 has two parts, 40 m and 50 m, with a 10 m
# gap between them; 2 is one part of 90 m. Both are MULTILINESTRING.
fixture(sf::st_sf(id = 1:2, aggregate_id = c("a", "a"), geom = sf::st_sfc(
  sf::st_multilinestring(list(
    matrix(c(0, 300, 0, 260), ncol = 2, byrow = TRUE),
    matrix(c(0, 250, 0, 200), ncol = 2, byrow = TRUE))),
  sf::st_multilinestring(list(matrix(c(0, 200, 0, 110), ncol = 2, byrow = TRUE))),
  crs = 5070)),
  "add_measures_multilinestring",
  "synthetic",
  "a two-part MULTILINESTRING whose parts leave a 10 m gap, above a one-part MULTILINESTRING",
  "G-10")

fixture(am_sf(1:3, c("a", "a", NA), list(c(0, 200, 0, 100), c(0, 100, 0, 0), c(100, 100, 0, 100))),
  "add_measures_aggregate_missing",
  "synthetic",
  "a flowline with no aggregate_id, a tributary of aggregate a",
  "G-9")

# The own start (make_attribute_topology.md Definition): 1 is a closed loop,
# 40 m, starting and ending at (0, 100); 2, 100 m, starts 0.00005 m from it.
fixture(sf::st_sf(id = 1:2, aggregate_id = c("a", "a"), geom = sf::st_sfc(
  sf::st_linestring(matrix(c(0, 100, 10, 100, 10, 110, 0, 110, 0, 100), ncol = 2, byrow = TRUE)),
  sf::st_linestring(matrix(c(0.00005, 100, 0.00005, 0), ncol = 2, byrow = TRUE)),
  crs = 5070)),
  "add_measures_own_start",
  "synthetic, one coordinate off the integer grid",
  "a closed loop whose own start is nearer its end than the start of the flowline below it, 0.00005 m away",
  "G-9")

fixture(am_worked[0, ], "add_measures_zero_rows",
  "add_measures_worked_example with no rows",
  "zero rows",
  "I-11")

fixture(dplyr::transmute(am_worked, COMID = id, REACHCODE = aggregate_id,
  FromMeas = -1, ToMeas = -1), "add_measures_source_names",
  "add_measures_worked_example in NHDPlus column names, with FromMeas and ToMeas set to -1",
  "source names on the data.frame route, and input measure columns the computed ones replace",
  c("B-4", "B-5"))

fixture(sf::st_drop_geometry(am_worked), "add_measures_no_geometry",
  "add_measures_worked_example without its geometry",
  "a table with no geometry column",
  "G-14")

am_empty <- am_worked
sf::st_geometry(am_empty)[[4]] <- sf::st_linestring()
fixture(am_empty, "add_measures_empty_geometry",
  "add_measures_worked_example with the geometry of 3 empty",
  "a flowline with empty geometry",
  "G-13")

fixture(sf::st_sf(id = 1:2, aggregate_id = c("a", "a"),
  geom = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(0, 100)), crs = 5070)),
  "add_measures_points",
  "synthetic",
  "features that are points, not lines",
  "G-10")

fixture(sf::st_transform(am_worked, 4326), "add_measures_geographic",
  "add_measures_worked_example transformed to EPSG:4326",
  "flowlines in a geographic CRS",
  "G-4")

fixture(sf::st_set_crs(am_worked, NA), "add_measures_no_crs",
  "add_measures_worked_example with no CRS",
  "flowlines with no CRS",
  "G-4")
