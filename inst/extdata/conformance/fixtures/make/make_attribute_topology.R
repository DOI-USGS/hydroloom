# Function fixtures: make_attribute_topology
# (algorithms/make_attribute_topology.md). Sourced by make_fixtures.R with
# fixture(), build(), and lines_5070() in scope. Every fixture holds an id and
# a line per flowline, in EPSG:5070 with integer coordinates in meters, so
# every distance between an end and a start is known exactly; the CRS
# fixtures are the exceptions their names give, and the rounding fixture has
# half-meter coordinates.

mat_sf <- function(id, coords) {
  sf::st_sf(id = id, geom = lines_5070(coords))
}

# The worked example: 1 splits into 9 and 10 at (0, 100); 9 continues as 3
# and 10 as 4, and the two rejoin at (0, 300) above 5, the outlet; 6 is a
# flowline on its own. Row order puts 9 before 10, as numeric order does,
# while identifier byte order puts "10" first.
mat_worked_lines <- list(
  c(0, 0, 0, 100),
  c(0, 100, 100, 200),
  c(0, 100, -100, 200),
  c(100, 200, 0, 300),
  c(-100, 200, 0, 300),
  c(0, 300, 0, 400),
  c(500, 0, 500, 100))
mat_worked <- mat_sf(c(1L, 9L, 10L, 3L, 4L, 5L, 6L), mat_worked_lines)

fixture(mat_worked, "make_attribute_topology_worked_example",
  "synthetic; the worked example in algorithms/make_attribute_topology.md",
  "a split whose two flowlines start at the end of the one above, in row order 9, 10 and byte order 10, 9; a confluence; an outlet; a flowline on its own",
  c("D-1", "D-10", "D-14", "I-5"))

# A fixed permutation, no seed: the rows reversed.
fixture(mat_worked[rev(seq_len(nrow(mat_worked))), ], "make_attribute_topology_worked_example_shuffled",
  "make_attribute_topology_worked_example with its rows reversed",
  "the same lines in another row order: the same connections, in the new input order",
  c("D-7", "D-14"))

# Ties (SPEC D-10, G-7). 1 ends at (0, 100); 9 starts at (3, 104) and 10 at
# (-3, 104), both 5 m away: an exact tie, 9 first in row order, 10 first in
# byte order. 11 ends at (1000, 100); 8 starts 5 m away at (1000, 105) and
# 70 at (1002, 105), sqrt(29) = 5.385 m away: a near tie, both 5 m rounded to
# tie_tol, the farther first in byte order. 12 ends at (2000, 100); 21 starts
# 5 m away and 20 6 m away: outside tie_tol, so 21 alone. Every other end is
# more than 100 m from any start.
fixture(mat_sf(c(1L, 9L, 10L, 11L, 8L, 70L, 12L, 21L, 20L), list(
  c(0, 0, 0, 100),
  c(3, 104, 100, 300),
  c(-3, 104, -100, 300),
  c(1000, 0, 1000, 100),
  c(1000, 105, 1000, 300),
  c(1002, 105, 1200, 300),
  c(2000, 0, 2000, 100),
  c(2000, 105, 2000, 300),
  c(2006, 100, 2200, 300))),
  "make_attribute_topology_ties",
  "synthetic (SPEC G-7 ties for endpoint matching)",
  "an exact tie at 5 m where row order and byte order disagree; a near tie (5 m and 5.385 m) inside tie_tol; two starts 5 m and 6 m away, outside tie_tol",
  c("D-1", "D-10"))

# Rounding to tie_tol (SPEC D-10), on half-meter coordinates, the one fixture
# here off the integer grid. 1 ends at (0, 100); 2 starts at (1.5, 102),
# 2.5 m away, and 3 at (0, 103), 3 m away. Halves to even rank 2 at 2 and 3 at
# 3, so 1 drains to 2 alone; half-up would rank both 3 and keep both. 4 ends
# at the start of 5, which is 0.3 m long and ends at the start of 6: 5 and 6
# both rank 0 from the end of 4, so 4 drains to both.
fixture(mat_sf(1:6, list(
  c(0, 0, 0, 100),
  c(1.5, 102, 100, 300),
  c(0, 103, 0, 300),
  c(1000, 0, 1000, 100),
  c(1000, 100, 1000, 100.3),
  c(1000, 100.3, 1000, 200))),
  "make_attribute_topology_rounding",
  "synthetic, coordinates on half meters and a 0.3 m flowline",
  "starts 2.5 m and 3 m from an end, which halves to even rank apart; a flowline shorter than 0.5 m, whose start and end both rank 0 from the end above it",
  "D-10")

# min_distance boundary: the start of 2 is 10 m from the end of 1, the start
# of 4 is 11 m from the end of 3; with min_distance = 10, 1 drains to 2 and 3
# is an outlet.
fixture(mat_sf(1:4, list(
  c(0, 0, 0, 100),
  c(0, 110, 0, 200),
  c(500, 0, 500, 100),
  c(500, 111, 500, 200))),
  "make_attribute_topology_min_distance",
  "synthetic",
  "a start exactly min_distance (10 m) from an end, which connects, and one 11 m away, which does not",
  "I-5")

# A flowline's own start is never a candidate. 1 is 2 m long and the start of
# 2 is 3 m beyond its end; 3 is a closed loop whose start is its end, and 4
# starts 3 m from it; 5 has zero length at the start of 6.
fixture(mat_sf(1:6, list(
  c(0, 0, 0, 2),
  c(0, 5, 0, 100),
  c(100, 0, 110, 10, 100, 10, 100, 0),
  c(100, -3, 100, -100),
  c(200, 0, 200, 0),
  c(200, 0, 200, 100))),
  "make_attribute_topology_own_start",
  "synthetic",
  "a short flowline, a closed loop, and a zero-length line whose own start is nearer than, or as near as, the start of the flowline below: each drains to that flowline")

# Character identifiers: the split's two flowlines are "b" and "B"; byte
# order puts "B" first. The outlets take "".
fixture(mat_sf(c("up", "b", "B"), list(
  c(0, 0, 0, 100),
  c(0, 100, 100, 200),
  c(0, 100, -100, 200))),
  "make_attribute_topology_character",
  "synthetic",
  "character identifiers: toid order by byte order, the outlet value \"\"",
  c("D-1", "I-5"))

# MULTILINESTRING: the start is the first point of the first part and the end
# the last point of the last part. 1 has two parts in order; 3 has two parts
# whose first ends at (50, -50), near nothing, and whose last ends at the
# start of 2.
mls <- function(...) sf::st_multilinestring(lapply(list(...), function(m)
  matrix(m, ncol = 2, byrow = TRUE)))
fixture(sf::st_sf(id = 1:3, geom = sf::st_sfc(
  mls(c(0, 0, 0, 50), c(0, 50, 0, 100)),
  mls(c(0, 100, 0, 200)),
  mls(c(50, -100, 50, -50), c(10, 10, 0, 100)), crs = 5070)),
  "make_attribute_topology_multilinestring",
  "synthetic",
  "MULTILINESTRING flowlines: ends read from the first point of the first part and the last point of the last part",
  "G-10")

fixture(mat_sf(1L, list(c(0, 0, 0, 100))), "make_attribute_topology_single_flowline",
  "synthetic",
  "one flowline: an outlet",
  c("S-6", "I-5"))

fixture(mat_worked[0, ], "make_attribute_topology_zero_rows",
  "make_attribute_topology_worked_example with no rows",
  "zero rows: zero rows, typed",
  "I-11")

# The first three rows of the worked example with 9's id given as 1.
fixture(mat_sf(c(1L, 1L, 10L), mat_worked_lines[1:3]),
  "make_attribute_topology_id_repeated",
  "make_attribute_topology_worked_example rows 1 to 3 with id 9 given as 1",
  "an id on two features: raises lines_id_repeated naming 1")

fixture(sf::st_sf(id = 1:3, geom = sf::st_sfc(
  sf::st_linestring(matrix(c(0, 0, 0, 100), ncol = 2, byrow = TRUE)),
  sf::st_linestring(),
  sf::st_linestring(matrix(c(0, 100, 0, 200), ncol = 2, byrow = TRUE)), crs = 5070)),
  "make_attribute_topology_empty_geometry",
  "synthetic",
  "flowline 2 has empty geometry: raises geometry_empty naming 2",
  "G-13")

fixture(sf::st_sf(id = 1:2, geom = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(0, 100)),
  crs = 5070)),
  "make_attribute_topology_points",
  "synthetic",
  "points in place of lines: raises geometry_type_invalid naming 1, 2",
  "G-10")

fixture(sf::st_drop_geometry(mat_worked), "make_attribute_topology_no_geometry",
  "make_attribute_topology_worked_example without its geometry",
  "a table with no geometry column: raises geometry_required")

fixture(stats::setNames(mat_worked, c("line", "geom")), "make_attribute_topology_no_id",
  "make_attribute_topology_worked_example with id renamed line",
  "no column read as id: raises no_id_column")

# G-14: the worked example with its geometry column written as shape.
fixture(mat_worked, "make_attribute_topology_shape",
  "make_attribute_topology_worked_example with its geometry column named shape",
  "a geometry column not named geom: the worked example's connections",
  "G-14", layer_options = "GEOMETRY_NAME=shape")

# min_distance in meters on a CRS in feet (SPEC G-2, G-4): EPSG:2264, NAD83 /
# North Carolina (ftUS), integer coordinates in US survey feet. The start of 2
# is 30 ft (9.144 m) from the end of 1 and connects at min_distance = 10; the
# start of 4 is 35 ft (10.668 m) from the end of 3 and does not.
fixture(sf::st_sf(id = 1:4, geom = sf::st_sfc(lapply(list(
  c(2000000, 700000, 2000000, 700300),
  c(2000000, 700330, 2000000, 700600),
  c(2001000, 700000, 2001000, 700300),
  c(2001000, 700335, 2001000, 700600)),
  function(m) sf::st_linestring(matrix(m, ncol = 2, byrow = TRUE))), crs = 2264)),
  "make_attribute_topology_feet",
  "synthetic, in EPSG:2264, NAD83 / North Carolina (ftUS)",
  "min_distance in meters converted to US survey feet: a start 9.144 m away connects at 10 m, one 10.668 m away does not",
  c("G-2", "G-4"))

fixture(sf::st_transform(mat_worked, 4326), "make_attribute_topology_geographic",
  "make_attribute_topology_worked_example transformed to EPSG:4326, WGS 84",
  "a geographic CRS: R warns crs_geographic_degrees and reads min_distance in degrees; Python raises crs_geographic",
  "G-4")

fixture(sf::st_set_crs(mat_worked, NA), "make_attribute_topology_no_crs",
  "make_attribute_topology_worked_example with no CRS",
  "no CRS: R reads the coordinates as meters; Python raises crs_missing",
  "G-4")
if (build("make_attribute_topology_no_crs"))
  index$make_attribute_topology_no_crs$geometry <- "no CRS"

# Longitude and latitude with no CRS, as a table of coordinates read from a
# file carries them (hydro H-01, H-04). 1 ends at (-78.900, 35.900), where 2
# starts; 3 starts 0.003 degree east of it. Both are within the case's
# min_distance of 0.005, read as coordinate units, and round to the same
# whole unit; 1.3.0 kept only 2, the nearer. The ends of 2 and 3 have no
# start within 0.005, so both are outlets, as in 1.3.0.
fixture(sf::st_sf(id = 1:3, geom = sf::st_sfc(lapply(list(
  c(-78.920, 35.900, -78.900, 35.900),
  c(-78.900, 35.900, -78.880, 35.890),
  c(-78.897, 35.900, -78.897, 35.880)),
  function(xy) sf::st_linestring(matrix(xy, ncol = 2, byrow = TRUE))))),
  "make_attribute_topology_no_crs_lonlat",
  "synthetic; three flowlines in longitude and latitude with no CRS",
  "longitude and latitude with no CRS: R reads them as meters and ranks the starts on their unrounded distance, keeping the nearer of two within one unit",
  c("G-4", "D-10"))
if (build("make_attribute_topology_no_crs_lonlat"))
  index$make_attribute_topology_no_crs_lonlat$geometry <- "no CRS"
