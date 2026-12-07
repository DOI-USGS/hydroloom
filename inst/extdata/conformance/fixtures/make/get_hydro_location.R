# Function fixtures: get_hydro_location
# (algorithms/get_hydro_location.md). Sourced by make_fixtures.R with
# fixture(), build(), and lines_5070() in scope. Each case reads an indexes
# fixture, an attribute table, as the first argument and a flowline fixture,
# named in the case's `flowpath` argument, as the flowlines. The indexes of
# the worked example are the output of index_points_to_lines() on its
# network, built with the package source in the checkout; the others are
# typed here. Every flowline fixture is in EPSG:5070 in meters unless its name
# says otherwise, with lines digitized upstream to downstream, so a flowline
# measure is 100 at the first vertex and 0 at the last (SPEC G-9).
#
# The worked example: reachcode A is 1 above 2, B is 3, a tributary joining A
# at (60, 120), where 1 ends and 2 begins.
#
#   id  aggregate  from  to   vertices                         length
#   1   A          50    100  (0, 300), (0, 200), (60, 120)    200
#   2   A          0     50   (60, 120), (60, -80)             200
#   3   B          0     100  (160, 120), (60, 120)            100
#
#   point  at          flowline  aggregate measure  location
#   1      (10, 250)   1         87.5               (0, 250)
#   2      (38, 166)   1         62.5               (30, 160)
#   3      (70, 20)    2         25                 (60, 20)
#   4      (90, 130)   3         30                 (90, 120)
#
# The edge network, hydroloom names, aggregate measures 0 to 100 but for 15:
#
#   id  vertices                                      reads
#   11  (0, 100), (0, 100), (0, 0), (0, 0)            first and last vertex repeated
#   12  (200, 100), (200, 50), (200, 50), (200, 0)    a vertex repeated inside
#   13  (300, 50), (300, 50)                          zero length
#   15  (500, 100), (500, 0), measures 60 to 60       an empty range
#
# The multipart flowline 14 is (400, 200) to (400, 100), then (400, 90) to
# (400, 0): 200 m with the 10 m between its parts. get_hydro_location_id_repeated
# is 14 cast to LINESTRING, two rows of id 14. The real-network case reads the
# index_points_to_lines New Hope fixtures from their files.

ghl_net <- function(names = c("COMID", "REACHCODE", "FromMeas", "ToMeas")) {
  x <- data.frame(1:3, c("A", "A", "B"), c(50, 0, 0), c(100, 50, 100))
  names(x) <- names
  sf::st_sf(x, geom = lines_5070(list(
    c(0, 300, 0, 200, 60, 120),
    c(60, 120, 60, -80),
    c(160, 120, 60, 120))))
}

ghl_hy_names <- c("id", "aggregate_id", "aggregate_id_from_measure", "aggregate_id_to_measure")

ghl_points <- sf::st_sfc(lapply(list(c(10, 250), c(38, 166), c(70, 20), c(90, 130)),
  sf::st_point), crs = 5070)

ghl_index <- function(net) ghl_index_on(net, ghl_points)

ghl_index_on <- function(net, points) {
  if (!requireNamespace("pkgload", quietly = TRUE)) stop("pkgload is needed to build the indexes")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  as.data.frame(index_points_to_lines(net, points))
}

ghl_ids <- function(id, measure) {
  data.frame(id = id, aggregate_id_measure = measure)
}

# worked example, NHDPlus names ------------------------------------------------

fixture(ghl_net(), "get_hydro_location_worked_example",
  "synthetic, NHDPlus column names (COMID, REACHCODE, FromMeas, ToMeas); the worked example in algorithms/get_hydro_location.md",
  "a two-flowline reachcode with a bend and a tributary joining at its interior boundary",
  c("G-9"))

fixture(ghl_index(ghl_net()), "get_hydro_location_worked_example_indexes",
  "index_points_to_lines() on get_hydro_location_worked_example for four points 10 m from their flowlines",
  "index_points_to_lines output in NHDPlus names (point_id, COMID, id_measure, REACHCODE, REACHCODE_measure, offset)",
  c("G-9"))

# nhdplusTools layout: id is the point, COMID the flowline, no id_measure
legacy <- ghl_index(ghl_net())
legacy <- data.frame(id = legacy$point_id, COMID = legacy$COMID,
  REACHCODE = legacy$REACHCODE, REACHCODE_measure = legacy$REACHCODE_measure,
  offset = legacy$offset)

fixture(legacy, "get_hydro_location_legacy_indexes",
  "get_hydro_location_worked_example_indexes in the nhdplusTools flowline-index layout (id, COMID, REACHCODE, REACHCODE_measure, offset)",
  "an id column that is the point, beside COMID, with no point_id (R only)",
  c("B-5"))

# worked example, hydroloom names ----------------------------------------------

fixture(ghl_net(ghl_hy_names), "get_hydro_location_hy_names",
  "get_hydro_location_worked_example in hydroloom names",
  "the worked example network under id, aggregate_id, aggregate_id_from_measure, aggregate_id_to_measure",
  c("G-9"))

fixture(ghl_index(ghl_net(ghl_hy_names)), "get_hydro_location_hy_names_indexes",
  "index_points_to_lines() on get_hydro_location_hy_names for the four points of the worked example",
  "index_points_to_lines output in hydroloom names (point_id, id, id_measure, aggregate_id, aggregate_id_measure, offset)",
  c("G-9", "B-3"))

fixture(ghl_index(ghl_net(ghl_hy_names))[0, ], "get_hydro_location_zero_rows_indexes",
  "get_hydro_location_hy_names_indexes with no rows",
  "zero indexes: an empty result",
  "I-11")

fixture(ghl_ids(c(1L, 1L, 1L, 2L, 2L), c(100, 75, 50, 50, 0)),
  "get_hydro_location_vertices_indexes",
  "synthetic; positions on get_hydro_location_hy_names",
  "measure 100, an interior vertex, and 0 on flowline 1, and the boundary of 1 and 2 named on 2 and its last vertex",
  c("G-9"))

fixture(ghl_ids(c(1L, 1L, 2L), c(49.95, 100.05, 50.05)),
  "get_hydro_location_tolerance_indexes",
  "synthetic; positions on get_hydro_location_hy_names",
  "measures within 0.1 outside their flowline's range, read as the nearer end",
  c("G-9"))

fixture(ghl_ids(c(1L, 1L, NA, 3L), c(87.5, NA, 50, 30)),
  "get_hydro_location_missing_indexes",
  "synthetic; positions on get_hydro_location_hy_names",
  "a missing measure and a missing id among present rows",
  c("I-7", "B-1"))

fixture(ghl_ids(c(1L, 99L, 3L, 99L), c(87.5, 50, 30, 20)),
  "get_hydro_location_id_unknown_indexes",
  "synthetic; positions on get_hydro_location_hy_names",
  "an id not in the flowlines, on two rows",
  c("B-1", "I-1"))

fixture(ghl_ids(c(1L, 1L), c(87.5, 20)),
  "get_hydro_location_outside_range_indexes",
  "synthetic; positions on get_hydro_location_hy_names",
  "a measure 30 below the range of flowline 1 (50 to 100), on row 2",
  c("G-9", "B-1"))

# networks that stop ------------------------------------------------------------

no_meas <- ghl_net(ghl_hy_names)[, c("id", "aggregate_id")]

fixture(no_meas, "get_hydro_location_no_measures",
  "get_hydro_location_hy_names without its aggregate measures",
  "flowlines with id and aggregate_id and no aggregate_id_from_measure or aggregate_id_to_measure",
  c("G-9"))

fixture(ghl_index(no_meas), "get_hydro_location_no_measures_indexes",
  "index_points_to_lines() on get_hydro_location_no_measures for the four points of the worked example",
  "index_points_to_lines output with id_measure and no aggregate_id_measure",
  c("G-9"))

no_position <- ghl_index(ghl_net(ghl_hy_names))
no_position <- no_position[, setdiff(names(no_position), c("id_measure", "aggregate_id_measure"))]

fixture(no_position, "get_hydro_location_no_position_indexes",
  "get_hydro_location_hy_names_indexes without id_measure and aggregate_id_measure",
  "an index with neither measure: hydro_location_indexes_columns_missing",
  c("G-9"))

fixture(sf::st_drop_geometry(ghl_net(ghl_hy_names)), "get_hydro_location_no_geometry",
  "get_hydro_location_hy_names without its geometry",
  "a flowpath table with no geometry column",
  c("G-14"))

pts <- ghl_net(ghl_hy_names)
sf::st_geometry(pts) <- sf::st_sfc(lapply(list(c(0, 300), c(60, 120), c(160, 120)),
  sf::st_point), crs = 5070)

fixture(pts, "get_hydro_location_points",
  "get_hydro_location_hy_names with each flowline replaced by its first vertex",
  "flowlines that are POINT geometry",
  c("G-10", "G-13"))

fixture(sf::st_transform(ghl_net(ghl_hy_names), 4326), "get_hydro_location_geographic",
  "get_hydro_location_hy_names transformed to EPSG:4326",
  "flowlines in a geographic CRS",
  c("G-4"))

no_crs <- ghl_net(ghl_hy_names)
sf::st_crs(no_crs) <- NA

fixture(no_crs, "get_hydro_location_no_crs",
  "get_hydro_location_hy_names with no CRS (GDAL writes an undefined Cartesian CRS)",
  "flowlines with no coordinate reference system",
  c("G-4"))

# the edge network ---------------------------------------------------------------

fixture(sf::st_sf(id = c(11L, 12L, 13L, 15L), aggregate_id = c("C", "D", "E", "F"),
  aggregate_id_from_measure = c(0, 0, 0, 60), aggregate_id_to_measure = c(100, 100, 100, 60),
  geom = lines_5070(list(
    c(0, 100, 0, 100, 0, 0, 0, 0),
    c(200, 100, 200, 50, 200, 50, 200, 0),
    c(300, 50, 300, 50),
    c(500, 100, 500, 0)))),
  "get_hydro_location_edge",
  "synthetic; the edge network in make/get_hydro_location.R",
  "repeated first, last, and interior vertices, a zero-length flowline, and a flowline whose measures are equal",
  c("G-9", "S-6"))

fixture(ghl_ids(c(11L, 11L, 11L, 12L, 12L), c(100, 50, 0, 50, 25)),
  "get_hydro_location_repeated_vertex_indexes",
  "synthetic; positions on get_hydro_location_edge",
  "measure 100 where the first two vertices repeat (D-03 of the M6f run 1 unit 3 diff review), 0 where the last two do, and positions at and below a repeated interior vertex",
  c("G-9", "B-3"))

fixture(ghl_ids(c(13L, 13L), c(50, 100)),
  "get_hydro_location_zero_length_indexes",
  "synthetic; positions on get_hydro_location_edge",
  "two positions on a zero-length flowline",
  c("S-6"))

fixture(ghl_ids(c(11L, 15L), c(50, 60)),
  "get_hydro_location_range_invalid_indexes",
  "synthetic; positions on get_hydro_location_edge",
  "a position on a flowline whose from and to measures are equal, on row 2",
  c("G-9", "B-1"))

fixture(sf::st_sf(id = 14L, aggregate_id = "G", aggregate_id_from_measure = 0,
  aggregate_id_to_measure = 100,
  geom = sf::st_sfc(sf::st_multilinestring(list(
    matrix(c(400, 200, 400, 100), ncol = 2, byrow = TRUE),
    matrix(c(400, 90, 400, 0), ncol = 2, byrow = TRUE))), crs = 5070)),
  "get_hydro_location_multipart",
  "synthetic; a two-part MULTILINESTRING with a 10 m gap between its parts",
  "a multipart flowline read as its parts joined in stored order",
  c("G-10"))

fixture(ghl_ids(c(14L, 14L), c(50, 25)),
  "get_hydro_location_multipart_indexes",
  "synthetic; positions on get_hydro_location_multipart",
  "a position at the end of the first part and one inside the second",
  c("G-10"))

# fix round (hydro H-01, H-08; diff D-03) ------------------------------------------

fixture(ghl_net(ghl_hy_names)[, c("aggregate_id", "aggregate_id_from_measure",
  "aggregate_id_to_measure")], "get_hydro_location_no_id_column",
  "get_hydro_location_hy_names without its id column",
  "flowlines with no column read as id",
  c("I-1"))

fixture(ghl_net(ghl_hy_names)[c(1, 1, 2, 3), ], "get_hydro_location_id_repeated_equal",
  "get_hydro_location_hy_names with flowline 1 on two equal rows, as a flownetwork carries it",
  "a repeated id whose rows agree in geometry and measures: the first row is read",
  c("B-1", "D-7"))

fixture(sf::st_cast(sf::read_sf(file.path(out_dir, "get_hydro_location_multipart.gpkg")),
  "LINESTRING", warn = FALSE), "get_hydro_location_id_repeated",
  "get_hydro_location_multipart cast to LINESTRING: its two parts on two rows of id 14, each with measures 0 to 100",
  "a repeated id whose rows differ in geometry, as casting a multipart flowline gives",
  c("B-1", "G-10"))

# The real network: the thirteen points of index_points_to_lines_new_hope_points
# indexed on index_points_to_lines_new_hope (REACHCODE with NHDPlus FromMeas and
# ToMeas), read from their fixture files (make/index_points_to_lines.R).
fixture(ghl_index_on(
  sf::read_sf(file.path(out_dir, "index_points_to_lines_new_hope.gpkg")),
  sf::st_geometry(sf::read_sf(file.path(out_dir, "index_points_to_lines_new_hope_points.gpkg")))),
  "get_hydro_location_new_hope_indexes",
  "index_points_to_lines() on index_points_to_lines_new_hope for the thirteen points of index_points_to_lines_new_hope_points",
  "reachcode positions of points beside a real network, located on its NHDPlus FromMeas and ToMeas",
  c("G-9"))
