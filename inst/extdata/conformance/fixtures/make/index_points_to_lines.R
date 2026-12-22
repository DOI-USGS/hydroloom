# Function fixtures: index_points_to_lines
# (algorithms/index_points_to_lines.md). Sourced by make_fixtures.R with
# fixture(), build(), lines_5070(), and the new_hope table nh in scope. Each
# case reads a lines fixture as the network and a points fixture, named in
# the case's `points` argument, as the points. Every fixture is in EPSG:5070
# in meters unless its name says otherwise, with integer coordinates except
# flowline 110 of index_points_to_lines_ties at x = 994.6, so every
# perpendicular distance and measure is known by hand. Lines are digitized
# upstream to downstream, so a measure is 100 at the first vertex and 0 at
# the last.

ipl_lines <- function(id, coords, ...) {
  sf::st_sf(id = id, ..., geom = lines_5070(coords))
}

ipl_points <- function(coords, crs = 5070) {
  sf::st_sf(geom = sf::st_sfc(lapply(coords, sf::st_point), crs = crs))
}

# The worked example: 9 runs down x = 100 and 10 down x = 0, both from
# y = 100 to y = 0, in row order 9, 10 and byte order 10, 9. The first point
# is 10 m from 10 at y = 25 (measure 25); the second 40 m from 9 and 60 m
# from 10 at y = 50 (measure 50); the third more than 200 m from both.
ipl_worked <- ipl_lines(c(9L, 10L), list(
  c(100, 100, 100, 0),
  c(0, 100, 0, 0)))

fixture(ipl_worked, "index_points_to_lines_worked_example",
  "synthetic; the worked example in algorithms/index_points_to_lines.md",
  "two straight flowlines with vertices only at their ends, in row order 9, 10 and byte order 10, 9",
  c("G-6", "D-1"))

fixture(ipl_points(list(c(10, 25), c(60, 50), c(1000, 1000))),
  "index_points_to_lines_worked_example_points",
  "synthetic; the points of the worked example in algorithms/index_points_to_lines.md",
  "a point 10 m from one flowline, a point between two flowlines, a point beyond search_radius of both",
  c("G-6", "G-9"))

fixture(ipl_points(list(c(10, 25), c(60, 50), c(1000, 1000)))[0, ],
  "index_points_to_lines_zero_points",
  "index_points_to_lines_worked_example_points with no rows",
  "zero points: zero rows, typed",
  "I-11")

# Ties (SPEC D-10, G-7), three groups 1000 m apart, one point each. Exact:
# the point (50, 50) is 50 m from 9 (x = 100) and from 10 (x = 0), integer
# coordinates; 9 first in row order, 10 first in byte order. Near: the point
# (1000, 50) is 5 m from 19 and 5.4 m from 110, both 5 rounded to tie_tol;
# 110, the farther, comes first in byte order. Outside: the point (2000, 50)
# is 5 m from 21 and 6 m from 20, 5 and 6 rounded, so 21 comes first though
# 20 comes first in byte order.
fixture(ipl_lines(c(9L, 10L, 19L, 110L, 21L, 20L), list(
  c(100, 100, 100, 0),
  c(0, 100, 0, 0),
  c(1005, 100, 1005, 0),
  c(994.6, 100, 994.6, 0),
  c(2005, 100, 2005, 0),
  c(1994, 100, 1994, 0))),
  "index_points_to_lines_ties",
  "synthetic (SPEC G-7 ties for point-to-line matching)",
  "an exact tie at 50 m where row order and byte order disagree; a near tie at 5 m and 5.4 m inside tie_tol; 5 m and 6 m, outside tie_tol",
  c("D-1", "D-10", "G-7"))

fixture(ipl_points(list(c(50, 50), c(1000, 50), c(2000, 50))),
  "index_points_to_lines_ties_points",
  "synthetic; one point per tie group of index_points_to_lines_ties",
  "a point equidistant from two flowlines, a point in a near tie, a point outside tie_tol",
  c("D-10", "G-7"))

# Projection against nearest vertex (SPEC G-6, G-7, G-8). 2 runs from (0, 0)
# to (1000, 0) with no other vertex; 1 runs from (605, 30) to (645, 30)
# through (625, 30). The point (625, 10) projects 10 m onto 2, at 625 m of
# 1000 (measure 37.5), and 20 m onto 1, at its middle vertex (measure 50).
# Without precision, no vertex of 2 is within 300 m, so 1 is the only
# candidate. With precision = 300, 2 is cut into four 250 m segments; its
# vertex (500, 0) is 125.4 m away, nearer than 300, so 2 is a candidate, and
# it wins on projected distance though the nearest densified vertex, (625,
# 30), is on 1.
fixture(ipl_lines(c(2L, 1L), list(
  c(0, 0, 1000, 0),
  c(605, 30, 625, 30, 645, 30))),
  "index_points_to_lines_projection",
  "synthetic (SPEC G-7, a nearest densified vertex on one line and a nearer projection on another)",
  "a long segment with no vertex near the point and a short line with a vertex near it: projection picks the long segment once precision makes it a candidate",
  c("G-6", "G-7", "G-8"))

fixture(ipl_points(list(c(625, 10))),
  "index_points_to_lines_projection_points",
  "synthetic; the point of index_points_to_lines_projection",
  "one point 10 m from a long segment's interior and 20 m from a short line's vertex",
  c("G-6", "G-7"))

# aggregate_ids (ROADMAP §2), in NHDPlus names. 1 (0, 200) to (0, 100) and 2
# (0, 100) to (0, 0) carry reachcode A, measures 50 to 100 and 0 to 50; 3
# (100, 100) to (0, 100), a tributary joining at (0, 100), carries B, 0 to
# 100. The first point (10, 95) is 5 m from 3, 10 m from 2, and 11.18 m from
# 1; the second (-10, 100) is 10 m from the confluence vertex (0, 100), the
# outlet of 1 and of 3 and the inlet of 2, and nearer no interior: an exact
# tie at a shared vertex, which SPEC G-9 gives to 2 at id_measure 100.
fixture(sf::st_sf(COMID = 1:3, REACHCODE = c("A", "A", "B"),
  FromMeas = c(50, 0, 0), ToMeas = c(100, 50, 100),
  geom = lines_5070(list(
    c(0, 200, 0, 100),
    c(0, 100, 0, 0),
    c(100, 100, 0, 100)))),
  "index_points_to_lines_aggregate",
  "synthetic, NHDPlus column names (COMID, REACHCODE, FromMeas, ToMeas)",
  "a tributary joining a two-flowline reachcode: a point nearer the tributary that aggregate_ids places on the reachcode; reachcode measures; a point equidistant from the confluence vertex on all three flowlines",
  c("G-6", "G-9", "D-10"))

fixture(ipl_points(list(c(10, 95), c(-10, 100))),
  "index_points_to_lines_aggregate_points",
  "synthetic; the points of index_points_to_lines_aggregate",
  "a point nearest a tributary near a confluence; a point whose nearest position on each of the three flowlines is the confluence vertex",
  c("G-6", "G-9", "D-10"))

# A divergence (SPEC D-10; algorithms/index_points_to_lines.md Edge cases):
# 1 runs from (0, 200) to (0, 100), where the minor channel 2 (divergence 2)
# leaves toward (-100, 0) and the main channel 3 (divergence 1) toward
# (100, 0). The point (0, 90), just below the split, is 7.07 m from each
# channel at id_measure 95, an exact tie in the float64 arithmetic, and 10 m
# from 1; byte order, not divergence, puts it on 2.
fixture(ipl_lines(1:3, list(
  c(0, 200, 0, 100),
  c(0, 100, -100, 0),
  c(0, 100, 100, 0)), divergence = c(0L, 2L, 1L)),
  "index_points_to_lines_divergence",
  "synthetic; a flowline splitting into a main and a minor channel at one vertex",
  "two flowlines leaving one vertex: a point just below it is an exact tie, decided by byte order, not divergence",
  c("D-1", "D-10"))

fixture(ipl_points(list(c(0, 90))),
  "index_points_to_lines_divergence_points",
  "synthetic; the point of index_points_to_lines_divergence",
  "one point equidistant from two channels just below a divergence",
  c("D-10"))

# S-6, ROADMAP §4: 2 is a zero-length line at (50, 50), 5 m from the point
# (45, 50); 1 runs down x = 0, 45 m away. The point is placed on 2 at
# id_measure 0 with a warning.
fixture(ipl_lines(1:2, list(
  c(0, 100, 0, 0),
  c(50, 50, 50, 50))),
  "index_points_to_lines_zero_length",
  "synthetic",
  "a zero-length flowline nearest the point: id_measure 0 and a warning",
  "S-6")

fixture(ipl_points(list(c(45, 50))),
  "index_points_to_lines_zero_length_points",
  "synthetic; the point of index_points_to_lines_zero_length",
  "one point 5 m from a zero-length flowline",
  "S-6")

# G-10: 1 is a MULTILINESTRING of two parts, (0, 200) to (0, 100) and (0, 100)
# to (0, 0), read as one line through the parts in order; 2 is a
# single-part MULTILINESTRING. The point (10, 150) is 10 m from 1 at 50 m of
# 200 (measure 75).
mls <- function(...) sf::st_multilinestring(lapply(list(...), function(m)
  matrix(m, ncol = 2, byrow = TRUE)))
fixture(sf::st_sf(id = 1:2, geom = sf::st_sfc(
  mls(c(0, 200, 0, 100), c(0, 100, 0, 0)),
  mls(c(100, 200, 100, 0)), crs = 5070)),
  "index_points_to_lines_multipart",
  "synthetic",
  "a two-part MULTILINESTRING read as one line, with a warning; a single-part MULTILINESTRING read as its LINESTRING",
  "G-10")

fixture(ipl_points(list(c(10, 150))),
  "index_points_to_lines_multipart_points",
  "synthetic; the point of index_points_to_lines_multipart",
  "one point 10 m from a two-part flowline",
  "G-10")

# CRS fixtures (SPEC G-4, G-5): the worked example in EPSG:4326, and with no
# CRS; its points in EPSG:4326 and with no CRS.
fixture(sf::st_transform(ipl_worked, 4326), "index_points_to_lines_geographic",
  "index_points_to_lines_worked_example transformed to EPSG:4326, WGS 84",
  "a geographic CRS: R warns points_crs_geographic_degrees and reads search_radius in degrees; Python raises points_crs_geographic",
  "G-4")

fixture(sf::st_transform(ipl_points(list(c(10, 25), c(60, 50), c(1000, 1000))), 4326),
  "index_points_to_lines_geographic_points",
  "index_points_to_lines_worked_example_points transformed to EPSG:4326, WGS 84",
  "points in a geographic CRS",
  "G-4")

fixture(sf::st_set_crs(ipl_worked, NA), "index_points_to_lines_no_crs",
  "index_points_to_lines_worked_example with no CRS",
  "no CRS: R reads the coordinates as meters; Python raises index_crs_missing",
  "G-4")
if (build("index_points_to_lines_no_crs"))
  index$index_points_to_lines_no_crs$geometry <- "no CRS"

fixture(sf::st_set_crs(ipl_points(list(c(10, 25), c(60, 50), c(1000, 1000))), NA),
  "index_points_to_lines_no_crs_points",
  "index_points_to_lines_worked_example_points with no CRS",
  "points with no CRS",
  "G-4")
if (build("index_points_to_lines_no_crs_points"))
  index$index_points_to_lines_no_crs_points$geometry <- "no CRS"

# Longitude and latitude with no CRS on both (hydro H-02, H-04). 9 runs east
# along y = 35.900 and 10 along y = 35.903, from x = -78.91 to -78.89 with a
# vertex at -78.90. The point (-78.900, 35.9005) is 0.0005 degree from 9 and
# 0.0025 from 10, both within the default search_radius read as coordinate
# units, and both round to 0 units, where byte order puts 10 first; 1.3.0
# chose 9, the nearer, at measure 50.
fixture(sf::st_sf(id = c(9L, 10L), geom = sf::st_sfc(lapply(list(
  c(-78.91, 35.900, -78.90, 35.900, -78.89, 35.900),
  c(-78.91, 35.903, -78.90, 35.903, -78.89, 35.903)),
  function(xy) sf::st_linestring(matrix(xy, ncol = 2, byrow = TRUE))))),
  "index_points_to_lines_no_crs_lonlat",
  "synthetic; two flowlines in longitude and latitude with no CRS",
  "longitude and latitude with no CRS: R reads them as meters and ranks on the unrounded offset, choosing the nearer of two flowlines within one unit",
  c("G-4", "D-10"))
if (build("index_points_to_lines_no_crs_lonlat"))
  index$index_points_to_lines_no_crs_lonlat$geometry <- "no CRS"

fixture(sf::st_set_crs(ipl_points(list(c(-78.900, 35.9005))), NA),
  "index_points_to_lines_no_crs_lonlat_points",
  "synthetic; one point in longitude and latitude with no CRS",
  "a point 0.0005 degree from one flowline and 0.0025 from another",
  c("G-4", "D-10"))
if (build("index_points_to_lines_no_crs_lonlat_points"))
  index$index_points_to_lines_no_crs_lonlat_points$geometry <- "no CRS"

# Points that are not points (G-10): the worked example's lines.
fixture(sf::st_sf(geom = sf::st_geometry(ipl_worked)),
  "index_points_to_lines_points_not_points",
  "index_points_to_lines_worked_example geometry as the points",
  "lines given as points: raises points_geometry_invalid",
  "G-10")

# Points stored as MULTIPOINT (G-10): the worked example's points, each a
# MULTIPOINT of one point, as GDAL also reads back a GeoPackage layer that
# mixes POINT and MULTIPOINT.
fixture(sf::st_cast(ipl_points(list(c(10, 25), c(60, 50), c(1000, 1000))), "MULTIPOINT"),
  "index_points_to_lines_points_multipoint",
  "index_points_to_lines_worked_example_points cast to MULTIPOINT",
  "MULTIPOINT given as points: raises points_geometry_invalid naming every position",
  "G-10")

# Real network (SPEC G-4, ROADMAP M6): thirteen points beside new_hope
# flowlines, every 60th row from row 10, each 30 m to the left of the
# midpoint of the segment that starts at its flowline's middle vertex (so
# away from the flowline's ends), rounded to the meter, in EPSG:5070; the same
# points in EPSG:2264, NAD83 / North Carolina (ftUS), for the state-plane
# case against index_points_to_lines_new_hope_state_plane.
#
# The network is inst/extdata/new_hope.gpkg with REACHCODE as aggregate_id, so
# FromMeas and ToMeas are measures along the aggregate_id the function reads
# (NHDPlus V2 User Guide); the new_hope fixture carries mainstemid with the
# reachcode measures, which would label reach percents as mainstem measures.
# Its rows and geometry are those of new_hope, in the same order.
ipl_nh <- local({
  x <- sf::read_sf(file.path("inst", "extdata", "new_hope.gpkg"))
  x <- x[, c("COMID", "REACHCODE", "LENGTHKM", "FromMeas", "ToMeas")]
  x <- sf::st_zm(sf::st_cast(x, "LINESTRING", warn = FALSE))
  sf::st_transform(x, 5070)
})

stopifnot(identical(ipl_nh$COMID, nh$COMID))

fixture(ipl_nh, "index_points_to_lines_new_hope",
  "inst/extdata/new_hope.gpkg, columns COMID, REACHCODE, LENGTHKM, FromMeas, ToMeas, LINESTRING with no Z or M, EPSG:5070; the rows of new_hope in its order",
  "a real network whose aggregate_id, REACHCODE, is the one FromMeas and ToMeas measure along",
  c("G-6", "G-9"))

fixture(sf::st_transform(ipl_nh, 2264), "index_points_to_lines_new_hope_state_plane",
  "index_points_to_lines_new_hope transformed to EPSG:2264, NAD83 / North Carolina (ftUS)",
  "the same network in a feet-based state plane zone; exact-factor unit conversion against the EPSG:5070 copy",
  c("G-2", "G-4"))
ipl_nh_points <- local({
  rows <- seq(10, nrow(nh), by = 60)

  pts <- lapply(rows, function(r) {
    xy <- sf::st_coordinates(sf::st_geometry(nh)[r])[, 1:2, drop = FALSE]
    k <- max(1, floor(nrow(xy) / 2))
    a <- xy[k, ]
    b <- xy[k + 1, ]
    d <- (b - a) / sqrt(sum((b - a)^2))
    round((a + b) / 2 + 30 * c(-d[2], d[1]))
  })

  ipl_points(pts)
})

fixture(ipl_nh_points, "index_points_to_lines_new_hope_points",
  "synthetic; thirteen points 30 m beside new_hope flowlines (every 60th row from row 10, the segment after the middle vertex), EPSG:5070",
  "points beside a real network, in meters",
  "G-6")

fixture(sf::st_transform(ipl_nh_points, 2264), "index_points_to_lines_new_hope_points_state_plane",
  "index_points_to_lines_new_hope_points transformed to EPSG:2264, NAD83 / North Carolina (ftUS)",
  "the same points in a feet-based state plane zone, against new_hope_state_plane",
  c("G-2", "G-4"))
