# Function fixtures: dissolve_polygons (algorithms/dissolve_polygons.md).
# Sourced by make_fixtures.R with fixture() and build() in scope. The
# synthetic fixtures store their geometry as geometry and the Walker Lake one
# as geom, so the cases check that the result keeps the input's geometry name
# (G-14). The cases also reuse make_attribute_topology_no_geometry.

dp_m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
dp_square <- function(x0, y0, s = 100) {
  sf::st_polygon(list(dp_m(x0, y0, x0 + s, y0, x0 + s, y0 + s, x0, y0 + s, x0, y0)))
}
dp_ring <- function(x0, y0, s) dp_m(x0, y0, x0, y0 + s, x0 + s, y0 + s, x0 + s, y0, x0, y0)

# The worked example: group b is two squares that share an edge, group a two
# squares of equal area 100 m apart, the farther one first. b is listed first,
# so it comes first.
fixture(sf::st_sf(grp = c("b", "a", "b", "a"), geometry = sf::st_sfc(
  dp_square(0, 0), dp_square(500, 0), dp_square(100, 0), dp_square(300, 0),
  crs = 5070)),
  "dissolve_polygons_squares",
  "synthetic; the worked example in algorithms/dissolve_polygons.md",
  "groups in first-appearance order, a shared edge dissolved, two disjoint parts kept, the largest-part tie",
  c("D-14", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Holes: a square with holes of 100, 400 (the threshold of one case), and
# 10000 square meters; four rectangles whose union encloses a 100 square meter
# hole; and a lake of 40000 square meters with an island of 10000.
fixture(sf::st_sf(grp = c("h", "r", "r", "r", "r", "i"), geometry = sf::st_sfc(
  sf::st_polygon(list(dp_m(0, 0, 1000, 0, 1000, 1000, 0, 1000, 0, 0),
    dp_ring(100, 100, 10), dp_ring(300, 300, 20), dp_ring(600, 600, 100))),
  sf::st_polygon(list(dp_m(2000, 0, 2030, 0, 2030, 10, 2000, 10, 2000, 0))),
  sf::st_polygon(list(dp_m(2000, 20, 2030, 20, 2030, 30, 2000, 30, 2000, 20))),
  sf::st_polygon(list(dp_m(2000, 10, 2010, 10, 2010, 20, 2000, 20, 2000, 10))),
  sf::st_polygon(list(dp_m(2020, 10, 2030, 10, 2030, 20, 2020, 20, 2020, 10))),
  sf::st_multipolygon(list(
    list(dp_m(3000, 0, 3300, 0, 3300, 300, 3000, 300, 3000, 0), dp_ring(3050, 50, 200)),
    list(dp_m(3100, 100, 3200, 100, 3200, 200, 3100, 200, 3100, 100)))),
  crs = 5070)),
  "dissolve_polygons_holes",
  "synthetic; holes of known area in EPSG:5070",
  "holes below, at, and above max_hole_area; a hole made by the union; an island in a filled lake",
  c("G-2", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Two 100 m squares 2 m apart: a gap_tolerance of 5 m closes the gap, 0.9 m
# does not.
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(
  dp_square(0, 0), dp_square(102, 0), crs = 5070)),
  "dissolve_polygons_gap",
  "synthetic; two squares 2 m apart in EPSG:5070",
  "the expand-contract gap step at 30 segments per quarter circle, closing and not closing a gap",
  c("G-2", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# The same kinds of holes and gap in feet (EPSG:2264, North Carolina state
# plane, US survey feet): holes of 100 and 400 square feet (9.29 and 37.16
# square meters), and two 100 ft squares 4 ft apart.
fixture(sf::st_sf(grp = c("h", "g", "g"), geometry = sf::st_sfc(
  sf::st_polygon(list(dp_m(0, 0, 1000, 0, 1000, 1000, 0, 1000, 0, 0),
    dp_ring(100, 100, 10), dp_ring(300, 300, 20))),
  dp_square(2000, 0), dp_square(2104, 0),
  crs = 2264)),
  "dissolve_polygons_feet",
  "synthetic; holes and a gap in EPSG:2264 (US survey feet)",
  "max_hole_area in square meters and gap_tolerance in meters, converted by the CRS's exact factor",
  c("G-2", "G-4"), layer_options = "GEOMETRY_NAME=geometry")

# A missing group value and an integer group column: grp a, NA, a, NA and
# code 2, 1, 2, 1, each its group's values first appearing in that order.
fixture(sf::st_sf(grp = c("a", NA, "a", NA), code = c(2L, 1L, 2L, 1L),
  geometry = sf::st_sfc(dp_square(0, 0, 10), dp_square(20, 0, 10),
    dp_square(10, 0, 10), dp_square(40, 0, 10), crs = 5070)),
  "dissolve_polygons_groups",
  "synthetic; a text group column with missing values and an integer one",
  "a missing group value is a group of its own; an integer group column keeps its type; first-appearance order",
  c("D-14"), layer_options = "GEOMETRY_NAME=geometry")

# Zero rows with a group column.
fixture(sf::st_sf(grp = "a", geometry = sf::st_sfc(dp_square(0, 0), crs = 5070))[0, ],
  "dissolve_polygons_zero_rows",
  "synthetic; zero rows with a text group column",
  "I-11: zero rows in, zero rows out with the group column",
  c("I-11"), layer_options = "GEOMETRY_NAME=geometry")

# Stops: a polygon of no area emptied as check_valid() returns it, beside a
# square; a line beside a square.
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(dp_square(0, 0), sf::st_polygon(), crs = 5070)),
  "dissolve_polygons_empty",
  "synthetic; a square and POLYGON EMPTY, as check_valid() returns a polygon of no area",
  "an empty polygon stops (G-13)",
  c("G-13"), layer_options = "GEOMETRY_NAME=geometry")

fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(dp_square(0, 0),
  sf::st_linestring(dp_m(0, 0, 100, 100)), crs = 5070)),
  "dissolve_polygons_not_polygon",
  "synthetic; a square and a line in one layer",
  "a feature that is not a polygon stops",
  c("G-10"), layer_options = "GEOMETRY_NAME=geometry")

# Two adjacent one-degree squares in longitude and latitude, and two adjacent
# squares with no CRS (GDAL writes an undefined Cartesian CRS).
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(
  dp_square(-90, 40, 1), dp_square(-89, 40, 1), crs = 4326)),
  "dissolve_polygons_geographic",
  "synthetic; two adjacent one-degree squares in EPSG:4326",
  "a geographic working CRS: R warns and works in degrees for one release, Python raises",
  c("G-4", "G-5"), layer_options = "GEOMETRY_NAME=geometry")

fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(dp_square(0, 0), dp_square(100, 0))),
  "dissolve_polygons_no_crs",
  "synthetic; two adjacent squares with no CRS (GDAL writes an undefined Cartesian CRS)",
  "no CRS: R warns and reads meters for one release with work_crs NULL; a work_crs stops; Python raises",
  c("G-4", "G-5"), layer_options = "GEOMETRY_NAME=geometry")

# The Walker Lake catchments in EPSG:5070, each labelled with the outlet of
# the basin it drains to, as the roxygen example labels them; the geometry
# stays geom, its name in inst/extdata/walker_cats.gpkg.
if (build("dissolve_polygons_walker")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  dp_cats <- sf::read_sf(file.path("inst", "extdata", "walker_cats.gpkg"))
  dp_fl <- sf::read_sf(file.path("inst", "extdata", "walker.gpkg"))
  dp_outlets <- c(5329365, 5329313, 5329303)
  dp_basins <- navigate_network_dfs(dp_fl, dp_outlets, reset = FALSE, direction = "up")
  dp_cats$basin <- NA_character_
  for (i in seq_along(dp_basins)) {
    dp_cats$basin[dp_cats$featureid %in% unlist(dp_basins[[i]])] <- as.character(dp_outlets[i])
  }
  dp_cats <- dp_cats[!is.na(dp_cats$basin), ]
  dp_cats <- sf::st_transform(sf::st_sf(featureid = dp_cats$featureid, basin = dp_cats$basin,
    geom = sf::st_geometry(dp_cats)), 5070)
  fixture(dp_cats, "dissolve_polygons_walker",
    "inst/extdata/walker_cats.gpkg in EPSG:5070 with featureid, a basin column from the roxygen example (the outlet each catchment drains to through navigate_network_dfs on inst/extdata/walker.gpkg), and its geometry as geom",
    "a real catchment coverage dissolved by basin, with and without the gap step; the geometry name kept",
    c("G-2", "G-14"))
}
