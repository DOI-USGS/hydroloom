# Function fixtures: check_valid (algorithms/check_valid.md). Sourced by
# make_fixtures.R with fixture() and build() in scope. Every fixture stores its
# geometry as geometry, the name both harnesses read it under, so the cases
# check geometry_name. The cases also reuse make_attribute_topology_zero_rows
# and make_attribute_topology_no_geometry.

cv_m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
cv_square <- function(x0, y0, s = 10) {
  sf::st_polygon(list(cv_m(x0, y0, x0 + s, y0, x0 + s, y0 + s, x0, y0 + s, x0, y0)))
}

# The worked example: a valid square, a bowtie, a square with a spike, a square
# with a collinear vertex and a hole, a multipolygon of one part, and a
# polygon of no area.
fixture(sf::st_sf(a = 1:6, geometry = sf::st_sfc(
  cv_square(0, 0),
  sf::st_polygon(list(cv_m(20, 0, 30, 10, 30, 0, 20, 10, 20, 0))),
  sf::st_polygon(list(cv_m(40, 0, 50, 0, 50, 10, 50, 20, 50, 10, 40, 10, 40, 0))),
  sf::st_polygon(list(cv_m(60, 0, 65, 0, 70, 0, 70, 10, 60, 10, 60, 0),
    cv_m(62, 2, 62, 8, 68, 8, 68, 2, 62, 2))),
  sf::st_multipolygon(list(list(cv_m(80, 0, 90, 0, 90, 10, 80, 10, 80, 0)))),
  sf::st_polygon(list(cv_m(100, 0, 110, 0, 105, 0, 100, 0))),
  crs = 5070)),
  "check_valid_polygons",
  "synthetic; the worked example in algorithms/check_valid.md",
  "valid and invalid polygons: reorientation, repair of a bowtie and a spike, a collinear vertex removed, a one-part multipolygon demoted, a polygon of no area emptied",
  c("G-13", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Polygons beside collections and a line: the highest dimension is polygon, a
# collection keeps its polygon parts, and a feature with none is emptied.
fixture(sf::st_sf(a = 1:6, geometry = sf::st_sfc(
  cv_square(0, 0),
  sf::st_geometrycollection(list(cv_square(20, 0), sf::st_linestring(cv_m(20, 0, 25, 5)))),
  sf::st_geometrycollection(list(sf::st_linestring(cv_m(40, 0, 45, 5)))),
  sf::st_linestring(cv_m(60, 0, 65, 5)),
  sf::st_multipolygon(list(list(cv_m(80, 0, 90, 0, 90, 10, 80, 10, 80, 0)),
    list(cv_m(100, 0, 110, 0, 110, 10, 100, 10, 100, 0)))),
  sf::st_polygon(),
  crs = 5070)),
  "check_valid_collections",
  "synthetic; mixed geometry types in one layer",
  "the highest dimension of the input kept: collection parts of that dimension, an empty geometry for a feature with none, every row kept",
  c("G-13", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Lines: a collinear and a repeated vertex removed, a line of no length
# emptied, a one-part multilinestring demoted, a two-part one kept, and a line
# that doubles back kept.
fixture(sf::st_sf(a = 1:6, geometry = sf::st_sfc(
  sf::st_linestring(cv_m(0, 0, 1, 1, 2, 2, 3, 0)),
  sf::st_linestring(cv_m(10, 0, 11, 1, 11, 1, 13, 0)),
  sf::st_linestring(cv_m(20, 0, 20, 0)),
  sf::st_multilinestring(list(cv_m(30, 0, 31, 1, 33, 0))),
  sf::st_multilinestring(list(cv_m(40, 0, 41, 1), cv_m(42, 2, 43, 3))),
  sf::st_linestring(cv_m(50, 0, 52, 0, 51, 0, 53, 3)),
  crs = 5070)),
  "check_valid_lines",
  "synthetic; lines and multilinestrings",
  "lines: repeated and collinear vertices removed, a line of no length emptied, one-part multilinestrings demoted",
  c("G-13", "G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Lines with Z: the result is two-dimensional.
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(
  sf::st_linestring(matrix(c(0, 0, 10, 1, 1, 20, 3, 0, 30), ncol = 3, byrow = TRUE)),
  sf::st_linestring(matrix(c(10, 0, 5, 12, 2, 6), ncol = 3, byrow = TRUE)),
  crs = 5070)),
  "check_valid_lines_z",
  "synthetic; lines with Z",
  "Z dropped: the result has X and Y only",
  c("G-14"), layer_options = "GEOMETRY_NAME=geometry")

# Points: a point, a one-part multipoint demoted, a two-part multipoint kept.
fixture(sf::st_sf(a = 1:3, geometry = sf::st_sfc(
  sf::st_point(c(0, 0)),
  sf::st_multipoint(cv_m(10, 0)),
  sf::st_multipoint(cv_m(20, 0, 21, 1)),
  crs = 5070)),
  "check_valid_points",
  "synthetic; points and multipoints",
  "points pass through; a one-part multipoint becomes a point",
  c("G-14"), layer_options = "GEOMETRY_NAME=geometry")

# A bowtie and a square in longitude and latitude: validity and repair on the
# plane, as in a projected CRS.
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(
  sf::st_polygon(list(cv_m(-90, 40, -89, 41, -89, 40, -90, 41, -90, 40))),
  sf::st_polygon(list(cv_m(-88, 40, -87, 40, -87, 41, -88, 41, -88, 40))),
  crs = 4326)),
  "check_valid_geographic",
  "synthetic; a bowtie and a square in EPSG:4326",
  "repair on the plane in a geographic CRS: both triangles of the bowtie kept",
  c("G-4", "G-13"), layer_options = "GEOMETRY_NAME=geometry")

# The bowtie and square of check_valid_polygons with no CRS (GDAL writes an
# undefined Cartesian CRS).
fixture(sf::st_sf(a = 1:2, geometry = sf::st_sfc(
  cv_square(0, 0),
  sf::st_polygon(list(cv_m(20, 0, 30, 10, 30, 0, 20, 10, 20, 0))))),
  "check_valid_no_crs",
  "synthetic; check_valid_polygons rows 1 and 2 with no CRS (GDAL writes an undefined Cartesian CRS)",
  "no CRS: repaired and returned with none; out_prj stops",
  c("G-4", "G-13"), layer_options = "GEOMETRY_NAME=geometry")

# New Hope's flowlines, valid LINESTRINGs in EPSG:5070, with COMID only, stored
# as geometry: a real network passes through with its coordinates. The other
# columns are left out, since check_valid() does not align names and the
# harness reads a numeric identifier column of an unaligned table as an I-1
# problem.
if (build("check_valid_new_hope")) {
  cv_nh <- sf::read_sf(file.path(out_dir, "new_hope.gpkg"))
  cv_nh <- sf::st_sf(COMID = cv_nh$COMID, geometry = sf::st_geometry(cv_nh))
  fixture(cv_nh, "check_valid_new_hope",
    "new_hope fixture with COMID and its geometry only, stored as geometry",
    "a real network of valid lines: coordinates unchanged",
    c("G-12", "G-14"), layer_options = "GEOMETRY_NAME=geometry")
}
