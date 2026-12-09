# Function fixtures: get_node (algorithms/get_node.md). Sourced by
# make_fixtures.R with fixture() and build() in scope. The cases also reuse
# make_attribute_topology_worked_example, _multilinestring, _own_start,
# _shape, _geographic, _no_crs, _zero_rows, _empty_geometry, _points, and
# _no_geometry, and new_hope.

gn_m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)

# A layer that mixes LINESTRING and MULTILINESTRING, its geometry type
# GEOMETRY: 1 a line, 2 two parts whose first ends near nothing, 3 a line.
# R's read_sf() promotes the layer to MULTILINESTRING; Python reads the mix.
fixture(sf::st_sf(id = 1:3, geom = sf::st_sfc(
  sf::st_linestring(gn_m(0, 0, 0, 100)),
  sf::st_multilinestring(list(gn_m(50, -100, 50, -50), gn_m(10, 10, 0, 100))),
  sf::st_linestring(gn_m(0, 100, 0, 200)), crs = 5070)),
  "get_node_mixed",
  "synthetic",
  "a layer that mixes LINESTRING and MULTILINESTRING: the first point of the first part and the last point of the last part of each",
  "G-10")

# Lines with Z in EPSG:5070: the points returned are x and y only.
fixture(sf::st_sf(id = 1:2, geom = sf::st_sfc(
  sf::st_linestring(matrix(c(0, 0, 10, 0, 100, 20), ncol = 3, byrow = TRUE)),
  sf::st_linestring(matrix(c(0, 100, 20, 100, 200, 35), ncol = 3, byrow = TRUE)),
  crs = 5070)),
  "get_node_xyz",
  "synthetic, lines with Z",
  "lines with Z: the start and end points are two-dimensional, Z not returned")
