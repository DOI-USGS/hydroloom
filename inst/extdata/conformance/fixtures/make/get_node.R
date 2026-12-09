# Function fixtures: get_node (algorithms/get_node.md). Sourced by
# make_fixtures.R with fixture() and build() in scope. The cases also reuse
# make_attribute_topology_worked_example, _multilinestring, _own_start,
# _shape, _geographic, _no_crs, _zero_rows, _empty_geometry, _points, and
# _no_geometry, and new_hope; _empty_geometry and _points carry an id, so
# their cases raise the _ids keys.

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

# The empty-geometry and points layers of make_attribute_topology with no
# attribute column: a table with no id, so get_node counts the features and
# gives the types (RULES B-2).
fixture(sf::st_sf(geom = sf::st_sfc(
  sf::st_linestring(gn_m(0, 0, 0, 100)),
  sf::st_linestring(),
  sf::st_linestring(gn_m(0, 100, 0, 200)), crs = 5070)),
  "get_node_empty_geometry_no_id",
  "make_attribute_topology_empty_geometry with no id column",
  "a table with no id whose second line has empty geometry: raises get_node_geometry_empty counting 1",
  c("G-13", "B-2"))

fixture(sf::st_sf(geom = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(0, 100)),
  crs = 5070)),
  "get_node_points_no_id",
  "make_attribute_topology_points with no id column",
  "points in place of lines in a table with no id: raises get_node_geometry_type_invalid giving POINT",
  c("G-10", "B-2"))

# The empty-geometry layer with its id under the NHDPlus name COMID: get_node
# aligns names before it reads id, so the stop names COMID 2 (RULES B-2, B-4).
fixture(sf::st_sf(COMID = 1:3, geom = sf::st_sfc(
  sf::st_linestring(gn_m(0, 0, 0, 100)),
  sf::st_linestring(),
  sf::st_linestring(gn_m(0, 100, 0, 200)), crs = 5070)),
  "get_node_empty_geometry_comid",
  "make_attribute_topology_empty_geometry with id named COMID",
  "a table whose id is under a source alias, the second line with empty geometry: raises get_node_geometry_empty_ids naming 2",
  c("G-13", "B-2", "B-4"))
