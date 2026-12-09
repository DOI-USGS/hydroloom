# Function fixtures: st_compatibalize (algorithms/st_compatibalize.md). Sourced
# by make_fixtures.R with fixture() and build() in scope. The cases also reuse
# rename_geometry_worked_example, rename_geometry_geometry,
# make_attribute_topology_shape, _zero_rows, _no_crs, and _no_geometry.

# The second table of the worked example: one point in NAD83 / UTM zone 14N,
# a CRS other than EPSG:5070 by design, stored as geometry, the name both
# harnesses read it under. Only its CRS and geometry column name are read.
fixture(sf::st_sf(site = "a",
  geometry = sf::st_sfc(sf::st_point(c(500000, 2500000)), crs = 26914)),
  "st_compatibalize_utm",
  "synthetic; sf2 of the worked example in algorithms/st_compatibalize.md",
  "a second table in EPSG:26914 whose CRS and geometry column name sf1 takes",
  c("G-14"), layer_options = "GEOMETRY_NAME=geometry")

# The worked example's points with no CRS (GDAL writes an undefined Cartesian
# CRS), stored as geometry: sf2 for the no-CRS cases.
fixture(sf::st_sf(a = 1:3, b = c("x", "y", "z"),
  geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(100, 0)),
    sf::st_point(c(100, 100)))),
  "st_compatibalize_no_crs",
  "rename_geometry_worked_example with no CRS (GDAL writes an undefined Cartesian CRS), stored as geometry",
  "a second table with no CRS: passes with an sf1 that has none, stops with one that has one",
  c("G-4", "G-14"), layer_options = "GEOMETRY_NAME=geometry")
