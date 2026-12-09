# Function fixtures: rename_geometry (algorithms/rename_geometry.md). Sourced
# by make_fixtures.R with fixture() and build() in scope. The cases also reuse
# make_attribute_topology_shape, _zero_rows, and _no_geometry.

# The worked example: three points in EPSG:5070 with an integer and a text
# attribute, the geometry column stored as geom.
rg_points <- sf::st_sf(a = 1:3, b = c("x", "y", "z"),
  geom = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(100, 0)),
    sf::st_point(c(100, 100)), crs = 5070))

fixture(rg_points, "rename_geometry_worked_example",
  "synthetic; the worked example in algorithms/rename_geometry.md",
  "a geometry column renamed: the attributes, points, and CRS pass through",
  c("G-14", "D-14"))

# The worked example with its geometry column stored as geometry, the name
# both harnesses read it under, so renaming it to geometry is a no-op in R and
# in Python.
fixture(rg_points, "rename_geometry_geometry",
  "rename_geometry_worked_example with its geometry column named geometry",
  "a geometry column already named geometry: renamed to its own name, the table unchanged",
  "G-14", layer_options = "GEOMETRY_NAME=geometry")
