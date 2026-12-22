# Function fixtures: fix_flowdir (algorithms/fix_flowdir.md). Sourced by
# make_fixtures.R with fixture() and build() in scope. The cases also reuse
# make_attribute_topology_worked_example (no toid), _zero_rows, _geographic,
# sort_chain (no geometry), and new_hope.

ff_m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)

ff_lines <- function(...) sf::st_sfc(lapply(list(...), function(x) sf::st_linestring(x)), crs = 5070)

# Eleven flowlines in EPSG:5070. 1 and 4 flow to 2, 2 and 8 to the outlet 3;
# 7 flows to the outlet 6, whose toid 99 is no id (I-4); 10 and 11 flow to
# the outlet 9, 10 first in row order and not touching it; 5 stands alone.
# Stored upstream: 2, 4, and 6. 8 ends on the interior of 3.
ff_network <- sf::st_sf(
  id = 1:11,
  toid = c(2L, 3L, 0L, 2L, 0L, 99L, 6L, 3L, 0L, 9L, 9L),
  geom = ff_lines(
    ff_m(0, 300, 0, 200),
    ff_m(0, 100, 0, 200),
    ff_m(0, 100, 0, 0),
    ff_m(0, 200, 100, 300),
    ff_m(500, 100, 500, 0),
    ff_m(300, 0, 300, 100),
    ff_m(300, 200, 300, 100),
    ff_m(-100, 50, 0, 50),
    ff_m(700, 100, 700, 0),
    ff_m(800, 300, 750, 250),
    ff_m(700, 200, 700, 100)))

fixture(ff_network,
  "fix_flowdir_network",
  "synthetic",
  "flowlines stored downstream and upstream: a headwater, a middle flowline, outlets with toid 0 and with a toid that is no id, an outlet whose first upstream flowline does not touch it, a tributary ending on the interior of its downstream flowline, and a flowline with no neighbor",
  "I-4")

# MULTILINESTRING flowlines: 1 two parts stored upstream (parts and
# coordinates reversed), 3 two parts stored downstream, both flowing to the
# outlet 2.
fixture(sf::st_sf(id = 1:3, toid = c(2L, 0L, 2L), geom = sf::st_sfc(
  sf::st_multilinestring(list(ff_m(0, 200, 0, 250), ff_m(0, 250, 0, 300))),
  sf::st_multilinestring(list(ff_m(0, 200, 0, 100))),
  sf::st_multilinestring(list(ff_m(100, 300, 50, 250), ff_m(50, 250, 0, 200))),
  crs = 5070)),
  "fix_flowdir_multilinestring",
  "synthetic",
  "two-part flowlines: one stored upstream, whose reversal puts the parts and their coordinates in reverse order, and one stored downstream",
  "G-10")

# A flownetwork: 2 splits to 3 and 4, two rows for 2.
fixture(sf::st_sf(id = c(1L, 2L, 2L, 3L, 4L), toid = c(2L, 3L, 4L, 0L, 0L),
  geom = ff_lines(
    ff_m(0, 300, 0, 200),
    ff_m(0, 200, 0, 100),
    ff_m(0, 200, 0, 100),
    ff_m(0, 100, 100, 0),
    ff_m(0, 100, -100, 0))),
  "fix_flowdir_flownetwork",
  "synthetic",
  "a flownetwork: 1 flows to 2, which has two rows, one per path below its split",
  "I-6")

# 1 a line to 2, whose geometry is empty; 3 a point flowing to 1.
fixture(sf::st_sf(id = 1:3, toid = c(2L, 0L, 1L), geom = sf::st_sfc(
  sf::st_linestring(ff_m(0, 200, 0, 100)),
  sf::st_linestring(),
  sf::st_point(c(0, 300)), crs = 5070)),
  "fix_flowdir_geometry_invalid",
  "synthetic",
  "a flowline with empty geometry, a point among the flowlines, and a flowline whose downstream flowline has empty geometry",
  "G-10")

# fn_list pairs: flowline 2 of fix_flowdir_network stored each way, the
# flowline below it, and the two above it.
fixture(sf::st_sf(id = 2L, toid = 3L, geom = ff_lines(ff_m(0, 200, 0, 100))),
  "fix_flowdir_fn_flowline",
  "fix_flowdir_network flowline 2 stored downstream",
  "the flowline of an fn_list pair, stored downstream")

fixture(sf::st_sf(id = 2L, toid = 3L, geom = ff_lines(ff_m(0, 100, 0, 200))),
  "fix_flowdir_fn_flowline_reversed",
  "fix_flowdir_network flowline 2",
  "the flowline of an fn_list pair, stored upstream")

fixture(sf::st_sf(id = 3L, toid = 0L, geom = ff_lines(ff_m(0, 100, 0, 0))),
  "fix_flowdir_fn_downstream",
  "fix_flowdir_network flowline 3",
  "the network of an fn_list pair: the flowline downstream")

fixture(sf::st_sf(id = c(1L, 4L), toid = 2L, geom = ff_lines(
  ff_m(0, 300, 0, 200), ff_m(100, 300, 0, 200))),
  "fix_flowdir_fn_upstream",
  "fix_flowdir_network flowlines 1 and 4, both stored downstream",
  "the network of an fn_list pair: two flowlines upstream, both ending at the flowline's start")
