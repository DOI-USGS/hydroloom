# Function fixtures: index_points_to_waterbodies
# (algorithms/index_points_to_waterbodies.md). Sourced by make_fixtures.R with
# fixture(), build(), and lines_5070() in scope. Each case reads a waterbodies
# fixture as the first argument, a points fixture named in its `points`
# argument, and, where it has one, a flowlines fixture named in its `flines`
# argument. Every fixture is in EPSG:5070 in meters unless its name says
# otherwise, with integer coordinates except the near-tie point of
# index_points_to_waterbodies_shared_boundary_points at x = 99.6, so every
# distance is known by hand.

ipw_square <- function(x0, y0, x1, y1) {
  matrix(c(x0, y0, x1, y0, x1, y1, x0, y1, x0, y0), ncol = 2, byrow = TRUE)
}

ipw_waterbodies <- function(wbid, rings, crs = 5070) {
  sf::st_sf(wbid = wbid,
    geom = sf::st_sfc(lapply(rings, function(r) sf::st_polygon(r)), crs = crs))
}

ipw_points <- function(coords, crs = 5070) {
  sf::st_sf(geom = sf::st_sfc(lapply(coords, sf::st_point), crs = crs))
}

# The worked example: 10 is the square (0, 0) to (100, 100) and 9 the
# rectangle (300, 0) to (700, 100), in row order 10, 9. The first point
# (50, 50) is in 10, 50 m from each side; the second (150, 50) is 50 m from
# 10 and 150 m from 9; the third (500, 150) is 50 m above 9's top edge, whose
# vertices are 206 m away; the fourth (1000, 1000) is 949 m from 9.
ipw_worked <- ipw_waterbodies(c(10L, 9L), list(
  list(ipw_square(0, 0, 100, 100)),
  list(ipw_square(300, 0, 700, 100))))

ipw_worked_points <- ipw_points(list(c(50, 50), c(150, 50), c(500, 150), c(1000, 1000)))

fixture(ipw_worked, "index_points_to_waterbodies_worked_example",
  "synthetic; the worked example in algorithms/index_points_to_waterbodies.md",
  "two waterbodies, one with long edges whose vertices are far from the shore beside a point",
  c("G-6", "D-10"))

fixture(ipw_worked_points, "index_points_to_waterbodies_worked_example_points",
  "synthetic; the points of the worked example in algorithms/index_points_to_waterbodies.md",
  "a point in a waterbody, a point beside one, a point 50 m from an edge whose vertices are 206 m away, a point beyond search_radius",
  c("G-6", "D-10"))

fixture(ipw_worked_points[0, ], "index_points_to_waterbodies_zero_points",
  "index_points_to_waterbodies_worked_example_points with no rows",
  "zero points: zero rows, typed",
  "I-11")

# The worked example's flowlines, digitized downstream from x = 0 to x = 700
# along y = 50: 1 and 2 in 10 (topo_sort 5 and 3), 3 between the waterbodies
# with no wbid, 4 in 9. The outlet of 10 is 2 and of 9 is 4; a point in no
# waterbody matches no flowline, though 3's wbid is missing too.
fixture(sf::st_sf(id = 1:4, wbid = c(10L, 10L, NA, 9L), topo_sort = c(5L, 3L, 2L, 1L),
  geom = lines_5070(list(
    c(0, 50, 50, 50),
    c(50, 50, 100, 50),
    c(100, 50, 300, 50),
    c(300, 50, 700, 50)))),
  "index_points_to_waterbodies_worked_example_flowlines",
  "synthetic; the flowlines of the worked example in algorithms/index_points_to_waterbodies.md",
  "artificial paths through two waterbodies and a flowline between them with no wbid: the outlet is the lowest topo_sort carrying the wbid",
  "D-1")

# Outlet ties (D-1), attributes only, as flines may be: 2 and 11 carry wbid
# 10 with topo_sort 3, in row order 2, 11 and byte order 11, 2; 3 carries 10
# with topo_sort 5. No flowline carries 9.
fixture(data.frame(id = c(2L, 11L, 3L), wbid = c(10L, 10L, 10L), topo_sort = c(3L, 3L, 5L)),
  "index_points_to_waterbodies_outlet_tie",
  "synthetic; flowlines for index_points_to_waterbodies_worked_example, no geometry",
  "two flowlines of one waterbody sharing the lowest topo_sort, where row order and byte order disagree",
  "D-1")

fixture(data.frame(id = c(2L, 11L), wbid = c(10L, 10L), topo_sort = c(NA, 3L)),
  "index_points_to_waterbodies_topo_sort_missing",
  "synthetic; flowlines for index_points_to_waterbodies_worked_example, no geometry",
  "a flowline of a reached waterbody with no topo_sort: raises waterbodies_outlet_topo_sort_missing",
  "A-10")

fixture(data.frame(id = c(1L, 2L), wbid = c(10L, 10L)),
  "index_points_to_waterbodies_no_topo_sort",
  "synthetic; flowlines for index_points_to_waterbodies_worked_example, no geometry",
  "flines without topo_sort: raises waterbodies_flines_columns_missing",
  "A-10")

# A shared boundary (D-1, D-10): 9 is the square (0, 0) to (100, 100) and 10
# the square (100, 0) to (200, 100), in row order 9, 10 and byte order 10, 9.
# The first point (100, 50) is on the shared edge, in both and 0 m from both;
# the second (50, 50) is in 9 and 50 m from both, through the shared edge; the
# third (100, 120) is 20 m from the shared corner; the fourth (99.6, 130) is
# 30 m from 9 and 30.003 m from 10, the same rank at tie_tol, so 10.
fixture(ipw_waterbodies(c(9L, 10L), list(
  list(ipw_square(0, 0, 100, 100)),
  list(ipw_square(100, 0, 200, 100)))),
  "index_points_to_waterbodies_shared_boundary",
  "synthetic (SPEC D-1, D-10 ties between waterbodies)",
  "two waterbodies sharing an edge, in row order 9, 10 and byte order 10, 9",
  c("D-1", "D-10"))

fixture(ipw_points(list(c(100, 50), c(50, 50), c(100, 120), c(99.6, 130))),
  "index_points_to_waterbodies_shared_boundary_points",
  "synthetic; the points of index_points_to_waterbodies_shared_boundary",
  "a point on the shared edge, a point in one waterbody as near the other's boundary, a point by the shared corner, a near tie at 30 m and 30.003 m",
  c("D-1", "D-10"))

# An island: 1 is the square (0, 0) to (300, 300) with the hole (100, 100) to
# (200, 200). The first point (150, 150), in the hole, is not in 1 and is
# 50 m from the island's shore; the second (150, 40), in the water, is 40 m
# from the outer shore and 60 m from the island's.
fixture(ipw_waterbodies(1L, list(list(ipw_square(0, 0, 300, 300),
  ipw_square(100, 100, 200, 200)[5:1, ]))),
  "index_points_to_waterbodies_island",
  "synthetic",
  "a waterbody with an island: the boundary is both rings, and a point in the hole is not in the waterbody",
  "G-6")

fixture(ipw_points(list(c(150, 150), c(150, 40))),
  "index_points_to_waterbodies_island_points",
  "synthetic; the points of index_points_to_waterbodies_island",
  "a point on the island, a point in the water nearer the outer shore",
  "G-6")

# Multipart (ROADMAP Â§2): 1 is a MULTIPOLYGON of two squares, 2 a MULTIPOLYGON
# of one, as NHDWaterbody stores every waterbody.
fixture(sf::st_sf(wbid = 1:2, geom = sf::st_sfc(
  sf::st_multipolygon(list(list(ipw_square(0, 0, 100, 100)), list(ipw_square(200, 0, 300, 100)))),
  sf::st_multipolygon(list(list(ipw_square(400, 0, 500, 100)))), crs = 5070)),
  "index_points_to_waterbodies_multipart",
  "synthetic",
  "a waterbody of two polygon parts beside a single-part MULTIPOLYGON: raises waterbodies_multipart naming 1",
  "G-10")

# Source names, aligned by the vocabulary's waterbody alias map (RULES B-4):
# the worked example with COMID for wbid, as NHDPlus NHDWaterbody names it;
# with 3DHP's id3dhp, base-36 text, for wbid, 10 as 00000ab and 9 as 00000a9;
# and with both wbid and a COMID that differs from it.
fixture(dplyr::rename(ipw_worked, COMID = "wbid"), "index_points_to_waterbodies_comid",
  "index_points_to_waterbodies_worked_example with the identifier named COMID, as in NHDPlus NHDWaterbody",
  "waterbodies identified by COMID, a waterbody alias of wbid: the result columns keep the hydroloom names",
  c("S-2", "B-4"))

fixture(dplyr::select(dplyr::mutate(ipw_worked, id3dhp = c("00000ab", "00000a9")), "id3dhp"),
  "index_points_to_waterbodies_3dhp",
  "index_points_to_waterbodies_worked_example with the identifier named id3dhp, text, as in the 3DHP_all waterbody table",
  "waterbodies identified by 3DHP id3dhp, a waterbody alias of wbid, holding text: near_wbid and in_wbid are text",
  c("S-2", "B-4", "I-2"))

fixture(dplyr::mutate(ipw_worked, COMID = c(110L, 109L), .after = "wbid"),
  "index_points_to_waterbodies_wbid_conflict",
  "index_points_to_waterbodies_worked_example with a COMID column beside wbid, holding other values",
  "two columns aligning to wbid: raises waterbodies_wbid_conflict naming wbid and COMID",
  c("B-4", "A-10"))

# CRS fixtures (SPEC G-2, G-4, G-5): the worked example and its points in
# EPSG:2264, in EPSG:4326, and with no CRS. The state-plane copies are moved
# first by (1500000, 1560000) m in EPSG:5070, beside New Hope in North
# Carolina, where the two projections' scales differ by about 1 percent (50 m
# in EPSG:5070 is 49.6 m to 50.4 m in EPSG:2264); at the EPSG:5070 origin,
# far outside the zone, 50 m is 52 m.
ipw_nc <- function(x) {
  sf::st_set_geometry(x, sf::st_sfc(sf::st_geometry(x) + c(1500000, 1560000), crs = 5070))
}

fixture(sf::st_transform(ipw_nc(ipw_worked), 2264), "index_points_to_waterbodies_state_plane",
  "index_points_to_waterbodies_worked_example moved by (1500000, 1560000) m and transformed to EPSG:2264, NAD83 / North Carolina (ftUS)",
  "waterbodies in a feet-based state plane zone; exact-factor unit conversion against the EPSG:5070 worked example",
  c("G-2", "G-4"))

fixture(sf::st_transform(ipw_nc(ipw_worked_points), 2264), "index_points_to_waterbodies_state_plane_points",
  "index_points_to_waterbodies_worked_example_points moved by (1500000, 1560000) m and transformed to EPSG:2264, NAD83 / North Carolina (ftUS)",
  "points in a feet-based state plane zone",
  c("G-2", "G-4", "G-5"))

fixture(sf::st_transform(ipw_worked, 4326), "index_points_to_waterbodies_geographic",
  "index_points_to_waterbodies_worked_example transformed to EPSG:4326, WGS 84",
  "a geographic CRS: R warns waterbodies_crs_geographic_degrees and reads degrees; Python raises waterbodies_crs_geographic",
  "G-4")

fixture(sf::st_transform(ipw_worked_points, 4326), "index_points_to_waterbodies_geographic_points",
  "index_points_to_waterbodies_worked_example_points transformed to EPSG:4326, WGS 84",
  "points in a geographic CRS",
  "G-4")

fixture(sf::st_set_crs(ipw_worked, NA), "index_points_to_waterbodies_no_crs",
  "index_points_to_waterbodies_worked_example with no CRS",
  "no CRS: R reads the coordinates as meters; Python raises waterbodies_crs_missing",
  "G-4")
if (build("index_points_to_waterbodies_no_crs"))
  index$index_points_to_waterbodies_no_crs$geometry <- "no CRS"

fixture(sf::st_set_crs(ipw_worked_points, NA), "index_points_to_waterbodies_no_crs_points",
  "index_points_to_waterbodies_worked_example_points with no CRS",
  "points with no CRS",
  "G-4")
if (build("index_points_to_waterbodies_no_crs_points"))
  index$index_points_to_waterbodies_no_crs_points$geometry <- "no CRS"

# Longitude and latitude with no CRS on both (hydro H-03, H-04). 9 spans
# y = 35.901 to 35.911 and 10 y = 35.890 to 35.898, both x = -78.905 to
# -78.895. The point (-78.900, 35.9005) is in neither, 0.0005 degree below 9
# and 0.0025 above 10, both within the default search_radius read as
# coordinate units, and both round to 0 units, where byte order puts 10
# first; ranked unrounded, as on a geographic CRS, 9 is nearest.
fixture(sf::st_set_crs(ipw_waterbodies(c(9L, 10L), list(
  list(ipw_square(-78.905, 35.901, -78.895, 35.911)),
  list(ipw_square(-78.905, 35.890, -78.895, 35.898)))), NA),
  "index_points_to_waterbodies_no_crs_lonlat",
  "synthetic; two waterbodies in longitude and latitude with no CRS",
  "longitude and latitude with no CRS: R reads them as meters and ranks on the unrounded distance, choosing the nearer of two waterbodies within one unit",
  c("G-4", "D-10"))
if (build("index_points_to_waterbodies_no_crs_lonlat"))
  index$index_points_to_waterbodies_no_crs_lonlat$geometry <- "no CRS"

fixture(sf::st_set_crs(ipw_points(list(c(-78.900, 35.9005))), NA),
  "index_points_to_waterbodies_no_crs_lonlat_points",
  "synthetic; one point in longitude and latitude with no CRS",
  "a point 0.0005 degree from one waterbody and 0.0025 from another, in neither",
  c("G-4", "D-10"))
if (build("index_points_to_waterbodies_no_crs_lonlat_points"))
  index$index_points_to_waterbodies_no_crs_lonlat_points$geometry <- "no CRS"

# Waterbody tables that stop (SPEC G-10, G-13, A-10): no geometry, no wbid,
# a missing wbid, and the worked example's boundaries as lines.
fixture(sf::st_drop_geometry(ipw_worked), "index_points_to_waterbodies_no_geometry",
  "index_points_to_waterbodies_worked_example without its geometry",
  "waterbodies with no geometry column: raises waterbodies_geometry_required",
  "G-14")

fixture(dplyr::rename(ipw_worked, lake = "wbid"), "index_points_to_waterbodies_no_wbid",
  "index_points_to_waterbodies_worked_example with the identifier named lake",
  "waterbodies with no wbid column or waterbody alias of it: raises waterbodies_wbid_required",
  "A-10")

fixture(dplyr::mutate(ipw_worked, wbid = c(10L, NA)), "index_points_to_waterbodies_wbid_missing",
  "index_points_to_waterbodies_worked_example with the second wbid missing",
  "a waterbody with no identifier: raises waterbodies_wbid_missing naming position 2",
  "A-10")

fixture(sf::st_cast(ipw_worked, "LINESTRING"), "index_points_to_waterbodies_not_polygons",
  "index_points_to_waterbodies_worked_example cast to LINESTRING, the boundaries as lines",
  "lines given as waterbodies: raises waterbodies_geometry_invalid naming 10 and 9",
  c("G-10", "G-13"))
