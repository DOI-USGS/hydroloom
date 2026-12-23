# Function fixtures: clean_coverage, coverage_log, coverage_gaps
# (algorithms/clean_coverage.md). Sourced by make_fixtures.R with fixture() and
# build() in scope. Every synthetic fixture is built from squares with integer
# coordinates, so every area and boundary length in the cases is exact in floating
# point and no case turns on a near-tie unless it is there to test the tie rule
# (clean_coverage_tie, _ring, _identical, _sliver). Geometry is stored as geometry.
# The geometries are those of the hf_to_gf tests of clean_coverage where they fit.

cv_m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
cv_sq <- function(x0, y0, x1, y1) {
  sf::st_polygon(list(cv_m(x0, y0, x1, y0, x1, y1, x0, y1, x0, y0)))
}
cv_layer <- "GEOMETRY_NAME=geometry"

# Four squares around a hole of 100 by 100 m (10,000 m2) between them. Features 3
# and 4 are the smallest neighbours of the hole and tie on area and on boundary, so
# the lower id takes it; features 1 and 2 tie on area at 2,100,000 m2.
cv_ring <- function(crs, rank = FALSE) {
  x <- sf::st_sf(id = 1:4, geometry = sf::st_sfc(
    cv_sq(0, 0, 1000, 2100), cv_sq(1100, 0, 2100, 2100),
    cv_sq(1000, 0, 1100, 1000), cv_sq(1000, 1100, 1100, 2100), crs = crs))

  if (rank) x$rank <- c(0L, 0L, 9L, 0L)

  x
}

# Two squares that overlap by 100 by 1,000 m (100,000 m2): feature 1 is the smaller,
# at 1,000,000 m2 against 1,600,000. rank orders them the other way round, and rank_na
# has a missing value.
fixture(sf::st_sf(id = 1:2, rank = c(1L, 2L), rank_na = c(1L, NA),
  geometry = sf::st_sfc(cv_sq(0, 0, 1000, 1000), cv_sq(900, 0, 2500, 1000), crs = 5070)),
  "clean_coverage_overlap",
  "synthetic; the worked example in algorithms/clean_coverage.md, from the hf_to_gf test two()",
  "an overlap given to the smaller feature, to the larger, by priority, to a fixed feature; fixed features that overlap; a priority with a missing value",
  c("D-14", "G-14"), layer_options = cv_layer)

# A square of 1,000,000 m2 inside one of 9,000,000 m2. rank puts the outer one first.
fixture(sf::st_sf(id = 1:2, rank = c(2L, 1L), geometry = sf::st_sfc(
  cv_sq(0, 0, 3000, 3000), cv_sq(1000, 1000, 2000, 2000), crs = 5070)),
  "clean_coverage_nested",
  "synthetic; from the hf_to_gf test nested()",
  "a feature cut out of the one around it; a feature wholly covered and dropped; a protected feature restored",
  c("D-14"), layer_options = cv_layer)

fixture(cv_ring(5070, rank = TRUE),
  "clean_coverage_ring",
  "synthetic; from the hf_to_gf test ring()",
  "a gap under, at and over max_gap; a tie on area and boundary that goes to the lowest id; a gap beside a fixed feature",
  c("D-1", "G-2"), layer_options = cv_layer)

# The same ring in feet (EPSG:2264, US survey feet): the hole is 10,000 ft2, which is
# 929.03 m2.
fixture(cv_ring(2264),
  "clean_coverage_ring_feet",
  "synthetic; the ring in EPSG:2264, US survey feet",
  "max_gap in square meters against a hole measured in square feet; areas in the log in square meters",
  c("G-2", "G-4"), layer_options = cv_layer)

# The ring with an island of 20 by 20 m inside the hole.
fixture(sf::st_sf(id = 1:5, geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 2100), cv_sq(1100, 0, 2100, 2100), cv_sq(1000, 0, 1100, 1000),
  cv_sq(1000, 1100, 1100, 2100), cv_sq(1040, 1040, 1060, 1060), crs = 5070)),
  "clean_coverage_island",
  "synthetic; from the hf_to_gf test of a feature inside a hole",
  "a gap face with a hole of its own, given to the island it surrounds",
  character(), layer_options = cv_layer)

# Feature 2 keeps 150 m of its 1,050 m width once feature 1, the smaller, takes the
# overlap, which is 14 percent of its input area. Both have rank 1.
fixture(sf::st_sf(id = 1:2, rank = c(1L, 1L), geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 1000), cv_sq(100, 0, 1150, 1000), crs = 5070)),
  "clean_coverage_remnant",
  "synthetic; from the hf_to_gf test of a remnant",
  "a remnant under erode_frac merged into its neighbour; a protected remnant kept; a remnant beside only a fixed feature kept",
  c("D-14"), layer_options = cv_layer)

# Feature 1 has a stray part of 100 by 100 m against feature 2; feature 3 has one far
# from every other feature.
fixture(sf::st_sf(id = 1:3, geometry = sf::st_sfc(
  sf::st_multipolygon(list(cv_sq(0, 0, 1000, 1000), cv_sq(1500, 0, 1600, 100))),
  cv_sq(1000, 0, 1500, 1000),
  sf::st_multipolygon(list(cv_sq(0, 3000, 1000, 4000), cv_sq(5000, 3000, 5100, 3100))),
  crs = 5070)),
  "clean_coverage_parts",
  "synthetic; from the hf_to_gf tests of a stray part",
  "a stray part up to part_max merged into the neighbour it touches; a stray part with no neighbour kept",
  character(), layer_options = cv_layer)

# Equal areas (1,000,000 m2 each) with different boundaries along the overlap: feature
# 2's runs 1,200 m, feature 1's 1,000 m.
fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(900, -500, 1400, 1500), cv_sq(0, 0, 1000, 1000), crs = 5070)),
  "clean_coverage_tie",
  "synthetic; from the hf_to_gf test of a tie on area",
  "a tie on area that passes to the next criterion; each criterion alone",
  c("D-13"), layer_options = cv_layer)

# Two identical squares with ids 9 and 10, 9 first: every criterion ties, and the id
# that sorts first as text, 10, takes the overlap.
fixture(sf::st_sf(id = c(9L, 10L), rank = c(1L, 1L), geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 1000), cv_sq(0, 0, 1000, 1000), crs = 5070)),
  "clean_coverage_identical",
  "synthetic; two identical squares with integer ids 9 and 10",
  "a full tie that goes to the lowest id in byte order of its decimal text, whatever the row order; two protected features that cannot both keep the area",
  c("D-1", "I-1"), layer_options = cv_layer)

# Three squares over one location: 1 and 2 and 3 share 100 by 500 m, 1 and 3 share
# 300 by 500 m and 2 and 3 share 1,200 by 500 m, 1 the smallest.
fixture(sf::st_sf(id = 1:3, geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 1000), cv_sq(800, 0, 2000, 1000), cv_sq(700, 500, 2500, 2000),
  crs = 5070)),
  "clean_coverage_three",
  "synthetic; from the hf_to_gf test of three features over one location",
  "a face under three features; one log row per pair of features",
  character(), layer_options = cv_layer)

# Feature 2 has a vertex 0.0001 m left of the edge it shares with feature 1: a sliver
# of 0.05 m2, under min_area, with a boundary 1e-8 m longer than feature 1's.
fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 1000),
  sf::st_polygon(list(cv_m(1000, 0, 2000, 0, 2000, 1000, 1000, 1000, 999.9999, 500, 1000, 0))),
  crs = 5070)),
  "clean_coverage_sliver",
  "synthetic; from the hf_to_gf test of shared edges with differing vertices",
  "an overlap under min_area given an owner and left out of the log; a tie within the tolerance on area and on boundary length",
  c("D-13"), layer_options = cv_layer)

# A coverage with no overlap and no gap.
fixture(sf::st_sf(id = 1:4, geometry = sf::st_sfc(
  cv_sq(0, 0, 1000, 1000), cv_sq(1000, 0, 2000, 1000), cv_sq(0, 1000, 1000, 2000),
  cv_sq(1000, 1000, 2000, 2000), crs = 5070)),
  "clean_coverage_clean",
  "synthetic; from the hf_to_gf test of clean input",
  "a coverage that needs no change comes back with an empty log and no gaps",
  character(), layer_options = cv_layer)

# Zero rows.
fixture(sf::st_sf(id = 1L, rank = 1L, geometry = sf::st_sfc(cv_sq(0, 0, 1000, 1000),
  crs = 5070))[0, ],
  "clean_coverage_zero_rows",
  "synthetic; zero rows with an id and a rank column",
  "I-11: zero rows in, zero rows out, with an empty log and no gaps",
  c("I-11"), layer_options = cv_layer)

# Stops.
fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(-90, 40, -89, 41), cv_sq(-89, 40, -88, 41), crs = 4326)),
  "clean_coverage_geographic",
  "synthetic; two adjacent one-degree squares in EPSG:4326",
  "a geographic CRS stops",
  c("G-4"), layer_options = cv_layer)

fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), cv_sq(100, 0, 200, 100))),
  "clean_coverage_no_crs",
  "synthetic; two adjacent squares with no CRS (GDAL writes an undefined Cartesian CRS)",
  "a missing CRS stops",
  c("G-4"), layer_options = cv_layer)

fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), sf::st_linestring(cv_m(0, 0, 100, 100)), crs = 5070)),
  "clean_coverage_not_polygon",
  "synthetic; a square and a line in one layer",
  "a feature that is not a polygon stops",
  c("G-10"), layer_options = cv_layer)

fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), sf::st_polygon(), crs = 5070)),
  "clean_coverage_empty",
  "synthetic; a square and POLYGON EMPTY",
  "an empty polygon stops (G-13)",
  c("G-13"), layer_options = cv_layer)

fixture(sf::st_sf(id = c(1L, 1L), geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), cv_sq(100, 0, 200, 100), crs = 5070)),
  "clean_coverage_id_repeated",
  "synthetic; two squares with the same id",
  "a repeated id stops",
  c("I-1"), layer_options = cv_layer)

fixture(sf::st_sf(id = c(1L, NA), geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), cv_sq(100, 0, 200, 100), crs = 5070)),
  "clean_coverage_id_missing",
  "synthetic; two squares, the second with no id",
  "a missing id stops, in hy() or as_hy",
  c("I-1"), layer_options = cv_layer)

fixture(sf::st_sf(name = c("a", "b"), geometry = sf::st_sfc(
  cv_sq(0, 0, 100, 100), cv_sq(100, 0, 200, 100), crs = 5070)),
  "clean_coverage_no_id",
  "synthetic; two squares with no column read as id",
  "a table with no id column stops, in hy() or as_hy",
  c("I-1"), layer_options = cv_layer)
# Feature 1 is a bowtie, two triangles of 250,000 m2 that cross at (500, 500), and
# is not valid. Feature 2 is a square beside it that shares no area.
fixture(sf::st_sf(id = 1:2, geometry = sf::st_sfc(
  sf::st_polygon(list(cv_m(0, 0, 1000, 1000, 1000, 0, 0, 1000, 0, 0))),
  cv_sq(1000, 0, 2000, 1000), crs = 5070)),
  "clean_coverage_bowtie",
  "synthetic; a bowtie and a square beside it",
  "a feature that is not valid is repaired and the repair is logged as repaired (G-13)",
  c("G-13"), layer_options = cv_layer)
# Step 7 (algorithms/clean_coverage.md): the protected features that own no face
# are listed at the start of each pass, and a feature emptied during a pass waits
# for the next. Seven rectangles 100 m tall in a row, all of rank 1. Each of 2 to 6
# overlaps the next, and the smaller of two takes their overlap, so 2 owns no face;
# taking back its faces empties 3, and so on down the row, one feature a pass, and
# after four passes 6 owns none. Read at each feature's turn, all five are restored
# in one pass.
fixture(sf::st_sf(id = 1:7, rank = 1L, geometry = sf::st_sfc(
  cv_sq(0, 0, 70, 100), cv_sq(10, 0, 120, 100), cv_sq(70, 0, 160, 100),
  cv_sq(120, 0, 190, 100), cv_sq(160, 0, 210, 100), cv_sq(190, 0, 220, 100),
  cv_sq(210, 0, 225, 100), crs = 5070)),
  "clean_coverage_restore_chain",
  "synthetic; a row of seven overlapping rectangles, each smaller than the one before",
  "protected features emptied one a pass, which four passes of step 7 do not restore",
  character(), layer_options = cv_layer)

# Six rectangles, all of rank 1. Features 2 and 4 own no face: 1 takes their
# overlap from 2, 3 from 2, 6 from 3 and 4, and 5 from 4. In the first pass 2 takes
# back the faces it shares with 1 and 3, which empties 3, and 4 takes back the face
# under 3, 4 and 6 and the face it shares with 5. In the second pass 3 takes back
# the faces it shares with 2 and with 4 and 6. Read at each feature's turn, 3 takes
# back in the first pass, before 4, and 4 keeps the face under 3, 4 and 6.
fixture(sf::st_sf(id = 1:6, rank = 1L, geometry = sf::st_sfc(
  cv_sq(0, 0, 50, 100), cv_sq(10, 0, 70, 100), cv_sq(50, 0, 90, 100),
  cv_sq(70, 0, 120, 100), cv_sq(90, 0, 130, 100), cv_sq(70, -10, 90, 110),
  crs = 5070)),
  "clean_coverage_restore_order",
  "synthetic; six overlapping rectangles, two of them owning no face",
  "a feature emptied during a pass of step 7 takes back in the next pass, after the features listed at the start of the pass",
  character(), layer_options = cv_layer)