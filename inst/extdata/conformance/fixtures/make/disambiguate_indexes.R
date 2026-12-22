# Function fixtures: disambiguate_indexes
# (algorithms/disambiguate_indexes.md). Sourced by make_fixtures.R with
# fixture() and build() in scope. Every fixture is an attribute table. The
# indexes fixtures are rows of the output of index_points_to_lines() on the
# synthetic network and points below, built with the package source in the
# checkout; the flowpath and hydro_location fixtures are typed here.
#
# The network, EPSG:5070 in meters, is straight flowlines running down
# x = constant from y = 100 to y = 0 under NHDPlus names (COMID), in groups
# 1000 m apart so no point reaches another group's flowlines within the
# default 200 m. Each point lies at y = 40, 50, or 60, so its offset to each
# flowline of its group is the difference in x, an integer number of meters
# but for points 17 and 18, whose offsets have fractions (D-10 rounding).
#
#   point  at           flowlines (COMID: x, offset, GNIS_NAME, TotDASqKM)
#   1      (0, 50)      11: 10, 10 m, Mill Creek, 5; 12: -30, 30 m, Big River, 200
#   2      (1000, 50)   23: 1005, 5 m, Fox Run, 5; 30: 1020, 20 m, Deer Creek, 60;
#                       4: 980, 20 m, Deer Creek, 40
#   3      (2000, 50)   31: 2008, 8 m, Fox Run, 21; 32: 1985, 15 m, Elk Fork, 30
#   4-6    (3000, 40/50/60) 41: 3003, 3 m, "", 1; 42: 3006, 6 m, Clear Creek, 2
#   7      (4000, 50)   71: 4004, 4 m, Dry Run, 1; 72: 4010, 10 m, Pine Fork, 2
#   8      (5000, 50)   81: 5004, 4 m, Rock Creek, 10; 82: 5009, 9 m, Rock Creek, 12
#   9      (6000, 50)   91: 6002, 2 m, Sand Creek, missing; 92: 6007, 7 m, Sand Creek, 12
#   10     (7000, 50)   101: 7050, 50 m, Spring Run, 3
#   11     (8000, 50)   111: 8001, 1 m, Mud Run, 4; 112: 8005, 5 m, not in flowpath
#   12-13  (8990, 50)   a confluence at (9000, 50), 10 m from every flowline's
#                       end there: 120 tributary from (9050, 100), at its
#                       outlet, "", 10; 121 upper from (9000, 100), at its
#                       outlet, Big River, 90; 122 lower to (9000, 0), at its
#                       inlet, Big River, 110
#   14     (10000, 50)  141: 10012, 12 m, Yahara River, 180; 142: 10006, 6 m,
#                       Token Creek, 20
#   15     (11000, 50)  151: 11004, 4 m, Hay Creek, 5; 152: 11012, 12 m,
#                       Unnamed O Hara Branch, 10
#   16     (12000, 50)  161: 12004, 4 m, Elm Creek, 5; 162: 12012, 12 m,
#                       Unnamed Tributary Elm Run, 10
#   17     (13000, 50)  171: 12979.6, 20.4 m, Ash Creek, 10; 172: 13020, 20 m,
#                       Ash Creek, 10
#   18     (14000, 50)  181: 14020.5, 20.5 m, Ash Creek, 10; 182: 13980.4,
#                       19.6 m, Ash Creek, 10
#   19     (15021, 70)  a confluence at (15000, 50): 192 Mill Creek from
#                       (15100, 50), 20 m, Mill Creek, 20; 191 upper Bear
#                       Creek from (15000, 100), 21 m, Bear Creek, 30; 193
#                       lower Bear Creek to (15000, 0), 29 m, Bear Creek, 50
#
#   point  site name (hydro_location)    drainage area (hydro_location)
#   1      Big Rv.                       190
#   2      Deer Creek                    50
#   3      Elk Creek                     20
#   4      "" (empty)                    1
#   5      Clear Ck                      2
#   6      missing                       1
#   7      Pine Creek                    2
#   8      Rock Creek                    missing
#   9      Sand Creek                    11
#   10     Big Rv.                       500
#   11     not in hydro_location         not in hydro_location
#   12     Big River                     100
#   13     BIG RIVER NEAR FORKS, WI      100
#   14     YAHARA RIVER AT WINDSOR, WI   190
#   15     "O'Hara \t Br." (space, tab, space)  10
#   16     UNT (Elm)                     10
#   17-18  Ash Creek                     10
#   19     Bear Creek                    50

di_groups <- list(
  list(points = 1:3, ids = c(11L, 12L, 23L, 30L, 4L, 31L, 32L)),
  list(points = 4:6, ids = c(41L, 42L)),
  list(points = 7L, ids = c(71L, 72L)),
  list(points = 8:9, ids = c(81L, 82L, 91L, 92L)),
  list(points = 10L, ids = 101L),
  list(points = 11L, ids = c(111L, 112L)),
  list(points = 12:13, ids = c(120L, 121L, 122L)),
  list(points = 14L, ids = c(141L, 142L)),
  list(points = 15L, ids = c(151L, 152L)),
  list(points = 16L, ids = c(161L, 162L)),
  list(points = 17L, ids = c(171L, 172L)),
  list(points = 18L, ids = c(181L, 182L)),
  list(points = 19L, ids = c(191L, 192L, 193L)))

di_lines <- data.frame(
  COMID = c(11L, 12L, 23L, 30L, 4L, 31L, 32L, 41L, 42L, 71L, 72L, 81L, 82L,
    91L, 92L, 101L, 111L, 112L, 120L, 121L, 122L, 141L, 142L, 151L, 152L,
    161L, 162L, 171L, 172L, 181L, 182L, 191L, 192L, 193L),
  x = c(10, -30, 1005, 1020, 980, 2008, 1985, 3003, 3006, 4004, 4010, 5004,
    5009, 6002, 6007, 7050, 8001, 8005, NA, NA, NA, 10012, 10006, 11004, 11012,
    12004, 12012, 12979.6, 13020, 14020.5, 13980.4, NA, NA, NA),
  GNIS_NAME = c("Mill Creek", "Big River", "Fox Run", "Deer Creek", "Deer Creek",
    "Fox Run", "Elk Fork", "", "Clear Creek", "Dry Run", "Pine Fork",
    "Rock Creek", "Rock Creek", "Sand Creek", "Sand Creek", "Spring Run",
    "Mud Run", NA, "", "Big River", "Big River", "Yahara River", "Token Creek",
    "Hay Creek", "Unnamed O Hara Branch", "Elm Creek", "Unnamed Tributary Elm Run",
    "Ash Creek", "Ash Creek", "Ash Creek", "Ash Creek", "Bear Creek", "Mill Creek",
    "Bear Creek"),
  TotDASqKM = c(5, 200, 5, 60, 40, 21, 30, 1, 2, 1, 2, 10, 12, NA, 12, 3, 4, NA,
    10, 90, 110, 180, 20, 5, 10, 5, 10, 10, 10, 10, 10, 30, 20, 50))

# Each flowline runs down x from y = 100 to y = 0, but for the confluences.
di_coords <- lapply(di_lines$x, function(x) c(x, 100, x, 0))
di_coords[match(c(120L, 121L, 122L), di_lines$COMID)] <- list(
  c(9050, 100, 9000, 50), c(9000, 100, 9000, 50), c(9000, 50, 9000, 0))
di_coords[match(c(191L, 192L, 193L), di_lines$COMID)] <- list(
  c(15000, 100, 15000, 50), c(15100, 50, 15000, 50), c(15000, 50, 15000, 0))

di_points <- data.frame(
  site = 1:19,
  x = c(0, 1000, 2000, 3000, 3000, 3000, 4000, 5000, 6000, 7000, 8000, 8990,
    8990, 10000, 11000, 12000, 13000, 14000, 15021),
  y = c(50, 50, 50, 40, 50, 60, 50, 50, 50, 50, 50, 50, 50, 50, 50, 50, 50, 50,
    70),
  station_name = c("Big Rv.", "Deer Creek", "Elk Creek", "", "Clear Ck", NA,
    "Pine Creek", "Rock Creek", "Sand Creek", "Big Rv.", NA, "Big River",
    "BIG RIVER NEAR FORKS, WI", "YAHARA RIVER AT WINDSOR, WI", "O'Hara \t Br.",
    "UNT (Elm)", "Ash Creek", "Ash Creek", "Bear Creek"),
  da_sqkm = c(190, 50, 20, 1, 2, 1, 2, NA, 11, 500, NA, 100, 100, 190, 10, 10,
    10, 10, 50))

# index_points_to_lines() output for every point, up to five flowlines each,
# in its row order (point order, then rank), with the package source loaded.
di_indexes <- local({
  need <- c("disambiguate_indexes_worked_example", "disambiguate_indexes_empty_name",
    "disambiguate_indexes_threshold", "disambiguate_indexes_missing_value",
    "disambiguate_indexes_one_candidate", "disambiguate_indexes_zero_rows",
    "disambiguate_indexes_no_offset", "disambiguate_indexes_offset_missing",
    "disambiguate_indexes_confluence", "disambiguate_indexes_station_name",
    "disambiguate_indexes_normalization", "disambiguate_indexes_rank_rounding",
    "disambiguate_indexes_exact_match")

  if (!any(vapply(need, build, TRUE))) return(NULL)

  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)

  lines <- sf::st_sf(COMID = di_lines$COMID, geom = lines_5070(di_coords))

  points <- sf::st_sf(geom = sf::st_sfc(lapply(seq_len(nrow(di_points)), function(i)
    sf::st_point(c(di_points$x[i], di_points$y[i]))), crs = 5070))

  out <- index_points_to_lines(lines, points, max_matches = 5)

  whole <- !out$point_id %in% c(17L, 18L)
  conf <- out$point_id %in% c(12L, 13L)
  exact <- out$point_id == 19L

  stopifnot(setequal(out$COMID, di_lines$COMID),
    all(out$offset[whole] == round(out$offset[whole])),
    all(out$offset[conf] == 10),
    all(out$id_measure[conf] == ifelse(out$COMID[conf] == 122L, 100, 0)),
    identical(out$COMID[exact], c(192L, 191L, 193L)),
    identical(out$offset[exact], c(20, 21, 29)))

  for (g in di_groups) stopifnot(setequal(out$COMID[out$point_id %in% g$points], g$ids))

  out
})

di_rows <- function(points) di_indexes[di_indexes$point_id %in% points, , drop = FALSE]

# The worked example: points 1 to 3, each point's rows reversed from
# index_points_to_lines() order, so the result does not follow input rank
# order, and for point 2 the input lists 4 before 30.
di_worked <- if (!is.null(di_indexes)) {
  w <- di_rows(1:3)
  w[order(w$point_id, -seq_len(nrow(w))), , drop = FALSE]
}

fixture(di_worked, "disambiguate_indexes_worked_example",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 1 to 3, each point's rows reversed; the worked example in algorithms/disambiguate_indexes.md",
  "a name match farther than the nearest flowline, an abbreviation (Rv.) that expands, two flowlines tied on name and distance and on drainage-area difference, names all below 0.6 where the nearest wins over the higher score",
  c("G-16", "D-1", "D-10"))

fixture(di_rows(4:6), "disambiguate_indexes_empty_name",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 4 to 6",
  "an empty site name, a missing site name, and an empty flowline name, each scoring 0; an abbreviation (Ck) that expands",
  c("G-16", "D-10"))

fixture(di_rows(7), "disambiguate_indexes_threshold",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, point 7",
  "a name scoring exactly 0.6 (Pine Creek, Pine Fork) farther than a name below it: 0.6 is a match",
  "G-16")

fixture(di_rows(c(8, 9, 11)), "disambiguate_indexes_missing_value",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 8, 9, and 11",
  "a site with no drainage area, a candidate flowline with none, a flowline absent from flowpath, and a point absent from hydro_location",
  c("G-16", "D-10"))

fixture(di_rows(10), "disambiguate_indexes_one_candidate",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, point 10",
  "a point with one candidate flowline, returned whatever its name score or drainage-area difference",
  "G-16")

fixture(if (!is.null(di_worked)) di_worked[0, , drop = FALSE], "disambiguate_indexes_zero_rows",
  "disambiguate_indexes_worked_example with no rows",
  "zero indexes: zero rows, typed",
  "I-11")

fixture(if (!is.null(di_worked)) di_worked[, setdiff(names(di_worked), "offset"), drop = FALSE],
  "disambiguate_indexes_no_offset",
  "disambiguate_indexes_worked_example without its offset column",
  "indexes lacking offset: raises disambiguate_indexes_columns_missing")

fixture(if (!is.null(di_worked)) within(di_worked, offset[2] <- NA),
  "disambiguate_indexes_offset_missing",
  "disambiguate_indexes_worked_example with the offset of its second row missing",
  "a candidate with no offset: raises disambiguate_indexes_value_missing naming row 2")

# Points 12 and 13 at a confluence, each point's rows reversed so the input
# lists the tributary 120 first.
fixture(if (!is.null(di_indexes)) {
  w <- di_rows(12:13)
  w[order(w$point_id, -seq_len(nrow(w))), , drop = FALSE]
}, "disambiguate_indexes_confluence",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 12 and 13, each point's rows reversed",
  "a point 10 m from a confluence vertex, at the outlet of a tributary and an upper flowline (id_measure 0) and the inlet of the lower flowline (id_measure 100), all at one rank: by a matching name, by a station name below 0.6 for every candidate, and by drainage area with a tie in difference, the lower flowline",
  c("G-9", "G-16", "D-1", "D-10"))

fixture(di_rows(14), "disambiguate_indexes_station_name",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, point 14",
  "a USGS station-style name (YAHARA RIVER AT WINDSOR, WI) scoring below 0.6 on its river: the nearest flowline, of another name",
  c("G-16", "D-10"))

fixture(di_rows(15:16), "disambiguate_indexes_normalization",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 15 and 16",
  "names whose farther flowline scores 0.6 or more only under the G-16 normalization: an apostrophe and parentheses replaced by spaces, a space-tab-space run collapsed, mixed case, br and unt expanded",
  c("G-16", "D-10"))

fixture(di_rows(17:18), "disambiguate_indexes_rank_rounding",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, points 17 and 18",
  "offsets with fractions: 20.4 and 20 m share rank 20 and byte order decides; 20.5 m rounds half to even to rank 20, with 19.6 m, and byte order decides",
  c("G-16", "D-1", "D-10"))

fixture(di_rows(19), "disambiguate_indexes_exact_match",
  "index_points_to_lines(max_matches = 5) on the synthetic network of make/disambiguate_indexes.R, point 19",
  "a Bear Creek point at the Bear Creek and Mill Creek confluence: Mill Creek, scoring 0.6, is a meter nearer than the upper Bear Creek, scoring 1, an exact match, which is kept",
  c("G-16", "D-10"))

# flowpath and hydro_location: the identifier, then the value compared, under
# names the function does not read.
fixture(di_lines[di_lines$COMID != 112L, c("COMID", "GNIS_NAME")],
  "disambiguate_indexes_flowline_names",
  "synthetic; COMID and GNIS_NAME of the flowlines in make/disambiguate_indexes.R, 112 left out",
  "flowpath by name: an empty name on 41; no row for 112",
  "G-16")

fixture(di_lines[di_lines$COMID != 112L, c("COMID", "TotDASqKM")],
  "disambiguate_indexes_flowline_areas",
  "synthetic; COMID and TotDASqKM of the flowlines in make/disambiguate_indexes.R, 112 left out",
  "flowpath by drainage area: a missing value on 91; no row for 112",
  "G-16")

fixture(di_points[di_points$site != 11L, c("site", "station_name")],
  "disambiguate_indexes_point_names",
  "synthetic; site and station_name of the points in make/disambiguate_indexes.R, 11 left out",
  "hydro_location by name: abbreviations, an empty and a missing name; no row for point 11",
  "G-16")

fixture(di_points[di_points$site != 11L, c("site", "da_sqkm")],
  "disambiguate_indexes_point_areas",
  "synthetic; site and da_sqkm of the points in make/disambiguate_indexes.R, 11 left out",
  "hydro_location by drainage area: a missing value on point 8; no row for point 11",
  "G-16")

fixture(di_lines[di_lines$COMID != 112L, c("COMID", "GNIS_NAME", "TotDASqKM")],
  "disambiguate_indexes_flowline_three_columns",
  "synthetic; COMID, GNIS_NAME, and TotDASqKM of the flowlines in make/disambiguate_indexes.R",
  "flowpath with three columns: raises disambiguate_two_columns")

fixture(rbind(di_lines[di_lines$COMID != 112L, c("COMID", "GNIS_NAME")],
  data.frame(COMID = 12L, GNIS_NAME = "Big Run")),
  "disambiguate_indexes_flowline_names_repeated",
  "disambiguate_indexes_flowline_names with a second row for 12",
  "a flowline twice in flowpath: raises disambiguate_flowpath_id_repeated naming 12")

fixture(rbind(di_points[di_points$site != 11L, c("site", "station_name")],
  data.frame(site = 1L, station_name = "Big River")),
  "disambiguate_indexes_point_names_repeated",
  "disambiguate_indexes_point_names with a second row for site 1",
  "a point twice in hydro_location: raises disambiguate_hydro_location_id_repeated naming 1")
