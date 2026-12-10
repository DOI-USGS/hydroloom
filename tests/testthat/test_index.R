test_that("index to waterbodies", {
  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()

  source(system.file("extdata/sample_data.R", package = "hydrogeofetch"))

  wb <- sf::read_sf(sample_data, "NHDWaterbody")
  gage <- sf::read_sf(sample_data, "Gage")
  fline <- sf::read_sf(sample_data, "NHDFlowline_Network")

  gage_l <- sf::st_drop_geometry(gage) |>
    dplyr::filter(!is.na(LonSite)) |>
    sf::st_as_sf(coords = c("LonSite", "LatSite"), crs = 4326)

  gage_l <- dplyr::select(gage_l, hy_locid = SOURCE_FEA)

  w <- testthat::capture_warnings(match <- index_points_to_waterbodies(wb, gage_l))

  expect_true(any(grepl("so the waterbodies are transformed to the points'", w)))
  expect_true(any(grepl("search_radius and near_wb_dist are read in degrees", w)))

  expect_equal(match[18, ]$near_wbid, match[18, ]$in_wbid)

  expect_equal(match[13, ]$near_wbid, 13293262)

  gage_l <- sf::st_transform(gage_l, 5070)
  wb_l <- sf::st_transform(dplyr::select(wb, COMID), 5070)

  match <- index_points_to_waterbodies(wb_l, gage_l, search_radius = units::set_units(50, "m"))

  expect_true(is.na(match[13, ]$near_wbid))

  expect_true(is.na(match[13, ]$near_wb_dist))

  match <- index_points_to_waterbodies(wb_l, gage_l, search_radius = units::set_units(200, "m"))

  expect_equal(match[13, ]$near_wb_dist, 164, tolerance = 1)

  match <- index_points_to_waterbodies(wb_l, gage_l, flines = fline,
    search_radius = units::set_units(200, "m"))

  gage_l <- cbind(gage_l, match)

  # waterbody without flowline
  expect_true(is.na(match[18, ]$wb_outlet_id))

  # point near waterbody
  expect_equal(match[7, ]$wb_outlet_id, 13294312)

  sf::st_geometry(wb_l)[[1]] <- sf::st_multipolygon(
    list(sf::st_geometry(wb_l)[[1]][[1]], sf::st_geometry(wb_l)[[1]][[1]]))

  expect_error(match <- index_points_to_waterbodies(wb_l, gage_l, search_radius = units::set_units(50, "m")),
    "These waterbodies have more than one polygon part")
})

test_that("index to waterbodies stops when only one input has a CRS", {

  sq <- sf::st_polygon(list(matrix(c(0, 0, 100, 0, 100, 100, 0, 100, 0, 0),
    ncol = 2, byrow = TRUE)))
  wb <- sf::st_sf(wbid = 1L, geom = sf::st_sfc(sq, crs = 5070))
  pt <- sf::st_sfc(sf::st_point(c(50, 50)))

  expect_error(index_points_to_waterbodies(wb, pt),
    "The points or the waterbodies have no coordinate reference system")

  expect_error(index_points_to_waterbodies(sf::st_set_crs(wb, NA), sf::st_set_crs(pt, 5070)),
    "The points or the waterbodies have no coordinate reference system")

  expect_warning(match <- index_points_to_waterbodies(sf::st_set_crs(wb, NA), pt),
    "For this release their coordinates are read as meters, and near_wb_dist with them")

  expect_equal(match$near_wb_dist, 50)
  expect_equal(match$in_wbid, 1L)
})

test_that("an undefined Cartesian CRS on one input stops as no CRS does", {

  f <- tempfile(fileext = ".gpkg")
  sf::write_sf(sf::st_sf(a = 1, geom = sf::st_sfc(sf::st_point(c(50, 50)))), f, quiet = TRUE)
  pt <- sf::read_sf(f)

  sq <- sf::st_polygon(list(matrix(c(0, 0, 40, 0, 40, 40, 0, 40, 0, 0),
    ncol = 2, byrow = TRUE)))
  wb <- sf::st_sf(wbid = 1L, geom = sf::st_sfc(sq, crs = 5070))
  fl <- sf::st_sf(COMID = 1L, geom = sf::st_sfc(
    sf::st_linestring(matrix(c(0, 0, 100, 0), ncol = 2, byrow = TRUE)), crs = 5070))

  expect_error(index_points_to_lines(fl, pt),
    "The points or the flowlines have no coordinate reference system")

  expect_error(index_points_to_waterbodies(wb, pt),
    "The points or the waterbodies have no coordinate reference system")
})

sr <- units::set_units(0.1, "degrees")

if (requireNamespace("hydrogeofetch", quietly = TRUE) &&
    (interactive() || identical(Sys.getenv("NOT_CRAN"), "true"))) {
  source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch"))

  sample_flines <- sf::st_cast(sample_flines, "LINESTRING", warn = FALSE)
}

test_that("point indexing projects each point onto the nearest flowline", {

  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()
  if (!requireNamespace("lwgeom", quietly = TRUE)) skip("Missing lwgeom")

  flines_in <- sample_flines

  flines_in <- sf::st_transform(flines_in, 4269)

  point <- sf::st_sfc(sf::st_point(c(-76.86876, 39.49345)), crs = 4269)

  # geographic input warns and reads degrees for this release (SPEC G-4)
  expect_warning(index_points_to_lines(flines_in, point),
    "geographic coordinate reference system")

  expect_equal(suppressWarnings(index_points_to_lines(flines_in, point)),
    data.frame(point_id = 1,
      COMID = 11688298,
      id_measure = 22.675,
      REACHCODE = "02060003000579",
      REACHCODE_measure = 22.675,
      offset = 1.30668e-05), tolerance = 0.001)

  expect_equal(suppressWarnings(index_points_to_lines(flines_in, point))$REACHCODE,
    index_points_to_lines(sf::st_transform(flines_in, 5070),
      sf::st_transform(point, 5070))$REACHCODE)

  # offset in meters, the projection of the point onto the flowline
  # (SPEC G-2, G-6)
  expect_equal(index_points_to_lines(sf::st_transform(flines_in, 5070),
    sf::st_transform(point, 5070)),
  data.frame(point_id = 1,
    COMID = 11688298,
    id_measure = 22.2695,
    REACHCODE = "02060003000579",
    REACHCODE_measure = 22.2695,
    offset = 1.4265), tolerance = 0.001)

  expect_equal(nrow(suppressWarnings(index_points_to_lines(flines_in, point, search_radius = sr,
    max_matches = 5))),
  5)

  # precision does not change offset or id_measure (SPEC G-8)
  expect_equal(suppressWarnings(index_points_to_lines(flines_in, point, search_radius = sr,
    precision = 30)),
  data.frame(point_id = 1,
    COMID = 11688298,
    id_measure = 22.675,
    REACHCODE = "02060003000579",
    REACHCODE_measure = 22.675,
    offset = 1.30668e-05), tolerance = 0.001)

  expect_equal(suppressWarnings(index_points_to_lines(dplyr::select(flines_in, -REACHCODE),
    point)),
  data.frame(point_id = 1,
    COMID = 11688298,
    id_measure = 22.675,
    offset = 1.30668e-05), tolerance = 0.001)

  point_w <- sf::st_sfc(sf::st_point(c(-76.86934, 39.49328)), crs = 4326)

  w <- capture_warnings(index_points_to_lines(flines_in, point_w,
    search_radius = sr))

  expect_true(any(grepl("the flowlines are transformed to the points' coordinate", w)))

  names(flines_in)[1] <- "broken"
  expect_error(suppressWarnings(index_points_to_lines(flines_in, point, search_radius = sr)),
    "No column was recognized as id")
})

test_that("point indexing works without measures", {

  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()

  flines_in <- sample_flines

  flines_in <- sf::st_cast(sf::st_transform(flines_in, 4269),
    "LINESTRING", warn = FALSE)

  flines_in <- dplyr::select(flines_in, -FromMeas, -ToMeas)

  point <- sf::st_sfc(sf::st_point(c(-76.86876, 39.49345)), crs = 4269)

  expect_equal(suppressWarnings(index_points_to_lines(flines_in, point)),
    data.frame(point_id = 1,
      COMID = 11688298,
      id_measure = 22.675,
      REACHCODE = "02060003000579",
      offset = 1.30668e-05), tolerance = 0.001)
})

test_that("point indexing to for multiple points works", {

  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()
  if (!requireNamespace("lwgeom", quietly = TRUE)) skip("Missing lwgeom")
  flines_in <- sample_flines

  flines_in <- sf::st_transform(flines_in, 4269)

  point <- sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
    sf::st_point(c(-76.91711, 39.40884)),
    sf::st_point(c(-76.88081, 39.36354))), crs = 4269)

  # geographic input reads search_radius in degrees for this release (G-4)
  index <- function(...) suppressWarnings(index_points_to_lines(...))

  expected <- data.frame(point_id = c(1, 2, 3),
    COMID = c(11688298, 11688808, 11688980),
    id_measure = c(2.0442, 50.833, 77.2922),
    REACHCODE = c("02060003000579",
      "02060003000519",
      "02060003000253"),
    REACHCODE_measure = c(2.0442, 50.833, 77.2922),
    offset = c(6.80296e-06,
      2.459846e-04,
      1.558380e-04))

  expect_equal(index(flines_in, point, search_radius = sr), expected, tolerance = 1e-3)

  # precision adds candidates only; the measures are those without it (G-8)
  expect_equal(index(flines_in, point, search_radius = sr, precision = 5),
    expected, tolerance = 1e-3)

  matches <- index(flines_in, point, search_radius = sr, max_matches = 10)
  expect_true("point_id" %in% names(matches))

  matches2 <- index(flines_in, point, search_radius = sr,
    precision = 50, max_matches = 10)

  expect_equal(nrow(matches), nrow(matches2))

  expect_true(all(matches2$REACHCODE %in% matches$REACHCODE))

  expect_equal(index(flines_in, point,
    search_radius = units::set_units(0.2, "degrees"),
    ids = c(11689926, 11690110, 11688990))$COMID,
  c(11689926L, 11690110L, 11688990L))

  # check that a large search radius still works
  expect_equal(index(flines_in, point,
    search_radius = units::set_units(5, "degrees"),
    ids = c(11689926, 11690110, 11688990))$COMID,
  c(11689926L, 11690110L, 11688990L))

  expect_error(index(flines_in, point,
    search_radius = units::set_units(0.2, "degrees"),
    ids = c(11689926, 11690110, 11688992)),
  "These ids are not flowline ids in the network: 11688992")

  expect_error(index(flines_in, point,
    search_radius = units::set_units(0.2, "degrees"),
    ids = c(11689926, 11690110)),
  "ids must hold one flowline id per point")

})

test_that("multipart indexing", {

  points <- sf::read_sf(list.files(pattern = "*flowline_index_reprex.gpkg",
    recursive = TRUE, full.names = TRUE), "sites")
  lines <- sf::read_sf(list.files(pattern = "*flowline_index_reprex.gpkg",
    recursive = TRUE, full.names = TRUE), "reaches")

  # a bare search_radius is meters (SPEC G-2); a multipart flowline warns
  # (G-10)
  warn <- capture_warnings(index <- index_points_to_lines(lines, points,
    search_radius = 500))

  expect_length(warn, 1)
  expect_match(warn, "These flowlines have more than one part")

  expect_true(all(index$COMID == 51664))

})

test_that("no duplicates when using precision", {
  # https://github.com/DOI-USGS/hydroloom/issues/11

  # Define points
  locs <- dplyr::tibble(id = c(1, 2),
    lon = c(-83.87865, -83.87975),
    lat = c(35.60989, 35.60963))
  points <- sf::st_as_sf(locs, coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(5070)
  flines_aoi <- sf::st_buffer(points, dist = units::as_units(5000, "m")) |>
    sf::st_bbox() |>
    sf::st_as_sfc()

  # Define objects that we'd pass to get_flowline_index
  search_rad <- units::as_units(500, "m")
  max_match <- 3
  precision <- 10
  flines <- sf::read_sf(list.files(pattern = "index_precision.gpkg",
    full.names = TRUE, recursive = TRUE))

  check <- index_points_to_lines(x = flines, points = points,
    search_radius = search_rad,
    max_matches = max_match,
    precision = precision) |>
    dplyr::filter(point_id == 2)

  expect_equal(length(unique(check$comid)), 3)
})

test_that("disambiguate", {

  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()

  source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch"))

  points <- sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
    sf::st_point(c(-76.91711, 39.40884)),
    sf::st_point(c(-76.88081, 39.36354))),
  crs = 4326)

  hydro_location <- sf::st_sf(point_id = c(1, 2, 3),
    geom = points,
    totda = c(23.6, 7.3, 427.9),
    nameid = c("Patapsco", "", "Falls Run River"))

  indexes <- suppressWarnings(index_points_to_lines(sample_flines,
    hydro_location,
    search_radius = units::set_units(0.2, "degrees"),
    max_matches = 10))

  result <- disambiguate_indexes(indexes,
    dplyr::select(sample_flines, COMID, TotDASqKM),
    dplyr::select(hydro_location, point_id, totda))

  expect_equal(nrow(result), 3)

  expect_equal(names(result),
    c("point_id", "COMID", "id_measure", "REACHCODE", "REACHCODE_measure", "offset"))

  result <- disambiguate_indexes(indexes,
    hy(dplyr::select(sample_flines, COMID, TotDASqKM)),
    dplyr::select(hydro_location, point_id, totda))

  expect_equal(nrow(result), 3)

  expect_equal(names(result),
    c("point_id", "id", "id_measure", "aggregate_id",
      "aggregate_id_measure", "offset"))

  result <- disambiguate_indexes(indexes,
    dplyr::select(sample_flines, COMID, GNIS_NAME),
    dplyr::select(hydro_location, point_id, nameid))

  expect_equal(nrow(result[result$point_id == 1, ]), 1)

  expect_equal(nrow(result[result$point_id == 2, ]), 1)

  expect_equal(nrow(result[result$point_id == 3, ]), 1)

  expect_error(disambiguate_indexes(indexes,
    dplyr::select(sample_flines, COMID, GNIS_NAME),
    hydro_location),
  "^hydro_location must have two columns besides any geometry")

  expect_error(disambiguate_indexes(indexes,
    dplyr::select(sample_flines, COMID, GNIS_NAME),
    dplyr::select(hydro_location, point_id, totda)),
  "must both be numbers or both be text")
})

test_that("3dhp", {
  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")

  try(source(system.file("extdata", "3dhp_yahara_flowlines.R", package = "hydrogeofetch")))

  if (!grepl("geojson", sample_3dhp_data)) skip("data not available?")

  threedhp_data <- sf::read_sf(sample_3dhp_data)

  suppressWarnings(threedhp_data <- select(threedhp_data, id3dhp, mainstemid) |>
    sf::st_transform(5070) |>
    sf::st_cast("LINESTRING"))

  expect_message(threedhp_data <- add_measures(threedhp_data), "no toid found")

  point <- sf::st_as_sfc("POINT (-89.3525 43.20889)", crs = 4326) |>
    sf::st_transform(5070)

  expect_equal(index_points_to_lines(threedhp_data, point),
    structure(list(point_id = 1L, id3dhp = "9Q1QM",
      id_measure = 80.7,
      mainstemid = "https://geoconnex.us/ref/mainstems/377002",
      mainstemid_measure = 80.7, offset = 16.825),
    row.names = c(NA, -1L),
    class = "data.frame"), tolerance = 0.1)
})

test_that("aggregate_ids constrains placement to the named mainstem", {
  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")

  try(source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch")))

  if (!exists("sample_new_hope_3dhp") || !file.exists(sample_new_hope_3dhp))
    skip("new_hope 3dhp sample not available")

  d <- sf::read_sf(sample_new_hope_3dhp)
  d <- suppressWarnings(sf::st_cast(d, "LINESTRING"))
  d <- sf::st_transform(d, 5070)

  ne <- "https://geoconnex.us/ref/mainstems/2408627"
  nh <- "https://geoconnex.us/ref/mainstems/2408056"

  # the confluence point is the end of Northeast Creek's bottom flowline
  # nearer the receiving river
  ne_fl <- d[d$mainstemid == ne, ]
  nh_fl <- d[d$mainstemid == nh, ]
  bottom <- ne_fl[which.min(ne_fl$hydrosequence), ]
  coords <- sf::st_coordinates(bottom)

  end_first <- sf::st_sfc(sf::st_point(as.numeric(coords[1, c("X", "Y")])),
    crs = sf::st_crs(d))
  end_last <- sf::st_sfc(sf::st_point(as.numeric(coords[nrow(coords), c("X", "Y")])),
    crs = sf::st_crs(d))

  mouth <- if (min(as.numeric(sf::st_distance(end_first, nh_fl))) <
    min(as.numeric(sf::st_distance(end_last, nh_fl)))) {
    end_first
  } else {
    end_last
  }

  sr <- units::set_units(500, "m")

  without <- index_points_to_lines(d, mouth, search_radius = sr)
  expect_equal(without$mainstemid, nh)

  with_agg <- index_points_to_lines(d, mouth, search_radius = sr,
    aggregate_ids = ne)
  expect_equal(with_agg$mainstemid, ne)
})

test_that("aggregate_ids input errors", {
  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()

  flines_in <- sf::st_transform(sample_flines, 4269)

  point <- sf::st_sfc(sf::st_point(c(-76.86876, 39.49345)), crs = 4269)

  expect_error(suppressWarnings(index_points_to_lines(flines_in, point,
    ids = 11688298, aggregate_ids = "02060003000579")),
  "ids and aggregate_ids cannot both be given")

  points <- sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
    sf::st_point(c(-76.91711, 39.40884))), crs = 4269)

  expect_error(suppressWarnings(index_points_to_lines(flines_in, points,
    aggregate_ids = "02060003000579")),
  "aggregate_ids must hold one aggregate_id per point")

  expect_error(suppressWarnings(index_points_to_lines(flines_in, points,
    aggregate_ids = c("02060003000579", NA))),
  "aggregate_ids holds missing values, at points 2")
})

test_that("project_point_to_line kernel", {

  # pair 1: a two-segment line, the point projects onto the second segment;
  # pair 2: a point equidistant from two segments takes the first; pair 3: a
  # zero-length line has fraction NaN (SPEC G-6, K-6)
  k <- project_point_to_line(
    rbind(c(15, 5), c(5, 5), c(3, 4)),
    rbind(c(0, 0), c(10, 0), c(20, 0),
      c(0, 0), c(10, 0), c(10, 10), c(0, 10),
      c(0, 0), c(0, 0)),
    c(0, 3, 7, 9))

  expect_equal(k$distance, c(5, 5, 5))
  expect_equal(k$fraction[1:2], c(0.75, 5 / 30))
  expect_true(is.nan(k$fraction[3]))

  empty <- project_point_to_line(matrix(numeric(), ncol = 2),
    matrix(numeric(), ncol = 2), 0)
  expect_identical(empty, list(distance = double(), fraction = double()))
})

test_that("state plane indexes equal the EPSG:5070 indexes (SPEC G-4)", {
  skip_if_no_conformance()

  fx <- function(n) sf::read_sf(file.path(conformance_dir(), "fixtures", paste0(n, ".gpkg")))

  albers <- index_points_to_lines(fx("index_points_to_lines_new_hope"),
    fx("index_points_to_lines_new_hope_points"))
  feet <- index_points_to_lines(fx("index_points_to_lines_new_hope_state_plane"),
    fx("index_points_to_lines_new_hope_points_state_plane"))

  expect_identical(feet$COMID, albers$COMID)

  # offsets in meters within 1 m; measures within 2 m along each flowline,
  # since the two projections scale distances differently by direction
  expect_true(all(abs(feet$offset - albers$offset) < 1))

  nh <- fx("index_points_to_lines_new_hope")
  len_m <- nh$LENGTHKM[match(albers$COMID, nh$COMID)] * 1000
  expect_true(all(abs(feet$id_measure - albers$id_measure) * len_m / 100 < 2))
})

test_that("zero points return a typed zero-row result (SPEC I-11)", {

  x <- sf::st_sf(id = 1:2, geom = sf::st_sfc(
    sf::st_linestring(rbind(c(0, 100), c(0, 0))),
    sf::st_linestring(rbind(c(100, 100), c(100, 0))), crs = 5070))

  r <- index_points_to_lines(x, sf::st_sfc(crs = 5070))

  expect_identical(nrow(r), 0L)
  expect_type(r$point_id, "integer")
  expect_type(r$id_measure, "double")
  expect_type(r$offset, "double")
})

test_that("a point at a shared vertex goes on the lower flowline (SPEC G-9)", {

  # 1 ends at (0, 100) where 2 starts; the point is 10 m from that vertex and
  # nearer neither interior, so 2 at id_measure 100 comes before 1 at 0,
  # though 1 comes first in byte order
  x <- sf::st_sf(id = 1:2, geom = sf::st_sfc(
    sf::st_linestring(rbind(c(0, 200), c(0, 100))),
    sf::st_linestring(rbind(c(0, 100), c(-100, 0))), crs = 5070))

  p <- sf::st_sfc(sf::st_point(c(10, 100)), crs = 5070)

  r <- index_points_to_lines(x, p, max_matches = 2)

  expect_identical(r$id, c(2L, 1L))
  expect_identical(r$id_measure, c(100, 0))
})
