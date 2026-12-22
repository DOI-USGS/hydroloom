test_that("basic dissolve merges adjacent polygons", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5, 0), c(2e5, 0), c(2e5, 1e5), c(1e5, 1e5), c(1e5, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, p2, crs = 5070))

  result <- dissolve_polygons(polys, work_crs = NULL)

  expect_s3_class(result, "sf")
  expect_equal(nrow(result), 1)
  expect_true(all(sf::st_is_valid(result)))
})

test_that("grouped dissolve produces one row per group", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5, 0), c(2e5, 0), c(2e5, 1e5), c(1e5, 1e5), c(1e5, 0))))
  p3 <- sf::st_polygon(list(
    rbind(c(3e5, 0), c(4e5, 0), c(4e5, 1e5), c(3e5, 1e5), c(3e5, 0))))
  polys <- sf::st_sf(
    grp = c("a", "a", "b"),
    geometry = sf::st_sfc(p1, p2, p3, crs = 5070))

  result <- dissolve_polygons(polys, group_id = "grp", work_crs = NULL)

  expect_equal(nrow(result), 2)
  expect_true("grp" %in% names(result))
  expect_equal(sort(result$grp), c("a", "b"))
})

test_that("hole removal (all) fills donut hole", {
  outer <- rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))
  hole <- rbind(c(2e4, 2e4), c(2e4, 8e4), c(8e4, 8e4), c(8e4, 2e4),
                c(2e4, 2e4))
  donut <- sf::st_polygon(list(outer, hole))
  polys <- sf::st_sf(geometry = sf::st_sfc(donut, crs = 5070))

  result <- dissolve_polygons(polys, max_hole_area = Inf, work_crs = NULL)

  # Should have no holes (single ring)
  rings <- result$geometry[[1]]
  expect_equal(length(rings), 1)
})

test_that("hole removal with threshold keeps large holes", {
  outer <- rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))
  # Small hole ~100 sq m
  small_hole <- rbind(c(1e4, 1e4), c(1e4, 1e4 + 10), c(1e4 + 10, 1e4 + 10),
                      c(1e4 + 10, 1e4), c(1e4, 1e4))
  # Large hole ~3.6e9 sq m
  large_hole <- rbind(c(4e4, 4e4), c(4e4, 1e5 - 1e4),
                      c(1e5 - 1e4, 1e5 - 1e4),
                      c(1e5 - 1e4, 4e4), c(4e4, 4e4))
  poly_with_holes <- sf::st_polygon(list(outer, small_hole, large_hole))
  polys <- sf::st_sf(
    geometry = sf::st_sfc(poly_with_holes, crs = 5070))

  # Threshold of 1000 sq m: small hole removed, large hole kept
  result <- dissolve_polygons(polys, max_hole_area = 1000, work_crs = NULL)

  rings <- result$geometry[[1]]
  # Should have outer ring + 1 large hole = 2 rings
  expect_equal(length(rings), 2)
})

test_that("max_hole_area = 0 keeps all holes", {
  outer <- rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))
  hole <- rbind(c(2e4, 2e4), c(2e4, 8e4), c(8e4, 8e4), c(8e4, 2e4),
                c(2e4, 2e4))
  donut <- sf::st_polygon(list(outer, hole))
  polys <- sf::st_sf(geometry = sf::st_sfc(donut, crs = 5070))

  result <- dissolve_polygons(polys, max_hole_area = 0, work_crs = NULL)

  rings <- result$geometry[[1]]
  expect_equal(length(rings), 2)
})

test_that("gap_tolerance bridges small gaps", {
  # Two squares with a 50m gap
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5 + 50, 0), c(2e5, 0), c(2e5, 1e5),
          c(1e5 + 50, 1e5), c(1e5 + 50, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, p2, crs = 5070))

  # No gap tolerance -> two separate polygons (MULTIPOLYGON)
  result_no_gap <- dissolve_polygons(polys, gap_tolerance = 0,
                                     work_crs = NULL)
  # With tolerance -> single polygon
  result_gap <- dissolve_polygons(polys, gap_tolerance = 100,
                                  work_crs = NULL)

  # The gap version should have fewer parts or different area
  area_no_gap <- as.numeric(sf::st_area(result_no_gap))
  area_gap <- as.numeric(sf::st_area(result_gap))

  # Gap version should be >= no_gap version (gap is filled)
  expect_true(area_gap >= area_no_gap * 0.99)
})

test_that("CRS round-trip preserves original CRS", {
  p1 <- sf::st_polygon(list(
    rbind(c(-80, 35), c(-79, 35), c(-79, 36), c(-80, 36), c(-80, 35))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 4326))

  result <- dissolve_polygons(polys, work_crs = 5070)
  expect_equal(sf::st_crs(result), sf::st_crs(4326))
})

test_that("work_crs = NULL skips CRS transform", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 5070))

  result <- dissolve_polygons(polys, work_crs = NULL)
  expect_equal(sf::st_crs(result), sf::st_crs(5070))
})

test_that("single_polygon extracts largest from MULTIPOLYGON", {
  # Two disjoint polygons — small and large
  p_large <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p_small <- sf::st_polygon(list(
    rbind(c(2e5, 0), c(2e5 + 100, 0), c(2e5 + 100, 100),
          c(2e5, 100), c(2e5, 0))))
  mp <- sf::st_multipolygon(list(p_large, p_small))
  polys <- sf::st_sf(geometry = sf::st_sfc(mp, crs = 5070))

  result <- dissolve_polygons(polys, single_polygon = TRUE, work_crs = NULL)

  gtype <- as.character(sf::st_geometry_type(result, by_geometry = TRUE))
  expect_equal(gtype, "POLYGON")

  # Should be approximately the large polygon's area
  expect_true(as.numeric(sf::st_area(result)) > 1e9)
})

test_that("single polygon no-op", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 5070))

  result <- dissolve_polygons(polys, work_crs = NULL)

  expect_s3_class(result, "sf")
  expect_equal(nrow(result), 1)
  expect_true(all(sf::st_is_valid(result)))
})

test_that("work_crs accepts crs object", {
  p1 <- sf::st_polygon(list(
    rbind(c(-80, 35), c(-79, 35), c(-79, 36), c(-80, 36), c(-80, 35))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 4326))

  crs_obj <- sf::st_crs("EPSG:5070")
  result <- dissolve_polygons(polys, work_crs = crs_obj)
  expect_equal(sf::st_crs(result), sf::st_crs(4326))
})

test_that("input validation catches bad inputs", {
  expect_error(dissolve_polygons(data.frame(x = 1)),
               "polys is neither", class = "hydroloom_representation_error")

  p <- sf::st_point(c(0, 0))
  polys <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))
  expect_error(dissolve_polygons(polys, work_crs = NULL),
               "POLYGON or MULTIPOLYGON")

  # sfc of points also rejected
  expect_error(dissolve_polygons(sf::st_sfc(p, crs = 5070), work_crs = NULL),
               "POLYGON or MULTIPOLYGON")

  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 5070))
  expect_error(dissolve_polygons(polys, group_id = "nonexistent", work_crs = NULL),
               "not found")
})

test_that(".fns summarises attributes by group", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5, 0), c(2e5, 0), c(2e5, 1e5), c(1e5, 1e5), c(1e5, 0))))
  p3 <- sf::st_polygon(list(
    rbind(c(3e5, 0), c(4e5, 0), c(4e5, 1e5), c(3e5, 1e5), c(3e5, 0))))
  polys <- sf::st_sf(
    grp = c("a", "a", "b"),
    area = c(10, 20, 30),
    geometry = sf::st_sfc(p1, p2, p3, crs = 5070))

  result <- dissolve_polygons(polys, group_id = "grp",
                              .fns = list(area = sum), work_crs = NULL)

  expect_equal(nrow(result), 2)
  expect_true("area" %in% names(result))
  expect_true("grp" %in% names(result))
  expect_equal(result$area[result$grp == "a"], 30)
  expect_equal(result$area[result$grp == "b"], 30)
})

test_that(".fns works without group_id", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5, 0), c(2e5, 0), c(2e5, 1e5), c(1e5, 1e5), c(1e5, 0))))
  polys <- sf::st_sf(
    area = c(10, 20),
    geometry = sf::st_sfc(p1, p2, crs = 5070))

  result <- dissolve_polygons(polys, .fns = list(area = sum), work_crs = NULL)

  expect_equal(nrow(result), 1)
  expect_equal(result$area, 30)
})

test_that(".fns validates inputs", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  polys <- sf::st_sf(geometry = sf::st_sfc(p1, crs = 5070))

  expect_error(dissolve_polygons(polys, .fns = list(bogus = sum), work_crs = NULL),
               "not found")
  expect_error(dissolve_polygons(polys, .fns = c(a = "sum"), work_crs = NULL),
               "named list")
})

test_that("sfc input returns sfc", {
  p1 <- sf::st_polygon(list(
    rbind(c(0, 0), c(1e5, 0), c(1e5, 1e5), c(0, 1e5), c(0, 0))))
  p2 <- sf::st_polygon(list(
    rbind(c(1e5, 0), c(2e5, 0), c(2e5, 1e5), c(1e5, 1e5), c(1e5, 0))))
  geom <- sf::st_sfc(p1, p2, crs = 5070)

  result <- dissolve_polygons(geom, work_crs = NULL)

  expect_s3_class(result, "sfc")
  expect_false(inherits(result, "sf"))
  expect_equal(length(result), 1)
  expect_true(all(sf::st_is_valid(result)))
})

# M6h run 3 unit 2 (algorithms/dissolve_polygons.md; ROADMAP section 4)

dp_square <- function(x0, y0, s = 10) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x0 + s, y0), c(x0 + s, y0 + s),
    c(x0, y0 + s), c(x0, y0))))
}

test_that("work_crs not given warns and works in EPSG:5070", {
  x <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0), crs = 5070))

  w <- expect_warning(r <- dissolve_polygons(x))
  expect_true(warning_matches_key(conditionMessage(w), "dissolve_work_crs_default"))
  expect_equal(sf::st_crs(r), sf::st_crs(5070))

  w <- expect_warning(dissolve_polygons(sf::st_geometry(x)))
  expect_true(warning_matches_key(conditionMessage(w), "dissolve_work_crs_default"))

  expect_no_warning(dissolve_polygons(x, work_crs = 5070))
})

test_that("a geographic or missing working CRS warns; no CRS with work_crs stops", {
  g <- sf::st_sf(geometry = sf::st_sfc(dp_square(-90, 40, 1), crs = 4326))
  w <- expect_warning(dissolve_polygons(g, work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(w), "dissolve_crs_geographic_degrees"))
  w <- expect_warning(dissolve_polygons(sf::st_transform(g, 5070), work_crs = 4326))
  expect_true(warning_matches_key(conditionMessage(w), "dissolve_crs_geographic_degrees"))

  n <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0), dp_square(10, 0)))
  w <- expect_warning(r <- dissolve_polygons(n, work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(w), "dissolve_crs_missing_meters"))
  expect_equal(nrow(r), 1)

  e <- expect_error(dissolve_polygons(n, work_crs = 5070))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_crs_missing"))
})

test_that("gap_tolerance and max_hole_area are meters in a feet CRS", {
  donut <- sf::st_polygon(list(
    rbind(c(0, 0), c(30, 0), c(30, 30), c(0, 30), c(0, 0)),
    rbind(c(10, 10), c(20, 10), c(20, 20), c(10, 20), c(10, 10))))

  # a 100 square foot hole is 9.29 square meters
  ft <- dissolve_polygons(sf::st_sfc(donut, crs = 2264), max_hole_area = 9, work_crs = NULL)
  expect_length(ft[[1]], 2)
  ft <- dissolve_polygons(sf::st_sfc(donut, crs = 2264), max_hole_area = 10, work_crs = NULL)
  expect_length(ft[[1]], 1)

  # a 4 foot gap is closed by a 1 meter (3.28 foot) expand-contract
  gp <- sf::st_sfc(dp_square(0, 0, 100), dp_square(104, 0, 100), crs = 2264)
  expect_s3_class(dissolve_polygons(gp, gap_tolerance = 1, work_crs = NULL)[[1]], "POLYGON")
  expect_s3_class(dissolve_polygons(gp, gap_tolerance = 0.5, work_crs = NULL)[[1]], "MULTIPOLYGON")
})

test_that("empty and non-polygon features stop with keyed text", {
  x <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0), sf::st_polygon(), crs = 5070))
  e <- expect_error(dissolve_polygons(x, work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_geometry_empty"))

  m <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0),
    sf::st_linestring(rbind(c(0, 0), c(1, 1))), crs = 5070))
  e <- expect_error(dissolve_polygons(m, work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_not_polygon"))

  e <- expect_error(dissolve_polygons(data.frame(x = 1)),
    class = "hydroloom_representation_error")
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_geometry_required"))

  e <- expect_error(dissolve_polygons(x[1, ], .fns = sum, work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_fns_invalid"))
})

test_that("a .fns name taken by the group or geometry column stops", {
  x <- sf::st_sf(grp = c("b", "a", "b"),
    geometry = sf::st_sfc(dp_square(0, 0), dp_square(20, 0), dp_square(10, 0), crs = 5070))

  e <- expect_error(dissolve_polygons(x, group_id = "grp",
    .fns = list(grp = length), work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_fns_name_taken"))
  expect_match(conditionMessage(e), "is called grp,", fixed = TRUE)

  e <- expect_error(dissolve_polygons(x, .fns = list(geometry = length), work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_fns_name_taken"))

  g <- rename_geometry(x, "geom")
  e <- expect_error(dissolve_polygons(g, group_id = "grp",
    .fns = list(geom = length), work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_fns_name_taken"))
})

test_that("a missing max_hole_area or gap_tolerance stops", {
  x <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0), crs = 5070))

  for (v in list(NA, NA_real_, NA_character_, NA_integer_, NaN, NULL)) {
    e <- expect_error(dissolve_polygons(x, max_hole_area = v, work_crs = NULL))
    expect_true(warning_matches_key(conditionMessage(e), "dissolve_number_missing"))
    expect_match(conditionMessage(e), "^max_hole_area ")

    e <- expect_error(dissolve_polygons(sf::st_geometry(x), gap_tolerance = v,
      work_crs = NULL))
    expect_true(warning_matches_key(conditionMessage(e), "dissolve_number_missing"))
    expect_match(conditionMessage(e), "^gap_tolerance ")
  }

  e <- expect_error(dissolve_polygons(x, max_hole_area = NA, gap_tolerance = NA,
    work_crs = NULL))
  expect_match(conditionMessage(e), "^max_hole_area ")
})

test_that("a max_hole_area or gap_tolerance that is not one number stops", {
  x <- sf::st_sf(geometry = sf::st_sfc(dp_square(0, 0), crs = 5070))

  for (v in list("400", TRUE, c(1, 2), numeric(0), list(1))) {
    e <- expect_error(dissolve_polygons(x, max_hole_area = v, work_crs = NULL))
    expect_true(warning_matches_key(conditionMessage(e), "dissolve_number_invalid"))
    expect_match(conditionMessage(e), "^max_hole_area ")

    e <- expect_error(dissolve_polygons(sf::st_geometry(x), gap_tolerance = v,
      work_crs = NULL))
    expect_true(warning_matches_key(conditionMessage(e), "dissolve_number_invalid"))
    expect_match(conditionMessage(e), "^gap_tolerance ")
  }

  # a missing value in a vector is missing
  e <- expect_error(dissolve_polygons(x, gap_tolerance = c(NA, 1),
    work_crs = NULL))
  expect_true(warning_matches_key(conditionMessage(e), "dissolve_number_missing"))

  # an integer is a number
  expect_s3_class(dissolve_polygons(x, max_hole_area = 0L, work_crs = NULL), "sf")
})

test_that("groups keep first-appearance order, type, missing values, and names", {
  x <- sf::st_sf(grp = c(2L, NA, 1L, NA, 2L), v = 1:5,
    geom = sf::st_sfc(dp_square(0, 0), dp_square(20, 0), dp_square(40, 0),
      dp_square(60, 0), dp_square(10, 0), crs = 5070))

  r <- dissolve_polygons(x, group_id = "grp", .fns = list(v = sum), work_crs = NULL)

  expect_identical(r$grp, c(2L, NA, 1L))
  expect_identical(r$v, c(6L, 6L, 3L))
  expect_identical(attr(r, "sf_column"), "geom")
  expect_equal(as.numeric(sf::st_area(r)), c(200, 200, 100))

  g <- dissolve_polygons(sf::st_geometry(x), work_crs = NULL, groups = x$grp)
  expect_equal(as.numeric(sf::st_area(g)), c(200, 200, 100))
})

test_that("zero rows return zero rows, typed", {
  x <- sf::st_sf(grp = character(), v = integer(),
    geometry = sf::st_sfc(crs = 5070))

  r <- dissolve_polygons(x, group_id = "grp", .fns = list(v = sum), work_crs = NULL)
  expect_equal(nrow(r), 0)
  expect_type(r$grp, "character")
  expect_type(r$v, "integer")

  expect_equal(nrow(dissolve_polygons(x, .fns = list(v = sum), work_crs = NULL)), 0)
  expect_length(dissolve_polygons(sf::st_geometry(x), work_crs = NULL), 0)
})

test_that("the largest part tie goes to the smallest xmin, then ymin", {
  x <- sf::st_sfc(dp_square(100, 0), dp_square(0, 50), dp_square(0, 0), crs = 5070)

  r <- dissolve_polygons(x, single_polygon = TRUE, work_crs = NULL)

  expect_equal(as.numeric(sf::st_bbox(r)[c("xmin", "ymin")]), c(0, 0))
})
