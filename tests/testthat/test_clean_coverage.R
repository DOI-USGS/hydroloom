# What a manifest case cannot carry: main_part, overrides, the settings of the
# log, and the accessors on a table with no log (algorithms/clean_coverage.md,
# Edge cases). The cases of manifest/clean_coverage.yaml cover the rest.

skip_if_not_installed("geos")

cc_sq <- function(x0, y0, x1, y1) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
}

# two squares that overlap by 100 by 1,000 m; feature 1 is the smaller
cc_two <- function(ids = 1:2) {
  sf::st_sf(id = ids, geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 1000), cc_sq(900, 0, 2500, 1000), crs = 5070))
}

# feature 1 has a square of 100 by 100 m 1,000 m from its main part, against
# feature 2
cc_stray <- function() {
  sf::st_sf(id = 1:2, geometry = sf::st_sfc(
    sf::st_multipolygon(list(
      cc_sq(0, 0, 1000, 1000), cc_sq(3000, 0, 3100, 100))),
    cc_sq(3100, 0, 4100, 100), crs = 5070))
}

test_that("a stray part goes to its neighbour, and the result is as given", {
  out <- clean_coverage(cc_stray())

  expect_equal(nrow(out), 2)
  expect_equal(as.character(sf::st_geometry_type(out)), c("POLYGON", "POLYGON"))

  lg <- coverage_log(out)

  expect_equal(lg$action, "part")
  expect_equal(c(lg$from, lg$to), c(1L, 2L))
  expect_equal(lg$area, 10000)
  expect_equal(lg$share, 10000 / 1010000)
})

test_that("main_part picks the part that is not moved", {
  mp <- sf::st_sfc(
    sf::st_linestring(rbind(c(2900, 50), c(3050, 50))),
    sf::st_linestring(), crs = 5070)

  out <- clean_coverage(cc_stray(), main_part = mp)

  expect_equal(nrow(coverage_log(out)), 0)
  expect_equal(as.character(sf::st_geometry_type(out)),
    c("MULTIPOLYGON", "POLYGON"))

  # no part meets the geometry: the largest part is the main part
  far <- sf::st_sfc(sf::st_linestring(rbind(c(9000, 0), c(9100, 0))),
    sf::st_linestring(), crs = 5070)

  expect_equal(coverage_log(clean_coverage(cc_stray(), main_part = far))$action,
    "part")

  # an empty geometry for the row
  empty <- sf::st_sfc(sf::st_linestring(), sf::st_linestring(), crs = 5070)

  expect_equal(coverage_log(clean_coverage(cc_stray(), main_part = empty))$action,
    "part")

  expect_error(clean_coverage(cc_stray(), main_part = mp[1]),
    "main_part must be one geometry for each feature")
  expect_error(clean_coverage(cc_stray(), main_part = 1:2),
    "main_part must be one geometry for each feature")
})

test_that("an override gives its pair's overlap to its owner", {
  ov <- data.frame(id = 1, other = 2, owner = 2)

  out <- clean_coverage(cc_two(), overrides = ov)
  lg <- coverage_log(out)

  expect_equal(lg$rule, "override")
  expect_equal(c(lg$from, lg$to), c(1L, 2L))
  expect_equal(lg$area, 1e5)

  # the pair in either order, and the ids as decimal text
  ov <- data.frame(id = "2", other = "1", owner = "2")
  lg <- coverage_log(clean_coverage(cc_two(), overrides = ov))

  expect_equal(c(lg$from, lg$to, lg$rule), c(1, 2, "override"))

  # ahead of rank
  x <- cc_two()
  x$rank <- c(1L, 2L)
  ov <- data.frame(id = 1, other = 2, owner = 1)
  lg <- coverage_log(clean_coverage(x, priority = "rank", overrides = ov))

  expect_equal(c(lg$from, lg$to, lg$rule), c(2, 1, "override"))

  # an empty table, or none, changes nothing
  base <- coverage_log(clean_coverage(cc_two()))

  expect_equal(nrow(coverage_log(clean_coverage(cc_two(), overrides = ov[0, ]))), nrow(base))
  expect_equal(coverage_log(clean_coverage(cc_two(), overrides = NULL))$area, base$area)

  # a fixed feature still wins over a row
  x <- cc_two()
  x$rank <- c(1L, 2L)
  lg <- coverage_log(clean_coverage(x, priority = "rank", fixed = 2,
    overrides = data.frame(id = 1, other = 2, owner = 1)))

  expect_equal(c(lg$from, lg$to, lg$rule), c(1, 2, "fixed"))
})

test_that("a row with other and owner missing deletes the feature", {
  ov <- data.frame(id = 1, other = NA, owner = NA)

  out <- clean_coverage(cc_two(), overrides = ov)
  lg <- coverage_log(out)

  expect_equal(out$id, 2L)
  expect_equal(lg$action, "deleted")
  expect_equal(lg$from, 1L)
  expect_equal(lg$area, 1e6)
  expect_equal(lg$rule, "override")

  # a deleted feature is not in the result whether or not it is fixed
  x <- cc_two()
  x$rank <- c(2L, 1L)
  out <- clean_coverage(x, priority = "rank", fixed = 2, overrides = ov)

  expect_equal(out$id, 2L)
})

test_that("the same pair given twice with one owner is allowed", {
  ov <- data.frame(id = c(1, 1), other = c(2, 2), owner = c(2, 2))

  lg <- coverage_log(clean_coverage(cc_two(), overrides = ov))

  expect_equal(nrow(lg), 1)
  expect_equal(lg$rule, "override")
})

test_that("rows that would remove every candidate of a face do not apply to it", {
  # three identical squares: 1 over 2, 2 over 3 and 3 over 1 remove all three
  x <- sf::st_sf(id = 1:3, geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 1000), cc_sq(0, 0, 1000, 1000), cc_sq(0, 0, 1000, 1000),
    crs = 5070))
  ov <- data.frame(id = c(1, 2, 3), other = c(2, 3, 1), owner = c(1, 2, 3))

  out <- clean_coverage(x, overrides = ov)
  lg <- coverage_log(out)

  expect_false("override" %in% lg$rule)
  expect_equal(out$id, 1L)
  expect_equal(lg$rule[lg$action == "overlap"], c("lowest_id", "lowest_id"))
})

test_that("the area of a deleted feature is filled as a gap where max_gap allows", {
  # four squares around a hole of 100 by 100 m, which feature 5 fills
  x <- sf::st_sf(id = 1:5, geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 2100), cc_sq(1100, 0, 2100, 2100),
    cc_sq(1000, 0, 1100, 1000), cc_sq(1000, 1100, 1100, 2100),
    cc_sq(1000, 1000, 1100, 1100), crs = 5070))
  ov <- data.frame(id = 5, other = NA, owner = NA)

  out <- clean_coverage(x, overrides = ov)
  lg <- coverage_log(out)

  expect_equal(out$id, 1:4)
  expect_equal(lg$action, c("deleted", "gap"))
  expect_equal(lg$area, c(10000, 10000))
  expect_equal(nrow(coverage_gaps(out)), 0)

  # under the area of the hole it is kept
  out <- clean_coverage(x, max_gap = 5000, overrides = ov)

  expect_equal(coverage_log(out)$action, "deleted")
  expect_equal(coverage_gaps(out)$area, 10000)
})
test_that("overrides stops on rows it cannot read", {
  expect_error(clean_coverage(cc_two(), overrides = data.frame(id = 1, other = 2)),
    "overrides must be a table with the columns id, other and owner.* missing owner")

  # a feature not in x, an owner outside the pair, one of other and owner
  # missing, a pair with two owners
  for (ov in list(
    data.frame(id = 9, other = 2, owner = 2),
    data.frame(id = 1, other = 2, owner = 3),
    data.frame(id = 1, other = 2, owner = NA),
    data.frame(id = c(1, 2), other = c(2, 1), owner = c(1, 2)))) {
    expect_error(clean_coverage(cc_two(), overrides = ov),
      "These rows of overrides identify a feature that is not in the polygons")
  }

  expect_error(clean_coverage(cc_two(), overrides = data.frame(
    id = c(1, 2), other = c(2, 1), owner = c(1, 2))), "polygons.*: 1, 2\\.")

  # a pair with no overlap
  x <- sf::st_sf(id = 1:3, geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 1000), cc_sq(900, 0, 2500, 1000),
    cc_sq(5000, 0, 6000, 1000), crs = 5070))

  expect_error(
    clean_coverage(x, overrides = data.frame(id = 1, other = 3, owner = 1)),
    "These rows of overrides identify two features that do not overlap: 1\\.")

  # nor does a pair with a deleted feature
  expect_error(
    clean_coverage(x, overrides = data.frame(id = c(1, 1), other = c(NA, 2),
      owner = c(NA, 2))),
    "do not overlap: 2\\.")
})

test_that("the log carries the settings of the run", {
  lg <- coverage_log(clean_coverage(cc_two(), max_gap = 5, erode_frac = 0.1))
  st <- attr(lg, "settings")

  expect_equal(st$max_gap, 5)
  expect_equal(st$erode_frac, 0.1)
  expect_equal(st$overlap_rule, c("smallest_area", "longest_boundary"))
  expect_false(st$main_part)
})

test_that("the accessors stop on a table with no log", {
  out <- clean_coverage(cc_two())

  expect_s3_class(coverage_log(out), "data.frame")
  expect_s3_class(coverage_gaps(out), "sf")

  expect_error(coverage_log(cc_two()), "no coverage_log to read")
  expect_error(coverage_gaps(cc_two()), "no coverage_gaps to read")

  # a rebuilt table drops the attributes; sf keeps them through `[`
  rebuilt <- data.frame(out)

  expect_error(coverage_log(rebuilt), "no coverage_log to read")
  expect_error(coverage_gaps(rebuilt), "no coverage_gaps to read")

  # the result is not changed by reading
  before <- out
  coverage_log(out)
  coverage_gaps(out)

  expect_identical(out, before)
})

test_that("an hy table comes back as hy, and the geometry column keeps its name", {
  x <- cc_two()
  names(x)[names(x) == "geometry"] <- "geom_x"
  sf::st_geometry(x) <- "geom_x"

  out <- clean_coverage(x)

  expect_equal(attr(out, "sf_column"), "geom_x")
  expect_s3_class(out, "sf")
  expect_false(inherits(out, "hy"))

  out <- clean_coverage(hy(cc_two()))

  expect_s3_class(out, "hy")
  expect_equal(out$id, 1:2)
})

test_that("areas are in square meters whatever the CRS unit", {
  x <- sf::st_sf(id = 1:4, geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 2100), cc_sq(1100, 0, 2100, 2100),
    cc_sq(1000, 0, 1100, 1000), cc_sq(1000, 1100, 1100, 2100), crs = 2264))

  # the hole is 10,000 ft2, 929.03 m2
  out <- clean_coverage(x, max_gap = 1000)

  expect_equal(nrow(coverage_gaps(out)), 0)
  expect_equal(coverage_log(out)$area, 10000 * (1200 / 3937)^2, tolerance = 1e-6)

  out <- clean_coverage(x, max_gap = 900)

  expect_equal(coverage_gaps(out)$area, 10000 * (1200 / 3937)^2, tolerance = 1e-6)
})

test_that("ids tie in byte order of their decimal text", {
  x <- sf::st_sf(id = c(9L, 10L), geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 1000), cc_sq(0, 0, 1000, 1000), crs = 5070))

  lg <- coverage_log(clean_coverage(x))

  # 10 takes the whole square, so 9 is dropped as covered
  expect_equal(lg$action, c("overlap", "dropped"))
  expect_equal(c(lg$from[1], lg$to[1], lg$rule[1]), c(9, 10, "lowest_id"))
})

test_that("numeric arguments are checked", {
  expect_error(clean_coverage(cc_two(), max_gap = NULL), "max_gap is missing")
  expect_error(clean_coverage(cc_two(), part_max = NA_real_), "part_max is missing")
  expect_error(clean_coverage(cc_two(), min_area = "1"), "min_area is not one number")
  expect_error(clean_coverage(cc_two(), erode_frac = TRUE), "erode_frac is not one number")
  expect_error(clean_coverage(cc_two(), precision = c(1, 2)), "precision is not one number")
  expect_error(clean_coverage(cc_two(), max_gap = -1), "max_gap is -1")
  expect_error(clean_coverage(cc_two(), erode_frac = 1.5), "erode_frac is 1.5")
})

# The same inputs and the same answers as test_clean_coverage.py
# test_fixed_overlap_and_overrides_messages
test_that("the two stops name each pair once and every row of a pair", {
  x <- sf::st_sf(id = c(30L, 10L, 20L), geometry = sf::st_sfc(
    cc_sq(0, 0, 1000, 1000), cc_sq(900, 0, 2000, 1000),
    cc_sq(800, 0, 1900, 1000), crs = 5070))

  expect_error(clean_coverage(x, fixed = c(TRUE, TRUE, TRUE)),
    "min_area or more: 30-10, 30-20, 10-20\\.")

  ov <- data.frame(id = c(1, 2, 1, 9), other = c(2, 1, 2, 1),
    owner = c(1, 2, 1, 1))

  expect_error(clean_coverage(cc_two(), overrides = ov),
    "two different owners: 1, 2, 3, 4\\.")
})