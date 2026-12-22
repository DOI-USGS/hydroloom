test_that("check_valid returns NULL for NULL input", {
  expect_null(check_valid(NULL))
})

test_that("check_valid stops with keyed text", {
  for (x in list(data.frame(a = 1), 42)) {
    e <- expect_error(check_valid(x), class = "hydroloom_representation_error")
    expect_true(warning_matches_key(conditionMessage(e), "check_valid_geometry_required"))
  }

  p <- sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))))
  e <- expect_error(check_valid(sf::st_sfc(p), out_prj = 5070))
  expect_true(warning_matches_key(conditionMessage(e), "check_valid_crs_missing"))
})

test_that("check_valid handles valid polygons", {
  p <- sf::st_polygon(list(
    rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))
  ))
  x <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))

  result <- check_valid(x)
  expect_s3_class(result, "sf")
  expect_true(all(sf::st_is_valid(result)))
})

test_that("check_valid fixes invalid geometry", {
  # Bowtie polygon (self-intersecting)
  p <- sf::st_polygon(list(
    rbind(c(0, 0), c(10, 10), c(10, 0), c(0, 10), c(0, 0))
  ))
  x <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))

  # Message only fires in interactive(); just verify it fixes the geometry
  result <- check_valid(x)
  expect_true(all(sf::st_is_valid(result)))
})

test_that("check_valid reprojects when out_prj differs", {
  p <- sf::st_polygon(list(
    rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))
  ))
  x <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))

  result <- check_valid(x, out_prj = sf::st_crs(4326))
  expect_equal(sf::st_crs(result), sf::st_crs(4326))
})

test_that("check_valid demotes single-part MULTIPOLYGON to POLYGON", {
  p <- sf::st_multipolygon(list(
    list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0)))
  ))
  x <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))

  result <- check_valid(x)
  expect_equal(
    as.character(sf::st_geometry_type(result, by_geometry = FALSE)),
    "POLYGON"
  )
})

test_that("check_valid.sf handles GEOMETRYCOLLECTION from st_make_valid", {
  # Figure-8 with pinch point — invalid polygon that gets repaired
  coords <- rbind(c(0,0), c(5,5), c(10,0), c(10,10), c(5,5), c(0,10), c(0,0))
  p <- sf::st_polygon(list(coords))
  x <- sf::st_sf(geometry = sf::st_sfc(p, crs = 5070))

  result <- check_valid(x)
  expect_true(all(sf::st_is_valid(result)))
  types <- as.character(sf::st_geometry_type(result, by_geometry = TRUE))
  expect_false(any(grepl("^GEOM", types)))
})

test_that("check_valid.sf demotes single-part MULTILINESTRING to LINESTRING", {
  l <- sf::st_multilinestring(list(rbind(c(0, 0), c(1, 1))))
  x <- sf::st_sf(geometry = sf::st_sfc(l, crs = 5070))

  result <- check_valid(x)
  expect_equal(
    as.character(sf::st_geometry_type(result, by_geometry = FALSE)),
    "LINESTRING"
  )
})

test_that("check_valid.sf unifies residual mixed geometry types", {
  # Mix of POLYGON + GEOMETRYCOLLECTION; polygons dominate, GC gets cast/dropped
  p1 <- sf::st_polygon(list(rbind(c(0,0), c(10,0), c(10,10), c(0,10), c(0,0))))
  p2 <- sf::st_polygon(list(rbind(c(20,20), c(30,20), c(30,30), c(20,30), c(20,20))))
  gc <- sf::st_geometrycollection(list(
    sf::st_polygon(list(rbind(c(40,40), c(50,40), c(50,50), c(40,50), c(40,40)))),
    sf::st_linestring(rbind(c(40,40), c(45,45)))
  ))
  x <- sf::st_sf(geometry = sf::st_sfc(p1, p2, gc, crs = 5070))

  result <- check_valid(x)
  types <- as.character(sf::st_geometry_type(result, by_geometry = TRUE))
  expect_false(any(grepl("^GEOM", types)))
})

test_that("check_valid.sfc mirrors sf behavior", {
  # Valid polygon

  p <- sf::st_polygon(list(rbind(c(0,0), c(10,0), c(10,10), c(0,10), c(0,0))))
  result <- check_valid(sf::st_sfc(p, crs = 5070))
  expect_s3_class(result, "sfc")
  expect_true(all(sf::st_is_valid(result)))

  # Bowtie (invalid)
  p <- sf::st_polygon(list(rbind(c(0,0), c(10,10), c(10,0), c(0,10), c(0,0))))
  result <- check_valid(sf::st_sfc(p, crs = 5070))
  expect_true(all(sf::st_is_valid(result)))

  # MULTIPOLYGON demotion
  p <- sf::st_multipolygon(list(
    list(rbind(c(0,0), c(10,0), c(10,10), c(0,10), c(0,0)))
  ))
  result <- check_valid(sf::st_sfc(p, crs = 5070))
  expect_equal(
    as.character(sf::st_geometry_type(result, by_geometry = FALSE)),
    "POLYGON"
  )

  # Reprojection
  p <- sf::st_polygon(list(rbind(c(0,0), c(10,0), c(10,10), c(0,10), c(0,0))))
  result <- check_valid(sf::st_sfc(p, crs = 5070), out_prj = sf::st_crs(4326))
  expect_equal(sf::st_crs(result), sf::st_crs(4326))

  # GEOMETRYCOLLECTION from repair
  coords <- rbind(c(0,0), c(5,5), c(10,0), c(10,10), c(5,5), c(0,10), c(0,0))
  result <- check_valid(sf::st_sfc(sf::st_polygon(list(coords)), crs = 5070))
  types <- as.character(sf::st_geometry_type(result, by_geometry = TRUE))
  expect_false(any(grepl("^GEOM", types)))

  # Residual mixed types (POLYGON + GEOMETRYCOLLECTION)
  p1 <- sf::st_polygon(list(rbind(c(0,0), c(10,0), c(10,10), c(0,10), c(0,0))))
  p2 <- sf::st_polygon(list(rbind(c(20,20), c(30,20), c(30,30), c(20,30), c(20,20))))
  gc <- sf::st_geometrycollection(list(
    sf::st_polygon(list(rbind(c(40,40), c(50,40), c(50,50), c(40,50), c(40,40)))),
    sf::st_linestring(rbind(c(40,40), c(45,45)))
  ))
  result <- check_valid(sf::st_sfc(p1, p2, gc, crs = 5070))
  types <- as.character(sf::st_geometry_type(result, by_geometry = TRUE))
  expect_false(any(grepl("^GEOM", types)))
})

test_that("check_valid keeps every row and each row's own dimension", {
  m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
  sq <- sf::st_polygon(list(m(0, 0, 10, 0, 10, 10, 0, 10, 0, 0)))
  gc <- sf::st_geometrycollection(list(sf::st_linestring(m(40, 40, 45, 45))))
  x <- sf::st_sf(a = 1:3, geometry = sf::st_sfc(sq, gc,
    sf::st_linestring(m(0, 0, 1, 1)), crs = 5070))

  result <- check_valid(x)
  expect_equal(result$a, 1:3)
  expect_equal(as.character(sf::st_geometry_type(result)),
    c("POLYGON", "LINESTRING", "LINESTRING"))
  expect_equal(sf::st_is_empty(result), c(FALSE, FALSE, FALSE))

  l <- sf::st_sfc(sf::st_linestring(m(0, 0, 0, 0)), sf::st_linestring(m(0, 0, 1, 0)),
    crs = 5070)
  result <- check_valid(l)
  expect_equal(as.character(sf::st_geometry_type(result)), c("LINESTRING", "LINESTRING"))
  expect_true(sf::st_is_empty(result[[1]]))
})

test_that("check_valid repairs on the plane whatever the CRS", {
  m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
  bowtie <- sf::st_polygon(list(m(-90, 40, -89, 41, -89, 40, -90, 41, -90, 40)))
  use_s2 <- sf::sf_use_s2()

  result <- check_valid(sf::st_sfc(bowtie, crs = 4326))
  expect_equal(sf::st_as_text(result[[1]]), paste0("MULTIPOLYGON (((-90 40, -90 41, ",
    "-89.5 40.5, -90 40)), ((-89.5 40.5, -89 41, -89 40, -89.5 40.5)))"))
  expect_identical(sf::sf_use_s2(), use_s2)
})

test_that("check_valid keeps geometry with no CRS", {
  p <- sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))))
  result <- check_valid(sf::st_sfc(p))
  expect_true(is.na(sf::st_crs(result)))
  expect_equal(sf::st_as_text(result[[1]]), "POLYGON ((0 0, 0 10, 10 10, 10 0, 0 0))")
})

test_that("get_empty returns correct empty geometries", {
  expect_true(sf::st_is_empty(hydroloom:::get_empty("POLYGON")))
  expect_true(sf::st_is_empty(hydroloom:::get_empty("MULTIPOLYGON")))
  expect_true(sf::st_is_empty(hydroloom:::get_empty("LINESTRING")))
  expect_true(sf::st_is_empty(hydroloom:::get_empty("MULTILINESTRING")))
  expect_true(sf::st_is_empty(hydroloom:::get_empty("POINT")))
  expect_true(sf::st_is_empty(hydroloom:::get_empty("MULTIPOINT")))
  expect_error(hydroloom:::get_empty("BOGUS"), "unexpected geometry type")
})
