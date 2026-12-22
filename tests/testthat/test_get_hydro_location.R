test_that("get location", {
  if (!requireNamespace("hydrogeofetch", quietly = TRUE)) skip("Missing hydrogeofetch")
  skip_on_cran()

  source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch"))

  points <- sf::st_sfc(sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
    sf::st_point(c(-76.91711, 39.40884)),
    sf::st_point(c(-76.88081, 39.36354))),
  crs = 4326))

  sample_flines <- sf::st_cast(sample_flines, "LINESTRING", warn = FALSE)

  indexes <- suppressWarnings(index_points_to_lines(sample_flines, points))

  # geographic sample flowlines: measured in degrees, with a warning for this
  # release (ROADMAP §4, G-4 row)
  expect_warning(locations <- get_hydro_location(indexes, sample_flines),
    "geographic coordinate reference system")

  expect_equal(as.numeric(sf::st_coordinates(locations)[, 1:2]),
    c(-76.8693382, -76.9171064, -76.8807536, 39.4932735,
      39.4090860, 39.3633947), tolerance = 1e-6)

  points <- sf::st_sfc(sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328))),
    crs = 4326))

  indexes <- suppressWarnings(index_points_to_lines(sample_flines, points))

  # geographic sample flowlines: measured in degrees, with a warning for this
  # release (ROADMAP §4, G-4 row)
  expect_warning(locations <- get_hydro_location(indexes, sample_flines),
    "geographic coordinate reference system")

  expect_equal(sf::st_coordinates(locations),
    sf::st_coordinates(sf::st_sfc(sf::st_point(c(-76.8694, 39.49326)), crs = 4326)),
    tolerance = 0.001)

})
