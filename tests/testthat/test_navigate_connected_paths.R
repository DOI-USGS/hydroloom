test_that("navigate connected paths", {
  fline <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))

  outlets <- c(5329357, 5329317, 5329365, 5329435, 5329817)

  fline <- add_toids(fline)

  pl <- navigate_connected_paths(fline, outlets)

  expect_equal(nrow(pl), 10)

  expect_type(pl$path, "list")

  expect_equal(pl$network_distance_km[pl$id_1 == 5329357 & pl$id_2 == 5329365],
    3.6, tolerance = 0.01)
  expect_equal(pl$network_distance_km[pl$id_1 == 5329357 & pl$id_2 == 5329817],
    8.9, tolerance = 0.01)

  outlets <- c(outlets, 5329303)

  pl <- navigate_connected_paths(fline, outlets)

  expect_equal(nrow(pl), 15)

  expect_equal(pl$network_distance_km[pl$id_1 == 5329317 & pl$id_2 == 5329303],
    5.8, tolerance = 0.01)

  expect_error(navigate_connected_paths(fline, c(outlets, 12345)),
    "These outlets are not ids in the network: 12345")

  mess <- capture_messages(navigate_connected_paths(fline, outlets, status = TRUE))

  pbopts <- pbapply::pboptions(type = "none")
  on.exit(pbapply::pboptions(pbopts), add = TRUE)

  expect_equal(length(mess), 2)
})

# List input/output, same case as above
test_that("navigate_connected_paths", {
  fline <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))
  outlets_vec <- c(5329357, 5329317, 5329365, 5329435, 5329817)
  fline <- add_toids(fline)

  pl <- navigate_connected_paths(fline, outlets_vec)

  # Checking recycling behavior
  outlets <- list(
    outlets_vec[1],
    outlets_vec[-1]
  )

  exp_len <- expand.grid(outlets) |> nrow()
  pl_recycle <- navigate_connected_paths(fline, outlets)
  expect_equal(nrow(pl_recycle), exp_len)
  
  # Checking if we can suppy pairs as-is with no recycling
  outlets <- list(
    outlets_vec[1:2],
    outlets_vec[3:4]
  )

  pl_asis <- navigate_connected_paths(fline, outlets)
  expect_equal(nrow(pl_asis), 2)

  # Checking for bad input (also names don't matter)
  expect_error(navigate_connected_paths(fline, list(1)))
  expect_error(navigate_connected_paths(fline, list(1, 2, 3)))

  # Checking for correctness with list input
  expect_equal(pl_asis$network_distance_km[pl_asis$id_1 == 5329357 & pl_asis$id_2 == 5329365],
    3.6, tolerance = 0.01)
})

# outlets = NULL is in no form; is.atomic(NULL) is TRUE before R 4.4
test_that("navigate_connected_paths stops on NULL outlets", {

  x <- data.frame(id = 1:2, toid = c(2L, 0L), length_km = 1)

  expect_error(navigate_connected_paths(x, NULL),
    "outlets is not one of the forms navigate_connected_paths() reads", fixed = TRUE)
})
