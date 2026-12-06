test_that("attribute topology basics", {

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  # select just the ID and the geometry
  y <- dplyr::select(x, COMID)

  # meters
  y <- sf::st_transform(y, 5070)

  # generate a network from the geometry
  z <- make_attribute_topology(y, 10)

  expect_equal(sum(z$toid == 0), 1)

  # add toids from the source network fromnode tonode
  x <- add_toids(hy(x), return_dendritic = FALSE)

  # make sure that all are the same from scratch
  expect_true(all(sapply(unique(x$id), function(i) {
    xtid <- sort(x[x$id == i, ]$toid)
    ztid <- sort(z[z$COMID == i, ]$toid)

    identical(xtid, ztid)
  })))

  expect_error(make_node_topology(z),
    "add_div is not TRUE")

  # add nodes to network from geometry
  z <- make_node_topology(z, add_div = TRUE)

  # add toids based on those nodes.
  a <- add_toids(z, return_dendritic = FALSE)

  # make sure we get the same toids!
  expect_true(all(z$toid == a$toid))
})

test_that("a repeated id with toid stops on the flownetwork route", {

  x <- sf::st_sf(id = c(1L, 1L, 2L, 3L), toid = c(2L, 3L, 0L, 0L),
    geom = sf::st_sfc(lapply(list(c(0, 0, 0, 1), c(0, 0, 0, 1), c(0, 1, 1, 2), c(0, 1, -1, 2)),
      function(m) sf::st_linestring(matrix(m, ncol = 2, byrow = TRUE))), crs = 5070))

  expect_error(make_attribute_topology(x, 10), "These ids are given to more than one feature: 1")
})
