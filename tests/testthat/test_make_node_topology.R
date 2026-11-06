# Node values are compared by the conformance cases (algorithms/make_node_topology.md).
# These tests check what a case cannot: classes, column order, and agreement
# with the NHDPlus nodes and divergence of new_hope.

test_that("make_node_topology", {
  nhf <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  d <- add_toids(
    dplyr::select(nhf, COMID, FromNode, ToNode, Divergence, FTYPE,
      AreaSqKM, LENGTHKM, GNIS_ID),
  )

  expect_error(make_node_topology(d), "already gives each flowline the junction points",
    class = "hydroloom_representation_error")

  x <- dplyr::select(d, -FromNode, -ToNode)

  y <- make_node_topology(x)

  expect_s3_class(y, "sf")

  expect_equal(names(y), c("COMID", "toid", "fromnode", "tonode",
    "Divergence", "FTYPE", "AreaSqKM", "LENGTHKM",
    "GNIS_ID", "geom"))

  y <- make_node_topology(x, add = FALSE)

  expect_s3_class(y, "tbl_df")

  expect_equal(names(y), c("COMID", "fromnode", "tonode"))

  # we expect the same number of tonodes
  expect_equal(length(unique(d$ToNode)), length(unique(y$tonode)))

  # we expect more fromnodes because we lost divergences.
  expect_equal(length(unique(nhf$FromNode)) + sum(nhf$Divergence == 2),
    length(unique(y$fromnode)))

  # just the divergences which have unique fromids in x but don't in new hope.
  add_div <- add_toids(st_drop_geometry(dplyr::select(nhf,
    COMID, FromNode, ToNode)),
  return_dendritic = FALSE)
  add_div <- add_div[add_div$toid %in%
    nhf$COMID[nhf$Divergence == 2], ]

  z <- make_node_topology(dplyr::select(x, -Divergence), add_div = add_div)

  # with the diverted paths added, the same number of fromnodes as new hope
  expect_equal(length(unique(nhf$FromNode)), length(unique(z$fromnode)))

  expect_equal(z$tonode[z$COMID == 8893700], z$fromnode[z$COMID == 8893714])
  expect_equal(z$tonode[z$COMID == 8893700], z$fromnode[z$COMID == 8893706])

  # if we put these in the same order, the new divergence attribute should match
  z <- dplyr::left_join(dplyr::select(st_drop_geometry(x), COMID), z, by = "COMID")
  expect_equal(z$divergence, x$Divergence)

})

test_that("add_div = TRUE returns an hy_node with names restored", {
  x <- data.frame(COMID = c(1L, 1L, 2L, 3L), toid = c(2L, 3L, 0L, 0L))

  y <- make_node_topology(x, add_div = TRUE, add = FALSE)

  expect_equal(names(y), c("COMID", "fromnode", "tonode"))

  expect_s3_class(make_node_topology(hy(x), add_div = TRUE), "hy_node")
})

# The conformance harness matches a stop's ids as a wildcard, so the ids each
# stop names, and their order, are checked here (make_node_topology.md
# Preconditions).
test_that("stops name the flowlines by id in output row order", {
  we <- data.frame(id = 1:6, toid = c(2L, 4L, 5L, 6L, 6L, 0L))
  div <- data.frame(id = 1L, toid = 3L)

  expect_error(
    make_node_topology(data.frame(id = c(1L, 2L, 2L, 3L, 4L),
      toid = c(3L, 3L, 4L, 0L, 0L)), add_div = TRUE),
    "adding one: 3\\. ")

  expect_error(make_node_topology(rbind(we, data.frame(id = 7L, toid = 3L)),
    add_div = div), "adding one: 3\\. ")

  expect_error(make_node_topology(rbind(we, data.frame(id = 7L, toid = 2L)),
    add_div = div), "adding one: 3\\. ")

  inconsistent <- data.frame(id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L),
    toid = c(2L, 3L, 4L, 5L, 6L, 6L, 0L),
    levelpath = c(6L, 5L, 6L, 5L, 6L, 5L, 6L))

  expect_error(make_node_topology(inconsistent, add_div = TRUE),
    "rows: 1\\. ")

  # a's rows come first, so a is named first, though b's second value is
  # the first repeat
  x <- data.frame(id = c("a", "b", "b", "a"), toid = c("c", "c", "d", "d"),
    v = c(1, 1, 2, 2))

  expect_error(make_node_topology(x, add_div = TRUE), "rows: a, b\\. ")
})
