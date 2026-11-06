# Node values are compared by the conformance cases (algorithms/make_node_topology.md).
# These tests check what a case cannot: classes, column order, and agreement
# with the NHDPlus nodes and divergence of new_hope.

test_that("make_node_topology", {
  nhf <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  d <- add_toids(
    dplyr::select(nhf, COMID, FromNode, ToNode, Divergence, FTYPE,
      AreaSqKM, LENGTHKM, GNIS_ID),
  )

  expect_error(make_node_topology(d), "already has fromnode and tonode",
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
