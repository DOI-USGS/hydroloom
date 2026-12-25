# The end-to-end test (VERIFICATION 5): the chain of the article "From a file
# to a model-ready network" (vignettes/articles/workflow.Rmd) on the New Hope
# NHDPlusV2 sample, read with only the columns a raw network file has, and
# compared with the attributes NHDPlusV2 publishes for the same flowlines.
# tests/python/test_workflow.py is the same chain and the same comparisons.

test_that("a raw network file becomes a model-ready network", {
  src <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  x <- src[, c("COMID", "GNIS_ID", "LENGTHKM", "AreaSqKM",
    "FromNode", "ToNode", "Divergence")]

  # the table stays in the file's names; R reports on it through hy()
  available <- function(x) {
    cap <- hy_capabilities(hy(x))
    cap[["function"]][cap$available]
  }

  expect_s3_class(hy(x), "hy_node")
  expect_false("sort_network" %in% available(x))

  x <- add_toids(x)
  expect_s3_class(hy(x), "hy_topo")
  expect_true(all(c("sort_network", "add_levelpaths", "add_pathlength") %in%
    available(x)))

  x <- sort_network(x)

  # every flowline comes before the flowline it flows to
  expect_true(all(match(x$toid[x$toid != 0], x$COMID) > which(x$toid != 0)))

  x$arbolate_sum <- suppressMessages(accumulate_downstream(x, "LENGTHKM"))

  x <- add_levelpaths(x, name_attribute = "GNIS_ID",
    weight_attribute = "arbolate_sum", status = FALSE)
  expect_s3_class(hy(x), "hy_leveled")

  x <- add_streamorder(x)
  x <- add_pathlength(x)

  expect_equal(nrow(x), nrow(src))

  nhdplus <- src[match(x$COMID, src$COMID), ]

  expect_equal(x$stream_order, nhdplus$StreamOrde)

  # the same flowlines share a level path, under different identifiers
  pairs <- unique(data.frame(hydroloom = x$levelpath, nhdplus = nhdplus$LevelPathI))
  expect_equal(nrow(pairs), length(unique(x$levelpath)))
  expect_equal(nrow(pairs), length(unique(nhdplus$LevelPathI)))

  # NHDPlus measures to the coast, hydroloom to the outlet of this network
  outlet <- nhdplus$Pathlength[x$toid == 0]
  expect_equal(x$pathlength_km + outlet, nhdplus$Pathlength, tolerance = 1e-9)

  # the file's columns keep their names and the added ones are beside them
  expect_true(all(c("COMID", "LENGTHKM", "FromNode", "ToNode", "toid",
    "levelpath", "stream_order", "pathlength_km") %in% names(x)))

  f <- tempfile(fileext = ".gpkg")
  sf::write_sf(x, f)
  expect_equal(nrow(sf::read_sf(f)), nrow(src))
  unlink(f)
})
