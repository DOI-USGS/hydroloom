test_that("add streamorder", {

  x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom")) |>
    add_toids(return_dendritic = FALSE)

  # an input stream order is replaced (RULES B-4)
  y <- add_streamorder(x)

  expect_false("stream_order" %in% names(y))
  expect_equal(y$StreamOrde, x$StreamOrde)

  y <- dplyr::select(x, -StreamOrde, -StreamCalc)

  y <- add_streamorder(y)

  expect_equal(y$stream_order, x$StreamOrde)

  # also works with fronnode and tonode
  x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))

  y <- x |>
    dplyr::select(-StreamOrde, -StreamCalc) |>
    add_streamorder()

  expect_equal(y$stream_order, x$StreamOrde)
  expect_equal(y$stream_calculator, x$StreamCalc)

  x <- readRDS(list.files(pattern = "network.rds", recursive = TRUE, full.names = TRUE)) |>
    add_toids(return_dendritic = FALSE)

  y <- select(x, -StreamOrde, -StreamCalc)

  y <- add_streamorder(y)

  expect_equal(y$stream_order,
    x$StreamOrde)

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom")) |>
    add_toids(return_dendritic = FALSE)

  y <- select(x, -StreamOrde, -StreamCalc)

  y <- add_streamorder(y)

  expect_equal(y$stream_order,
    x$StreamOrde)

  # this catchment is downstream of a fourth order secondary path.
  # the first order primary path should dominate according to the
  # nhdplus algorithm.
  expect_equal(y$stream_order[y$COMID == 8893794], 1)

})

test_that("get_streamlevel", {

  x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom")) |>
    add_toids()

  x$DnLevelPat[1] <- 0

  x <- dplyr::rename(x, orig_streamlevel = StreamLeve)

  expect_equal(x$orig_streamlevel, add_streamlevel(x)$stream_level)

  x$coastal <- rep(FALSE, nrow(x))
  expect_equal(x$orig_streamlevel + 3, add_streamlevel(x, coastal = "coastal")$stream_level)

  x$coastal[!x$DnLevelPat %in% x$LevelPathI] <- TRUE
  expect_equal(x$orig_streamlevel, add_streamlevel(x, coastal = "coastal")$stream_level)

})

test_that("streamlevel with only levelpath columns", {

  x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))

  test_flowline <- data.frame(
    LevelPathI = x$LevelPathI,
    DnLevelPat = x$DnLevelPat)

  test_flowline$DnLevelPat[1] <- 0

  expect_equal(x$StreamLeve, add_streamlevel(test_flowline)$stream_level)

  test_flowline$coastal <- rep(FALSE, nrow(test_flowline))
  expect_equal(x$StreamLeve + 3,
    add_streamlevel(test_flowline, coastal = "coastal")$stream_level)

  test_flowline$coastal[!test_flowline$DnLevelPat %in% test_flowline$LevelPathI] <- TRUE
  expect_equal(x$StreamLeve,
    add_streamlevel(test_flowline, coastal = "coastal")$stream_level)

})

test_that("streamlevel stops on levelpaths that drain into each other", {

  x <- data.frame(LevelPathI = c(1, 2, 3), DnLevelPat = c(2, 1, 0))

  expect_error(add_streamlevel(x), "These levelpaths drain back into themselves")

})

test_that("streamlevel on a levelpath with many tributary levelpaths #113", {

  n <- 100000

  x <- data.frame(id = seq_len(n + 1), toid = c(0, rep(1, n)),
    levelpath = seq_len(n + 1), dn_levelpath = c(1, rep(1, n)))

  expect_equal(add_streamlevel(x)$stream_level, c(1L, rep(2L, n)))

})

test_that("exists bug #35", {

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom")) |>
    hydroloom::add_toids() |>
    dplyr::select(-StreamOrde)

  net = data.frame()

  expect_true(is.data.frame(hydroloom::add_streamorder(x)))

})
