test_that("s3 class creation", {
  x <- data.frame(comid = 1, fromnode = 2, tonode = 3)

  y <- hy(x)

  expect_equal(names(y), c("id", "fromnode", "tonode"))

  expect_s3_class(y, "hy")

  x <- dplyr::tibble(comid = c(1, 2), tocomid = c(2, NA), fromnode = c(1, 2), tonode = c(2, 3))

  y <- hy(x)

  expect_true("orig_names" %in% names(attributes(y)))

  expect_true(inherits(y, "tbl"))

  expect_message(expect_false(is.hy(unclass(y))), "no hy class attribute")

  # NA toid is a valid outlet marker under the is_outlet() rule;
  # is.hy() accepts it.
  y$toid[1] <- NA

  expect_true(is.hy(y))

  y <- hy(x)

  attr(y, "orig_names") <- NULL

  expect_message(expect_false(is.hy(y)), "no original names attribute")

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  expect_s3_class(hy(x), "sf")

  expect_false(inherits(hy(x, clean = TRUE), "sf"))

  expect_true(inherits(hy(x), "tbl"))

  expect_message(expect_error(x <- hy_reverse(x)), "no hy class attribute")

  x <- sf::st_sf(dplyr::as_tibble(x))

  # 1/0 flags become logical in hy() (M-18)
  x$StartFlag <- x$StartFlag == 1
  x$TerminalFl <- x$TerminalFl == 1

  expect_equal(x, hy_reverse(hy(x)))
})

test_that("hy ingest: infinite identifier stops, non-binary flag warns", {

  # I2-3: rows named by position; the identifier value is the problem
  x <- data.frame(COMID = c(1, 2, Inf), ToCOMID = c(2, 3, NA))

  expect_error(hy(x), "Column COMID holds an infinite number \\(Inf or -Inf\\) on these rows: 3\\.")

  x <- data.frame(COMID = c(1, 2, 3), ToCOMID = c(2, -Inf, NA))

  expect_error(hy(x), "Column ToCOMID holds an infinite number \\(Inf or -Inf\\) on these rows: 2\\.")

  # NaN stays missing (D3-180)
  x <- data.frame(COMID = c(1, 2, 3), ToCOMID = c(2, 3, NaN))

  expect_identical(hy(x)$toid, c(2L, 3L, 0L))

  # RULES B-1 (2026-11-05): a flag value other than 0/1 stops, naming the
  # column and the rows by id
  x <- data.frame(COMID = c(10L, 20L, 30L), ToCOMID = c(20L, 30L, NA),
    TerminalFl = c(0L, 2L, 3L), StartFlag = c(1L, 0L, 1L))

  expect_error(hy(x),
    "Flag column TerminalFl holds a value other than 0 or 1 \\(TRUE or FALSE\\) on these rows: 20, 30\\.")

  # a missing flag value stops too, in a numeric or a logical column
  x <- data.frame(COMID = c(10L, 20L, 30L), ToCOMID = c(20L, 30L, NA),
    TerminalFl = c(0L, 1L, 1L), StartFlag = c(1L, 0L, NA))

  expect_error(hy(x),
    "Flag column StartFlag holds a value other than 0 or 1 \\(TRUE or FALSE\\) on these rows: 30\\.")

  x$StartFlag <- c(TRUE, FALSE, NA)

  expect_error(hy(x),
    "Flag column StartFlag holds a value other than 0 or 1 \\(TRUE or FALSE\\) on these rows: 30\\.")

  x$StartFlag <- c(TRUE, FALSE, TRUE)

  expect_identical(hy(x)$start_flag, c(TRUE, FALSE, TRUE))
})

test_that("flag_value_not_binary stops any function that ingests (I23-2)", {

  x <- sf::st_drop_geometry(
    sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom")))

  x$TerminalFl[1] <- 2

  nodes <- x[, c("COMID", "FromNode", "ToNode", "Divergence", "TerminalFl")]

  expect_error(hy(x), "^Flag column TerminalFl")
  expect_error(hy(nodes, add_topo = TRUE), "^Flag column TerminalFl")
  expect_error(add_toids(x), "^Flag column TerminalFl")
  expect_error(add_topo_sort(nodes), "^Flag column TerminalFl")
  expect_error(add_streamorder(nodes), "^Flag column TerminalFl")
  expect_error(navigate_network_dfs(x, x$COMID[1], "up"), "^Flag column TerminalFl")
})

test_that("hy ingest: a missing id and a repeated (id, toid) pair stop", {

  # B-1, I-12: rows named by position, after the identifier type checks
  x <- data.frame(COMID = c(10L, NA, NA), ToCOMID = c(NA, 10L, 10L))

  expect_error(hy(x), "^Column COMID, read as id, has no value on these rows: 2, 3\\.")

  x <- data.frame(COMID = c(10, NA, 3.5), ToCOMID = c(NA, 10, 10))

  expect_error(hy(x), "^Column COMID holds numbers with a fractional part")

  # S-6, D3-57: flowlines named by id, read after the toid fill
  x <- data.frame(id = c(1L, 1L, 2L, 3L, 3L), toid = c(2L, 2L, NA, NA, NA),
    a = 1:5)

  expect_error(hy(x),
    "^These flowlines are given the same downstream flowline \\(toid\\) on more than one row: 1, 3\\.")
  expect_error(sort_network(x), "^These flowlines are given the same downstream flowline")
  expect_error(is_dendritic(x, validate_data = FALSE),
    "^These flowlines are given the same downstream flowline")

  # check_hy_graph lists the pairs rather than raising (D3-166, D3-209)
  expect_equal(check_hy_graph(x), data.frame(id = c(1L, 3L), toid = c(2L, 0L)))

  # a repeated id with distinct toid is a divergence, not a repeat (I-6)
  x <- data.frame(id = c(1L, 1L, 2L, 3L), toid = c(2L, 3L, 0L, 0L))

  expect_s3_class(hy(x), "hy_flownetwork")
  expect_false(is_dendritic(x))
})

test_that("is_dendritic stops on hy() ingest conditions and reads a split with no divergence 2", {

  # B-3: the ingest conditions stop as in hy(); no id column is a
  # representation error (no_id_column)
  x <- data.frame(fromnode = c(10L, 20L, 20L), tonode = c(20L, 30L, 40L))

  expect_error(is_dendritic(x), "^No column was recognized as the identifier id",
    class = "hydroloom_representation_error")

  x <- data.frame(COMID = c(1, 2, 3.5), ToCOMID = c(2, 3, NA))

  expect_error(is_dendritic(x, validate_data = FALSE),
    "^Column COMID holds numbers with a fractional part on these rows: 3\\.")

  x <- data.frame(COMID = c(1, 2, Inf), ToCOMID = c(2, 3, NA))

  expect_error(is_dendritic(x), "^Column COMID holds an infinite number")

  x <- data.frame(COMID = c(10L, 20L, 30L), ToCOMID = c(20L, 30L, 0L),
    TerminalFl = c(0L, 0L, 2L))

  expect_error(is_dendritic(x),
    "^Flag column TerminalFl holds a value other than 0 or 1 \\(TRUE or FALSE\\) on these rows: 30\\.")

  # B-1: a divergence column with no 2 beside a shared fromnode is a split
  x <- data.frame(id = 1:4, fromnode = c(10L, 20L, 20L, 30L),
    tonode = c(20L, 30L, 40L, 50L), divergence = NA_integer_)

  expect_false(is_dendritic(x))
  expect_true(is_dendritic(x, validate_data = FALSE))

  x$divergence <- c(0L, 1L, 0L, 0L)

  expect_false(is_dendritic(x))
})

test_that("test print", {

  p <- capture_output(print(hydroloom_name_definitions))

  expect_true(grepl("topo_sort", p))

})
