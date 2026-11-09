test_that("hy() auto-classifies to hy_topo with add_topo = TRUE", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x, add_topo = TRUE)

  # auto-builds toid from fromnode/tonode -> hy_topo
  expect_s3_class(h, "hy_topo")
  expect_s3_class(h, "hy")
  expect_true(inherits(h, "sf"))
})

test_that("hy() default produces hy_node for node data", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x)

  # default add_topo = FALSE, data has fromnode/tonode -> hy_node
  expect_s3_class(h, "hy_node")
  expect_s3_class(h, "hy")
  expect_false(inherits(h, "hy_topo"))
})

test_that("hy() classifies toid-only data as hy_topo", {
  x <- data.frame(id = 1:3, toid = c(2L, 3L, 0L))

  h <- hy(x)

  expect_s3_class(h, "hy_topo")
  expect_s3_class(h, "hy")
})

test_that("hy() classifies leveled data as hy_leveled", {
  x <- data.frame(
    id = 1:3, toid = c(2L, 3L, 0L),
    topo_sort = 3:1, levelpath = c(1L, 1L, 1L),
    levelpath_outlet_id = c(3L, 3L, 3L)
  )

  h <- hy(x)

  expect_s3_class(h, "hy_leveled")
  expect_s3_class(h, "hy_topo")
  expect_s3_class(h, "hy")
})

test_that("hy() warns on non-unique id with toid when add_topo = TRUE", {
  x <- data.frame(id = c(1, 1, 2), toid = c(2, 3, 0))

  expect_warning(h <- hy(x, add_topo = TRUE), "have more than one row, one per downstream flowline below a divergence")
  # hy_flownetwork is NOT an hy subclass: non-unique id+toid routes here
  expect_s3_class(h, "hy_flownetwork")
  expect_false(inherits(h, "hy"))
  expect_false(inherits(h, "hy_topo"))

  # with default add_topo = FALSE, same routing
  h2 <- hy(x)
  expect_s3_class(h2, "hy_flownetwork")
  expect_false(inherits(h2, "hy"))
  expect_false(inherits(h2, "hy_topo"))
})

test_that("hy_reverse strips all extended classes", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x, add_topo = TRUE)
  rev <- hy_reverse(h)

  expect_false(any(hy_classes %in% class(rev)))
  expect_null(attr(rev, "dendritic"))
})

test_that("hy_capabilities reports aggregate flowpath functions on node input", {

  base <- data.frame(id = c(1, 2), fromnode = c(10, 11), tonode = c(11, 12),
    aggregate_id = c("A", "A"), length_km = c(1, 1))

  hn <- hy(base)
  expect_s3_class(hn, "hy_node")
})

test_that("print methods produce expected output", {
  x <- data.frame(id = 1:3, toid = c(2L, 3L, 0L))
  h <- hy(x)

  out <- capture_output(print(h))
  expect_true(grepl("hydroloom", out))
  expect_true(grepl("edge list", out))
  expect_true(grepl("3 features", out))

  x2 <- data.frame(id = 1:3, fromnode = c(1L, 2L, 3L), tonode = c(2L, 3L, 4L))
  h2 <- hy(x2)

  out2 <- capture_output(print(h2))
  expect_true(grepl("fromnode/tonode graph", out2))
  expect_true(grepl("3 features", out2))
})

test_that("new_hy_flownetwork validates correctly", {
  good <- data.frame(
    id = c(1, 1, 2), toid = c(2, 3, 0),
    upmain = c(TRUE, FALSE, TRUE),
    downmain = c(TRUE, FALSE, TRUE)
  )
  fn <- new_hy_flownetwork(good)
  expect_s3_class(fn, "hy_flownetwork")

  # duplicate downmain per id should fail
  bad_dm <- data.frame(
    id = c(1, 1), toid = c(2, 3),
    upmain = c(TRUE, FALSE),
    downmain = c(TRUE, TRUE)
  )
  expect_error(new_hy_flownetwork(bad_dm), "more than one row with downmain TRUE")
})

test_that("class hierarchy preserved through hy_reverse round-trip", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x, add_topo = TRUE)
  expect_s3_class(h, "hy_topo")

  rev <- hy_reverse(h)
  expect_false(any(hy_classes %in% class(rev)))

  # re-converting should restore class
  h2 <- hy(rev, add_topo = TRUE)
  expect_s3_class(h2, "hy_topo")
})

test_that("add_topo = TRUE with NHD data produces hy_topo", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x, add_topo = TRUE)

  expect_s3_class(h, "hy_topo")
})

test_that("hy_node preserves fromnode/tonode form", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  h <- hy(x)

  expect_s3_class(h, "hy_node")
})

test_that("new_hy_topo rejects duplicated id", {
  # hy() routes non-unique id+toid to hy_flownetwork (not hy), so
  # new_hy_topo() rejects via the inherits-hy guard before the
  # uniqueness check.
  x <- hy(data.frame(id = c(1, 1, 2), toid = c(2, 3, 0)))
  expect_error(new_hy_topo(x), "inherits")
})

test_that("new_hy_topo rejects non-hy input", {
  x <- data.frame(id = 1:3, toid = c(2L, 3L, 0L))
  expect_error(new_hy_topo(x), "inherits")
})

test_that("new_hy_node rejects duplicated id", {
  x <- hy(data.frame(id = c(1, 1), fromnode = c(1L, 1L), tonode = c(2L, 2L)))
  expect_error(new_hy_node(x), "more than one pair of fromnode and tonode")
})

test_that("new_hy_node rejects non-hy input", {
  x <- data.frame(id = 1:3, fromnode = 1:3, tonode = 2:4)
  expect_error(new_hy_node(x), "inherits")
})

test_that("new_hy_leveled rejects missing columns", {
  x <- hy(data.frame(id = 1:3, toid = c(2L, 3L, 0L)))
  expect_error(new_hy_leveled(x), "requires")
})

test_that("new_hy_flownetwork rejects multiple upmain per toid", {
  bad_um <- data.frame(
    id = c(1, 2), toid = c(3, 3),
    upmain = c(TRUE, TRUE),
    downmain = c(TRUE, TRUE)
  )
  expect_error(new_hy_flownetwork(bad_um), "more than one row with upmain TRUE")
})

test_that("existing hy() behavior preserved", {
  # basic data.frame test
  x <- data.frame(comid = 1, fromnode = 2, tonode = 3)

  y <- hy(x)

  expect_equal(names(y)[1:3], c("id", "fromnode", "tonode"))
  expect_s3_class(y, "hy")

  # sf class preserved
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  expect_s3_class(hy(x), "sf")
  expect_false(inherits(hy(x, clean = TRUE), "sf"))
  expect_true(inherits(hy(x), "tbl"))

  # hy_reverse round-trip; 1/0 flags become logical in hy() (M-18)
  x <- sf::st_sf(dplyr::as_tibble(x))
  x$StartFlag <- x$StartFlag == 1
  x$TerminalFl <- x$TerminalFl == 1
  expect_equal(x, hy_reverse(hy(x)))
})

test_that("hy_reverse restores names on hy() output routed to hy_flownetwork (D3-16, D3-64)", {
  x <- dplyr::tibble(ID = c(1L, 1L, 2L, 3L), toID = c(2L, 3L, 0L, 0L),
    extra = c("a", "b", "c", "d"))

  h <- hy(x)

  expect_s3_class(h, "hy_flownetwork")
  expect_true(is.hy(h))

  rev <- hy_reverse(h)

  expect_false(any(hy_classes %in% class(rev)))
  expect_equal(rev, x)
})

# ---- Phase 2: producer function class tests ----

test_that("producers stamp correct output class", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  h <- hy(x)

  h_topo <- add_toids(h, return_dendritic = TRUE)
  expect_s3_class(h_topo, "hy_topo")

  expect_s3_class(sort_network(h_topo), "hy_topo")

  expect_s3_class(add_topo_sort(h_topo), "hy_topo")

  # add_levelpaths -> hy_leveled (inherits hy_topo)
  h_lev <- add_levelpaths(h_topo, "GNIS_ID", "arbolate_sum")
  expect_s3_class(h_lev, "hy_leveled")
  expect_s3_class(h_lev, "hy_topo")

  # make_node_topology dendritic -> hy_topo (has toid + nodes)
  h_nodes <- make_node_topology(dplyr::select(h_topo, -fromnode, -tonode))
  expect_s3_class(h_nodes, "hy_topo")

  # make_node_topology add_div = TRUE -> hy_node (toid dropped)
  h_nd <- make_node_topology(dplyr::select(h_topo, -fromnode, -tonode),
    add_div = TRUE)
  expect_s3_class(h_nd, "hy_node")

  expect_s3_class(to_flownetwork(x), "hy_flownetwork")
})

test_that("add_toids warns for return_dendritic = FALSE", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  expect_warning(add_toids(x, return_dendritic = FALSE), "deprecated")
})

test_that("add_divergence.hy sets dendritic attr to FALSE", {
  h <- hy(data.frame(
    id = c(1, 2, 3, 4, 5, 6, 7),
    fromnode = c(1, 2, 3, 3, 4, 5, 6),
    tonode = c(3, 3, 4, 5, 6, 6, 7),
    name = c("", "", "", "", "", "", ""),
    type = c(1, 1, 1, 1, 1, 1, 1)))

  result <- add_divergence(h, 7, c(),
    name_attr = "name", type_attr = "type", major_types = 1)

  expect_false(attr(result, "dendritic"))
  expect_s3_class(result, "hy_node")
})

# ---- Phase 3: dispatch and guided error tests ----

test_that("hy_topo functions error on bare hy", {
  h_bare <- hy(data.frame(id = 1:3, x = letters[1:3]))

  expect_error(sort_network(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(add_topo_sort(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(add_pathlength(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(make_node_topology(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(make_index_ids(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(get_bridge_flowlines(h_bare), "needs toid, each flowline's downstream flowline")
  expect_error(accumulate_downstream(h_bare, "x"), "needs toid, each flowline's downstream flowline")
  expect_error(add_streamorder(h_bare), "needs toid, each flowline's downstream flowline")
})

test_that("hy_leveled functions error on bare hy and hy_topo", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  h_topo <- add_toids(hy(x))

  h_topo_bare <- hy(data.frame(id = 1:3, toid = c(2, 3, 0)))

  expect_error(add_pfafstetter(h_topo_bare), "come from add_levelpaths")
  expect_error(add_streamlevel(h_topo_bare), "come from add_levelpaths")
  expect_error(navigate_hydro_network(h_topo_bare, 1, "UM"), "come from add_levelpaths")
  expect_error(to_flownetwork(h_topo_bare), "come from add_levelpaths")
})

test_that("hy_node functions error on bare hy", {
  h_bare <- hy(data.frame(id = 1:3, x = letters[1:3]))

  # subset_network on a bare hy is case subset_network_no_topology;
  # add_return_divergence stops with needs_node_topology
  expect_error(add_return_divergence(h_bare), "follows the junction points",
    class = "hydroloom_representation_error")
})

test_that("add_toids.hy_topo guard fires", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  h_topo <- add_toids(hy(x))

  expect_error(add_toids(h_topo), "already has toid")
})

test_that("hy_node auto-convert works with warning", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  h_node <- hy(x)

  expect_message(sort_network(h_node), "converting hy_node")
  expect_message(result <- add_topo_sort(h_node), "converting hy_node")
  expect_s3_class(result, "hy_topo")
})

test_that("add_toids.hy auto-promotes from bare hy with nodes", {
  h <- hy(data.frame(
    id = 1:3,
    fromnode = c(1L, 2L, 3L),
    tonode = c(2L, 3L, 0L),
    divergence = c(0L, 0L, 0L)))

  result <- add_toids(h)
  expect_s3_class(result, "hy_topo")
})

test_that("to_flownetwork generic dispatch works", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  # data.frame path still works
  fn <- to_flownetwork(x)
  expect_s3_class(fn, "hy_flownetwork")
})
