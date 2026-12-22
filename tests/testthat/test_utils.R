test_that("compatibalize", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
  one <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  attr(one, "sf_column") <- "geotest"
  names(one)[names(one) == "geom"] <- "geotest"

  two <- sf::st_transform(x, 5070)

  three <- st_compatibalize(one, two)

  expect_equal(sf::st_crs(two), sf::st_crs(three))

  expect_true(all(names(two) == names(three)))

  # algorithms/st_compatibalize.md: sf2's geometry name already a column of
  # sf1 stops, compatibalize_geometry_name_taken (no shared case, BACKLOG M6)
  four <- sf::st_sf(geom = "x", geotest = sf::st_geometry(two)[1])
  expect_error(st_compatibalize(four, two),
    "sf1 already has a column named geom that is not its geometry column")

  # an hy table keeps its classes and orig_names (Edge cases)
  h <- hy(x[1:3, ])
  hr <- st_compatibalize(h, rename_geometry(two, "geotest"))
  expect_setequal(class(hr), class(h))
  expect_identical(attr(hr, "orig_names"), attr(h, "orig_names"))
  expect_equal(attr(hr, "sf_column"), "geotest")

  # neither table with a CRS: sf1 renamed, coordinates unchanged
  na1 <- sf::st_set_crs(one[1:2, ], NA)
  na2 <- sf::st_set_crs(x[1:2, ], NA)
  five <- st_compatibalize(na1, na2)
  expect_equal(attr(five, "sf_column"), "geom")
  expect_equal(sf::st_coordinates(five), sf::st_coordinates(na1))

  expect_error(st_compatibalize(na1, two), "sf1 has no coordinate reference system")
  expect_error(st_compatibalize(two, na1), "sf2 has no coordinate reference system")
  expect_error(st_compatibalize(one, sf::st_geometry(two)), "sf2 has no geometry column",
    class = "hydroloom_representation_error")

})

test_that("drop_geometry", {

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  expect_true("sf" %in% class(x))

  x <- sf::st_drop_geometry(x)

  expect_true(!"sf" %in% class(x))

  x <- sf::st_drop_geometry(x)

  expect_true(!"sf" %in% class(x))
})

test_that("rname geometry", {
  g <- sf::st_sf(a = 3, geo = sf::st_sfc(sf::st_point(1:2)))

  g <- rename_geometry(g, "geometry")

  expect_true("geometry" %in% names(g))

  expect_equal(attr(g, "sf_column"), "geometry")

})

test_that("get_node", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  start <- get_node(x, "start")
  end <- get_node(x, "end")

  #nolint start
  # plot(sf::st_zm(x$geom[1]))
  # plot(sf::st_geometry(start)[1], add = TRUE)
  # plot(sf::st_geometry(end)[1], add = TRUE)
  # dput(sf::st_coordinates(sf::st_geometry(start)[1]))
  # dput(sf::st_coordinates(sf::st_geometry(end)[1]))
  #nolint end

  expect_equal(sf::st_coordinates(sf::st_geometry(start)[1]),
    structure(c(1518702.12558262, 1557297.72465482), dim = 1:2, dimnames = list(
      "1", c("X", "Y"))), ignore_attr = TRUE, tolerance = 1e-3)

  expect_equal(sf::st_coordinates(sf::st_geometry(end)[1]),
    structure(c(1517348.69555168, 1556089.85144106), dim = 1:2, dimnames = list(
      "1", c("X", "Y"))), ignore_attr = TRUE, tolerance = 1e-3)

  x <- suppressWarnings(sf::st_cast(x, "LINESTRING"))

  start <- get_node(x, "start")
  end <- get_node(x, "end")

  expect_equal(sf::st_coordinates(sf::st_geometry(start)[1]),
    structure(c(1518702.12558262, 1557297.72465482), dim = 1:2, dimnames = list(
      "1", c("X", "Y"))), ignore_attr = TRUE, tolerance = 1e-3)

  expect_equal(sf::st_coordinates(sf::st_geometry(end)[1]),
    structure(c(1517348.69555168, 1556089.85144106), dim = 1:2, dimnames = list(
      "1", c("X", "Y"))), ignore_attr = TRUE, tolerance = 1e-3)
})

test_that("get_node mixed lines, sfc, zero rows, and stops", {

  # algorithms/get_node.md: a mix of LINESTRING and MULTILINESTRING, the
  # first point of the first part and the last point of the last part
  m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
  mixed <- sf::st_sfc(sf::st_linestring(m(0, 0, 0, 100)),
    sf::st_multilinestring(list(m(5, 5, 5, 50), m(6, 6, 6, 60))), crs = 5070)

  expect_equal(unname(sf::st_coordinates(get_node(mixed, "start"))), m(0, 0, 5, 5))
  expect_equal(unname(sf::st_coordinates(get_node(mixed, "end"))), m(0, 100, 6, 60))
  expect_equal(attr(get_node(mixed), "sf_column"), "geometry")

  z <- get_node(sf::st_sf(id = 1L, geom = mixed[1])[0, ])
  expect_equal(nrow(z), 0)
  expect_s3_class(sf::st_geometry(z), "sfc_POINT")
  expect_equal(sf::st_crs(z), sf::st_crs(5070))

  expect_error(get_node(data.frame(id = 1)), "x has no geometry",
    class = "hydroloom_representation_error")
  expect_error(get_node(mixed, "middle"), "position must be \"start\" or \"end\"")
  expect_error(get_node(mixed, c("start", "end")), "position must be")
  expect_error(get_node(mixed, NA), "position must be")
  expect_error(get_node(c(mixed, sf::st_sfc(sf::st_linestring(), crs = 5070))),
    "Lines with empty geometry in x: 1, so")
  expect_error(get_node(sf::st_sfc(sf::st_point(c(0, 0)),
    sf::st_polygon(list(m(0, 0, 1, 0, 1, 1, 0, 0))), crs = 5070)),
    "features that are not lines: POINT, POLYGON")

  # a table with an id names the features by it, under a source alias too
  # (RULES B-2, B-4); an sfc or a table with no id counts them
  lines <- sf::st_sf(id = c(7L, 8L, 9L),
    geom = c(mixed, sf::st_sfc(sf::st_linestring(), crs = 5070)))
  expect_error(get_node(lines),
    "with these ids have empty geometry, so they have no first or last point: 9\\.")
  names(lines)[1] <- "COMID"
  expect_error(get_node(lines), "first or last point: 9\\.")
  expect_error(get_node(lines[, "geom"]), "Lines with empty geometry in x: 1, so")
  pts <- sf::st_sf(id = c(4L, 5L), geom = sf::st_sfc(sf::st_point(c(0, 0)),
    sf::st_polygon(list(m(0, 0, 1, 0, 1, 1, 0, 0))), crs = 5070))
  expect_error(get_node(pts), "by id and type: 4 \\(POINT\\), 5 \\(POLYGON\\)\\.")

  # two columns named id stop where a feature stop names the features
  # (column_name_duplicate); a GeoPackage cannot hold them, so no shared case
  lines$id2 <- c(1L, 2L, 3L)
  names(lines)[names(lines) %in% c("COMID", "id2")] <- "id"
  expect_error(get_node(lines),
    "^Columns id, id have the same name ignoring case")
  expect_equal(nrow(get_node(lines[1:2, ])), 2)
  two_three <- lines
  names(two_three)[names(two_three) == "id"] <- c("COMID", "featureid")
  expect_error(get_node(two_three), "first or last point: 3\\.")
  two_three$nhdplusid <- 4:6
  expect_error(get_node(two_three), "Lines with empty geometry in x: 1, so")
})

test_that("fix_flowdir", {
  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  x <- add_toids(hy(x))

  # Look at the end node of the 10th line.
  n1 <- get_node(x[10, ], position = "end")

  # Break the geometry by reversing it.
  sf::st_geometry(x)[10] <- sf::st_reverse(sf::st_geometry(x)[10])

  # Note that the end node is different now.
  n2 <- get_node(x[10, ], position = "end")

  # Pass the broken geometry to fix_flowdir with the network for toCOMID
  sf::st_geometry(x)[10] <- fix_flowdir(x$id[10], x)

  # Note that the geometry is now in the right order.
  n3 <- get_node(x[10, ], position = "end")

  expect_equal(n1, n3)

  n1 <- get_node(x[1, ], position = "end")
  sf::st_geometry(x)[1] <- sf::st_reverse(sf::st_geometry(x)[1])
  sf::st_geometry(x)[1] <- fix_flowdir(x$id[1], x)
  expect_equal(n1, get_node(x[1, ], position = "end"))

  x$toid[707] <- 0
  n1 <- get_node(x[707, ], position = "end")
  sf::st_geometry(x)[707] <- sf::st_reverse(sf::st_geometry(x)[707])
  sf::st_geometry(x)[707] <- fix_flowdir(x$id[707], x)
  expect_equal(n1, get_node(x[707, ], position = "end"))

  fn_list <- list(flowline = x[707, ],
    network = x[x$toid == x$id[707], ],
    check_end = "start")

  sf::st_geometry(x)[707] <- sf::st_reverse(sf::st_geometry(x)[707])
  sf::st_geometry(x)[707] <- fix_flowdir(x$id[707], fn_list = fn_list)
  expect_equal(n1, get_node(x[707, ], position = "end"))
})

test_that("fix_flowdir reads headwaters, outlets, and multipart lines", {

  m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)

  # 1 and 4 flow to 2, 2 to the outlet 3; 5 stands alone
  net <- sf::st_sf(id = 1:5, toid = c(2L, 3L, 0L, 2L, 0L), geom = sf::st_sfc(
    sf::st_linestring(m(0, 300, 0, 200)),
    sf::st_linestring(m(0, 200, 0, 100)),
    sf::st_linestring(m(0, 100, 0, 0)),
    sf::st_linestring(m(100, 300, 0, 200)),
    sf::st_linestring(m(500, 100, 500, 0)), crs = 5070))

  rev_net <- net
  sf::st_geometry(rev_net) <- sf::st_reverse(sf::st_geometry(net))

  # a headwater, a middle flowline, and an outlet, either way they are stored
  for (i in 1:4) {
    expect_equal(fix_flowdir(i, net), sf::st_geometry(net)[i])
    expect_equal(fix_flowdir(i, rev_net), sf::st_geometry(net)[i])
  }

  # every New Hope headwater comes back as it is (1.3.0 reversed each)
  x <- add_toids(hy(sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))))
  hw <- which(!x$id %in% x$toid)[1:10]
  for (i in hw) expect_equal(fix_flowdir(x$id[i], x), sf::st_geometry(x)[i])

  # a two-part line stored upstream: the parts and their coordinates reversed
  ml <- sf::st_sf(id = 1:2, toid = c(2L, 0L), geom = sf::st_sfc(
    sf::st_multilinestring(list(m(0, 200, 0, 250), m(0, 250, 0, 300))),
    sf::st_multilinestring(list(m(0, 200, 0, 100))), crs = 5070))

  expect_identical(sf::st_as_text(fix_flowdir(1, ml)),
    "MULTILINESTRING ((0 300, 0 250), (0 250, 0 200))")

  # fn_list with two flowlines upstream, both touching the start
  expect_equal(fix_flowdir(fn_list = list(flowline = net[2, ], network = net[c(1, 4), ],
    check_end = "start")), sf::st_geometry(net)[2])
})

test_that("fix_flowdir returns a try-error with keyed text", {

  m <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)

  net <- sf::st_sf(id = 1:3, toid = c(2L, 0L, 0L), geom = sf::st_sfc(
    sf::st_linestring(m(0, 200, 0, 100)),
    sf::st_linestring(m(0, 100, 0, 0)),
    sf::st_linestring(m(500, 100, 500, 0)), crs = 5070))

  keyed <- function(r, key) {
    expect_s3_class(r, "try-error")
    expect_true(warning_matches_key(conditionMessage(attr(r, "condition")), key), info = key)
  }

  quiet <- function(expr) {
    utils::capture.output(r <- expr, type = "message")
    r
  }

  keyed(quiet(fix_flowdir(1)), "fix_flowdir_input_required")
  keyed(quiet(fix_flowdir(9, net)), "fix_flowdir_id_invalid")
  keyed(quiet(fix_flowdir(network = net)), "fix_flowdir_id_invalid")
  keyed(quiet(fix_flowdir(3, net)), "fix_flowdir_no_neighbor")
  keyed(quiet(fix_flowdir(1, net[, c("id")])), "needs_topo")
  dup <- net[1, ]
  dup$toid <- 3L
  keyed(quiet(fix_flowdir(1, rbind(net, dup))), "needs_one_toid")
  keyed(quiet(fix_flowdir(fn_list = list(flowline = net[1, ], network = net[2, ],
    check_end = "middle"))), "fix_flowdir_fn_list_invalid")
  keyed(quiet(fix_flowdir(fn_list = list(flowline = net[1, ], network = net[0, ],
    check_end = "end"))), "fix_flowdir_no_neighbor")

  keyed(quiet(fix_flowdir(1, sf::st_drop_geometry(net))), "get_node_geometry_required")
  empty <- net
  sf::st_geometry(empty)[1] <- sf::st_linestring()
  keyed(quiet(fix_flowdir(1, empty)), "get_node_geometry_empty_ids")
  point <- net
  sf::st_geometry(point)[1] <- sf::st_point(c(0, 200))
  keyed(quiet(fix_flowdir(1, point)), "get_node_geometry_type_invalid_ids")

  # an fn_list flowline with no id: the count keys (RULES B-2)
  keyed(quiet(fix_flowdir(fn_list = list(flowline = empty[1, "geom"], network = net[2, ],
    check_end = "end"))), "get_node_geometry_empty")
  keyed(quiet(fix_flowdir(fn_list = list(flowline = point[1, "geom"], network = net[2, ],
    check_end = "end"))), "get_node_geometry_type_invalid")

  # the text names the flowline checked and the lines read (H-18, H-19)
  said <- function(r) conditionMessage(attr(r, "condition"))
  expect_match(said(quiet(fix_flowdir(3, net))), "the flowline checked, id 3, has none",
    fixed = TRUE)
  expect_match(said(quiet(fix_flowdir(fn_list = list(flowline = net[1, ], network = net[0, ],
    check_end = "end")))), "the flowline checked, fn_list$flowline, has none", fixed = TRUE)
  expect_match(said(quiet(fix_flowdir(1, sf::st_drop_geometry(net)))),
    "fix_flowdir() reads the first or last point of each line in network", fixed = TRUE)
  expect_match(said(quiet(fix_flowdir(1, empty))), "The lines in network with these ids",
    fixed = TRUE)
  expect_match(said(quiet(fix_flowdir(fn_list = list(flowline = point[1, "geom"],
    network = net[2, ], check_end = "end")))), "and fn_list$flowline holds features",
    fixed = TRUE)
})

test_that("rescale", {
  expect_equal(rescale_measures(50, 50, 100), 0)
  expect_equal(rescale_measures(49.95, 50, 100), 0)
  expect_equal(rescale_measures(50, 0, 50), 100)
  expect_equal(rescale_measures(50.01, 0, 50), 100)
  expect_equal(rescale_measures(25, 0, 50), 50)
  expect_error(rescale_measures(75, 0, 50), "0.1 or more outside their flowline's range, from `from` to `to`")
})
