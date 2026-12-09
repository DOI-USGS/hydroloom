future_available <- function() {
  if (!requireNamespace("future", quietly = TRUE) ||
    inherits(future::plan(), "sequential")) NULL else "future"
}

# Writer-side helper: returns the reserved outlet `toid` value for the table's
# id type (the canonical hydroloom marker — `0L` for integer ids, `0` for
# other numeric ids, `""` for character). Used when a function needs to fill
# in a value for a row that has no downstream (e.g., add_toids assigning toid
# to disconnected segments). For
# outlet *detection*, use is_outlet() instead.
get_outlet_value <- function(x) {
  if (inherits(x$id, "character")) {
    ""
  } else if (is.integer(x$id)) {
    0L
  } else {
    0
  }
}

# Detector: TRUE for rows whose toid does not refer to any id in the table.
# A row whose downstream is not part of the network is, by definition, an
# outlet. Independent of any reserved-value convention: tolerates 0, "", NA,
# implicit absence, foreign reserved values, or unique-per-outlet ids.
is_outlet <- function(x) {
  !x$toid %in% x$id
}

get_hyg <- function(x, add, id = "id") {
  if (add && inherits(x, "sf")) {
    select(x, all_of(id)) |>
      group_by(.data$id) |>
      filter(row_number() == 1) |>
      ungroup()
  } else {
    NULL
  }
}

put_hyg <- function(x, hy_g) {
  if (!is.null(hy_g)) {
    orig_names <- attr(x, "orig_names")
    dendritic_attr <- attr(x, "dendritic")

    x <- st_sf(left_join(x, hy_g, by = id))

    attr(x, "orig_names") <- orig_names
    attr(x, "dendritic") <- dendritic_attr

    x <- classify_hy(x)
  }
  x
}

#' @title Make Spatial Inputs Compatible
#' @description makes sf1 compatible with sf2 by projecting into
#' the projection of 2 and ensuring that the geometry columns are the
#' same name.
#' @param sf1 sf data.frame
#' @param sf2 sf data.frame
#' @returns sf1 transformed and renamed to be compatible with sf2
#' @export
#' @examples
#'
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' one <- dplyr::select(x)
#' two <- sf::st_transform(one, 5070)
#'
#' attr(one, "sf_column") <- "geotest"
#' names(one)[names(one) == "geom"] <- "geotest"
#'
#' st_compatibalize(one, two)
#'
st_compatibalize <- function(sf1, sf2) {

  check_st_compatibalize(sf1, sf2)

  if (!crs_undefined(sf1) && st_crs(sf1) != st_crs(sf2)) {
    sf1 <- st_transform(sf1, st_crs(sf2))
  }

  rename_geometry(sf1, attr(sf2, "sf_column"))

}

# Both tables with geometry, the geometry name of sf2 free in sf1, and a CRS
# on both or on neither (algorithms/st_compatibalize.md; RULES B-1, B-2, B-3):
# remedies.json keys compatibalize_geometry_required,
# compatibalize_geometry_name_taken, and compatibalize_crs_missing.
check_st_compatibalize <- function(sf1, sf2) {

  for (arg in c("sf1", "sf2")) {
    if (!inherits(get(arg), "sf")) {
      hy_representation_error("st_compatibalize() transforms the geometry of ",
        "sf1 to the coordinate reference system of sf2 and gives it the name of ",
        "the geometry column of sf2, and ", arg, " has no geometry column. Pass ",
        "the table itself, not its geometry or its coordinate reference system, ",
        "or read the table with its geometry, as sf::read_sf() does, then call ",
        "again.", call. = FALSE)
    }
  }

  name <- attr(sf2, "sf_column")

  if (name %in% setdiff(names(sf1), attr(sf1, "sf_column"))) {
    stop("sf1 already has a column named ", name, " that is not its geometry ",
      "column, and ", name, " is the name of the geometry column of sf2, which ",
      "st_compatibalize() gives the geometry of sf1. Rename or drop that column ",
      "of sf1, or rename the geometry column of sf2, as rename_geometry() does, ",
      "then call again.", call. = FALSE)
  }

  no_crs <- c(sf1 = crs_undefined(sf1), sf2 = crs_undefined(sf2))

  if (no_crs[["sf1"]] != no_crs[["sf2"]]) {
    arg <- names(no_crs)[no_crs]
    other <- names(no_crs)[!no_crs]
    stop(arg, " has no coordinate reference system and ", other, " has one, ",
      "so sf1 cannot be transformed to the coordinate reference system of sf2. ",
      "Set the coordinate reference system the coordinates of ", arg, " are in, ",
      "with sf::st_set_crs() and the EPSG code of those coordinates, then call ",
      "again.", call. = FALSE)
  }

  invisible(NULL)
}

# No CRS (SPEC G-4): none, or one that is not geographic and whose axes carry
# no unit of length with a known factor to meters, as the undefined Cartesian
# system of a GeoPackage written without a CRS.
crs_undefined <- function(x) {

  if (is.na(st_crs(x))) return(TRUE)

  if (isTRUE(st_is_longlat(x))) return(FALSE)

  meters <- tryCatch(
    as.numeric(set_units(st_crs(x, parameters = TRUE)$ud_unit, "m")),
    error = function(e) NULL)

  !(length(meters) == 1 && is.finite(meters) && meters > 0)
}

#' @title Rename Geometry
#' @description correctly renames the geometry column
#' of a sf object.
#' @param g sf data.frame
#' @param name character name to be used for geometry
#' @returns sf data.frame with geometry column renamed according to name parameter
#' @export
#' @examples
#'
#' (g <- sf::st_sf(a = 3, geo = sf::st_sfc(sf::st_point(1:2))))
#' rename_geometry(g, "geometry")
#'
rename_geometry <- function(g, name) {

  check_rename_geometry(g, name)

  current <- attr(g, "sf_column")

  names(g)[names(g) == current] <- name

  attr(g, "sf_column") <- name

  g
}

# The geometry column and its new name (algorithms/rename_geometry.md; RULES
# B-1, B-3): an sf table (remedies.json key rename_geometry_required), one
# non-empty string (geometry_name_invalid), not another column's name
# (geometry_name_taken).
check_rename_geometry <- function(g, name) {

  if (!inherits(g, "sf")) {
    hy_representation_error("rename_geometry() renames the geometry column of g, ",
      "and g has no geometry column. Read the table with its geometry, as ",
      "sf::read_sf() does, then call again.", call. = FALSE)
  }

  if (!(is.character(name) && length(name) == 1 && !is.na(name) && nzchar(name))) {
    stop("name must be one non-empty character string: rename_geometry() gives ",
      "the geometry column of g this name. Pass name = \"geometry\" or another ",
      "column name, then call again.", call. = FALSE)
  }

  if (name != attr(g, "sf_column") && name %in% names(g)) {
    stop("g already has a column named ", name, " that is not its geometry ",
      "column, and two columns cannot share a name. Pass another name, or ",
      "rename or drop that column of g, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

#' @title Get Line Node
#' @description Given one or more lines, returns a particular node from
#' the line.
#' @param x sf sf data.frame with one or more LINESTRING features
#' @param position character either "start" or "end"
#' @export
#' @returns sf data.frame containing requested nodes
#' @examples
#'
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' start <- get_node(x, "start")
#' end <- get_node(x, "end")
#'
#' plot(sf::st_zm(sf::st_geometry(x)),
#'   lwd = x$StreamOrde, col = "blue")
#' plot(sf::st_geometry(start), add = TRUE)
#'
#' plot(sf::st_zm(sf::st_geometry(x)),
#'   lwd = x$StreamOrde, col = "blue")
#' plot(sf::st_geometry(end), add = TRUE)
#'
get_node <- function(x, position = "end") {

  check_get_node(x, position)

  in_crs <- st_crs(x)

  geom <- st_geometry(x)

  if (length(geom) == 0) {
    return(st_sf(geometry = st_sfc(st_point(), crs = in_crs)[0]))
  }

  # every feature as a MULTILINESTRING, so L2 numbers the features whatever
  # their mix of LINESTRING and MULTILINESTRING (algorithms/get_node.md)
  x <- st_cast(geom, "MULTILINESTRING") |>
    st_coordinates() |>
    as.data.table()

  by <- "L2"

  if (position == "end") {
    x <- x[, .SD[.N], by = by]
  } else if (position == "start") {
    x <- x[, .SD[1], by = by]
  }

  x <- x[, c("X", "Y")]

  st_as_sf(x, coords = c("X", "Y"), crs = in_crs)
}

# The lines and the position (algorithms/get_node.md; RULES B-1, B-3): an sf
# table or an sfc (remedies.json key get_node_geometry_required), "start" or
# "end" (get_node_position_invalid), no empty geometry
# (get_node_geometry_empty, SPEC G-13), and lines only
# (get_node_geometry_type_invalid, G-10).
check_get_node <- function(x, position) {

  if (!inherits(x, c("sf", "sfc"))) {
    hy_representation_error("get_node() reads the first or last point of each ",
      "line in x, and x has no geometry. Pass an sf table or an sfc geometry ",
      "list of lines, as sf::read_sf() reads, then call again.", call. = FALSE)
  }

  if (!(is.character(position) && length(position) == 1 && !is.na(position) &&
    position %in% c("start", "end"))) {
    stop("position must be \"start\" or \"end\": get_node() returns the first ",
      "point of each line for \"start\" and the last point for \"end\". Pass ",
      "position = \"start\" or position = \"end\", then call again.", call. = FALSE)
  }

  geom <- st_geometry(x)
  empty <- st_is_empty(geom)

  if (any(empty)) {
    stop(sum(empty), " of the lines in x have empty geometry, so they have no ",
      "first or last point. Remove them, as x[!sf::st_is_empty(x), ] does, or ",
      "give each its line geometry, then call again.", call. = FALSE)
  }

  type <- as.character(st_geometry_type(geom, by_geometry = TRUE))
  other <- unique(type[!type %in% c("LINESTRING", "MULTILINESTRING")])

  if (length(other)) {
    stop("get_node() reads the first or last point of each line, and x holds ",
      "features that are not lines: ", paste(other, collapse = ", "), ". Every ",
      "feature must be a LINESTRING or MULTILINESTRING. Remove the other ",
      "features, or give them their line geometry, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

#' @title Fix Flow Direction
#' @description If flowlines aren't digitized in the expected direction,
#' this will reorder the nodes so they are.
#' @param id integer The id of the flowline to check
#' @param network data.frame. A table of flowlines or catchments; columns hydroloom knows by another name, from NHDPlusV2,
#' NHDPlusHR, 3DHP, or elsewhere (such as NHDPlus `COMID`, `ToCOMID`), are
#' renamed to hydroloom names first. In R, \link{hydroloom_names} gives the
#' source names hydroloom knows.
#' @param fn_list list containing named elements `flowline`, `network`, and `check_end`,
#' where `flowline` is the flowline to be checked and `network` the feature up or downstream
#' of the flowline to be checked, and `check_end` is `"start"` or `"end"` depending if the
#' `network` input is upstream (`"start"`) or downstream (`"end"`) of the flowline to be checked.
#' This option allows pre-compilation of pairs of features which may be useful for very large
#' numbers of flow direction checks.
#' @returns a geometry for the feature that has been reversed if needed.
#' @export
#' @examples
#'
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' # We add a tocomid with prepare_nhdplus
#' x <- add_toids(hy(x))
#'
#' # Look at the end node of the 10th line.
#' (n1 <- get_node(x[10, ], position = "end"))
#'
#' # Break the geometry by reversing it.
#' sf::st_geometry(x)[10] <- sf::st_reverse(sf::st_geometry(x)[10])
#'
#' # Note that the end node is different now.
#' (n2 <- get_node(x[10, ], position = "end"))
#'
#' # Pass the broken geometry to fix_flowdir with the network for toCOMID
#' sf::st_geometry(x)[10] <- fix_flowdir(x$id[10], x)
#'
#' # Note that the geometry is now in the right order.
#' (n3 <- get_node(x[10, ], position = "end"))
#'
#' plot(sf::st_geometry(x)[10])
#' plot(n1, add = TRUE)
#' plot(n2, add = TRUE, col = "blue")
#' plot(n3, add = TRUE, cex = 2, col = "red")
#'
fix_flowdir <- function(id, network = NULL, fn_list = NULL) {

  if (!is.null(network))
    network <- hy(network)

  try({

    if (!is.null(fn_list)) {
      f <- fn_list$flowline

      check_line <- hy(fn_list$network)

      check_position <- fn_list$check_end
    } else {
      f <- network[network$id == id, ]

      if (is_outlet(f)) {

        check_line <- network[network$toid == f$id, ][1, ]

        check_position <- "start"

      } else {

        check_line <- network[network$id == f$toid, ][1, ]

        check_position <- "end"

      }
    }

    suppressMessages(
      check_end <- st_join(get_node(f, position = check_position),
        select(check_line, check_id = "id")))

    reverse <- is.na(check_end$check_id)

    if (reverse) {
      st_geometry(f)[reverse] <- st_reverse(st_geometry(f)[reverse])
    }

    return(st_geometry(f))
  })
}

#' @title Rescale Aggregate id Measure to id Measure
#' @description Given an aggregate_id (e.g. reachcode in NHDPlus) measure and
#' the from and to measure for an id (e.g. COMID flowline in NHDPlus), returns
#' the measure along the id flowline. This is useful where many flowlines make
#' up a single aggregate feature. "Measures" are typically referenced to the
#' aggregate feature. Flowlines have a stated from-measure / to-measure. In
#' some cases it is useful to rescale the measure such that it is relative only
#' to the flowline.
#'
#' from is downstream -- 0 is the outlet
#' to is upstream -- 100 is the inlet
#'
#' @param measure numeric aggregate measure between 0 and 100
#' @param from numeric from-measure relative to the aggregate
#' @param to numeric to-measure relative to the aggregate
#' @returns numeric rescaled measure
#' @export
#' @examples
#' rescale_measures(40, 0, 50)
#' rescale_measures(60, 50, 100)
#'
rescale_measures <- function(measure, from, to) {

  lens <- c(length(measure), length(from), length(to))
  n <- if (any(lens == 0)) 0 else max(lens)

  # measure_lengths_differ (A-10): each argument has one value or n
  if (any(!lens %in% c(1, n))) {
    stop("measure, from, and to have ", paste(lens, collapse = ", "),
      " values. rescale_measures() pairs them element by element, so each ",
      "needs the same number of values, or one value to use for every ",
      "element. Give them matching lengths, then call again.", call. = FALSE)
  }

  measure <- rep_len(measure, n)
  from <- rep_len(from, n)
  to <- rep_len(to, n)

  # arithmetic first, so a value that is not numeric raises R's own error
  out <- 100 * (measure - from) / (to - from)

  present <- !is.na(measure) & !is.na(from) & !is.na(to)

  # measure_range_invalid (A-10): a flowline's from is below its to (G-9)
  reversed <- which(present & from >= to)
  if (length(reversed)) {
    stop("These elements have from not less than to: ",
      paste(reversed, collapse = ", "),
      ", by position counting from 1. A flowline's from-measure is at its ",
      "downstream end and its to-measure at its upstream end, so from must be ",
      "less than to. Pass each flowline's aggregate_id_from_measure as from ",
      "and its aggregate_id_to_measure as to, then call again.", call. = FALSE)
  }

  # measure_outside_range (A-10): within 0.1 of the range reads as its end
  outside <- which(present & (from - measure >= 0.1 | measure - to >= 0.1))
  if (length(outside)) {
    stop("These measures lie 0.1 or more outside the from to to range of ",
      "their flowline: ", paste(outside, collapse = ", "),
      ", by position counting from 1. A measure along the aggregate feature ",
      "rescales to a flowline only where the flowline covers it. Pair each ",
      "measure with the from and to of the flowline it was indexed to, then ",
      "call again.", call. = FALSE)
  }

  pmin(pmax(out, 0), 100)
}

add_index <- function(x) {
  x |>
    as.data.frame() |>
    mutate(index = seq_len(nrow(x)))
}

add_len <- function(x) {
  x |>
    mutate(len = sqrt(((.data$X - (lag(.data$X)))^2) +
      (((.data$Y - (lag(.data$Y)))^2)))) |>
    mutate(len = replace_na(.data$len, 0)) |>
    mutate(len = cumsum(.data$len)) |>
    mutate(id_measure = 100 - (100 * .data$len / max(.data$len)))
}

force_linestring <- function(x) {
  if (st_geometry_type(x, by_geometry = FALSE) != "LINESTRING") {
    warning("converting to LINESTRING, this may be slow, check results")
  }

  suppressWarnings(x <- st_cast(x, "LINESTRING", warn = FALSE))

  if (!"XY" %in% class(st_geometry(x)[[1]])) {
    warning("dropping z coordinates, this may be slow")
    x <- st_zm(x)
  }

  x
}

add_toids_internal <- function(x, var = NULL, keep = FALSE) {

  if (all(c(id, fromnode, tonode) %in% names(x)) &&
    !toid %in% names(x)) {

    x <- st_drop_geometry(x)

    if (!keep) x <- select(x, any_of(c(id, fromnode, tonode, divergence, as.character(var))))

    x <- classify_hy(x)

    add_toids(x, return_dendritic = FALSE)

  } else {

    x

  }

}
