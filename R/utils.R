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
    # the first row of each id
    x <- select(x, all_of(id))
    x[!duplicated(x$id), ]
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
    hy_representation_error("rename_geometry() renames the geometry column of ",
      "g, and g has no geometry column. Read the table with its geometry, as ",
      "sf::read_sf() does, or rebuild it with sf::st_as_sf(), then call again.",
      call. = FALSE)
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
    # sf 1.0-11 gives an empty subset the class sfc_GEOMETRY
    pts <- st_sfc(st_point(), crs = in_crs)[0]
    class(pts) <- c("sfc_POINT", "sfc")
    attr(pts, "classes") <- NULL

    return(st_sf(geometry = pts))
  }

  # the first point of a feature's first part or the last point of its last
  # part, read from the feature's own coordinates: a LINESTRING is a matrix
  # and a MULTILINESTRING a list of them (algorithms/get_node.md)
  end <- position == "end"

  xy <- vapply(geom, function(g) {
    if (is.list(g)) g <- g[[if (end) length(g) else 1L]]
    g[if (end) nrow(g) else 1L, 1:2]
  }, numeric(2), USE.NAMES = FALSE)

  x <- data.table(X = xy[1, ], Y = xy[2, ])

  st_as_sf(x, coords = c("X", "Y"), crs = in_crs)
}

# The lines and the position (algorithms/get_node.md; RULES B-1, B-3): an sf
# table or an sfc (remedies.json key get_node_geometry_required), "start" or
# "end" (get_node_position_invalid), no empty geometry
# (get_node_geometry_empty, SPEC G-13), and lines only
# (get_node_geometry_type_invalid, G-10); the _ids form of the last two where
# x has an id (RULES B-2). fun and arg name the function and the lines read
# where fix_flowdir() checks its flowline (remedies.json {function}, {argument}).
check_get_node <- function(x, position, fun = "get_node", arg = "x") {

  if (!inherits(x, c("sf", "sfc"))) {
    hy_representation_error(fun, "() reads the first or last point of each ",
      "line in ", arg, ", and ", arg, " has no geometry. Pass an sf table or ",
      "an sfc geometry list of lines, as sf::read_sf() reads, then call again.",
      call. = FALSE)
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
    ids <- get_node_ids(x)

    # a table with an id names the features by it, others count them (B-2):
    # get_node_geometry_empty_ids and get_node_geometry_empty
    if (!is.null(ids)) {
      stop("The lines in ", arg, " with these ids have empty geometry, so ",
        "they have no first or last point: ",
        paste(unique(ids[empty]), collapse = ", "), ". Remove them, as ", arg,
        "[!sf::st_is_empty(", arg, "), ] does, or give each its line ",
        "geometry, then call again.", call. = FALSE)
    }

    stop("Lines with empty geometry in ", arg, ": ", sum(empty), ", so they ",
      "have no first or last point. Remove them, as ", arg,
      "[!sf::st_is_empty(", arg, "), ] does, or give each its line geometry, ",
      "then call again.", call. = FALSE)
  }

  type <- as.character(st_geometry_type(geom, by_geometry = TRUE))
  not_line <- !type %in% c("LINESTRING", "MULTILINESTRING")
  other <- unique(type[not_line])

  if (length(other)) {
    ids <- get_node_ids(x)

    # get_node_geometry_type_invalid_ids and get_node_geometry_type_invalid
    if (!is.null(ids)) {
      stop(fun, "() reads the first or last point of each line, and ", arg,
        " holds features that are not lines, by id and type: ",
        paste0(ids[not_line], " (", type[not_line], ")", collapse = ", "), ". ",
        "Every feature must be a LINESTRING or MULTILINESTRING. Remove the ",
        "other features, as ", arg, "[sf::st_geometry_type(", arg, ") %in% ",
        "c(\"LINESTRING\", \"MULTILINESTRING\"), ] does, or give them their ",
        "line geometry, then call again.", call. = FALSE)
    }

    stop(fun, "() reads the first or last point of each line, and ", arg,
      " holds features that are not lines: ", paste(other, collapse = ", "),
      ". Every feature must be a LINESTRING or MULTILINESTRING. Remove the ",
      "other features, as ", arg, "[sf::st_geometry_type(", arg, ") %in% ",
      "c(\"LINESTRING\", \"MULTILINESTRING\"), ] does, or give them their ",
      "line geometry, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# The id of each feature of x, read as align_names() reads id, so a source
# alias such as NHDPlus COMID counts (RULES B-4); NULL for an sfc or a table
# with no id. A table whose names do not align is read under its own names.
# Two columns named id stop (remedies.json key column_name_duplicate), since
# either could be the id.
get_node_ids <- function(x) {

  if (!inherits(x, "sf")) return(NULL)

  d <- st_drop_geometry(x)

  if (sum(names(d) == "id") > 1) {
    stop("Columns ", paste(names(d)[names(d) == "id"], collapse = ", "),
      " have the same name ignoring case, and hydroloom compares names ",
      "lowercased. Rename one so the lowercased names differ.", call. = FALSE)
  }

  if ("id" %in% names(d)) return(d$id)

  aligned <- tryCatch(
    names(suppressMessages(suppressWarnings(
      align_names(as.data.frame(d)[0, , drop = FALSE])))),
    error = function(e) names(d))

  j <- match("id", aligned)

  if (is.na(j)) return(NULL)

  d[[j]]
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

      check_fix_flowdir_fn_list(fn_list)

      f <- fn_list$flowline

      check_line <- fn_list$network

      check_position <- fn_list$check_end

      # the lines read and the flowline checked, as the stops name them
      arg <- checked <- "fn_list$flowline"

    } else {

      check_fix_flowdir(if (missing(id)) NULL else id, network)

      f <- network[network$id == id, ]

      arg <- "network"
      checked <- paste("id", id)

      # an outlet's toid is not an id of the network (I-4): its start is
      # checked against every flowline upstream; any other flowline's end
      # against the flowline downstream (algorithms/fix_flowdir.md)
      if (!f$toid %in% network$id) {

        check_line <- network[which(network$toid == f$id), ]

        check_position <- "start"

      } else {

        check_line <- network[which(network$id == f$toid), ]

        check_position <- "end"

      }
    }

    check_get_node(f, check_position, "fix_flowdir", arg)

    node <- get_node(f, position = check_position)

    # a feature with empty geometry is no flowline to check against
    check_line <- st_geometry(check_line)
    check_line <- check_line[!st_is_empty(check_line)]

    if (length(check_line) == 0) {
      stop("fix_flowdir() reads the direction of a flowline from a flowline ",
        "it connects to, and the flowline checked, ", checked, ", has none to ",
        "read it from: it is an outlet no flowline in network flows to, the ",
        "flowlines it connects to have empty geometry, or fn_list$network ",
        "holds no feature with geometry. Where the flowline is below a ",
        "divergence (where flow splits), pass to_flownetwork() of the network ",
        "as network; otherwise pass a network that holds a flowline upstream ",
        "or downstream of it, then call again, or skip this flowline and keep ",
        "its geometry as it is.", call. = FALSE)
    }

    if (!any(st_intersects(node, check_line, sparse = FALSE))) {
      st_geometry(f) <- reverse_line(st_geometry(f))
    }

    return(st_geometry(f))
  })
}

# Every coordinate in reverse order: a MULTILINESTRING's parts in reverse
# order, each part reversed, so the start becomes the end as get_node() reads
# them (algorithms/fix_flowdir.md); st_reverse() keeps the order of the parts.
reverse_line <- function(g) {

  st_sfc(lapply(g, function(l) {
    if (!inherits(l, "MULTILINESTRING")) return(st_reverse(l))

    structure(rev(lapply(l, function(p) p[rev(seq_len(nrow(p))), , drop = FALSE])),
      class = class(l))
  }), crs = st_crs(g))
}

# The network form (algorithms/fix_flowdir.md; RULES B-1, B-3): network given
# (remedies.json key fix_flowdir_input_required), with toid (needs_topo), id
# one identifier of network (fix_flowdir_id_invalid), and one row for it
# (needs_one_toid).
check_fix_flowdir <- function(id, network) {

  if (is.null(network)) {
    stop("fix_flowdir() checks the direction of one flowline against the ",
      "flowlines it connects to, and neither network nor fn_list was given. ",
      "Pass network, a table of flowlines with id and toid, and the id of the ",
      "flowline to check, or pass fn_list, then call again.", call. = FALSE)
  }

  if (!"toid" %in% names(network))
    hy_representation_error("fix_flowdir", hy_guidance_topo, call. = FALSE)

  if (!(is.atomic(id) && length(id) == 1 && !is.na(id) && id %in% network$id)) {
    stop("id must be one identifier of a flowline in network: fix_flowdir() ",
      "checks the direction of that flowline. Pass id as one value of the id ",
      "column of network, then call again.", call. = FALSE)
  }

  if (sum(network$id == id) > 1) {
    hy_representation_error("fix_flowdir() needs one downstream flowline per ",
      "flowline, and this network gives these flowlines more than one toid, one ",
      "per path below a divergence (a place where a river splits): ", id,
      ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
      "call again.", call. = FALSE)
  }

  invisible(NULL)
}

# The fn_list form (algorithms/fix_flowdir.md; RULES B-1, B-3; remedies.json
# key fix_flowdir_fn_list_invalid): a list holding flowline, an sf table of
# one row; network, an sf table in the same coordinate reference system; and
# check_end, "start" or "end".
check_fix_flowdir_fn_list <- function(fn_list) {

  ok <- is.list(fn_list) && !inherits(fn_list, "data.frame") &&
    inherits(fn_list$flowline, "sf") && nrow(fn_list$flowline) == 1 &&
    inherits(fn_list$network, "sf") &&
    st_crs(fn_list$flowline) == st_crs(fn_list$network) &&
    is.character(fn_list$check_end) && length(fn_list$check_end) == 1 &&
    !is.na(fn_list$check_end) && fn_list$check_end %in% c("start", "end")

  if (!ok) {
    stop("fn_list must be a list with three named elements: flowline, one ",
      "flowline as an sf table of one row; network, an sf table of the ",
      "flowlines upstream or downstream of it, in the same coordinate ",
      "reference system; and check_end, \"start\" where network is upstream ",
      "or \"end\" where it is downstream. Build fn_list in that form, then ",
      "call again.", call. = FALSE)
  }

  invisible(NULL)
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
      paste(reversed, collapse = ", "), ", by position counting from 1. A ",
      "flowline's from-measure is at its downstream end and its to-measure at ",
      "its upstream end along its aggregate feature (the reach or mainstem ",
      "the flowline is part of, its aggregate_id, NHDPlus REACHCODE), so from ",
      "must be less than to. Pass each flowline's aggregate_id_from_measure ",
      "as from and its aggregate_id_to_measure as to, then call again. A ",
      "flowline of zero length has equal measures; merge it into the flowline ",
      "beside it and run add_measures() again.", call. = FALSE)
  }

  # measure_outside_range (A-10): within 0.1 of the range reads as its end
  outside <- which(present & (from - measure >= 0.1 | measure - to >= 0.1))
  if (length(outside)) {
    stop("These measures lie 0.1 or more outside their flowline's range, from ",
      "`from` to `to`: ", paste(outside, collapse = ", "), ", by position ",
      "counting from 1. A measure along the aggregate feature (the reach or ",
      "mainstem the flowline is part of, its aggregate_id, NHDPlus REACHCODE) ",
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
