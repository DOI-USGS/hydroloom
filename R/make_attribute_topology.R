#' @title Make Attribute Topology
#' @description given a set of lines with starting and ending nodes that
#' form a geometric network, construct an attribute topology.
#' @inheritParams hy
#' @details
#'
#' Required attributes: `id` and sf linestring geometry
#'
#' In R, if a `future` plan is set up, node distance calculations will be
#' applied using future workers.
#'
#' @param min_distance numeric distance in meters, converted to the units of
#' the projection of `lines`. If no nodes are found within this distance, no
#' connection will be returned.
#' @returns data.frame with id and toid
#' @export
#' @examples
#'
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' y <- dplyr::select(x, COMID)
#'
#' y <- sf::st_transform(y, 5070)
#'
#' z <- make_attribute_topology(y, 10)
#'
#' x <- add_toids(hy(x), return_dendritic = FALSE)
#'
#' x[x$id == x$id[1], ]$toid
#' z[z$COMID == x$id[1], ]$toid
#'
make_attribute_topology <- function(x, min_distance) {
  UseMethod("make_attribute_topology")
}

#' @name make_attribute_topology
#' @export
make_attribute_topology.data.frame <- function(x, min_distance) {

  x <- hy(x)

  # a repeated id with toid is a flownetwork, which has no method here
  if (inherits(x, "hy_flownetwork")) check_lines_id_unique(x$id)

  hy_reverse(make_attribute_topology(x, min_distance))

}

#' @name make_attribute_topology
#' @export
make_attribute_topology.hy <- function(x, min_distance) {

  check_min_distance(min_distance)

  if (!id %in% names(x)) {
    hy_representation_error("No column was recognized as id, the identifier of each ",
      "catchment or flowline. Rename the identifier column to id, or register its ",
      "name as an alias of id with hydroloom_names(), and call again.", call. = FALSE)
  }

  check_line_geometry(x)

  meters <- crs_meters_per_unit(x)

  check_lines_id_unique(x$id)

  # min_distance is in meters (G-2); compared in the units of the CRS. On
  # geographic input, for this release, it is read in degrees (G-4).
  if (!is.na(meters)) min_distance <- min_distance / meters

  attribute_topology(x, min_distance, meters)

}

# Endpoint matching (algorithms/make_attribute_topology.md). Each flowline's
# end is matched to the starts of the other flowlines within min_distance, in
# CRS units; candidates are ranked by distance in meters rounded to tie_tol,
# and every candidate in the first rank is kept, so a split keeps all its
# downstream flowlines (SPEC D-10). meters is the CRS unit in meters; NA reads
# distances as they are, ties on equal distance. The rows of one flowline are
# in toid byte order (D-1, D-10); a flowline with no candidate gets the
# reserved outlet value (I-5). Called directly by add_measures().
attribute_topology <- function(x, min_distance, meters = 1) {

  x <- select(x, all_of(c(id)))
  ids <- x$id

  if (nrow(x) == 0) {
    out <- data.frame(id = ids, toid = ids[0])
    return(add_attribute_topology_class(out, x))
  }

  start <- st_coordinates(get_node(x, "start"))
  end <- st_coordinates(get_node(x, "end"))

  # a start within min_distance of an end has its x within min_distance of the
  # end's x, so each end is compared with those starts only, found in the
  # starts sorted by x, where comparing it with every start took time that
  # grew with the square of the network. The window is a little wider than
  # min_distance so that rounding in its bounds leaves no start out; the
  # distance test below decides.
  ord <- order(start[, 1], na.last = NA)
  sx <- start[ord, 1]
  pad <- min_distance +
    8 * .Machine$double.eps * max(abs(sx), abs(end[, 1]), na.rm = TRUE)
  lo <- findInterval(end[, 1] - pad, sx, left.open = TRUE) + 1L
  hi <- findInterval(end[, 1] + pad, sx)

  closest <- pblapply(seq_len(nrow(x)), function(i, start, end, min_distance, meters,
                                                 ord, lo, hi) {

    if (is.na(lo[i]) || lo[i] > hi[i]) return(integer())

    # in row order, as a comparison with every start gave them
    near <- sort(ord[lo[i]:hi[i]])

    d <- sqrt((end[i, 1] - start[near, 1])^2 + (end[i, 2] - start[near, 2])^2)

    # a flowline's own start is never its downstream end
    d[near == i] <- NA

    candidate <- which(d <= min_distance)

    if (length(candidate) == 0) return(integer())

    rank <- if (is.na(meters)) {
      d[candidate]
    } else {
      round(d[candidate] * meters / endpoint_tie_tol)
    }

    near[candidate[rank == min(rank)]]

  }, start = start, end = end, min_distance = min_distance, meters = meters,
  ord = ord, lo = lo, hi = hi, cl = future_available())

  row <- rep(seq_len(nrow(x)), pmax(lengths(closest), 1L))

  torow <- unlist(lapply(closest, function(r) if (length(r)) r else NA_integer_))

  out <- data.frame(row = row, id = ids[row], toid = ids[torow])

  out$toid <- replace_na(out$toid, get_outlet_value(out))

  out <- arrange(out, .data$row, as.character(.data$toid))

  out <- out[, c("id", "toid")]

  add_attribute_topology_class(out, x)
}

# tie_tol, 1 m: the D-10 tie tolerance for endpoint distances (SPEC D-10).
endpoint_tie_tol <- 1

add_attribute_topology_class <- function(out, x) {

  out <- as_tibble(out)

  if (inherits(x, "hy")) {
    attr(out, "orig_names") <- attr(x, "orig_names")
    class(out) <- c("hy", class(out))
  }

  out
}

# min_distance is one number of 0 or more (RULES B-1, B-2); text of
# remedies.json key min_distance_invalid (A-10).
check_min_distance <- function(min_distance) {

  if (length(min_distance) == 1 && is.numeric(min_distance) &&
    !is.na(min_distance) && min_distance >= 0) return(invisible(NULL))

  stop("min_distance must be one number of 0 or more, in meters: ",
    "make_attribute_topology() connects the end of each flowline to the start ",
    "of another flowline when the two are no farther apart than min_distance. ",
    "Pass min_distance = 10 or another distance in meters, then call again.",
    call. = FALSE)
}

# Geometry the end points are read from (SPEC G-10, G-13): an sf geometry
# column (remedies.json key geometry_required), no empty geometry
# (geometry_empty), LINESTRING or MULTILINESTRING only (geometry_type_invalid).
check_line_geometry <- function(x) {

  if (!inherits(x, "sf")) {
    hy_representation_error("make_attribute_topology() reads the end points of ",
      "each flowline's geometry, and the table has no geometry column. Read the ",
      "flowlines with their geometry, as sf::read_sf() does, then call again.",
      call. = FALSE)
  }

  empty <- st_is_empty(x)

  if (any(empty)) {
    stop("These flowlines have no geometry, so they have no end points to ",
      "connect: ", paste(unique(x$id[empty]), collapse = ", "), ". Give each ",
      "listed flowline its line geometry, or remove it, then call again.",
      call. = FALSE)
  }

  type <- as.character(st_geometry_type(x))
  bad <- !type %in% c("LINESTRING", "MULTILINESTRING")

  if (any(bad)) {
    stop("These features are not lines: ", paste(unique(x$id[bad]), collapse = ", "),
      ". make_attribute_topology() connects the end of each flowline to the ",
      "start of another, so every feature must be a LINESTRING or ",
      "MULTILINESTRING. Remove the listed features, or give them their line ",
      "geometry, then call again.",
      call. = FALSE)
  }

  invisible(NULL)
}

# Meters per CRS unit (SPEC G-2, G-4). A geographic CRS warns
# (remedies.json key crs_geographic_degrees) and returns NA, so distances are
# read in degrees for this release. No CRS, or one with no unit of length,
# warns (crs_missing_meters) and returns NA, so the coordinates are read as
# meters and candidates ranked unrounded for this release, as 1.3.0 did;
# Python raises crs_missing (ROADMAP §4; RULES B-5).
crs_meters_per_unit <- function(x) {

  crs <- st_crs(x)

  if (crs_undefined(x)) {
    warning("The flowlines have no coordinate reference system with a unit of ",
      "length, and min_distance is in meters. For this release their ",
      "coordinates are read as meters; a later release will stop. Set the ",
      "coordinate reference system the coordinates are in, as ",
      "sf::st_set_crs(x, 5070) does, then call again.",
      call. = FALSE)
    return(NA_real_)
  }

  if (isTRUE(st_is_longlat(x))) {
    warning("The flowlines are in ", crs$input, ", a geographic coordinate ",
      "reference system in degrees, and min_distance is in meters. For this ",
      "release min_distance is read in degrees; a later release will stop. ",
      "Project the flowlines first, as sf::st_transform(x, 5070) does for the ",
      "conterminous United States, then call again.",
      call. = FALSE)
    return(NA_real_)
  }

  meters <- tryCatch(
    as.numeric(set_units(st_crs(x, parameters = TRUE)$ud_unit, "m")),
    error = function(e) NULL)

  if (length(meters) != 1 || !is.finite(meters) || meters <= 0) return(1)

  meters
}

# One row per flowline (RULES B-1); text of remedies.json key
# lines_id_repeated (A-10).
check_lines_id_unique <- function(ids) {

  repeated <- unique(ids[duplicated(ids)])

  if (length(repeated) == 0) return(invisible(NULL))

  stop("These ids are given to more than one feature: ",
    paste(repeated, collapse = ", "), ". make_attribute_topology() connects ",
    "each flowline to the flowlines that start at its end, so each flowline ",
    "needs its own id. Give each listed feature its own id, or merge its ",
    "features into one line, then call again.",
    call. = FALSE)
}
