# renames to align
rename_measures <- function(x) {
  orig_aggregate_id <- names(attr(x, "orig_names")[attr(x, "orig_names") == aggregate_id])
  new_aggregate_from_measure <- paste0(orig_aggregate_id, "_from_measure")
  new_aggregate_to_measure <- paste0(orig_aggregate_id, "_to_measure")

  rename(x, any_of(setNames(c(aggregate_id_from_measure, aggregate_id_to_measure),
    c(new_aggregate_from_measure, new_aggregate_to_measure))))
}

#' Add aggregate id measures to flowlines
#' @description
#' given a set of connected flowlines that have ids and aggregate ids, adds
#' aggregate_id_from_measure and aggregate_id_to_measure for use with
#' \link{index_points_to_lines}
#'
#' Aggregate ids, such as mainstem ids or reachcodes span multiple flowlines.
#' Linear referencing along these features requires knowledge of the portion
#' of the aggregate line a given flowline makes up. This function assumes
#' that the complete aggregate feature is included and calculates the measure
#' of the top and bottom of each flowline along each aggregate line.
#' @param x sf data.frame compatible with \link{hydroloom_names} with at least
#' id and aggregate_id attributes. A pre-populated toid attribute will be used
#' if present.
#' @returns x with aggregate measures added to it
#' @details
#' If no "toid" attribute is included, \link{make_attribute_topology} is used to
#' create one. This is required to ensure the flowlines making up each
#' aggregate line are sorted in a known upstream to downstream order.
#'
#' This function assumes that all flowlines that make up an aggregate feature
#' are included. Returned measures will be incomplete and incorrect if aggregate
#' features (mainstems or reaches) are truncated.
#'
#' @examples
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' d <- dplyr::select(g, COMID, REACHCODE) |>
#'   sf::st_cast("LINESTRING")
#'
#' add_measures(d)
#' @export
add_measures <- function(x) {
  UseMethod("add_measures")
}

#' @name add_measures
#' @export
add_measures.data.frame <- function(x) {
  x <- hy(x)

  orig_names <- attr(x, "orig_names")

  x <- x |>
    add_measures() |>
    rename_measures()

  attr(x, "orig_names") <- orig_names
  if (!inherits(x, "hy")) class(x) <- c("hy", class(x))

  hy_reverse(x)

}

#' @name add_measures
#' @export
add_measures.hy <- function(x) {
  add_measures_impl(x)
}

#' @name add_measures
#' @export
add_measures.hy_flownetwork <- function(x) {
  add_measures_impl(x)
}

# Measures along each aggregate feature (algorithms/add_measures.md). Each
# aggregate_id must be one unbroken line of flowlines, linked by toid, or by
# the end-to-start topology from the geometry where the table has no toid;
# the measures are flowline lengths accumulated from the aggregate's
# downstream end, as percent of its length (SPEC G-9, RULES B-1).
add_measures_impl <- function(x) {

  if (!id %in% names(x)) {
    hy_representation_error("No column was recognized as id, the identifier of each ",
      "catchment or flowline. Rename the identifier column to id, or register its ",
      "name as an alias of id with hydroloom_names(), and call again.", call. = FALSE)
  }

  if (!aggregate_id %in% names(x)) {
    stop("add_measures() measures each flowline along its aggregate feature ",
      "(the reach or mainstem the flowline is part of, its aggregate_id, ",
      "NHDPlus REACHCODE), and no column was recognized as aggregate_id, such ",
      "as a reachcode or mainstem identifier. Add the column, or register its ",
      "name as an alias of aggregate_id with hydroloom_names(), then call ",
      "again.", call. = FALSE)
  }

  check_measures_lines(x)

  meters <- measures_crs_meters(x)

  attrs <- lapply(c(orig_names = "orig_names", dendritic = "dendritic"),
    function(a) attr(x, a))
  cls <- class(x)

  # a measure column in the input (NHDPlus FromMeas, ToMeas) is replaced (RULES B-4)
  x <- x[, setdiff(names(x), c(aggregate_id_from_measure, aggregate_id_to_measure))]

  # a flowline on more than one row is measured from its first row
  first <- !duplicated(x$id)
  ids <- x$id[first]
  agg <- x$aggregate_id[first]
  len <- measures_line_length(st_geometry(x)[first])

  if (toid %in% names(x)) {
    topo <- data.frame(id = x$id, toid = x$toid)
  } else {
    message("no toid found, attempting to add one from geometry.")
    radius <- if (is.na(meters)) 0.0001 else 0.0001 / meters
    topo <- attribute_topology(x[first, ], radius, meters = NA)
  }

  fi <- match(topo$id, ids)
  ti <- match(topo$toid, ids)
  inside <- !is.na(ti) & !is.na(agg[fi]) & !is.na(agg[ti]) & agg[fi] == agg[ti]
  e <- unique(data.frame(f = fi[inside], t = ti[inside]))

  n <- length(ids)
  n_out <- tabulate(e$f, n)
  n_in <- tabulate(e$t, n)

  up <- rep(NA_integer_, n)
  up[e$t] <- e$f

  from_m <- to_m <- rep(NA_real_, n)
  reached <- rep(FALSE, n)

  bad <- !is.na(agg) & (n_out > 1 | n_in > 1)

  # walk each aggregate up from its one bottom flowline
  for (b in which(!is.na(agg) & n_out == 0)) {
    chain <- integer()
    i <- b
    while (!is.na(i) && !reached[i] && length(chain) <= n) {
      reached[i] <- TRUE
      chain <- c(chain, i)
      i <- up[i]
    }
    below <- c(0, cumsum(len[chain]))
    total <- below[length(below)]
    if (total > 0) {
      from_m[chain] <- 100 * below[-length(below)] / total
      to_m[chain] <- 100 * below[-1] / total
    } else {
      from_m[chain] <- 0
      to_m[chain] <- 0
    }
  }

  # a split, a confluence, a cycle, or a gap (two bottom flowlines)
  bottom_agg <- agg[!is.na(agg) & n_out == 0]
  bad <- bad | (!is.na(agg) & !reached) |
    (!is.na(agg) & agg %in% bottom_agg[duplicated(bottom_agg)])
  bad_agg <- unique(agg[bad])

  if (length(bad_agg)) {
    stop("The flowlines of these aggregate features (the reach or mainstem ",
      "each flowline is part of, its aggregate_id, NHDPlus REACHCODE) do not ",
      "link one to the next from top to bottom, so no measure runs along ",
      "them: ", paste(bad_agg, collapse = ", "), ". Each aggregate_id must be ",
      "one unbroken line of flowlines, with no divergence (where flow ",
      "splits), confluence, gap, or loop (a cycle) among them. Where the ",
      "table has toid, correct the toid or aggregate_id of their flowlines; ",
      "where it has none, add toid, or reverse flowlines digitized upstream ",
      "with fix_flowdir() and merge zero-length flowlines; or give each piece ",
      "its own aggregate_id, then call again.", call. = FALSE)
  }

  zero <- ids[len == 0]
  if (length(zero)) {
    warning("These flowlines have zero length, so their from and to measures are ",
      "equal, and both are 0 where every flowline of an aggregate feature has ",
      "zero length: ", paste(zero, collapse = ", "), ". Merge the zero-length ",
      "flowlines into the flowlines beside them to measure along those.",
      call. = FALSE)
  }

  m <- match(x$id, ids)
  x[[aggregate_id_from_measure]] <- from_m[m]
  x[[aggregate_id_to_measure]] <- to_m[m]

  for (a in names(attrs)) if (!is.null(attrs[[a]])) attr(x, a) <- attrs[[a]]
  class(x) <- cls

  x

}

# Planar length of each line in CRS units, the segments of each part summed;
# no segment joins two parts (algorithms/add_measures.md).
measures_line_length <- function(geom) {

  out <- numeric(length(geom))

  if (length(geom) == 0) return(out)

  # the segment lengths of a feature's parts, added in stored order, read
  # from the feature's own coordinates: a LINESTRING is a matrix and a
  # MULTILINESTRING a list of them
  vapply(geom, function(g) {
    if (!is.list(g)) g <- list(g)
    sum(unlist(lapply(g, function(m) sqrt(diff(m[, 1])^2 + diff(m[, 2])^2))))
  }, numeric(1), USE.NAMES = FALSE)
}

# Flowline geometry (SPEC G-10, G-13; remedies.json keys
# measures_geometry_required, measures_geometry_invalid).
check_measures_lines <- function(x) {

  if (!inherits(x, "sf")) {
    hy_representation_error("add_measures() measures along each flowline's ",
      "geometry, and the table has no geometry column. Read the flowlines with ",
      "their geometry, as sf::read_sf() does, then call again.", call. = FALSE)
  }

  bad <- st_is_empty(x) |
    !as.character(st_geometry_type(x)) %in% c("LINESTRING", "MULTILINESTRING")

  if (any(bad)) {
    stop("These flowlines have no line geometry: ",
      paste(unique(x$id[bad]), collapse = ", "), ". add_measures() measures ",
      "along each flowline, so every feature must be a non-empty LINESTRING or ",
      "MULTILINESTRING. Remove the listed features, or give them their line ",
      "geometry, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# Meters per CRS unit (SPEC G-4, G-5). A geographic CRS warns (remedies.json
# key measures_crs_geographic_degrees) and returns NA, so lengths are read in
# degrees for this release; no CRS, or one with no unit of length, warns
# (measures_crs_missing_meters) and reads the coordinates as meters for this
# release, as 1.3.0 did, where Python raises measures_crs_missing (ROADMAP §4;
# RULES B-5).
measures_crs_meters <- function(x) {

  if (crs_undefined(x)) {
    warning("The flowlines have no coordinate reference system with a unit of ",
      "length, so add_measures() cannot tell whether their coordinates give ",
      "distances. For this release their coordinates are read as meters; a ",
      "later release will stop. Set the coordinate reference system the ",
      "coordinates are in, as sf::st_set_crs(x, 5070) does, then call again.",
      call. = FALSE)
    return(1)
  }

  if (isTRUE(st_is_longlat(x))) {
    warning("The flowlines are in ", crs_name(x), ", a geographic coordinate ",
      "reference system in degrees, so their lengths are not distances. For this ",
      "release add_measures() measures them in degrees; a later release will ",
      "stop. Project the flowlines first, as sf::st_transform(x, 5070) does for ",
      "the conterminous United States, then call again.", call. = FALSE)
    return(NA_real_)
  }

  meters <- tryCatch(
    as.numeric(set_units(st_crs(x, parameters = TRUE)$ud_unit, "m")),
    error = function(e) NULL)

  if (length(meters) != 1 || !is.finite(meters) || meters <= 0) return(1)

  meters
}
