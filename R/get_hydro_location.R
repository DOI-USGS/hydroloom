#' Get Hydro Location
#' @description given a flowline index, returns the hydrologic location (point)
#' along the specific linear element referenced by the index.
#' @param indexes data.frame as output from \link{index_points_to_lines},
#' with id and aggregate_id_measure, the position along the flowline's
#' aggregate feature, or, where it has no aggregate_id_measure, id and
#' id_measure, the position along the flowline itself.
#' @param flowpath data.frame with three columns: id, frommeas, and tomeas
#' as well as geometry.
#' @returns sfc_POINT simple feature geometry list of length `nrow(indexes)`
#' @export
#' @examples
#' \donttest{
#' if (require(hydrogeofetch)) {
#'   try(source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch")))
#'
#'   if (exists("sample_flines")) {
#'     indexes <- index_points_to_lines(sample_flines,
#'       sf::st_sfc(sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
#'         sf::st_point(c(-76.91711, 39.40884)),
#'         sf::st_point(c(-76.88081, 39.36354))),
#'       crs = 4326)))
#'
#'     get_hydro_location(indexes, sample_flines)
#'   }
#' }
#' }
get_hydro_location <- function(indexes, flowpath) {

  flowpath <- hy(flowpath)

  check_hydro_location_flowpath(flowpath)

  indexes <- hydro_location_indexes(indexes)

  # aggregate_id_measure where indexes carries it, else id_measure on the
  # flowline itself, 0 to 100 (SPEC G-9); the aggregate measures of flowpath
  # are read only for the first
  aggregate <- "aggregate_id_measure" %in% names(indexes)

  if (aggregate) check_hydro_location_flowpath_measures(flowpath)

  crs <- st_crs(flowpath)

  if (isTRUE(st_is_longlat(flowpath))) {
    warning("The flowlines are in ", crs_name(flowpath), ", a geographic ",
      "coordinate reference system in degrees, so their lengths are not ",
      "distances. For this release get_hydro_location() measures along them in ",
      "degrees; a later release will stop. Project the flowlines first, as ",
      "sf::st_transform(flowpath, 5070) does for the conterminous United States, ",
      "then call again.", call. = FALSE)
  }

  # no CRS, or one with no unit of length: planar for this release, as 1.3.0
  # read it (remedies.json key hydro_location_crs_missing_planar; ROADMAP §4;
  # RULES B-5)
  if (crs_undefined(flowpath)) {
    warning("The flowlines have no coordinate reference system with a unit of ",
      "length, so get_hydro_location() cannot tell whether their coordinates ",
      "give distances. For this release get_hydro_location() measures along ",
      "them as planar coordinates; a later release will stop. Set the ",
      "coordinate reference system the coordinates are in, as ",
      "sf::st_set_crs(flowpath, 5070) does, then call again.", call. = FALSE)
  }

  n <- nrow(indexes)

  if (n == 0) return(st_sfc(st_point(), crs = crs)[0])

  # the first row of each id (a flownetwork carries one flowline on several
  # rows), identifiers compared as text (SPEC I-1)
  rows <- if (is.numeric(indexes$id) && is.numeric(flowpath$id)) {
    match(indexes$id, flowpath$id)
  } else {
    match(as.character(indexes$id), as.character(flowpath$id))
  }

  unknown <- !is.na(indexes$id) & is.na(rows)
  if (any(unknown)) {
    stop("These ids of indexes are not flowline ids in flowpath: ",
      paste(unique(indexes$id[unknown]), collapse = ", "), ". Each row of ",
      "indexes names the flowline its position is on. Pass the flowlines the ",
      "indexes were made on as flowpath, then call again.", call. = FALSE)
  }

  geom <- st_geometry(flowpath)
  named <- unique(rows[!is.na(rows)])

  # rows of one named id must be one flowline: a flownetwork repeats a row, a
  # cast multipart flowline gives parts that share its id and measures (B-1)
  fp_key <- as.character(flowpath$id)
  named_key <- unique(fp_key[named])
  dup <- which(duplicated(fp_key) & fp_key %in% named_key)

  if (length(dup)) {
    first <- match(fp_key[dup], fp_key)
    same <- vapply(seq_along(dup), function(i) {
      a <- dup[i]
      b <- first[i]
      identical(sf::st_as_binary(geom[a])[[1]], sf::st_as_binary(geom[b])[[1]]) &&
        (!aggregate ||
          (identical(flowpath$aggregate_id_from_measure[a], flowpath$aggregate_id_from_measure[b]) &&
            identical(flowpath$aggregate_id_to_measure[a], flowpath$aggregate_id_to_measure[b])))
    }, logical(1))

    differ <- named_key[named_key %in% fp_key[dup[!same]]]

    if (length(differ)) {
      stop("These flowline ids are on more than one row of flowpath, and their ",
        "rows differ in geometry or measures: ", paste(differ, collapse = ", "),
        ". Each row of indexes names its flowline by id, so the rows of one id ",
        "must be one flowline. Merge the rows of each listed id into one line in ",
        "flow order, or pass one row for each flowline, then call again.",
        call. = FALSE)
    }
  }

  bad <- named[st_is_empty(geom[named]) |
    !as.character(st_geometry_type(geom[named])) %in% c("LINESTRING", "MULTILINESTRING")]

  if (length(bad)) {
    stop("These flowlines have no line geometry: ",
      paste(flowpath$id[bad], collapse = ", "), ". get_hydro_location() places ",
      "each position along its flowline, so every flowline indexes names must be ",
      "a non-empty LINESTRING or MULTILINESTRING. Give the listed flowlines their ",
      "line geometry, then call again.", call. = FALSE)
  }

  multi <- sort(named[vapply(geom[named], function(g)
    inherits(g, "MULTILINESTRING") && length(g) > 1, logical(1))])

  if (length(multi)) {
    warning("These flowlines have more than one part, which are joined end to end ",
      "in their stored order to measure along them, so a measure on them can be ",
      "wrong where the parts are not in flow order: ",
      paste(flowpath$id[multi], collapse = ", "), ". Merge the parts of each ",
      "flowline into one line in flow order, as sf::st_line_merge() does where ",
      "they touch, then call again. Do not cast them to single-part lines, whose ",
      "rows would share one id and its whole range of measures.", call. = FALSE)
  }

  # the measures, checked here so the text names flowpath and indexes; the
  # same conditions as rescale_measures, which then raises nothing. An
  # id_measure is on the flowline's own scale, so its bounds are 0 and 100
  if (aggregate) {
    am <- indexes$aggregate_id_measure
    from <- flowpath$aggregate_id_from_measure[rows]
    to <- flowpath$aggregate_id_to_measure[rows]
  } else {
    am <- indexes$id_measure
    from <- ifelse(is.na(rows), NA_real_, 0)
    to <- ifelse(is.na(rows), NA_real_, 100)
  }

  span <- to - from
  low <- from - am
  high <- am - to

  present <- !is.na(am) & !is.na(from) & !is.na(to)

  reversed <- which(present & span <= 0)
  if (length(reversed)) {
    stop("These rows of indexes are on flowlines whose ",
      "aggregate_id_from_measure is not less than their ",
      "aggregate_id_to_measure: ", paste(reversed, collapse = ", "), ", by ",
      "position counting from 1. A flowline's from-measure is at its ",
      "downstream end and its to-measure at its upstream end, so a flowline ",
      "with the two equal has no extent on its aggregate feature (the reach ",
      "or mainstem the flowline is part of, its aggregate_id, NHDPlus ",
      "REACHCODE) and no position along it exists. Correct those flowlines' ",
      "measures in flowpath, or drop those rows of indexes, then call again. ",
      "A flowline of zero length has equal measures; merge it into the ",
      "flowline beside it and run add_measures() again.", call. = FALSE)
  }

  outside <- which(present & (low >= 0.1 | high >= 0.1))
  if (length(outside)) {
    stop("These rows of indexes have an aggregate_id_measure 0.1 or more ",
      "outside their flowline's range in flowpath, from ",
      "aggregate_id_from_measure to aggregate_id_to_measure: ",
      paste(outside, collapse = ", "), ", by position counting from 1. A ",
      "position along the aggregate feature (the reach or mainstem the ",
      "flowline is part of, its aggregate_id, NHDPlus REACHCODE) is on a ",
      "flowline only where the flowline covers it. Pass as flowpath the same ",
      "flowlines, with the same FromMeas and ToMeas, that ",
      "index_points_to_lines() was given to make indexes, then call again.",
      call. = FALSE)
  }

  # the position on each flowline's own 0 to 100 scale (algorithms/rescale_measures.md)
  m <- rescale_measures(am, from, to)

  out <- lapply(seq_len(n), function(i) {
    if (is.na(m[i])) return(st_point())
    hydro_location_point(st_coordinates(geom[[rows[i]]]), m[i])
  })

  st_sfc(out, crs = crs)

}

# The point at measure m along a line (algorithms/get_hydro_location.md
# Algorithm steps 5 and 6): m = 100 at the first vertex, the upstream end, and
# 0 at the last (SPEC G-9); the distance along the line from the first vertex
# is (100 - m) / 100 of its length. The parts of a multipart line are joined
# end to end; a repeated vertex is a segment of length 0 and is never
# interpolated on.
hydro_location_point <- function(coords, m) {

  x <- coords[, "X"]
  y <- coords[, "Y"]
  k <- length(x)

  s <- sqrt(diff(x)^2 + diff(y)^2)
  cum <- c(0, cumsum(s))
  len <- cum[k]

  d <- len * (100 - m) / 100

  if (len == 0 || d <= 0) return(st_point(c(x[1], y[1])))
  if (d >= len) return(st_point(c(x[k], y[k])))

  j <- which(cum[-1] >= d)[1]
  t <- (d - cum[j]) / s[j]

  st_point(c(x[j] + t * (x[j + 1] - x[j]), y[j] + t * (y[j + 1] - y[j])))
}

# flowpath (algorithms/get_hydro_location.md Preconditions; remedies.json keys
# no_id_column, hydro_location_geometry_required).
check_hydro_location_flowpath <- function(flowpath) {

  if (!id %in% names(flowpath)) {
    hy_representation_error("No column was recognized as id, the identifier of each ",
      "catchment or flowline. Rename the identifier column to id, or register its ",
      "name as an alias of id with hydroloom_names(), and call again.", call. = FALSE)
  }

  if (!inherits(flowpath, "sf")) {
    hy_representation_error("get_hydro_location() places each position along its ",
      "flowline's geometry, and flowpath has no geometry column. Read the flowlines ",
      "with their geometry, as sf::read_sf() does, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# The aggregate measures of flowpath, read where indexes carries
# aggregate_id_measure (remedies.json key hydro_location_flowpath_columns_missing).
check_hydro_location_flowpath_measures <- function(flowpath) {

  missing <- setdiff(c(aggregate_id_from_measure, aggregate_id_to_measure), names(flowpath))

  if (length(missing)) {
    stop("flowpath must carry aggregate_id_from_measure and ",
      "aggregate_id_to_measure, the measures of each flowline's ends along ",
      "its aggregate feature (the reach or mainstem the flowline is part of, ",
      "its aggregate_id, NHDPlus REACHCODE), and it lacks ",
      paste(missing, collapse = ", "), ". Pass flowlines with NHDPlus ",
      "FromMeas and ToMeas, or add them with add_measures(), then call again.",
      call. = FALSE)
  }

  invisible(NULL)
}

# indexes, names aligned (remedies.json key
# hydro_location_indexes_columns_missing): id, and aggregate_id_measure or
# id_measure. An id column beside a column that aligns to id, with no
# point_id, is the point, as in the nhdplusTools flowline
# index (id, COMID, REACHCODE, REACHCODE_measure, offset); R only (RULES B-5).
hydro_location_indexes <- function(indexes) {

  name_map <- get("hydroloom_name_map", envir = hydroloom_env)
  id_alias <- tolower(names(indexes)) %in% names(name_map)[name_map == id] &
    tolower(names(indexes)) != id

  if (id %in% names(indexes) && !"point_id" %in% names(indexes) && any(id_alias))
    indexes <- rename(indexes, point_id = "id")

  indexes <- align_names(indexes)

  missing <- c(if (!id %in% names(indexes)) id,
    if (!any(c("aggregate_id_measure", "id_measure") %in% names(indexes)))
      c("aggregate_id_measure", "id_measure"))

  if (length(missing)) {
    stop("indexes must carry id, the flowline, and a position on it, either ",
      "aggregate_id_measure along its aggregate feature (the reach or ",
      "mainstem the flowline is part of, its aggregate_id, NHDPlus REACHCODE) ",
      "or id_measure along the flowline itself, and it lacks ",
      paste(missing, collapse = ", "), ". Pass the output of ",
      "index_points_to_lines(), then call again.", call. = FALSE)
  }

  as.data.frame(indexes)
}
