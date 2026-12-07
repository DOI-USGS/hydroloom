#' Get Hydro Location
#' @description given a flowline index, returns the hydrologic location (point)
#' along the specific linear element referenced by the index.
#' @param indexes data.frame as output from \link{index_points_to_lines}.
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

  crs <- st_crs(flowpath)

  if (isTRUE(st_is_longlat(flowpath))) {
    warning("The flowlines are in ", crs_name(flowpath), ", a geographic ",
      "coordinate reference system in degrees, so their lengths are not ",
      "distances. For this release get_hydro_location() measures along them in ",
      "degrees; a later release will stop. Project the flowlines first, as ",
      "sf::st_transform(flowpath, 5070) does for the conterminous United States, ",
      "then call again.", call. = FALSE)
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
      paste(flowpath$id[multi], collapse = ", "), ". Cast the flowlines to ",
      "single-part lines, as sf::st_cast(x, \"LINESTRING\") does, or merge their ",
      "parts, then call again.", call. = FALSE)
  }

  # the position on each flowline's own 0 to 100 scale (algorithms/rescale_measures.md)
  m <- rescale_measures(indexes$aggregate_id_measure,
    flowpath$aggregate_id_from_measure[rows],
    flowpath$aggregate_id_to_measure[rows])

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
# no_id_column, hydro_location_geometry_required,
# hydro_location_flowpath_columns_missing).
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

  missing <- setdiff(c(aggregate_id_from_measure, aggregate_id_to_measure), names(flowpath))

  if (length(missing)) {
    stop("flowpath must carry aggregate_id_from_measure and ",
      "aggregate_id_to_measure, the measures of each flowline's ends along its ",
      "aggregate feature, and it lacks ", paste(missing, collapse = ", "), ". ",
      "Pass flowlines with NHDPlus FromMeas and ToMeas, or add them with ",
      "add_measures(), then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# indexes, names aligned (remedies.json key
# hydro_location_indexes_columns_missing). An id column beside a column that
# aligns to id, with no point_id, is the point, as in the nhdplusTools flowline
# index (id, COMID, REACHCODE, REACHCODE_measure, offset); R only (RULES B-5).
hydro_location_indexes <- function(indexes) {

  name_map <- get("hydroloom_name_map", envir = hydroloom_env)
  id_alias <- tolower(names(indexes)) %in% names(name_map)[name_map == id] &
    tolower(names(indexes)) != id

  if (id %in% names(indexes) && !"point_id" %in% names(indexes) && any(id_alias))
    indexes <- rename(indexes, point_id = "id")

  indexes <- align_names(indexes)

  missing <- setdiff(c(id, "aggregate_id_measure"), names(indexes))

  if (length(missing)) {
    stop("indexes must carry id and aggregate_id_measure, the flowline and the ",
      "position along its aggregate feature, and it lacks ",
      paste(missing, collapse = ", "), ". Pass the output of ",
      "index_points_to_lines() on flowlines that carry aggregate_id and both ",
      "aggregate measures, then call again.", call. = FALSE)
  }

  as.data.frame(indexes)
}
