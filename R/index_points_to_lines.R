utils::globalVariables(c("L1", "N", "nn.dists"))

#' @importFrom data.table .N .SD
matcher_dt <- function(coords, points, search_radius, max_matches = 1) {

  max_match_ <- ifelse(nrow(coords) < 1000, nrow(coords), 1000)

  matched <- nn2(data = coords[, 1:2],
    query = matrix(points[, c("X", "Y")], ncol = 2),
    k = ifelse(max_matches > 1, max_match_, 1),
    searchtype = "radius",
    radius = search_radius)

  matched <- data.table(nn.idx = as.integer(matched$nn.idx),
    nn.dists = as.numeric(matched$nn.dists),
    point_id = rep(seq_len(nrow(points)), ncol(matched$nn.idx)))

  matched <- merge(matched,
    data.table(L1 = coords[, "L1"],
      index = seq_len(nrow(coords))),
    by.x = "nn.idx", by.y = "index", sort = FALSE)

  matched <- matched[nn.dists <= search_radius]

  # First get rid of duplicate nodes on the same line.
  matched <- matched[, .SD[nn.dists == min(nn.dists)],
    by = list(L1, point_id)]

  # Now limit to max matches per point
  matched <- matched[, N := seq_len(.N), by = list(point_id)]

  matched <- matched[N <= max_matches]

  matched <- as.data.frame(matched[, !c("N")])

  matched
}

check_search_radius <- function(search_radius, points) {

  if (is.null(search_radius)) {
    if (st_is_longlat(points)) {
      search_radius <- set_units(0.01, "degrees")
    } else {
      search_radius <- set_units(200, "m")

      units(search_radius) <- as_units(
        st_crs(points, parameters = TRUE)$ud_unit)
    }
  }

  if (!inherits(search_radius, "units")) {
    warning("search_radius units not set, trying units of points CRS.")
    units(search_radius) <- as_units(
      st_crs(points, parameters = TRUE)$ud_unit)
  }

  search_radius
}

match_crs <- function(x, y, warn_text = "") {
  if (st_crs(x) != st_crs(y)) {
    warning(warn_text)
    x <- st_transform(x, st_crs(y))
  }
  x
}

make_singlepart <- function(x, warn_text = "", stop_on_real_multi = FALSE) {
  check <- nrow(x)

  gt <- st_geometry_type(x, by_geometry = FALSE)

  x <- st_zm(x)

  if (grepl("^MULTI", gt)) {
    x <- st_cast(x, gsub("^MULTI", "", gt), warn = FALSE)
  }

  if (nrow(x) != check) {
    if (stop_on_real_multi) stop("Multipart geometries not supported.")
    warning(warn_text)
  }

  x
}

rename_indexed <- function(x, matched) {
  orig_id <- names(attr(x, "orig_names")[attr(x, "orig_names") == id])
  orig_aggregate_id <- names(attr(x, "orig_names")[attr(x, "orig_names") == aggregate_id])
  new_aggregate_measure <- paste0(orig_aggregate_id, "_measure")

  rename(matched, any_of(setNames(c(id, aggregate_id, aggregate_id_measure),
    c(orig_id, orig_aggregate_id, new_aggregate_measure))))
}

#' @title Index Points to Lines
#' @description given an sf point geometry column, return id, aggregate_id
#' (e.g. reachcode), and aggregate id measure for each point.
#' @inheritParams hy
#' @param points sf or sfc of type POINT in analysis projection. NOTE: x will
#' be projected to the projection of the points layer.
#' @param search_radius distance in meters within which flowlines are
#' searched for each point. If missing or NULL, 200 m is used. In R, a units
#' value is converted to meters. In R, if points are in a lon lat projection,
#' for this release search_radius is read in degrees with a default of 0.01
#' degree, with a warning; a later release will stop.
#' @param precision numeric spacing in meters. If given, vertices no more
#' than `precision` apart are added to the flowlines for the search, so a
#' flowline whose vertices are all farther than `search_radius` from a point
#' can still be found. It does not change `offset` or `id_measure`. A warning
#' is given when `precision` is greater than `search_radius`.
#' @param max_matches numeric the maximum number of matches to return if multiple are
#' found in search_radius
#' @param ids vector of ids corresponding to flowline ids from `x` of the same length
#' as and order as `points`. If included, index searching will be constrained to one
#' and only one flowline per point.
#'
#' `search_radius` is still used with this option but `max_matches` is overridden.
#'
#' @param aggregate_ids vector of aggregate_ids corresponding to the aggregate_id
#' field of `x` of the same length and order as `points`. If included, index
#' searching for each point is constrained to the flowlines that carry its
#' aggregate_id, so a point on a tributary is placed on the tributary and not
#' the receiving river. Exclusive with `ids`.
#'
#' @returns data.frame with up to six columns, point_id, id, id_measure,
#' aggregate_id, aggregate_id_measure, and offset. point_id is the row or list
#' element in the point input. id_measure is the interpolative measure along the
#' matched flowline (0 at the outlet, 100 at the inlet) and is always returned.
#' If an aggregate_id (e.g. mainstem or reachcode) is not included in x,
#' it will not be included in the output. If from and to measures are not included
#' for each id in x, aggregate measures will not be included in the output.
#'
#' @details
#'
#' Required attributes: `id` and sf linestring geometry
#'
#' Note 1: Inputs are cast into LINESTRINGS. Because of this, the measure output
#' of inputs that are true multipart lines may be in error. A warning names
#' the flowlines with more than one part.
#'
#' Note 2: A flowline is a candidate for a point when one of its vertices is
#' within `search_radius` of the point. The point is placed at the nearest
#' point along each candidate flowline. Candidates are ranked by that
#' distance rounded to the meter, then by identifier compared as text, except
#' that at a vertex where one candidate ends and another starts, the one that
#' starts there comes first.
#'
#' Note 3: Offset is returned in meters. In R, if points are in a lon lat
#' projection, offset is in degrees for this release.
#'
#' Note 4: To add vertices for `precision`, each segment of a flowline is split
#' into equal parts no longer than `precision`.
#'
#' Note 5: "from" is downstream -- 0 is the outlet "to" is upstream -- 100 is the inlet
#'
#' Note 6: This function does not assume that it has access to the complete
#' aggregate feature. From and to aggregate id measures must be included for each
#' flowline in order to have aggregate id measures (reachcode or mainstem
#' measures) in the output.
#'
#' Note 7: A point indexed to a flowline of zero length is given id_measure 0,
#' with a warning.
#'
#' @section Measures:
#' `id_measure` is an interpolative measure along a single flowline: a percent
#' of the line from its outlet, 0 at the outlet (downstream end) and 100 at the
#' inlet (upstream, head end).
#'
#' @name index_points_to_lines
#' @export
#' @examples
#' \donttest{
#' if (require(hydrogeofetch)) {
#'   try(source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch")))
#'
#'   if (exists("sample_flines")) {
#'     if (!any(lengths(sf::st_geometry(sample_flines)) > 1))
#'       sample_flines <- sf::st_cast(sample_flines, "LINESTRING", warn = FALSE)
#'
#'     point <- sf::st_sfc(sf::st_point(c(-76.87479, 39.48233)),
#'       crs = 4326)
#'
#'     index_points_to_lines(sample_flines, point)
#'
#'     point <- sf::st_transform(point, 5070)
#'
#'     index_points_to_lines(sample_flines, point,
#'       search_radius = units::set_units(200, "m"))
#'
#'     index_points_to_lines(sample_flines, point, precision = 30)
#'
#'     points <- sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
#'       sf::st_point(c(-76.91711, 39.40884)),
#'       sf::st_point(c(-76.88081, 39.36354))),
#'     crs = 4326)
#'
#'     index_points_to_lines(sample_flines, points,
#'       search_radius = units::set_units(0.2, "degrees"),
#'       max_matches = 10)
#'
#'     index_points_to_lines(sample_flines, points,
#'       search_radius = units::set_units(0.2, "degrees"),
#'       ids = c(11689926, 11690110, 11688990))
#'   }
#' }
#' }
#'
index_points_to_lines <- function(x, points,
                                  search_radius = NULL,
                                  precision = NA,
                                  max_matches = 1,
                                  ids = NULL,
                                  aggregate_ids = NULL) {

  UseMethod("index_points_to_lines")

}

#' @name index_points_to_lines
#' @export
index_points_to_lines.data.frame <- function(x, points,
                                             search_radius = NULL,
                                             precision = NA,
                                             max_matches = 1,
                                             ids = NULL,
                                             aggregate_ids = NULL) {

  x <- hy(x)

  matched <- index_points_to_lines(x, points,
    search_radius = search_radius,
    precision = precision,
    max_matches = max_matches,
    ids = ids,
    aggregate_ids = aggregate_ids)

  rename_indexed(x, matched)

}

#' @name index_points_to_lines
#' @export
index_points_to_lines.hy <- function(x, points,
                                     search_radius = NULL,
                                     precision = NA,
                                     max_matches = 1,
                                     ids = NULL,
                                     aggregate_ids = NULL) {

  if (!id %in% names(x)) {
    hy_representation_error("No column was recognized as id, the identifier of each ",
      "catchment or flowline. Rename the identifier column to id, or register its ",
      "name as an alias of id with hydroloom_names(), and call again.", call. = FALSE)
  }

  check_index_lines(x)

  points <- check_index_points(points)

  check_index_arguments(search_radius, precision, max_matches)

  check_index_ids(x, points, ids, aggregate_ids)

  meters <- index_crs_meters(x, points)

  if (st_crs(x) != st_crs(points)) {
    warning("The flowlines are in ", crs_name(x), " and the points in ",
      crs_name(points), ", so the flowlines are transformed to the points' ",
      "coordinate reference system. Transform the flowlines first, as ",
      "sf::st_transform(x, sf::st_crs(points)) does, to match them yourself.",
      call. = FALSE)
    x <- st_transform(x, st_crs(points))
  }

  radius <- index_search_radius(search_radius, meters)

  if (!is.na(meters) && !is.null(precision) && !is.na(precision) &&
    precision > radius * meters) {
    warning("precision (", precision, " m) is greater than search_radius (",
      radius * meters, " m), so a flowline within search_radius of a point ",
      "can be missed where none of its vertices is. Pass a search_radius of ",
      "at least precision, then call again.", call. = FALSE)
  }

  point_to_line_index(x, points, radius, precision, meters, max_matches,
    ids, aggregate_ids)

}

# The candidate search and selection (algorithms/index_points_to_lines.md,
# Algorithm). radius is in CRS units; meters is the CRS unit in meters, NA
# on a geographic CRS, where distances are ranked unrounded (G-4 release).
point_to_line_index <- function(x, points, radius, precision, meters,
                                max_matches, ids, aggregate_ids) {

  keep <- intersect(c(id, aggregate_id, aggregate_id_from_measure,
    aggregate_id_to_measure), names(x))

  atts <- st_drop_geometry(x)[, keep, drop = FALSE]

  if (!all(c(aggregate_id, aggregate_id_from_measure, aggregate_id_to_measure) %in% keep)) {
    atts <- atts[, intersect(c(id, aggregate_id), keep), drop = FALSE]
  }

  lines <- index_line_coords(x)
  pxy <- if (length(points)) {
    unname(st_coordinates(points)[, 1:2, drop = FALSE])
  } else {
    matrix(numeric(), ncol = 2)
  }

  pairs <- candidate_pairs(x, lines, pxy, radius, precision, meters)

  if (!is.null(ids)) {
    pairs <- pairs[id_text(atts$id[pairs$line]) == id_text(ids)[pairs$point], ]
    max_matches <- 1
  }

  if (!is.null(aggregate_ids)) {
    pairs <- pairs[as.character(atts$aggregate_id[pairs$line]) ==
      as.character(aggregate_ids)[pairs$point], ]
  }

  first <- lines$first[pairs$line]
  count <- lines$count[pairs$line]

  proj <- project_point_to_line(
    pxy[pairs$point, , drop = FALSE],
    lines$xy[sequence(count, from = first), , drop = FALSE],
    c(0, cumsum(count)))

  offset <- if (is.na(meters)) proj$distance else proj$distance * meters
  rank <- if (is.na(meters)) offset else round(offset / index_tie_tol)

  key <- id_text(atts$id[pairs$line])
  boundary <- boundary_order(lines, pairs, proj$fraction, rank, key)

  o <- order(pairs$point, rank, boundary$key, boundary$after, key, method = "radix")

  pairs <- pairs[o, , drop = FALSE]
  offset <- offset[o]
  fraction <- proj$fraction[o]

  within <- sequence(rle(pairs$point)$lengths) <= max_matches

  pairs <- pairs[within, , drop = FALSE]
  offset <- offset[within]
  fraction <- fraction[within]

  zero <- is.nan(fraction)

  if (any(zero)) {
    warning("These flowlines have zero length, so a point indexed to them is ",
      "given id_measure 0: ", paste(unique(atts$id[pairs$line[zero]]), collapse = ", "),
      ". Remove or merge the zero-length flowlines before indexing to place ",
      "the points on the flowlines beside them.", call. = FALSE)
  }

  measure <- 100 - 100 * fraction
  measure[zero] <- 0

  out <- data.frame(point_id = as.integer(pairs$point))
  out$id <- atts$id[pairs$line]
  out$id_measure <- measure

  if (aggregate_id %in% names(atts)) out$aggregate_id <- atts$aggregate_id[pairs$line]

  if (aggregate_id_from_measure %in% names(atts)) {
    from <- atts$aggregate_id_from_measure[pairs$line]
    to <- atts$aggregate_id_to_measure[pairs$line]
    out$aggregate_id_measure <- round(from + (to - from) * (measure / 100), digits = 4)
  }

  out$offset <- offset
  rownames(out) <- NULL

  out
}

# tie_tol, 1 m: the D-10 tie tolerance for point-to-line distances.
index_tie_tol <- 1

# SPEC G-9 at an exact tie on a shared vertex: a pair whose projection is the
# last vertex of its flowline (fraction 1, id_measure 0) and is the first
# vertex (fraction 0, id_measure 100) of another candidate of the same point
# and rank sorts just after that lower flowline, the first in byte order where
# more than one starts there. Every other pair keeps its own key.
boundary_order <- function(lines, pairs, fraction, rank, key) {

  after <- integer(length(key))
  sort_key <- key

  inlet <- which(!is.na(fraction) & fraction == 0)
  outlet <- which(!is.na(fraction) & fraction == 1)

  if (length(inlet) == 0 || length(outlet) == 0) {
    return(list(key = sort_key, after = after))
  }

  first <- lines$first[pairs$line]
  last <- first + lines$count[pairs$line] - 1

  up <- data.frame(b = outlet, point = pairs$point[outlet], rank = rank[outlet],
    x = lines$xy[last[outlet], 1], y = lines$xy[last[outlet], 2])
  down <- data.frame(point = pairs$point[inlet], rank = rank[inlet],
    x = lines$xy[first[inlet], 1], y = lines$xy[first[inlet], 2],
    key = key[inlet])

  m <- merge(up, down, by = c("point", "rank", "x", "y"))

  if (nrow(m) == 0) return(list(key = sort_key, after = after))

  m <- m[order(m$b, m$key, method = "radix"), , drop = FALSE]
  m <- m[!duplicated(m$b), , drop = FALSE]

  sort_key[m$b] <- m$key
  after[m$b] <- 1L

  list(key = sort_key, after = after)
}

# Identifier as text for byte-order comparison (D-1, I-1): an integer or a
# whole double as its decimal string.
id_text <- function(x) {

  if (is.double(x)) return(format(x, scientific = FALSE, trim = TRUE))

  as.character(x)
}

crs_name <- function(x) {

  crs <- st_crs(x)

  if (is.na(crs)) return("no coordinate reference system")

  crs$input
}

# Each flowline's coordinates, x and y, in digitized order; the parts of a
# multipart flowline joined end to end in stored order, with a warning naming
# them (G-10). first is the 1-based row of each flowline's first vertex.
index_line_coords <- function(x) {

  g <- st_geometry(x)

  if (inherits(g, "sfc_GEOMETRY")) g <- st_cast(g, "MULTILINESTRING")

  xy <- st_coordinates(g)
  feature <- xy[, ncol(xy)]

  if ("L2" %in% colnames(xy)) {
    parts <- tapply(xy[, "L1"], feature, function(p) length(unique(p)))
    multi <- as.integer(names(parts)[parts > 1])

    if (length(multi)) {
      warning("These flowlines have more than one part, which are joined end ",
        "to end in their stored order to measure along them, so a measure on ",
        "them can be wrong where the parts are not in flow order: ",
        paste(unique(x$id[multi]), collapse = ", "), ". Cast the flowlines to ",
        "single-part lines, as sf::st_cast(x, \"LINESTRING\") does, or merge ",
        "their parts, then call again.", call. = FALSE)
    }
  }

  count <- tabulate(feature, nbins = nrow(x))

  list(xy = unname(xy[, c("X", "Y"), drop = FALSE]),
    feature = feature,
    count = count,
    first = cumsum(c(1, count))[seq_len(nrow(x))])
}

# Point-flowline pairs where a vertex of the flowline, densified to precision
# (in meters) when given, is within radius of the point (SPEC G-6, G-8). A
# geographic CRS densifies with sf::st_segmentize() in meters, as 1.3.0 did.
candidate_pairs <- function(x, lines, pxy, radius, precision, meters) {

  empty <- data.frame(point = integer(), line = integer())

  if (nrow(pxy) == 0) return(empty)

  vxy <- lines$xy
  vline <- lines$feature

  if (!is.null(precision) && !is.na(precision)) {
    if (is.na(meters)) {
      d <- st_coordinates(st_segmentize(st_geometry(x),
        dfMaxLength = as_units(precision, "m")))
      vxy <- unname(d[, c("X", "Y"), drop = FALSE])
      vline <- d[, ncol(d)]
    } else {
      d <- densify_vertices(vxy, vline, precision / meters)
      vxy <- d$xy
      vline <- d$line
    }
  }

  k <- min(nrow(vxy), 64L)

  repeat {
    nn <- nn2(vxy, pxy, k = k, searchtype = "radius", radius = radius * (1 + 1e-9))
    if (k == nrow(vxy) || !any(nn$nn.idx[, k] > 0)) break
    k <- min(nrow(vxy), k * 4L)
  }

  idx <- nn$nn.idx
  hit <- idx > 0

  if (!any(hit)) return(empty)

  point <- row(idx)[hit]
  v <- idx[hit]

  d <- sqrt((vxy[v, 1] - pxy[point, 1])^2 + (vxy[v, 2] - pxy[point, 2])^2)
  ok <- d <= radius

  pairs <- unique(data.frame(point = point[ok], line = vline[v][ok]))

  pairs[order(pairs$point, pairs$line), , drop = FALSE]
}

# Vertices added so no segment is longer than step: a segment of length L is
# split into ceiling(L / step) equal parts (SPEC G-8). Original vertices are
# kept; only the vertex-to-line map matters to the search.
densify_vertices <- function(xy, line, step) {

  n <- nrow(xy)

  if (n < 2) return(list(xy = xy, line = line))

  seg <- which(line[-n] == line[-1])

  dx <- xy[seg + 1, 1] - xy[seg, 1]
  dy <- xy[seg + 1, 2] - xy[seg, 2]
  parts <- pmax(1, ceiling(sqrt(dx^2 + dy^2) / step))

  add <- parts - 1
  s <- rep(seq_along(seg), add)
  j <- sequence(add)

  new <- cbind(xy[seg[s], 1] + dx[s] * j / parts[s],
    xy[seg[s], 2] + dy[s] * j / parts[s])

  list(xy = rbind(xy, new), line = c(line, line[seg[s]]))
}

# search_radius in CRS units (SPEC G-2, G-4): meters, default 200, a units
# value converted to meters. On a geographic CRS (meters NA), for this
# release, degrees with a default of 0.01, and a units value that is not an
# angle read as its number, as 1.3.0 read it.
index_search_radius <- function(search_radius, meters) {

  if (is.na(meters)) {
    if (is.null(search_radius)) return(0.01)

    if (inherits(search_radius, "units")) {
      search_radius <- tryCatch(set_units(search_radius, "degrees"),
        error = function(e) search_radius)
    }

    return(as.numeric(search_radius))
  }

  if (is.null(search_radius)) search_radius <- 200

  if (inherits(search_radius, "units")) search_radius <- set_units(search_radius, "m")

  as.numeric(search_radius) / meters
}

# Meters per CRS unit of the points (SPEC G-4, G-5). A geographic CRS warns
# (remedies.json key points_crs_geographic_degrees) and returns NA for this
# release. Neither input with a CRS reads the coordinates as meters, as 1.3.0
# did; one with and one without stops (index_crs_missing).
index_crs_meters <- function(x, points) {

  if (is.na(st_crs(points)) != is.na(st_crs(x))) {
    stop("The points or the flowlines have no coordinate reference system ",
      "with a unit of length, so search_radius, in meters, cannot be compared ",
      "with their coordinates. Set the coordinate reference system the ",
      "coordinates are in on both, as sf::st_set_crs(points, 5070) does, then ",
      "call again.", call. = FALSE)
  }

  if (is.na(st_crs(points))) return(1)

  if (isTRUE(st_is_longlat(points))) {
    warning("The points are in ", crs_name(points), ", a geographic coordinate ",
      "reference system in degrees, and search_radius is in meters. For this ",
      "release search_radius and offset are read in degrees, with a default ",
      "of 0.01 degree; a later release will stop. Project the points first, ",
      "as sf::st_transform(points, 5070) does for the conterminous United ",
      "States, then call again.", call. = FALSE)
    return(NA_real_)
  }

  meters <- tryCatch(
    as.numeric(set_units(st_crs(points, parameters = TRUE)$ud_unit, "m")),
    error = function(e) NULL)

  if (length(meters) != 1 || !is.finite(meters) || meters <= 0) return(1)

  meters
}

# Flowline geometry (SPEC G-10, G-13; remedies.json keys
# index_lines_geometry_required, index_lines_geometry_invalid).
check_index_lines <- function(x) {

  if (!inherits(x, "sf")) {
    hy_representation_error("index_points_to_lines() measures along each ",
      "flowline's geometry, and the table has no geometry column. Read the ",
      "flowlines with their geometry, as sf::read_sf() does, then call again.",
      call. = FALSE)
  }

  bad <- st_is_empty(x) |
    !as.character(st_geometry_type(x)) %in% c("LINESTRING", "MULTILINESTRING")

  if (any(bad)) {
    stop("These flowlines have no line geometry: ",
      paste(unique(x$id[bad]), collapse = ", "), ". index_points_to_lines() ",
      "measures along each flowline, so every feature must be a non-empty ",
      "LINESTRING or MULTILINESTRING. Remove the listed features, or give them ",
      "their line geometry, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# Point geometry (SPEC G-10, G-13; remedies.json key points_geometry_invalid),
# returned as sfc.
check_index_points <- function(points) {

  if (inherits(points, "sf")) points <- st_geometry(points)

  bad <- if (inherits(points, "sfc")) {
    st_is_empty(points) | as.character(st_geometry_type(points)) != "POINT"
  } else {
    rep(TRUE, max(1, NROW(points)))
  }

  if (any(bad)) {
    stop("These points are not points: ", paste(which(bad), collapse = ", "),
      ", by position in points. index_points_to_lines() indexes each POINT, so ",
      "points must be POINT geometry, none empty. Remove the listed features, ",
      "or give them point geometry, then call again.", call. = FALSE)
  }

  points
}

# search_radius, precision, max_matches (RULES B-1, B-2; remedies.json keys
# search_radius_invalid, precision_invalid, max_matches_invalid).
check_index_arguments <- function(search_radius, precision, max_matches) {

  one_number <- function(v) {
    length(v) == 1 && is.numeric(unclass(v)) && !is.na(v)
  }

  if (!is.null(search_radius) && !(one_number(search_radius) && as.numeric(search_radius) > 0)) {
    stop("search_radius must be one number greater than 0, in meters: ",
      "index_points_to_lines() looks for flowlines within search_radius of ",
      "each point. Pass search_radius = 200 or another distance in meters, ",
      "then call again.", call. = FALSE)
  }

  no_precision <- is.null(precision) ||
    (length(precision) == 1 && is.na(precision) && !is.nan(precision))

  if (!no_precision && !(one_number(precision) && precision > 0)) {
    stop("precision must be one number greater than 0, in meters, or missing ",
      "for no added vertices: index_points_to_lines() adds vertices no farther ",
      "apart than precision to the flowlines for the search. Pass precision = ",
      "10 or another spacing in meters, or leave it out, then call again.",
      call. = FALSE)
  }

  if (!(one_number(max_matches) && is.finite(max_matches) && max_matches >= 1 &&
    max_matches == round(max_matches))) {
    stop("max_matches must be one whole number of 1 or more: the most ",
      "flowlines index_points_to_lines() returns for each point. Pass ",
      "max_matches = 1 for the nearest flowline, then call again.", call. = FALSE)
  }

  invisible(NULL)
}

# ids and aggregate_ids (remedies.json keys aggregate_ids_with_ids,
# aggregate_id_required, aggregate_ids_length, aggregate_ids_missing,
# index_ids_length, index_ids_unknown).
check_index_ids <- function(x, points, ids, aggregate_ids) {

  n <- length(points)

  if (!is.null(aggregate_ids)) {
    if (!is.null(ids)) {
      stop("ids and aggregate_ids cannot both be given: ids names the one ",
        "flowline for each point and aggregate_ids the aggregate flowpath. Pass ",
        "one of them, then call again.", call. = FALSE)
    }

    if (!aggregate_id %in% names(x)) {
      stop("aggregate_ids was given but the network has no aggregate_id column, ",
        "such as a reachcode or mainstem identifier. Add the column, or register ",
        "its name as an alias of aggregate_id with hydroloom_names(), then call ",
        "again.", call. = FALSE)
    }

    if (length(aggregate_ids) != n) {
      stop("aggregate_ids must hold one aggregate_id per point, in point order: ",
        length(aggregate_ids), " values for ", n, " points. Pass one value for ",
        "each point, then call again.", call. = FALSE)
    }

    if (anyNA(aggregate_ids)) {
      stop("aggregate_ids holds missing values, at points ",
        paste(which(is.na(aggregate_ids)), collapse = ", "), ". Each point needs ",
        "the aggregate_id of the flowlines it can be indexed to. Give each point ",
        "a value, or index those points without aggregate_ids, then call again.",
        call. = FALSE)
    }
  }

  if (!is.null(ids)) {
    if (length(ids) != n) {
      stop("ids must hold one flowline id per point, in point order: ",
        length(ids), " ids for ", n, " points. Pass one id for each point, then ",
        "call again.", call. = FALSE)
    }

    unknown <- unique(ids[is.na(ids) | !id_text(ids) %in% id_text(x$id)])

    if (length(unknown)) {
      stop("These ids are not flowline ids in the network: ",
        paste(unknown, collapse = ", "), ". ids names the one flowline each ",
        "point is indexed to. Pass ids found in the network's id, then call ",
        "again.", call. = FALSE)
    }
  }

  invisible(NULL)
}

#' @title Index Points to Waterbodies
#' @description given an sf point geometry column, return waterbody id, and
#' id of dominant artificial path
#' @param waterbodies sf data.frame of type POLYGON or MULTIPOLYGON including
#' a "wbid" attribute.
#' @param points sfc of type POINT
#' @param flines sf data.frame (optional) of type LINESTRING or MULTILINESTRING including
#' id, wbid, and topo_sort attributes. If omitted, only waterbody indexes are returned.
#' @param search_radius units class with a numeric value indicating how far to
#' search for a waterbody boundary in units of provided projection. Set units with
#' \link[units]{set_units}.
#' @returns data.frame with columns `in_wb_COMID` (or `in_wbid`), `near_wb_COMID`
#' (or `near_wbid`), `near_wb_dist`, and `outlet_fline_COMID` (or `wb_outlet_id`).
#' Column names use COMID when input contains a COMID attribute, otherwise
#' hydroloom names (wbid) are used.
#' Distance is in units of provided projection.
#' @export
#' @examples
#' \donttest{
#' if (require(hydrogeofetch)) {
#'
#'   try(source(system.file("extdata/sample_data.R", package = "hydrogeofetch")))
#'
#'   if (exists("sample_data")) {
#'     waterbodies <- sf::st_transform(
#'       sf::read_sf(sample_data, "NHDWaterbody"), 5070)
#'
#'     points <- sf::st_transform(
#'       sf::st_sfc(sf::st_point(c(-89.356086, 43.079943)),
#'         crs = 4326), 5070)
#'
#'     index_points_to_waterbodies(waterbodies, points,
#'       search_radius = units::set_units(500, "m"))
#'   }
#' }
#' }
#'
index_points_to_waterbodies <- function(waterbodies, points, flines = NULL,
                                        search_radius = NULL) {

  rename_comid <- FALSE
  if ("COMID" %in% names(waterbodies)) {
    waterbodies <- rename(waterbodies, any_of(c(wbid = "COMID")))
    rename_comid <- TRUE
  }

  check_names(waterbodies, wbid, "index_points_to_waterbodies")

  points <- st_geometry(points)

  search_radius <- as.numeric(check_search_radius(search_radius, points))

  points <- st_sf(id = seq_along(points), geometry = points)

  waterbodies <- select(waterbodies, wbid)

  points <- match_crs(points, waterbodies, "st_transform points to match waterbodies")

  points <- suppressMessages(st_join(points, waterbodies))

  wb_atts <- mutate(st_drop_geometry(waterbodies), index = seq_len(nrow(waterbodies)))

  waterbodies <- make_singlepart(waterbodies, stop_on_real_multi = TRUE)

  if (nrow(waterbodies) != nrow(wb_atts)) stop("Multipart waterbody polygons not supported.")

  waterbodies <- st_coordinates(waterbodies)

  if (ncol(waterbodies) == 4) waterbodies[, 3] <- waterbodies[, 4]

  near_wb <- matcher_dt(waterbodies,
    st_coordinates(points), search_radius)
  near_wb <- left_join(near_wb, wb_atts, by = c("L1" = "index"))
  near_wb <- left_join(data.frame(point_id = seq_len(nrow(points))), near_wb, by = point_id)
  near_wb <- mutate(near_wb, nn.dists = ifelse(.data$nn.dists > search_radius,
    NA, .data$nn.dists))

  out <- st_drop_geometry(st_as_sf(bind_cols(select(near_wb, near_wbid = wbid,
    near_wb_dist = "nn.dists"),
  select(points, in_wbid = wbid))))

  if (!is.null(flines)) {

    flines <- hy(flines)

    check_names(flines, c(id, wbid, topo_sort), "index_points_to_waterbodies flowlines")

    out <- mutate(out, joiner = ifelse(!is.na(.data$in_wbid),
      .data$in_wbid, .data$near_wbid),
    id = seq_len(nrow(out)))

    flines <- st_drop_geometry(flines)

    out <- left_join(out, select(flines,
      wb_outlet_id = id,
      wbid, topo_sort),
    by = c("joiner" = wbid), relationship = "many-to-many")

    out <- ungroup(filter(group_by(out, .data$id),
      is.na(topo_sort) | topo_sort == min(topo_sort)))

    out <- select(out, -all_of(c(id, topo_sort, "joiner")))

  }

  if (rename_comid) {
    out <- rename(out, any_of(c(near_wb_COMID = "near_wbid",
      in_wb_COMID = "in_wbid",
      outlet_fline_COMID = "wb_outlet_id")))
  }

  out
}
