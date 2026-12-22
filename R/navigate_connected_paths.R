#' @title Navigate Connected Paths
#' @description Given a dendritic network and set of ids, finds paths or
#' lengths between all identified flowpath outlets. This algorithm finds
#' paths between outlets regardless of flow direction.
#' @inheritParams hy
#' @param outlets vector or list of length 2 of ids from data.frame
#' @param status logical print status and progress bars?
#' @details
#'
#' Required attributes: `id`, `toid`, `length_km`
#' 
#' If `outlets` is a vector, all combinations (\link{combn}) of the given `outlets` will be produced.
#' If `outlets` is a list, it must be of length 2 (froms, tos). 
#' Recycling is performed via \link{expand.grid} if child vector lengths do not match.
#' `outlets` may also be a 2-column dataframe.
#'
#' @returns data.frame containing the distance between pairs of network outlets
#' and a list column containing flowpath identifiers along path that connect outlets.
#' A pair of outlets that no path connects, on a network with more than one
#' terminal, has no row.
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))
#'
#' outlets <- c(5329303, 5329357, 5329317, 5329365, 5329435, 5329817)
#'
#' x <- add_toids(hy(x))
#'
#' navigate_connected_paths(x, outlets)
#'
navigate_connected_paths <- function(x, outlets, status = FALSE) {

  x <- hy(x)

  # a node table is converted with add_toids()
  # (algorithms/navigate_connected_paths.md Preconditions)
  if (inherits(x, "hy_node") && !toid %in% names(x))
    return(hy_node_to_topo(x, "navigate_connected_paths", outlets = outlets, status = status))

  # needs_topo (A-10)
  if (!toid %in% names(x))
    hy_representation_error("navigate_connected_paths", hy_guidance_topo, call. = FALSE)

  # connected_paths_length_required (A-10)
  if (!length_km %in% names(x)) {
    stop("navigate_connected_paths() adds up length_km, the length of each flowline in km, ",
      "along the path between two outlets, and the network has no length_km. Add the length ",
      "of each flowline in km from the source data (NHDPlus LENGTHKM, 3DHP lengthkm), then ",
      "call again.", call. = FALSE)
  }

  if (!status) {
    pbopts <- pboptions(type = "none")
    on.exit(pboptions(pbopts), add = TRUE)
  }

  pairs <- connected_paths_pairs(outlets)

  # outlet_not_in_network (A-10); identifiers compared as text (SPEC I-1)
  given <- pairs$given
  absent <- unique(given[is.na(given) | !id_text(given) %in% id_text(x$id)])
  if (length(absent)) {
    stop("These outlets are not ids in the network: ", paste(absent, collapse = ", "),
      ". Every outlet must be the id of a flowline in it; pass values of id as outlets.",
      call. = FALSE)
  }

  x <- st_drop_geometry(x)

  # connected_paths_not_dendritic (A-10)
  repeated <- unique(x$id[duplicated(x$id)])
  if (length(repeated)) {
    stop("These ids are on more than one row of the network: ",
      paste(repeated, collapse = ", "), ". navigate_connected_paths() follows ",
      "the one downstream flowline of each flowline, so the network must be ",
      "dendritic, one row per flowline. A flownetwork, the table ",
      "to_flownetwork() returns with one row per downstream connection, gives ",
      "a flowline a row for each downstream flowline at a divergence (where ",
      "flow splits), so that flowline has more than one path downstream. Pass ",
      "a network with one downstream flowline per flowline, as add_toids() ",
      "returns with return_dendritic = TRUE, then call again.", call. = FALSE)
  }

  # connected_paths_length_missing (A-10), whether or not a path reaches the
  # flowline (RULES B-1)
  no_length <- is.na(x$length_km)
  if (any(no_length)) {
    stop("length_km has no value on these flowlines: ", paste(x$id[no_length], collapse = ", "),
      ". navigate_connected_paths() adds up length_km along the path between two outlets, so ",
      "a path through a flowline with no length has no distance. Take each listed flowline's ",
      "length in km from the source data (NHDPlus LENGTHKM, 3DHP lengthkm), then call again.",
      call. = FALSE)
  }

  empty <- data.frame(id_1 = x$id[0], id_2 = x$id[0], network_distance_km = numeric(0))
  empty$path <- list()

  # network_cycle from make_index_ids (A-10), before the empty return, so a
  # cyclic network stops with no pair too (algorithms/navigate_connected_paths.md
  # Algorithm step 2)
  index <- make_index_ids(select(x, id, toid))

  if (length(pairs$from) == 0) return(empty)

  ids <- index$to_list$id
  to_pos <- as.integer(index$to[1, ])
  len <- x$length_km[match(ids, x$id)]

  from_pos <- match(id_text(pairs$from), id_text(ids))
  to_pos_pair <- match(id_text(pairs$to), id_text(ids))

  # the flowlines below each outlet, downstream order, the outlet excluded
  # (algorithms/navigate_connected_paths.md Algorithm step 3)
  below <- function(p) {
    out <- integer()
    nxt <- to_pos[p]
    while (nxt != 0) {
      out <- c(out, nxt)
      nxt <- to_pos[nxt]
    }
    out
  }

  if (status) message("Finding all downstream paths.")

  starts <- unique(c(from_pos, to_pos_pair))
  dn <- pblapply(starts, below)

  if (status) message("Finding all connected pairs.")

  # the path from the outlet of a to the outlet of b, walk order
  # (algorithms/navigate_connected_paths.md Algorithm step 4); NULL where the
  # two reach different terminals
  connect <- function(k) {
    a <- from_pos[k]
    b <- to_pos_pair[k]
    da <- dn[[match(a, starts)]]
    db <- dn[[match(b, starts)]]

    ta <- if (length(da)) da[length(da)] else a
    tb <- if (length(db)) db[length(db)] else b
    if (ta != tb) return(NULL)

    c(da[!da %in% db], rev(db[!db %in% da]))
  }

  paths <- pblapply(seq_along(from_pos), connect)

  keep <- !vapply(paths, is.null, logical(1))
  if (!any(keep)) return(empty)

  paths <- paths[keep]

  out <- data.frame(
    id_1 = ids[from_pos[keep]],
    id_2 = ids[to_pos_pair[keep]],
    network_distance_km = vapply(paths, function(p) sum(len[p]), numeric(1)))

  out$path <- lapply(paths, function(p) ids[p])

  out
}

# The pairs of outlets navigate_connected_paths() connects, a list of from,
# to, and every value given (algorithms/navigate_connected_paths.md Algorithm
# step 1): every combination of a vector's unique values; the elements of a
# list of two vectors of one length, or the rows of a two-column table; or
# every from with every to, the first varying fastest as expand.grid() gives
# them, where the two lengths differ.
connected_paths_pairs <- function(outlets) {

  if (is.data.frame(outlets)) {
    if (inherits(outlets, "sf")) outlets <- st_drop_geometry(outlets)
    if (ncol(outlets) != 2) stop_connected_paths_outlets_form()

    outlets <- as.list(outlets)
  }

  if (is.list(outlets)) {
    if (length(outlets) != 2 ||
        !all(vapply(outlets, function(o) is.atomic(o) && is.null(dim(o)), logical(1))))
      stop_connected_paths_outlets_form()

    a <- outlets[[1]]
    b <- outlets[[2]]

    if (length(a) == length(b)) return(list(from = a, to = b, given = c(a, b)))

    return(list(from = rep(a, times = length(b)), to = rep(b, each = length(a)),
      given = c(a, b)))
  }

  # is.atomic(NULL) is TRUE before R 4.4
  if (is.null(outlets) || !is.atomic(outlets) || !is.null(dim(outlets)))
    stop_connected_paths_outlets_form()

  u <- unique(outlets)
  if (length(u) < 2) return(list(from = u[0], to = u[0], given = u))

  cm <- utils::combn(length(u), 2)

  list(from = u[cm[1, ]], to = u[cm[2, ]], given = u)
}

# Text of remedies.json key connected_paths_outlets_form (A-10).
stop_connected_paths_outlets_form <- function() {

  stop("outlets is not one of the forms navigate_connected_paths() reads: a vector of ids, ",
    "every pair of which is connected; a list of two vectors of ids, from and to, paired ",
    "element by element, or every from with every to where their lengths differ; or a ",
    "table of two columns of ids, one pair per row. Pass outlets in one of these forms, then ",
    "call again.", call. = FALSE)
}

#' @title Get Partial Flowpath Length
#' @param hydro_location list containing a hydrologic locations with names
#' aggregate_id (reachcode) and aggregate_id_measure (reachcode measure).
#' @param network data.frame. A table of flowlines or catchments; columns hydroloom knows by another name, from NHDPlusV2,
#' NHDPlusHR, 3DHP, or elsewhere (such as NHDPlus `COMID`, `ToCOMID`), are
#' renamed to hydroloom names first. In R, \link{hydroloom_names} gives the
#' source names hydroloom knows.
#' @param flowpath data.frame containing one flowpath that corresponds to the
#' `hydro_location`. Not required if `network` is provided. `network` is not required if
#' `flowpath` is provided.
#' @description Finds the upstream and downstream lengths along a given
#' flowline. Internally, the function
#' rescales the aggregate_id_measure to a id_measure and applies that
#' rescaled measure to the length of the flowline.
#'
#' @returns list containing `up` and `dn` elements with numeric length in
#' km.
#' @export
#' @examples
#'
#' x <- sf::read_sf(system.file("extdata", "walker.gpkg", package = "hydroloom"))
#'
#' hydro_location <- list(comid = 5329339,
#'   reachcode = "18050005000078",
#'   reach_meas = 30)
#'
#' (pl <- get_partial_length(hydro_location, x))
#'
get_partial_length <- function(hydro_location, network = NULL, flowpath = NULL) {

  hydro_location <- align_names(as.data.frame(hydro_location))

  # partial_length_location_columns_missing (A-10)
  missing <- setdiff(c(aggregate_id, aggregate_id_measure), names(hydro_location))
  if (length(missing)) {
    stop("hydro_location must carry aggregate_id and aggregate_id_measure ",
      "(NHDPlus REACHCODE, and REACHCODE_measure as index_points_to_lines() ",
      "returns it), the aggregate feature (the reach or mainstem a location ",
      "is on) and the position along it, and it lacks ",
      paste(missing, collapse = ", "), ". Pass locations that carry both, as ",
      "index_points_to_lines() returns on flowlines that carry aggregate ",
      "measures, then call again.", call. = FALSE)
  }

  # a location's id, where it carries one, names its flowline
  # (algorithms/get_partial_length.md Algorithm step 3)
  by_id <- id %in% names(hydro_location)

  # flowpath, when given, is the table searched; network is not read
  # (algorithms/get_partial_length.md Preconditions)
  if (!is.null(flowpath)) {
    flowlines <- flowpath
    arg <- "flowpath"
  } else if (!is.null(network)) {
    flowlines <- network
    arg <- "network"
  } else {
    # partial_length_network_required (A-10)
    stop("get_partial_length() finds the flowline that holds each location in network, or ",
      "in flowpath when it is given, and neither was passed. Pass the flowlines as ",
      "network, then call again.", call. = FALSE)
  }

  flowlines <- align_names(flowlines)
  if (inherits(flowlines, "sf")) flowlines <- st_drop_geometry(flowlines)

  # partial_length_flowlines_columns_missing (A-10)
  missing <- setdiff(c(aggregate_id, aggregate_id_from_measure, aggregate_id_to_measure,
    length_km, if (by_id) id), names(flowlines))
  if (length(missing)) {
    stop(arg, " must carry aggregate_id, aggregate_id_from_measure, ",
      "aggregate_id_to_measure, and length_km, and id when hydro_location carries id, and ",
      "it lacks ", paste(missing, collapse = ", "), ". Pass flowlines that carry these ",
      "columns, as NHDPlus REACHCODE, FromMeas, ToMeas, LENGTHKM, and COMID, then call ",
      "again.", call. = FALSE)
  }

  n <- nrow(hydro_location)

  # aggregate_id compared as text (SPEC I-1)
  loc <- as.character(hydro_location$aggregate_id)
  am <- as.numeric(hydro_location$aggregate_id_measure)

  fl <- as.character(flowlines$aggregate_id)
  from <- as.numeric(flowlines$aggregate_id_from_measure)
  to <- as.numeric(flowlines$aggregate_id_to_measure)
  len <- as.numeric(flowlines$length_km)

  present <- which(!is.na(loc) & !is.na(am))
  named <- unique(loc[present])

  # rows found by the flowline their id names; the others by position
  lid <- if (by_id) as.character(hydro_location$id) else rep(NA_character_, n)
  fid <- if (by_id) as.character(flowlines$id) else rep(NA_character_, nrow(flowlines))
  with_id <- present[!is.na(lid[present])]

  # partial_length_id_unknown (A-10)
  unknown <- unique(lid[with_id][!lid[with_id] %in% fid])
  if (length(unknown)) {
    stop("These ids of hydro_location are not flowline ids in ", arg, ": ",
      paste(unknown, collapse = ", "), ". A location's id names the flowline it was ",
      "indexed on. Pass the flowlines the locations were indexed on, then call again.",
      call. = FALSE)
  }

  # partial_length_id_repeated (A-10): rows of one id are one flowline only
  # where they agree (B-1)
  key <- sprintf("%s %.17g %.17g %.17g", fl, from, to, len)
  ids <- unique(lid[with_id])
  repeated <- ids[vapply(ids, function(i) length(unique(key[fid %in% i])) > 1, logical(1))]
  if (length(repeated)) {
    stop("These ids of hydro_location are on more than one row of ", arg, ", and the ",
      "rows differ in aggregate_id, a measure, or length_km: ",
      paste(repeated, collapse = ", "), ". A location is measured on the one flowline its ",
      "id names. Pass flowlines with one row per id, or rows of one id that agree, then ",
      "call again.", call. = FALSE)
  }

  rows <- rep(NA_integer_, n)
  rows[with_id] <- match(lid[with_id], fid)

  # partial_length_measures_invalid (A-10): a candidate whose measures are
  # missing or reversed could be the flowline that holds a position (B-1);
  # a flowline an id names with no extent has no range to measure on
  bad <- !is.na(fl) & fl %in% named & (is.na(from) | is.na(to) | from > to)
  r <- rows[with_id]
  flat <- with_id[!is.na(fl[r]) & fl[r] == loc[with_id] & !is.na(from[r]) & !is.na(to[r]) &
    from[r] == to[r]]
  if (any(bad) || length(flat)) {
    bad_named <- named[named %in% fl[bad] | named %in% loc[flat]]
    stop("These aggregate_id values in ", arg, " have a flowline whose ",
      "measures cannot place a location: ", paste(bad_named, collapse = ", "),
      ". Such a flowline has a missing aggregate_id_from_measure or ",
      "aggregate_id_to_measure, or a from-measure greater than its ",
      "to-measure, or is the flowline a location's id names and has the two ",
      "equal. The flowline that holds a location is chosen by these measures ",
      "and its length split by them. Correct the measures of those flowlines, ",
      "then call again.", call. = FALSE)
  }

  not_found <- integer()
  ambiguous <- integer()

  # a row with an id: its flowline, when it has the row's aggregate_id and
  # the position lies less than 0.1 outside its range, rescale_measures'
  # tolerance (algorithms/rescale_measures.md)
  for (i in with_id) {
    j <- rows[i]
    if (is.na(fl[j]) || fl[j] != loc[i] || from[j] - am[i] >= 0.1 || am[i] - to[j] >= 0.1) {
      not_found <- c(not_found, i)
      rows[i] <- NA_integer_
    }
  }

  for (i in setdiff(present, with_id)) {
    held <- partial_length_held(loc[i], am[i], fl, from, to, len)

    if (length(held) == 0) {
      not_found <- c(not_found, i)
    } else if (is.na(held[1])) {
      ambiguous <- c(ambiguous, i)
    } else {
      rows[i] <- held
    }
  }

  not_found <- sort(not_found)

  # partial_length_location_not_found (A-10)
  if (length(not_found)) {
    stop("These rows of hydro_location have a position that no flowline of ",
      arg, " holds: ", paste(not_found, collapse = ", "), ", by position ",
      "counting from 1. A location with an id is on that flowline when the ",
      "flowline has the location's aggregate_id and its range, from ",
      "aggregate_id_from_measure to aggregate_id_to_measure, includes the ",
      "aggregate_id_measure within 0.1. A location without an id is on a ",
      "flowline of its aggregate_id whose range includes it. Pass the ",
      "flowlines the locations were indexed on, then call again.", call. = FALSE)
  }

  # partial_length_location_ambiguous (A-10)
  if (length(ambiguous)) {
    stop("These rows of hydro_location have a position that more than one flowline of ",
      arg, " holds, and the flowlines do not meet at it end to end: ",
      paste(ambiguous, collapse = ", "), ", by position counting from 1. The flowlines ",
      "of one aggregate_id cover separate stretches of it, so two share a position only ",
      "at the end where one meets the next. Correct the measures or length_km of the ",
      "overlapping flowlines, then call again.", call. = FALSE)
  }

  # the position on each flowline's own 0 to 100 scale
  # (algorithms/rescale_measures.md); nothing is raised, since each measure
  # lies in a range of positive extent, or less than 0.1 outside it
  f <- rescale_measures(am, from[rows], to[rows]) / 100

  list(dn = len[rows] * f,
    up = len[rows] * (1 - f))
}

# The flowline that holds position m of aggregate feature a
# (algorithms/get_partial_length.md Algorithm step 3): the flowlines of a with
# from < to and from <= m <= to, rows that agree on from, to, and length_km
# counted once. One holds it, or two meeting end to end at m, and then the
# lower, whose to is m (SPEC G-9). Returns the row, integer() when none holds
# it, and NA when the holders cannot be chosen between.
partial_length_held <- function(a, m, fl, from, to, len) {

  held <- which(fl == a & from < to & from <= m & m <= to)

  key <- sprintf("%.17g %.17g %.17g", from[held], to[held], len[held])
  held <- held[!duplicated(key)]

  if (length(held) < 2) return(held)

  if (length(held) == 2) {
    lower <- held[to[held] == m]
    upper <- held[from[held] == m]

    if (length(lower) == 1 && length(upper) == 1 && lower != upper) return(lower)
  }

  NA_integer_
}
