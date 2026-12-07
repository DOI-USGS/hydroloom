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
#' For a network with one terminal outlet, the data.frame will have `nrow(x)^2` rows.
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

  if (!status) {
    pbopts <- pboptions(type = "none")
    on.exit(pboptions(pbopts), add = TRUE)
  }

  outlet_ids <- if (is.list(outlets)) {
    stopifnot(length(outlets) == 2)
    unique(unlist(outlets))
  } else {
    stopifnot(is.vector(outlets))
    unique(outlets)
  }

  if (!all(outlet_ids %in% x$id))
    stop("All outlets must be in x.")

  x <- st_drop_geometry(x)

  if (any(duplicated(x$id)))
    stop("x contains duplicate ids. Please remove duplicates before proceeding.")

  index <- make_index_ids(distinct(select(x, id, toid)))

  if (dim(index$to)[1] != 1) stop("network must be dendritic")

  get_dwn <- function(indid, toindid) {
    next_dn <- toindid[indid]
    out <- list(indid)
    i <- 2
    while (next_dn != 0) {
      indid <- next_dn
      next_dn <- toindid[indid]
      out[[i]] <- indid
      i <- i + 1
    }
    unlist(out)
  }

  id_match <- match(outlet_ids, index$to_list$id)
  
  if (status)
    message("Finding all downstream paths.")

  # we could in theory be storing these as we go and looking up
  # subsequences but that gets pretty complicated
  all_dn <- pblapply(id_match, function(indid, toindid) {
    out <- get_dwn(indid, toindid)
    if ((lo <- length(out)) > 1) {
      out[2:lo] # don't want to include the starting flowpath
    } else {
      out[1]
    }
  }, toindid = index$to)

  if (status)
    message("Finding all connected pairs.")    

  get_path <- function(p, all_dn) {
    x <- all_dn[[p[1]]]
    y <- all_dn[[p[2]]]
    x_len <- length(x)
    y_len <- length(y)

    if (x_len == 1) # if one end is a terminal
      return(y)
    
    if (y_len == 1)
      return(x)
    
    if (x[x_len] == y[y_len]) {
      return(c(x[match(x, y, nomatch = 0) == 0], y[match(y, x, nomatch = 0) == 0]))
    }
    
    numeric(0)
  }

  # outlet_ids and id_match are interchangeable in combn
  # but for outlet list we need to get to an index
  pairs <- if(is.list(outlets)) {
    if (is.data.frame(outlets) || diff(lengths(outlets)) == 0) {
      # if the lengths are equal no recycling should be applied
      sapply(outlets, \(x) match(x, outlet_ids))
    } else {
      expand.grid(lapply(outlets, \(x) match(x, outlet_ids)))
    }
  } else {
    t(combn(length(id_match), 2))
  }

  length_km <- x$length_km

  paths <- pbapply(pairs, 1, \(p) {
    path <- get_path(p, all_dn)
    if (length(path) != 0) {
      list(
        id_1 = p[1],
        id_2 = p[2],
        network_distance_km = sum(length_km[path]),
        path = list(path)
      )  
    }
  }, simplify = FALSE)

  df <- rbindlist(paths)

  df$id_1 <- outlet_ids[match(df$id_1, seq_along(id_match))]
  df$id_2 <- outlet_ids[match(df$id_2, seq_along(id_match))]

  as.data.frame(df)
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
    stop("hydro_location must carry aggregate_id and aggregate_id_measure (NHDPlus ",
      "REACHCODE and REACHCODE_measure), the aggregate feature and the position along it, ",
      "and it lacks ", paste(missing, collapse = ", "), ". Pass locations that carry both, ",
      "as index_points_to_lines() returns on flowlines that carry aggregate measures, then ",
      "call again.", call. = FALSE)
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
    stop("The flowlines of these aggregate_id values in ", arg, " include one with a ",
      "missing aggregate_id_from_measure or aggregate_id_to_measure, or a from-measure ",
      "greater than its to-measure, or one a location's id names whose from-measure ",
      "equals its to-measure: ", paste(bad_named, collapse = ", "), ". The flowline that ",
      "holds a location is chosen by these measures and its length split by them. ",
      "Correct the measures of those flowlines, then call again.", call. = FALSE)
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
    stop("These rows of hydro_location have a position that no flowline of ", arg,
      " holds: ", paste(not_found, collapse = ", "), ", by position counting from 1. A ",
      "location with an id is on that flowline when the flowline has the location's ",
      "aggregate_id and its aggregate_id_from_measure to aggregate_id_to_measure range ",
      "includes the aggregate_id_measure, within 0.1; a location without one is on a ",
      "flowline of its aggregate_id whose range includes it. Pass the flowlines the ",
      "locations were indexed on, then call again.", call. = FALSE)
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
