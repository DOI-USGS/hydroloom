utils::globalVariables(c(".pair", "segment_order"))

##### get_subpath.R -- subpaths of an aggregate flowpath #####
# The subpath between two positions on one aggregate flowpath of x, as an
# ordered list of pieces, each a flowline id with a from and to measure. Reads
# the chain order of the aggregate flowpath axis and each flowline's
# length_km; reads geometry only to cut pieces when x is sf and lwgeom is
# installed. See algorithms/get_subpath.md and the mainstem referencing
# article for the design.

#' Get the subpath between two positions
#'
#' @description Returns the subpath between two positions on one aggregate
#' flowpath. An aggregate flowpath is the run of flowlines that share an
#' `aggregate_id` and link end to end, such as an identified mainstem. A
#' subpath is the part of it between two positions, each given as a flowline
#' `id` and `id_measure`. The result lists the flowlines of the subpath from
#' the `from` position to the `to` position, with the two end flowlines cut at
#' the positions' measures. This is how to pull a stretch of river, such as
#' the river between a gage and a confluence, out of any network that carries
#' `aggregate_id`.
#'
#' Both positions must be on the same aggregate flowpath. A stretch that
#' crosses a confluence of two mainstems takes two calls, one for each
#' mainstem, split at the confluence.
#'
#' Support for cross-aggregate_id paths may be included in a future release.
#'
#' @details
#' `from` and `to` can be given in either order. The pieces are listed in
#' walk order from the `from` position to the `to` position, and
#' `id_from_measure` is always the downstream end of a piece. If a `from`
#' position is upstream of its `to`, `reversed` is `TRUE` on every row for
#' that pair. A position at the downstream end of a flowline is the same point
#' as the upstream end of the flowline below it.
#'
#' `snap_m` keeps small offsets from cutting slivers. An end within `snap_m`
#' meters of an end of its flowline, measured along `length_km`, moves to that
#' end before cutting, so a node a few meters inside a flowline does not leave
#' a sliver, and two source flowlines that share a node share one cut.
#' Zero-length pieces are dropped. If both ends land on one point after
#' snapping, the result for that `line_id` is a single row with an `NA` `id`
#' and zero `length_km`. A pair with a missing `id` or `id_measure` gives a
#' single row with an `NA` `id` and `NA` `length_km`.
#'
#' When `x` is `sf` and \pkg{lwgeom} is installed, each piece's geometry is cut
#' with `lwgeom::st_linesubstring()` and attached.
#'
#' @param from data.frame. One end of each subpath, with `id` and
#' `id_measure`; the subpath is walked from this end to `to`, either of which
#' may be upstream. An optional `line_id` column labels
#' the output; without it the row number is used.
#' @param to data.frame. The other end, row-aligned with `from`.
#' @param x `hy_topo` or `hy_node`, or a data.frame coercible with [hy()].
#' Carries `aggregate_id` and `length_km`. A `topo_sort` column keeps building
#' the aggregate flowpath axis cheap; without it a full topological sort is
#' run.
#' @param snap_m numeric. An end within this many meters of an end of its
#' flowline snaps to it. Default 0.
#' @returns data.frame with `line_id`, `segment_order` (1 at the `from` end),
#' `id`, `id_from_measure`, `id_to_measure`, `length_km` and `reversed`,
#' one or more rows per subpath, plus piece geometry when `x` is `sf` and
#' \pkg{lwgeom} is installed.
#' @inheritSection index_points_to_lines Measures
#' @name get_subpath
#' @export
#' @examples
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' csv <- utils::read.csv(
#'   system.file("extdata/new_hope_mainstems.csv", package = "hydroloom"))
#'
#' g$mainstemid <- csv$mainstem_uri[match(g$COMID, csv$comid)]
#' g$REACHCODE <- NULL
#'
#' g <- sf::st_cast(g, "LINESTRING", warn = FALSE)
#'
#' net <- add_toids(hy(g))
#'
#' # flowlines of one mainstem, bottom and top by topo_sort
#' nh <- "https://geoconnex.us/ref/mainstems/2408056"
#' on_nh <- net[!is.na(net$aggregate_id) & net$aggregate_id == nh, ]
#'
#' from <- data.frame(id = on_nh$id[which.min(on_nh$topo_sort)], id_measure = 0)
#' to <- data.frame(id = on_nh$id[which.max(on_nh$topo_sort)], id_measure = 100)
#'
#' get_subpath(from, to, net)
get_subpath <- function(from, to, x, snap_m = 0) {
  UseMethod("get_subpath", x)
}

#' @name get_subpath
#' @export
get_subpath.data.frame <- function(from, to, x, snap_m = 0) {
  get_subpath(from, to, hy(x), snap_m)
}

#' @name get_subpath
#' @export
get_subpath.hy <- function(from, to, x, snap_m = 0) {
  hy_classify_and_redispatch(x, "get_subpath", "hy_topo or hy_node",
    hy_guidance_topo, from = from, to = to, snap_m = snap_m)
}

#' @name get_subpath
#' @export
get_subpath.hy_topo <- function(from, to, x, snap_m = 0) {
  get_subpath_impl(from, to, x, aggregate_flowpath_axis(x, "get_subpath"), snap_m)
}

#' @name get_subpath
#' @export
get_subpath.hy_flownetwork <- function(from, to, x, snap_m = 0) {

  hy_representation_error("get_subpath() needs one downstream ",
    "flowline per flowline, and this network gives these flowlines more than one ",
    "toid, one per path below a divergence (a place where a river splits): ",
    paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
    ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
    "call again.", call. = FALSE)
}

#' @name get_subpath
#' @export
get_subpath.hy_node <- function(from, to, x, snap_m = 0) {
  get_subpath_impl(from, to, x, aggregate_flowpath_axis(x, "get_subpath"), snap_m)
}

#' Shared body for get_subpath
#' @description Vectorized over all subpaths (algorithms/get_subpath.md). Each
#' end is read as a flowline of the aggregate flowpath axis and a measure on
#' it, snapped to an end of its flowline within snap_m, then moved down off a
#' flowline's downstream end (SPEC G-9). The pieces are the flowlines between
#' the two ends in chain order, the end pieces cut at the ends' measures, so
#' no piece's measures come from km arithmetic. Geometry is cut with lwgeom
#' when x is sf.
#' @noRd
get_subpath_impl <- function(from, to, x, axis, snap_m) {

  # snap_m is one number of meters (SPEC G-2; remedies.json key
  # subpath_snap_invalid)
  if (!is.numeric(snap_m) || length(snap_m) != 1 || is.na(snap_m))
    stop("snap_m must be one number, the meters within which an end of a subpath ",
      "moves to an end of its flowline, and it is missing, not a number, or more ",
      "than one value. Pass snap_m as one number of meters, 0 for no snapping, ",
      "then call again.", call. = FALSE)

  snap_km <- as.numeric(snap_m) / 1000

  # an infinite or negative length gives no length to a piece and no order of
  # positions along the flowline (RULES B-1; remedies.json key
  # aggregate_flowpath_length_invalid). A flowline with no aggregate_id is not
  # on the axis and is not read.
  bad_length <- is.infinite(axis$length_km) | axis$length_km < 0
  if (any(bad_length)) {
    bad_id <- x$id[as.character(x$id) %in% as.character(axis$id[bad_length])]
    stop("length_km is infinite or negative on these flowlines: ",
      paste(bad_id, collapse = ", "), ". get_subpath() reads length_km as the ",
      "length in km of each flowline along its aggregate flowpath, so a length that ",
      "is not a finite number of km at or above 0 gives no length to the pieces cut ",
      "from it. Take each listed flowline's length in km from the source data ",
      "(NHDPlus LENGTHKM, 3DHP lengthkm), then call again.", call. = FALSE)
  }

  from_in <- subpath_table(from, "from")
  to_in <- subpath_table(to, "to")

  if (nrow(from_in) != nrow(to_in))
    stop("from has ", nrow(from_in), " rows and to has ", nrow(to_in), ". Row i ",
      "of from and row i of to are the two ends of one subpath, so the two tables ",
      "must have the same number of rows. Pass one row of each for every subpath, ",
      "then call again.", call. = FALSE)

  n <- nrow(from_in)

  line_id <- if ("line_id" %in% names(from_in)) from_in$line_id else seq_len(n)

  # each flowline's place on the axis: its row, its aggregate flowpath, and its
  # chain position from 1 at the bottom (the axis is ordered bottom first
  # within each aggregate_id)
  axis_agg <- as.character(axis$aggregate_id)
  chain <- stats::ave(seq_len(nrow(axis)), axis_agg, FUN = seq_along)

  pf <- subpath_position(from_in, "from", x, axis, chain, snap_km)
  pt <- subpath_position(to_in, "to", x, axis, chain, snap_km)

  present <- !is.na(pf$k) & !is.na(pt$k)

  differ <- which(present & axis_agg[pf$k] != axis_agg[pt$k])
  if (length(differ))
    stop("The two ends of these subpaths are on different aggregate flowpaths: ",
      paste(differ, collapse = ", "), ", by row of from and to counting from 1. A ",
      "subpath runs along one aggregate flowpath, so a stretch that crosses a ",
      "confluence is two calls, one for each aggregate flowpath. Split the listed ",
      "subpaths at the confluence, then call again.", call. = FALSE)

  # positions compared by chain position, then measure; rows of one aggregate
  # flowpath are contiguous on the axis, so the axis row orders them too
  above <- present & (pf$k > pt$k | (pf$k == pt$k & pf$m > pt$m))
  same <- present & pf$k == pt$k & pf$m == pt$m

  lo_k <- ifelse(above, pt$k, pf$k)
  lo_m <- ifelse(above, pt$m, pf$m)
  hi_k <- ifelse(above, pf$k, pt$k)
  hi_m <- ifelse(above, pf$m, pt$m)

  span <- which(present & !same)

  pieces <- subpath_pieces(span, lo_k, lo_m, hi_k, hi_m, above, axis)

  # a pair whose ends are one point: one row with no flowline and zero length;
  # a pair with a missing end: one row with missing values (RULES B-1)
  one <- c(which(same), which(!present))
  none <- rep(NA_real_, length(one))
  empty <- data.frame(.pair = one, segment_order = rep(1L, length(one)),
    k = rep(NA_integer_, length(one)), id_from_measure = none, id_to_measure = none,
    length_km = as.numeric(ifelse(present[one], 0, NA_real_)),
    reversed = as.logical(ifelse(present[one], FALSE, NA)))

  out <- rbind(pieces, empty)
  out <- out[order(out$.pair, out$segment_order), ]

  result <- tibble(
    line_id = line_id[out$.pair],
    segment_order = as.integer(out$segment_order),
    id = axis$id[out$k],
    id_from_measure = out$id_from_measure,
    id_to_measure = out$id_to_measure,
    length_km = out$length_km,
    reversed = out$reversed)

  if (inherits(x, "sf") && requireNamespace("lwgeom", quietly = TRUE))
    result <- attach_piece_geometry(result, x)

  result
}

#' Read from or to for get_subpath
#' @description Names aligned (RULES B-4), geometry dropped, and the columns
#' read checked (remedies.json key subpath_columns_missing).
#' @noRd
subpath_table <- function(tbl, argument) {

  if (inherits(tbl, "sf")) tbl <- sf::st_drop_geometry(tbl)

  tbl <- align_names(as.data.frame(tbl))

  missing <- setdiff(c(id, id_measure), names(tbl))
  if (length(missing))
    stop(argument, " lacks ", paste(missing, collapse = ", "), ", which ",
      "get_subpath() reads. from and to each carry id and id_measure, a position on ",
      "a flowline, as index_points_to_lines() returns. Pass tables with these ",
      "columns, then call again.", call. = FALSE)

  tbl
}

#' One end of each subpath on the axis
#' @description The axis row k and measure m of each position: the id matched
#' to x as text (SPEC I-1), the measure read within 0.1 of 0 to 100 as the
#' nearer end, snapped to an end of its flowline within snap_km along
#' length_km (the nearer end; at equal distance the downstream end), then a
#' position on a zero-length flowline read at its downstream end and a
#' position at the downstream end of any flowline but the bottom one moved to
#' the upstream end of the flowline below (SPEC G-9). Missing id or measure:
#' NA k and m.
#' @noRd
subpath_position <- function(tbl, argument, x, axis, chain, snap_km) {

  ids <- tbl[[id]]
  m <- tbl[[id_measure]]

  key <- as.character(ids)

  unknown <- !is.na(ids) & !key %in% as.character(x$id)
  if (any(unknown))
    stop("These ids of ", argument, " are not flowline ids in x: ",
      paste(unique(ids[unknown]), collapse = ", "), ". Each end of a subpath is a ",
      "position on a flowline of x. Pass the network the positions were made on as ",
      "x, then call again.", call. = FALSE)

  k <- match(key, as.character(axis$id), incomparables = NA)

  off <- !is.na(ids) & is.na(k)
  if (any(off))
    stop("These ids of ", argument, " are flowlines of x with no aggregate_id: ",
      paste(unique(ids[off]), collapse = ", "), ". A subpath runs along one ",
      "aggregate flowpath, so each end must be on a flowline that has one. Pass ",
      "positions on flowlines with an aggregate_id, or set the aggregate_id of the ",
      "listed flowlines, then call again.", call. = FALSE)

  # within 0.1 of 0 to 100 reads as the nearer end, as add_hydro_location_distance
  # reads id_measure (RULES B-4; remedies.json key
  # hydro_location_distance_measure_outside)
  outside <- !is.na(m) & (0 - m >= 0.1 | m - 100 >= 0.1)
  if (any(outside))
    stop("id_measure is 0.1 or more outside 0 to 100 on these rows of ", argument,
      ": ", paste(which(outside), collapse = ", "), ". id_measure is a percent ",
      "along the flowline, 0 at its downstream end and 100 at its upstream end, ",
      "so these positions are not on their flowlines; a value less than 0.1 ",
      "outside is read as the nearer end. Correct the id_measure of the listed ",
      "rows, then call again.", call. = FALSE)

  m <- pmin(pmax(m, 0), 100)

  k[is.na(m)] <- NA
  m[is.na(k)] <- NA

  len <- axis$length_km[k]

  if (snap_km > 0) {
    d_down <- len * m / 100
    d_up <- len * (100 - m) / 100

    to_down <- !is.na(m) & d_down <= snap_km & d_down <= d_up
    to_up <- !is.na(m) & !to_down & d_up <= snap_km

    m[to_down] <- 0
    m[to_up] <- 100
  }

  # a zero-length flowline is one point, its downstream end; a downstream end
  # is the upstream end of the flowline below (SPEC G-9), repeated down a run
  # of zero-length flowlines
  repeat {
    m[!is.na(k) & axis$length_km[k] == 0] <- 0

    down <- !is.na(k) & chain[k] > 1 & m == 0
    if (!any(down)) break

    k[down] <- k[down] - 1L
    m[down] <- 100
  }

  list(k = k, m = m)
}

#' Pieces of each subpath with two distinct ends
#' @description For subpath j, the axis rows lo_k[j] to hi_k[j], the end
#' pieces cut at the ends' measures and the others whole (0 to 100), pieces
#' of no length dropped, listed in walk order from the from end and numbered
#' from 1.
#' @noRd
subpath_pieces <- function(span, lo_k, lo_m, hi_k, hi_m, above, axis) {

  count <- hi_k[span] - lo_k[span] + 1L

  pair <- rep(span, count)
  k <- sequence(count, from = lo_k[span])

  a <- as.numeric(ifelse(k == lo_k[pair], lo_m[pair], 0))
  b <- as.numeric(ifelse(k == hi_k[pair], hi_m[pair], 100))

  len <- axis$length_km[k]

  keep <- b > a & len > 0

  out <- data.frame(.pair = pair, k = k, id_from_measure = a, id_to_measure = b,
    length_km = len * (b - a) / 100, reversed = above[pair])[keep, ]

  # walk order from the from end: up the chain, or down it where from is the
  # upper end
  walk <- ifelse(out$reversed, -out$k, out$k)
  out <- out[order(out$.pair, walk), ]

  out$segment_order <- stats::ave(out$k, out$.pair, FUN = seq_along)

  out[, c(".pair", "segment_order", "k", "id_from_measure", "id_to_measure",
    "length_km", "reversed")]
}

#' Attach piece geometry cut with lwgeom
#' @description For each piece, lwgeom::st_linesubstring() on its flowline
#' between 1 - id_to_measure/100 and 1 - id_from_measure/100, fractions of the
#' line's planar length in its coordinate units. st_linesubstring() measures
#' fractions from the first vertex, which is the flowline's inlet (id_measure
#' 100), so the measures are flipped; the piece keeps the flowline's
#' upstream-to-downstream vertex order. A multipart flowline is read as its
#' parts joined end to end in stored order, with a warning (SPEC G-10;
#' remedies.json key lines_multipart_combined); a flowline with no line
#' geometry stops (key subpath_geometry_invalid). Rows with no flowline get
#' empty geometry. st_linesubstring() takes a single from/to applied to all of
#' x, so the cut is made one piece at a time.
#' @noRd
attach_piece_geometry <- function(result, x) {

  geom <- sf::st_zm(sf::st_geometry(x))
  m <- match(as.character(result$id), as.character(x$id))

  have <- !is.na(m)

  used <- sort(unique(m[have]))

  bad <- used[sf::st_is_empty(geom[used]) |
    !as.character(sf::st_geometry_type(geom[used])) %in% c("LINESTRING", "MULTILINESTRING")]

  if (length(bad))
    stop("These flowlines of x have no line geometry: ",
      paste(x$id[bad], collapse = ", "), ". get_subpath() cuts the geometry of each ",
      "piece from its flowline, so every flowline a piece is on must be a non-empty ",
      "LINESTRING or MULTILINESTRING. Give the listed flowlines their line ",
      "geometry, or drop the geometry of x, then call again.", call. = FALSE)

  multi <- used[vapply(geom[used], function(g)
    inherits(g, "MULTILINESTRING") && length(g) > 1, logical(1))]

  if (length(multi))
    warning("These flowlines have more than one part, which are joined end to end ",
      "in their stored order to measure along them, so a measure on them can be ",
      "wrong where the parts are not in flow order: ",
      paste(x$id[multi], collapse = ", "), ". Merge the parts of each ",
      "flowline into one line in flow order, as sf::st_line_merge() does where ",
      "they touch, then call again. Do not cast them to single-part lines, whose ",
      "rows would share one id and its whole range of measures.", call. = FALSE)

  # start every row empty, then overwrite the real pieces
  g <- sf::st_sfc(rep(list(sf::st_linestring()), nrow(result)),
    crs = sf::st_crs(geom))

  if (any(have)) {
    cut <- mapply(function(line, from, to) {
      if (inherits(line, "MULTILINESTRING"))
        line <- sf::st_linestring(sf::st_coordinates(line)[, c("X", "Y"), drop = FALSE])
      lwgeom::st_linesubstring(line, from, to)
    },
      geom[m[have]],
      1 - result$id_to_measure[have] / 100,
      1 - result$id_from_measure[have] / 100,
      SIMPLIFY = FALSE)
    # cut holds sfg linestrings; c() on sfg would merge them into one
    # multilinestring, so build the sfc directly
    g[have] <- sf::st_sfc(cut, crs = sf::st_crs(geom))
  }

  sf::st_sf(result, geometry = g)
}
