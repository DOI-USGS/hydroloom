utils::globalVariables(c(".ord", "enters", "from_km", "n_cand", "n_enters",
  "prev_id", "ref_km", "to_km"))

##### hydro_location_distance.R -- distances from confluences along mainstems #####
# The aggregate flowpath axis and the three exported functions it underlies.
# Every position and hydro location on an aggregate_id is a kilometer value on
# the axis, so the work is arithmetic on the axis rather than coordinate
# geometry. The mainstem referencing article walks the design.

#' Link to the next flowline down the aggregate flowpath for hy_topo input
#' @description For each row, the id of the next flowline down within the
#' same mainstem: toid where the row's toid points to a flowline with the
#' same aggregate_id, NA otherwise.
#' @param x data.frame with id, toid, aggregate_id
#' @returns vector of links parallel to x, NA at the downstream end of each
#' aggregate flowpath
#' @noRd
aggregate_flowpath_link_topo <- function(x) {

  agg <- x$aggregate_id

  m <- match(x$toid, x$id)

  same <- !is.na(m) & !is.na(agg) & !is.na(agg[m]) & agg == agg[m]

  link <- x$toid
  link[!same] <- NA

  link
}

#' Link to the next flowline down the aggregate flowpath for hy_node input
#' @description For each row, the id of the row on the same aggregate
#' flowpath whose
#' fromnode equals this row's tonode: a join on (aggregate_id, tonode) to
#' (aggregate_id, fromnode).
#' @param x data.frame with id, fromnode, tonode, aggregate_id
#' @returns vector of links parallel to x, NA at the downstream end of each
#' aggregate flowpath
#' @noRd
aggregate_flowpath_link_node <- function(x) {

  key_down <- paste(x$aggregate_id, x$tonode)
  key_up   <- paste(x$aggregate_id, x$fromnode)

  # a missing node links nothing (RULES B-1)
  key_up[is.na(x$fromnode)] <- NA

  m <- match(key_down, key_up, incomparables = NA)
  m[is.na(x$tonode)] <- NA

  link <- x$id[m]
  link[is.na(x$aggregate_id)] <- NA

  link
}

#' Build the aggregate flowpath axis
#' @description The ordered flowlines of each identified mainstem, with
#' cumulative kilometers from the bottom flowline present. See the mainstem
#' referencing article.
#' @param x hy_topo (id, toid, aggregate_id, length_km) or hy_node
#' (fromnode, tonode in place of toid). Rows with NA aggregate_id are
#' dropped. If length_km is absent and x is sf, st_length() supplies it.
#' @param fun name of the calling function, for the stop text
#' (remedies.json keys aggregate_flowpath_aggregate_id_required,
#' aggregate_flowpath_length_required, aggregate_flowpath_length_missing and
#' aggregate_flowpath_length_invalid).
#' @returns tibble with id, aggregate_id, topo_sort, length_km, link,
#' from_km, to_km, one row per identified flowline, ordered bottom first
#' within each mainstem.
#' @noRd
aggregate_flowpath_axis <- function(x, fun = "aggregate_flowpath_axis") {

  if (inherits(x, "hy_flownetwork"))
    stop("aggregate_flowpath_axis() needs a unique link per flowline; a hy_flownetwork ",
      "has a duplicated id where one flowline has two downstream rows. ",
      "Drop divergence == 2 rows first.", call. = FALSE)

  if (!aggregate_id %in% names(x))
    stop(fun, "() reads aggregate_id, the mainstem or other aggregate flowpath ",
      "each flowline is on, and no column was recognized as aggregate_id. Add the ",
      "column, or register its name as an alias of aggregate_id with ",
      "hydroloom_names(), then call again.", call. = FALSE)

  if (!length_km %in% names(x)) {
    if (inherits(x, "sf")) {
      x[[length_km]] <- as.numeric(units::set_units(sf::st_length(x),
        "km", mode = "standard"))
    } else {
      stop(fun, "() builds each aggregate flowpath (the mainstem or other run ",
        "of linked flowlines that share an aggregate_id; an aggregate feature ",
        "is that grouping read by its from- and to-measures) from its bottom ",
        "flowline up by length_km, the length of each flowline in km, and the ",
        "network has no length_km and no geometry to measure it from. Add the ",
        "length of each flowline in km from the source data (NHDPlus ",
        "LENGTHKM, 3DHP lengthkm), then call again.", call. = FALSE)
    }
  }

  # a text length_km is read as its number; text with no numeric reading is
  # read as missing, so on the axis it stops below and off the axis it is not
  # read (RULES B-2)
  x$length_km <- number_or_text(x$length_km)$value

  # the axis adds up length_km along each aggregate flowpath, so a flowline
  # on one with no length leaves the km above it unknown (RULES B-1;
  # remedies.json key aggregate_flowpath_length_missing). A flowline with no
  # aggregate_id is not on the axis and is not read.
  no_length <- !is.na(x$aggregate_id) & is.na(x$length_km)
  if (any(no_length))
    stop("length_km has no value on these flowlines: ",
      paste(x$id[no_length], collapse = ", "), ". ", fun, "() adds up ",
      "length_km along each aggregate flowpath (the mainstem or other run of ",
      "linked flowlines that share an aggregate_id; an aggregate feature is ",
      "that grouping read by its from- and to-measures) from its bottom ",
      "flowline, so a flowline with no length leaves every flowline above it ",
      "on its aggregate flowpath without a distance. Take each listed ",
      "flowline's length in km from the source data (NHDPlus LENGTHKM, 3DHP ",
      "lengthkm), then call again.", call. = FALSE)

  # an infinite length makes from_km infinite or NaN on every flowline above
  # it and a negative one makes the km decrease up the chain, so a position
  # above it has no km (RULES B-1; remedies.json key
  # aggregate_flowpath_length_invalid; get_confluences.md Definition). A
  # flowline with no aggregate_id is not on the axis and is not read.
  bad_length <- !is.na(x$aggregate_id) &
    (is.infinite(x$length_km) | x$length_km < 0)
  if (any(bad_length))
    stop("length_km is infinite or negative on these flowlines: ",
      paste(x$id[bad_length], collapse = ", "), ". ", fun, "() reads ",
      "length_km as the length in km of each flowline along its aggregate ",
      "flowpath (the mainstem or other run of linked flowlines that share an ",
      "aggregate_id; an aggregate feature is that grouping read by its from- ",
      "and to-measures), so a length that is not a finite number of km at or ",
      "above 0 gives no length to the pieces cut from it. Take each listed ",
      "flowline's length in km from the source data (NHDPlus LENGTHKM, 3DHP ",
      "lengthkm), then call again.", call. = FALSE)

  if (inherits(x, "hy_node")) {
    link <- aggregate_flowpath_link_node(x)
  } else {
    link <- aggregate_flowpath_link_topo(x)
  }

  keep <- c(id, aggregate_id, length_km, intersect(topo_sort, names(x)))
  axis <- as_tibble(sf::st_drop_geometry(x[, keep]))
  axis$link <- link

  axis <- axis[!is.na(axis$aggregate_id), ]

  if (!topo_sort %in% names(axis)) {

    sort_in <- data.frame(id = axis$id, toid = axis$link)
    sort_in$toid[is.na(sort_in$toid)] <- get_outlet_value(sort_in)

    sorted <- sort_network_impl(sort_in)

    axis$topo_sort <- match(axis$id, rev(sorted$id))
  }

  axis <- arrange(axis, .data$aggregate_id, .data$topo_sort)

  # from_km of each flowline is from_km of the one below plus its length_km,
  # one float64 addition at a time from 0 at the bottom. cumsum adds in long
  # double where the platform has it, so its last place differs by platform
  # (get_confluences.md Definition, "The aggregate flowpath axis").
  axis <- mutate(group_by(axis, .data$aggregate_id),
    from_km = Reduce(`+`, .data$length_km[-n()], accumulate = TRUE, 0),
    to_km = .data$from_km + .data$length_km)

  axis <- ungroup(axis)

  broken <- check_axis_continuity(axis)

  # a topo_sort tied within an aggregate flowpath gives no one order, so
  # whether the walk passes would depend on row order (SPEC D-7)
  tied <- duplicated(axis[, c("aggregate_id", "topo_sort")])
  broken <- unique(c(broken, axis$aggregate_id[tied]))

  # named in the order of each one's first row in x (remedies.json key
  # aggregate_flowpath_not_continuous)
  broken <- broken[order(match(broken, x$aggregate_id))]

  if (length(broken) > 0)
    stop("The flowlines of these aggregate flowpaths (the mainstem or other ",
      "run of linked flowlines that share an aggregate_id; an aggregate ",
      "feature is that grouping read by its from- and to-measures) do not ",
      "link one to the next from bottom to top: ",
      paste(broken, collapse = ", "), ". Each aggregate_id must be one ",
      "unbroken run of flowlines, each draining to the one below it. A ",
      "missing flowline, a toid down a minor path (the smaller channel where ",
      "a river splits), one aggregate_id on both paths below a divergence, ",
      "two runs given one aggregate_id, or a topo_sort (the ",
      "upstream-to-downstream order) that does not increase up the run breaks ",
      "this. No hydroloom call finds which of these applies. Correct the ",
      "aggregate_id, toid or fromnode and tonode, or topo_sort of their ",
      "flowlines, or give each run its own aggregate_id, then call again.",
      call. = FALSE)

  axis
}

#' Continuity check over an ordered aggregate flowpath axis
#' @description After ordering bottom first, each flowline's link to the
#' next flowline down the aggregate flowpath must be the id of the flowline
#' before it, the bottom row excepted (link NA). One shifted comparison over
#' the whole axis, the shift taken within each aggregate_id, vectorized over
#' all rows.
#' @param axis ordered aggregate flowpath axis (grouped output of
#' aggregate_flowpath_axis, ungrouped)
#' @returns character vector of aggregate_ids that fail the check
#' @noRd
check_axis_continuity <- function(axis) {

  dt <- data.table::data.table(aggregate_id = axis$aggregate_id,
    id = axis$id, link = axis$link)

  # downstream end of each aggregate flowpath: no row before it, so prev_id
  # and link are NA; every other row's link must equal the id of the row
  # before it. The axis
  # is already ordered bottom first within each mainstem, so the shift down
  # one within aggregate_id is the row before.
  dt[, prev_id := data.table::shift(id, 1L), by = "aggregate_id"]

  ok <- (is.na(dt$prev_id) & is.na(dt$link)) |
    (!is.na(dt$prev_id) & !is.na(dt$link) & dt$link == dt$prev_id)

  unique(axis$aggregate_id[!ok])
}


#' Get confluences of aggregate flowpaths
#'
#' @description Returns a hydro location for each confluence where one
#' aggregate flowpath flows into another, such as a tributary mainstem joining
#' the mainstem it drains to. An aggregate flowpath is the run of flowlines
#' that share an `aggregate_id` and link end to end. Each confluence is
#' identified by the tributary's `aggregate_id` and placed on the first
#' flowline of the receiving aggregate flowpath below it.
#'
#' Confluences work as reference points for distances along a river because
#' any network that carries both mainstems has the confluence too. Pass the
#' result to [add_hydro_location_distance()] to record positions as distances
#' from these confluences, and to [index_hydro_location_distance()] to place
#' those distances on the same or another network.
#'
#' @details
#' A confluence is found where the bottom flowline of one aggregate flowpath
#' connects downstream to a flowline with a different `aggregate_id`. The
#' hydro location goes at the upstream end (`id_measure` 100) of that
#' downstream flowline rather than at the end of the tributary. That keeps it
#' on the receiving aggregate flowpath, and it still exists when the receiving
#' flowpath is truncated just above the confluence. Only topology is used; no
#' coordinates are read.
#'
#' Each aggregate flowpath has one bottom flowline, so it yields at most one
#' confluence. A tributary whose downstream connection is a diversion
#' (`divergence == 2`) is dropped with a warning.
#'
#' The output follows the `hydrolocation` feature type of OGC 25-045, with
#' `aggregate_id` in the role of `mainstem_id` and `hydro_location_id` in the
#' role of `link`.
#'
#' @param x `hy_topo` or `hy_node`, or a data.frame coercible with [hy()].
#' `aggregate_id` is set on the flowlines of each aggregate flowpath and `NA`
#' elsewhere. A `topo_sort` column keeps building the aggregate flowpath axis
#' cheap; without it a full topological sort is run.
#' @returns data.frame with one row per confluence: `aggregate_id` (the
#' receiving aggregate flowpath), `hydro_location_id` (the tributary's
#' `aggregate_id`), `id` (the receiving flowline just below the confluence)
#' and `id_measure` (always 100, the upstream end of that flowline).
#' @inheritSection index_points_to_lines Measures
#' @name get_confluences
#' @export
#' @examples
#' # New Hope flowlines, with ref/mainstems URIs joined on as aggregate_id
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' csv <- utils::read.csv(
#'   system.file("extdata/new_hope_mainstems.csv", package = "hydroloom"))
#'
#' g$mainstemid <- csv$mainstem_uri[match(g$COMID, csv$comid)]
#' g$REACHCODE <- NULL
#'
#' net <- add_toids(hy(g))
#'
#' confluences <- get_confluences(net)
#'
#' head(confluences)
get_confluences <- function(x) {
  UseMethod("get_confluences")
}

#' @name get_confluences
#' @export
get_confluences.data.frame <- function(x) {
  hy_as_dataframe(x, "get_confluences")
}

#' @name get_confluences
#' @export
get_confluences.hy <- function(x) {
  hy_classify_and_redispatch(x, "get_confluences", "hy_topo or hy_node",
    hy_guidance_topo)
}

#' @name get_confluences
#' @export
get_confluences.hy_topo <- function(x) {

  # the axis's continuity check makes the bottom flowline unique per
  # mainstem, so each tributary yields at most one confluence
  aggregate_flowpath_axis(x, "get_confluences")

  agg <- x$aggregate_id
  m <- match(x$toid, x$id)

  rows <- !is.na(m) & !is.na(agg) & !is.na(agg[m]) & agg != agg[m]

  if (divergence %in% names(x)) {
    div <- number_or_text(x$divergence)

    # read as missing, a text divergence is not 2, and a tributary draining to
    # a minor path would get a confluence (RULES B-1, B-2; remedies.json key
    # confluences_divergence_not_number)
    if (any(div$text))
      stop("Column divergence holds a value that is not a number on these ",
        "flowlines: ", paste(x$id[div$text], collapse = ", "), ". A flowline ",
        "with divergence 2 is a minor path, and a tributary that drains to ",
        "one gets no confluence, so a text value could place a confluence ",
        "that should be dropped. Recompute divergence with add_divergence(), ",
        "passing the ids of the network's outlet flowlines as ",
        "coastal_outlet_ids or inland_outlet_ids, or give the listed ",
        "flowlines their number from the source data, then call again. ",
        "add_divergence() recodes every divergence, NHDPlus Divergence ",
        "included; to keep the source coding, give the listed flowlines their ",
        "value from the source data instead.", call. = FALSE)

    minor <- !is.na(div$value[m]) & div$value[m] == 2
    if (any(rows & minor))
      warning("These tributary flowlines end at a divergence (where flow ",
        "splits) and drain to its minor path, a flowline with divergence 2, ",
        "so no confluence is placed for their aggregate flowpaths (the ",
        "mainstem or other run of linked flowlines that share an ",
        "aggregate_id; an aggregate feature is that grouping read by its ",
        "from- and to-measures): ", paste(x$id[rows & minor], collapse = ", "),
        ". Set each one's toid to the main path flowline below the ",
        "divergence, or pass the network with fromnode and tonode in place of ",
        "toid, then call again.", call. = FALSE)
    rows <- rows & !minor
  }

  get_confluences_rows(agg[m[rows]], agg[rows], x$id[m[rows]])
}

#' @name get_confluences
#' @export
get_confluences.hy_flownetwork <- function(x) {

  hy_representation_error("get_confluences() needs one downstream flowline per ",
    "flowline, and this network gives these flowlines more than one toid, one ",
    "per path below a divergence (a place where a river splits): ",
    paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
    ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
    "call again.", call. = FALSE)
}

#' @name get_confluences
#' @export
get_confluences.hy_node <- function(x) {

  # the axis's continuity check makes the bottom flowline unique per
  # mainstem; the axis already carries the link to the next flowline down
  # the aggregate flowpath, so map it
  # back to x by id rather than recomputing it
  axis <- aggregate_flowpath_axis(x, "get_confluences")

  # downstream end of each aggregate flowpath (link NA). The axis
  # dropped NA-aggregate_id rows and reordered, so index into it by id.
  link <- axis$link[match(x$id, axis$id)]
  bottoms <- !is.na(x$aggregate_id) & is.na(link)

  # tributary bottoms, kept in order so the output and any warning follow it;
  # r_agg is a character join/group key, r_idx indexes back into x so output
  # columns keep the uncoerced aggregate_id type
  trib <- data.table::data.table(
    .ord = seq_len(sum(bottoms)),
    r_agg = as.character(x$aggregate_id[bottoms]),
    r_node = x$tonode[bottoms],
    r_idx = which(bottoms))

  # candidates: identified flowlines starting at a node; c_agg is a character
  # join key, c_idx indexes back into x for the output. A missing node joins
  # nothing: a bottom with no tonode is a terminal, and a flowline with no
  # fromnode receives no tributary (RULES B-1)
  ident <- !is.na(x$aggregate_id) & !is.na(x$fromnode)
  cand <- data.table::data.table(
    c_agg = as.character(x$aggregate_id[ident]),
    c_node = x$fromnode[ident],
    c_idx = which(ident))

  # a candidate's mainstem enters the node when its (aggregate_id, node)
  # appears as a (aggregate_id, tonode) among the identified rows
  ident <- !is.na(x$aggregate_id) & !is.na(x$tonode)
  enters_key <- paste(x$aggregate_id[ident], x$tonode[ident])

  # one join of bottoms to candidates on node = fromnode, dropping a
  # candidate on the tributary's own mainstem
  trib <- trib[!is.na(trib$r_node), ]
  j <- cand[trib, on = c(c_node = "r_node"), allow.cartesian = TRUE,
    nomatch = NULL]
  j <- j[j$c_agg != j$r_agg, ]

  conf <- get_confluences_rows(x$aggregate_id[0], x$aggregate_id[0], x$id[0])

  if (nrow(j) > 0) {

    j$enters <- paste(j$c_agg, j$c_node) %in% enters_key

    # per tributary: the single entering candidate when exactly one enters;
    # otherwise the sole candidate when there is exactly one; more than one
    # candidate with no single entering receiver is ambiguous and dropped
    j[, n_cand := .N, by = ".ord"]
    j[, n_enters := sum(enters), by = ".ord"]

    pick <- (j$n_enters == 1 & j$enters) |
      (j$n_enters != 1 & j$n_cand == 1)

    drop <- j$n_enters != 1 & j$n_cand > 1

    # named by the tributary's bottom flowline, in x row order (remedies.json
    # key confluences_receiver_ambiguous)
    ambiguous <- unique(x$id[j$r_idx[drop]][order(j$.ord[drop])])
    if (length(ambiguous) > 0)
      warning("These tributary flowlines end where flowlines of more than one ",
        "other aggregate flowpath (the mainstem or other run of linked ",
        "flowlines that share an aggregate_id; an aggregate feature is that ",
        "grouping read by its from- and to-measures) begin (a node, the point ",
        "where flowlines meet), and none of those aggregate flowpaths, or ",
        "more than one, also has a flowline ending at that point, so the ",
        "receiving one cannot be told and no confluence is placed for their ",
        "aggregate flowpaths: ", paste(ambiguous, collapse = ", "), ". Add ",
        "the flowline of the receiving aggregate flowpath that ends at that ",
        "point, or pass a network with toid, then call again.", call. = FALSE)

    sel <- j[pick, ]
    data.table::setorder(sel, .ord)

    conf <- get_confluences_rows(x$aggregate_id[sel$c_idx],
      x$aggregate_id[sel$r_idx], x$id[sel$c_idx])
  }

  conf
}

#' Assemble the confluence output table
#' @noRd
get_confluences_rows <- function(aggregate_id, hydro_location_id, id) {

  tibble(aggregate_id = aggregate_id,
    hydro_location_id = hydro_location_id,
    id = id,
    id_measure = rep(100, length(id)))
}

#' Kilometer value of positions on an aggregate flowpath axis
#' @description A position (id, id_measure) is at from_km + length_km *
#' id_measure / 100. Joins by id; positions whose id is not on the axis
#' get NA.
#' @param id vector of flowline ids
#' @param id_measure vector of interpolative measures (0-100)
#' @param axis aggregate flowpath axis
#' @returns list with km (numeric) and aggregate_id (the mainstem each id
#' is on), parallel to id
#' @noRd
position_to_km <- function(id, id_measure, axis) {

  m <- match(id, axis$id)

  km <- axis$from_km[m] + axis$length_km[m] * id_measure / 100

  list(km = km, aggregate_id = axis$aggregate_id[m])
}

#' Map kilometer values on an aggregate flowpath axis back to flowline and
#' measure
#' @description For each (aggregate_id, km), the flowline whose interval
#' holds km and the measure within it. A km below the bottom or above the
#' top of the flowlines present is placed at that end (measure 0 or 100)
#' and the overshoot returned as past_end_km.
#' @param aggregate_id vector of mainstem ids
#' @param km vector of kilometer values
#' @param axis aggregate flowpath axis
#' @returns tibble with id, id_measure, past_end_km, status parallel to km
#' @noRd
km_to_position <- function(aggregate_id, km, axis) {

  n <- length(km)

  axis_dt <- as.data.table(axis)

  # per-aggregate-flowpath ends, for the past-end branches
  ends <- axis_dt[, list(
    bottom_id = id[which.min(from_km)],
    bottom_from = min(from_km),
    top_id = id[which.max(to_km)],
    top_to = max(to_km)),
    by = "aggregate_id"]

  ei <- match(as.character(aggregate_id), as.character(ends$aggregate_id))
  e_bottom_id <- ends$bottom_id[ei]
  e_bottom_from <- ends$bottom_from[ei]
  e_top_id <- ends$top_id[ei]
  e_top_to <- ends$top_to[ei]

  # rolling join to the flowline whose interval holds km: within each aggregate_id
  # the last row with from_km <= km (roll = +Inf). An exact interval
  # boundary resolves to the lower interval (a confluence at measure 100
  # stays on the flowline below it), so nudge the join key down by 1e-9 to
  # exclude the next interval's from_km; a km at the downstream end then misses
  # and is filled from the bottom row below. See the mainstem referencing
  # article.
  look <- axis_dt[, list(aggregate_id, from_km,
    match_id = id, match_from = from_km, match_len = length_km)]
  data.table::setkey(look, aggregate_id, from_km)

  q <- data.table::data.table(.row = seq_len(n),
    aggregate_id = as.character(aggregate_id),
    from_km = km - 1e-9)

  hit <- look[q, on = c("aggregate_id", "from_km"), roll = Inf,
    mult = "first"]
  data.table::setorder(hit, .row)

  match_id <- hit$match_id
  match_from <- hit$match_from
  match_len <- hit$match_len

  out_id <- vector(mode = class(axis$id), length = n)
  out_id[] <- NA
  out_meas <- rep(NA_real_, n)
  past <- rep(0, n)
  status <- rep("placed", n)

  in_aggregate_flowpath <- !is.na(e_bottom_id) & !is.na(km)
  status[!in_aggregate_flowpath] <- "hydro_location_not_in_x"

  below <- in_aggregate_flowpath & km < e_bottom_from
  above <- in_aggregate_flowpath & km > e_top_to
  inside <- in_aggregate_flowpath & !below & !above

  out_id[below] <- e_bottom_id[below]
  out_meas[below] <- 0
  past[below] <- e_bottom_from[below] - km[below]
  status[below] <- "past_end"

  out_id[above] <- e_top_id[above]
  out_meas[above] <- 100
  past[above] <- km[above] - e_top_to[above]
  status[above] <- "past_end"

  # km exactly at the downstream end's from_km falls just below the
  # down-nudged join key and misses; it belongs to the bottom interval
  bottom_hit <- inside & is.na(match_id)
  match_id[bottom_hit] <- e_bottom_id[bottom_hit]
  match_from[bottom_hit] <- e_bottom_from[bottom_hit]
  match_len[bottom_hit] <- axis$length_km[match(e_bottom_id[bottom_hit], axis$id)]

  out_id[inside] <- match_id[inside]
  out_meas[inside] <- (km[inside] - match_from[inside]) /
    match_len[inside] * 100

  tibble(id = out_id, id_measure = out_meas, past_end_km = past,
    status = status)
}

#' Add distance from the nearest hydro location
#'
#' @description Records each position as a signed distance along its
#' aggregate flowpath from the nearest of a set of hydro locations, such as
#' the confluences returned by [get_confluences()]. An aggregate flowpath is
#' the run of flowlines that share an `aggregate_id` and link end to end, such
#' as an identified mainstem. Each position is a flowline `id` and
#' `id_measure`. The result adds the `aggregate_id` the position is on, the
#' `hydro_location_id` it is measured from, and `distance_km`.
#'
#' A distance from a confluence does not depend on the flowline ids of the
#' network it was recorded on. [index_hydro_location_distance()] takes the
#' same record and places it on any network that carries the same aggregate
#' flowpaths, for example to move a gage location from NHDPlusV2 to 3DHP. The
#' placed position is approximate in absolute terms, since the receiving
#' network puts the confluence at its own spot, but it stays on the same side
#' of the confluence.
#'
#' @details
#' Positions and hydro locations are converted to kilometers along the
#' aggregate flowpath axis (the aggregate flowpath measured from its
#' downstream end in `x`). Only hydro locations on the same `aggregate_id` as
#' a position are candidates, and the one with the smallest absolute
#' difference in kilometers is recorded. A position exactly halfway between
#' two hydro locations takes the one with the smaller `hydro_location_id`,
#' compared as strings.
#'
#' `distance_km` is negative when the position is downstream of the hydro
#' location (toward the outlet) and positive when it is upstream (toward the
#' headwater). The sign is a hydroloom convention; HY_DistanceDescription in
#' HY_Features describes the same two directions as downstream and upstream.
#'
#' @param indexes data.frame. Positions with `id` and `id_measure`, on `x`.
#' @param hydro_locations data.frame. Hydro locations to measure from, with
#' `hydro_location_id`, `id` and `id_measure`, on `x` (for example the output
#' of [get_confluences()]).
#' @param x `hy_topo` or `hy_node`, or a data.frame coercible with [hy()].
#' Carries `aggregate_id` and `length_km`. A `topo_sort` column keeps building
#' the aggregate flowpath axis cheap; without it a full topological sort is
#' run.
#' @returns `indexes` with `aggregate_id`, `hydro_location_id` and
#' `distance_km` added. `aggregate_id` is written into the column of
#' `indexes` that [align_names()] reads as `aggregate_id`, such as
#' `mainstemid`, where there is one. `aggregate_id` is `NA` for a position
#' on a flowline without one. A position on an aggregate flowpath with no
#' hydro location gets `NA` `hydro_location_id` and `distance_km`, with a
#' message.
#' @inheritSection index_points_to_lines Measures
#' @name add_hydro_location_distance
#' @export
#' @examples
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' csv <- utils::read.csv(
#'   system.file("extdata/new_hope_mainstems.csv", package = "hydroloom"))
#'
#' g$mainstemid <- csv$mainstem_uri[match(g$COMID, csv$comid)]
#' g$REACHCODE <- NULL
#'
#' net <- add_toids(hy(g))
#'
#' confluences <- get_confluences(net)
#'
#' # the midpoint of every identified flowline, as a distance from its
#' # nearest confluence
#' positions <- data.frame(id = net$id[!is.na(net$aggregate_id)],
#'   id_measure = 50)
#'
#' recorded <- add_hydro_location_distance(positions, confluences, net)
#'
#' head(recorded)
add_hydro_location_distance <- function(indexes, hydro_locations, x) {
  UseMethod("add_hydro_location_distance", x)
}

#' @name add_hydro_location_distance
#' @export
add_hydro_location_distance.data.frame <- function(indexes, hydro_locations, x) {
  add_hydro_location_distance(indexes, hydro_locations, hy(x))
}

#' @name add_hydro_location_distance
#' @export
add_hydro_location_distance.hy <- function(indexes, hydro_locations, x) {
  hy_classify_and_redispatch(x, "add_hydro_location_distance",
    "hy_topo or hy_node", hy_guidance_topo,
    indexes = indexes, hydro_locations = hydro_locations)
}

#' @name add_hydro_location_distance
#' @export
add_hydro_location_distance.hy_topo <- function(indexes, hydro_locations, x) {
  add_hydro_location_dist_impl(indexes, hydro_locations, x,
    aggregate_flowpath_axis(x, "add_hydro_location_distance"))
}

#' @name add_hydro_location_distance
#' @export
add_hydro_location_distance.hy_flownetwork <- function(indexes, hydro_locations, x) {

  hy_representation_error("add_hydro_location_distance() needs one downstream ",
    "flowline per flowline, and this network gives these flowlines more than one ",
    "toid, one per path below a divergence (a place where a river splits): ",
    paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
    ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
    "call again.", call. = FALSE)
}

#' @name add_hydro_location_distance
#' @export
add_hydro_location_distance.hy_node <- function(indexes, hydro_locations, x) {
  add_hydro_location_dist_impl(indexes, hydro_locations, x,
    aggregate_flowpath_axis(x, "add_hydro_location_distance"))
}

#' Read indexes or hydro_locations for add_hydro_location_distance
#' @description Names aligned (RULES B-4), geometry dropped, and the columns
#' read checked (remedies.json key hydro_location_distance_columns_missing).
#' @param tbl data.frame
#' @param argument name of the argument, for the stop text
#' @param needed hydroloom names read
#' @returns data.frame with names aligned
#' @noRd
hydro_location_distance_table <- function(tbl, argument, needed) {

  if (inherits(tbl, "sf")) tbl <- sf::st_drop_geometry(tbl)

  tbl <- align_names(as.data.frame(tbl))

  missing <- setdiff(needed, names(tbl))
  if (length(missing))
    stop(argument, " lacks ", paste(missing, collapse = ", "), ", which ",
      "add_hydro_location_distance() reads. indexes carries id and ",
      "id_measure, a position on each flowline, as index_points_to_lines() ",
      "returns; hydro_locations carries hydro_location_id, id, and id_measure ",
      "for each hydro location (a named point on a flowline, such as a ",
      "confluence get_confluences() returns). Pass a table with these ",
      "columns, then call again.", call. = FALSE)

  tbl
}

#' Check the rows of indexes or hydro_locations against x
#' @description An id that is not an id of x, compared as text (SPEC I-1),
#' stops (RULES B-1; remedies.json key hydro_location_distance_id_unknown);
#' then an id_measure 0.1 or more outside 0 to 100 (SPEC G-9; key
#' hydro_location_distance_measure_outside), rows by position from 1.
#' @param tbl aligned table
#' @param argument name of the argument, for the stop text
#' @param x_id ids of the network
#' @param placing TRUE for index_hydro_location_distance, whose hydro
#' locations are on x and whose positions are not (remedies.json key
#' distance_placement_id_unknown)
#' @noRd
hydro_location_distance_check <- function(tbl, argument, x_id, placing = FALSE) {

  ids <- tbl[[id]]

  known <- if (is.numeric(ids) && is.numeric(x_id)) {
    ids %in% x_id
  } else {
    as.character(ids) %in% as.character(x_id)
  }

  unknown <- !is.na(ids) & !known
  if (any(unknown) && placing)
    stop("These ids of hydro_locations are not flowline ids in x: ",
      paste(unique(ids[unknown]), collapse = ", "), ". ",
      "index_hydro_location_distance() finds each hydro location (a named ",
      "point on a flowline, such as a confluence get_confluences() returns) ",
      "on x by the flowline it is on, so hydro_locations must be on x, the ",
      "network the positions are placed on. Pass hydro locations made on x, ",
      "such as get_confluences(x), then call again.", call. = FALSE)

  if (any(unknown))
    stop("These ids of ", argument, " are not flowline ids in x: ",
      paste(unique(ids[unknown]), collapse = ", "), ". Each row of ", argument,
      " identifies the flowline it is on. Pass the network the positions and ",
      "hydro locations (a named point on a flowline, such as a confluence ",
      "get_confluences() returns) were made on as x, then call again.",
      call. = FALSE)

  m <- tbl[[id_measure]]

  # within 0.1 of 0 to 100 reads as the nearer end, the rescale_measures
  # tolerance get_hydro_location reads id_measure with (RULES B-4)
  outside <- !is.na(m) & (0 - m >= 0.1 | m - 100 >= 0.1)
  if (any(outside))
    stop("id_measure is 0.1 or more outside 0 to 100 on these rows of ", argument,
      ": ", paste(which(outside), collapse = ", "), ". id_measure is a percent ",
      "along the flowline, 0 at its downstream end and 100 at its upstream end, ",
      "so these positions are not on their flowlines; a value less than 0.1 ",
      "outside is read as the nearer end. Correct the id_measure of the listed ",
      "rows, then call again.", call. = FALSE)

  invisible(NULL)
}

#' Read a column as numbers
#' @description A number is itself and text that reads as a decimal number is
#' that number (RULES B-2, B-4); a present value with no numeric reading is
#' flagged for the caller to stop on (RULES B-1, B-2).
#' @param v vector
#' @returns list of value, a double vector, and text, TRUE where v is present
#' and has no numeric reading
#' @noRd
number_or_text <- function(v) {

  if (is.numeric(v) || is.logical(v))
    return(list(value = as.numeric(v), text = rep(FALSE, length(v))))

  value <- suppressWarnings(as.numeric(as.character(v)))

  list(value = value, text = !is.na(v) & is.na(value))
}

#' Read the numeric column of indexes or positions
#' @description id_measure of indexes or distance_km of positions as numbers;
#' a value with no numeric reading stops, naming the rows by the identifier
#' the table carries (RULES B-1, B-2; remedies.json key
#' hydro_location_distance_number_invalid).
#' @param tbl aligned table
#' @param argument name of the argument, for the stop text
#' @param column hydroloom name of the column read as numbers
#' @param identifier hydroloom name of the column the rows are named by
#' @returns tbl with column as double
#' @noRd
hydro_location_distance_number <- function(tbl, argument, column, identifier) {

  num <- number_or_text(tbl[[column]])

  if (any(num$text))
    stop(argument, " holds text in ", column, " where a number belongs, on the ",
      "rows with these ", identifier, " values: ",
      paste(unique(tbl[[identifier]][num$text]), collapse = ", "), ". A position ",
      "with no number cannot be measured, and reading the text as missing would ",
      "give a missing result where a value was given. Give each listed row a ",
      "number, or leave it empty, then call again.", call. = FALSE)

  tbl[[column]] <- num$value

  tbl
}

#' Read the id_measure of hydro_locations
#' @description id_measure as numbers; a value with no numeric reading on a
#' row with a hydro_location_id stops, naming those rows by
#' hydro_location_id (RULES B-1, B-2; remedies.json key
#' hydro_location_measure_number_invalid). A row with no hydro_location_id is
#' left to the missing-value stop.
#' @param tbl aligned hydro_locations
#' @returns tbl with id_measure as double
#' @noRd
hydro_location_measure_number <- function(tbl) {

  num <- number_or_text(tbl[[id_measure]])
  text <- num$text & !is.na(tbl[[hydro_location_id]])

  if (any(text))
    stop("hydro_locations holds text in id_measure where a number belongs, on ",
      "the rows with these hydro_location_id values: ",
      paste(unique(tbl[[hydro_location_id]][text]), collapse = ", "), ". A ",
      "hydro location (a named point on a flowline, such as a confluence ",
      "get_confluences() returns) whose id_measure is not a number cannot be ",
      "placed on its flowline. Give each listed row a measure from 0 to 100, ",
      "percent along the flowline from its downstream end, then call again.",
      call. = FALSE)

  tbl[[id_measure]] <- num$value

  tbl
}

#' Elementwise a <= b with strings compared in byte order
#' @description SPEC D-1: sort(method = "radix") orders character vectors in
#' the C locale, so the comparison does not follow the session's collation.
#' @noRd
string_le_bytes <- function(a, b) {

  u <- sort(unique(c(a, b)), method = "radix")

  match(a, u) <= match(b, u)
}

#' Shared body for add_hydro_location_distance
#' @noRd
add_hydro_location_dist_impl <- function(indexes, hydro_locations, x, axis) {

  pos_in <- hydro_location_distance_table(indexes, "indexes", c(id, id_measure))
  ref_in <- hydro_location_distance_table(hydro_locations, "hydro_locations",
    c(hydro_location_id, id, id_measure))

  pos_in <- hydro_location_distance_number(pos_in, "indexes", id_measure, id)
  ref_in <- hydro_location_measure_number(ref_in)

  hydro_location_distance_check(pos_in, "indexes", x$id)
  hydro_location_distance_check(ref_in, "hydro_locations", x$id)

  # a hydro location with no id or id_measure cannot be placed and one with no
  # hydro_location_id cannot be named, and either could be the nearest one to
  # a position (RULES B-1; remedies.json key
  # hydro_location_distance_value_missing)
  no_value <- is.na(ref_in[[hydro_location_id]]) | is.na(ref_in[[id]]) |
    is.na(ref_in[[id_measure]])
  if (any(no_value))
    stop("These rows of hydro_locations have no id, id_measure, or ",
      "hydro_location_id: ", paste(which(no_value), collapse = ", "), ". A ",
      "hydro location (a named point on a flowline, such as a confluence ",
      "get_confluences() returns) that cannot be placed or named could be the ",
      "nearest one to a position, so no distance could be trusted. Drop the ",
      "listed rows or fill their values, then call again.", call. = FALSE)

  pos <- position_to_km(pos_in[[id]], pmin(pmax(pos_in[[id_measure]], 0), 100), axis)
  ref <- position_to_km(ref_in[[id]], pmin(pmax(ref_in[[id_measure]], 0), 100), axis)

  ref_tbl <- tibble(aggregate_id = ref$aggregate_id,
    hydro_location_id = ref_in[[hydro_location_id]],
    ref_km = ref$km)

  ref_tbl <- ref_tbl[!is.na(ref_tbl$aggregate_id) & !is.na(ref_tbl$ref_km), ]

  n <- length(pos$km)

  pos_dt <- data.table::data.table(.row = seq_len(n),
    aggregate_id = as.character(pos$aggregate_id),
    pos_km = pos$km)
  pos_dt <- pos_dt[!is.na(pos_dt$aggregate_id) & !is.na(pos_dt$pos_km), ]

  ref_dt <- data.table::as.data.table(ref_tbl)
  ref_dt$aggregate_id <- as.character(ref_dt$aggregate_id)
  ref_dt$hl_str <- as.character(ref_dt$hydro_location_id)
  # the rolling join overwrites its roll column (ref_km) with the position's
  # km, so keep the hydro location km under a second column to recover the
  # distance
  ref_dt$ref_km_val <- ref_dt$ref_km

  hl <- rep(NA_character_, n)
  dist <- rep(NA_real_, n)

  if (nrow(ref_dt) > 0 && nrow(pos_dt) > 0) {

    # hydro locations sorted so coincident ones put the smaller
    # hydro_location_id string first (setorderv sorts in the C locale, SPEC
    # D-1), and of each coincident set only that first one kept: it is the
    # nearest whichever side the position is on, and the rolling joins below
    # then meet one row per km. See the mainstem referencing article.
    data.table::setorderv(ref_dt, c("aggregate_id", "ref_km", "hl_str"))
    ref_dt <- unique(ref_dt, by = c("aggregate_id", "ref_km"))
    data.table::setkey(ref_dt, aggregate_id, ref_km)

    q <- data.table::data.table(.row = pos_dt$.row,
      aggregate_id = pos_dt$aggregate_id, ref_km = pos_dt$pos_km)

    # nearest hydro location at or below each position, and at or above; pick
    # the smaller absolute difference, ties already broken by the sort. A
    # single roll = "nearest" would break an equidistant tie to the lower key,
    # not to the smaller hydro_location_id string.
    below <- ref_dt[q, on = c("aggregate_id", "ref_km"), roll = Inf,
      mult = "first"]
    above <- ref_dt[q, on = c("aggregate_id", "ref_km"), roll = -Inf,
      mult = "first"]

    data.table::setorder(below, .row)
    data.table::setorder(above, .row)

    pos_km <- pos_dt$pos_km
    d_below <- pos_km - below$ref_km_val
    d_above <- pos_km - above$ref_km_val

    # smaller absolute difference wins; an exact tie between a hydro location
    # below and one above takes the smaller hydro_location_id string, in byte
    # order (SPEC D-1, D-17)
    tie <- !is.na(d_below) & !is.na(d_above) & abs(d_below) == abs(d_above)
    tie_below <- tie & string_le_bytes(below$hl_str, above$hl_str)

    take_below <- !is.na(d_below) &
      (is.na(d_above) | (abs(d_below) < abs(d_above)) | tie_below)

    best_hl <- ifelse(take_below, below$hl_str, above$hl_str)
    best_d <- ifelse(take_below, d_below, d_above)

    hl[pos_dt$.row] <- best_hl
    dist[pos_dt$.row] <- best_d
  }

  # a position with a km on an aggregate flowpath that has no hydro location
  if (any(is.na(hl) & !is.na(pos$aggregate_id) & !is.na(pos$km)))
    message("some positions are on an aggregate flowpath with no hydro location; ",
      "distance_km is NA there.")

  # each column goes where align_names reads its term, under the caller's
  # name (mainstemid, REACHCODE), else appended under the hydroloom name, so
  # a second call on the result runs (RULES B-4, B-1)
  aligned <- names(suppressWarnings(align_names(as.data.frame(indexes)[0, , drop = FALSE])))
  column <- function(term) {
    j <- match(term, aligned)
    if (is.na(j)) term else names(indexes)[j]
  }

  indexes[[column(aggregate_id)]] <- pos$aggregate_id
  indexes[[column(hydro_location_id)]] <- hl
  indexes[[column(distance_km)]] <- dist

  indexes
}

#' Index a distance from a hydro location to a flowline
#'
#' @description Places distances from hydro locations on the flowlines of
#' `x`, the inverse of [add_hydro_location_distance()]. Each record gives an
#' `aggregate_id`, a `hydro_location_id` and a `distance_km`, and the result
#' adds the flowline `id` and `id_measure` at that distance. An aggregate
#' flowpath is the run of flowlines that share an `aggregate_id` and link end
#' to end, such as an identified mainstem.
#'
#' Because a record points to a hydro location rather than to a flowline, `x`
#' does not have to be the network the distance was recorded on. A distance
#' recorded on NHDPlusV2 can be placed on 3DHP, as long as both carry the same
#' `aggregate_id` values and `hydro_locations` is on `x`, for example
#' `get_confluences(x)`.
#'
#' A transferred position is approximate in absolute terms. `x` has unique
#' flowlines and puts the hydro location at its own location along them, so
#' `distance_km` laid out on `x` may not land at the same point on
#' the ground as it did on the network it was recorded on. However, which 
#' side of the referenced hydro location the position is on is transfered intact. 
#' For a confluence that is what matters: crossing it changes the upstream
#' drainage by a whole tributary basin, while moving along the mainstem
#' between confluences changes it only by local drainage. Where a position has 
#' to be exact on `x`, index the original point on `x` instead.
#' The mainstem referencing article shows a worked case:
#' \url{https://doi-usgs.github.io/hydroloom/articles/mainstem_referencing.html}
#'
#' @details
#' Each record's hydro location is converted to kilometers along the
#' aggregate flowpath axis of `x` (the aggregate flowpath measured from its
#' downstream end), `distance_km` is added, and the flowline holding the
#' result is found. A result that lands on a boundary between two flowlines
#' goes to the lower one, at `id_measure` 100. `distance_km` uses the sign
#' convention of [add_hydro_location_distance()]: negative downstream,
#' positive upstream.
#'
#' `status` reports what happened to each record. `placed` is a normal
#' result. `hydro_location_not_in_x` means the `aggregate_id` and
#' `hydro_location_id` pair is not in `hydro_locations`, or that hydro
#' location is on a flowline of `x` with no `aggregate_id`, and `id`,
#' `id_measure`, and `past_end_km` are `NA`. A hydro location's
#' `aggregate_id` is that of its flowline in `x`. `past_end`
#' means the distance runs past the downstream or upstream end of the
#' aggregate flowpath's flowlines in `x` (a truncated network, for example).
#' The record is placed at that end, at `id_measure` 0 or 100, and
#' `past_end_km` gives how far past the end it reached.
#'
#' @param positions data.frame. Records with `aggregate_id`,
#' `hydro_location_id` and `distance_km`.
#' @param hydro_locations data.frame. Hydro locations to measure from, with
#' `hydro_location_id`, `id` and `id_measure`, on `x` (for example the output
#' of `get_confluences(x)`).
#' @param x `hy_topo` or `hy_node`, or a data.frame coercible with [hy()].
#' Carries `aggregate_id` and `length_km`. A `topo_sort` column keeps building
#' the aggregate flowpath axis cheap; without it a full topological sort is
#' run.
#' @returns `positions` with `id`, `id_measure`, `past_end_km` and `status`
#' added. `status` is `placed`, `hydro_location_not_in_x` or `past_end`, as
#' described in Details, and `NA` for a record with no `distance_km`. `id` and
#' `id_measure` are written into the columns of `positions` that
#' [align_names()] reads as `id` and `id_measure`, such as `COMID`, where
#' `positions` has them.
#' @inheritSection index_points_to_lines Measures
#' @name index_hydro_location_distance
#' @export
#' @examples
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' csv <- utils::read.csv(
#'   system.file("extdata/new_hope_mainstems.csv", package = "hydroloom"))
#'
#' g$mainstemid <- csv$mainstem_uri[match(g$COMID, csv$comid)]
#' g$REACHCODE <- NULL
#'
#' net <- add_toids(hy(g))
#'
#' confluences <- get_confluences(net)
#'
#' # 0.5 km upstream of each confluence, back to a flowline id and measure
#' records <- data.frame(
#'   aggregate_id = confluences$aggregate_id,
#'   hydro_location_id = confluences$hydro_location_id,
#'   distance_km = 0.5)
#'
#' index_hydro_location_distance(records, confluences, net)
index_hydro_location_distance <- function(positions, hydro_locations, x) {
  UseMethod("index_hydro_location_distance", x)
}

#' @name index_hydro_location_distance
#' @export
index_hydro_location_distance.data.frame <- function(positions, hydro_locations, x) {
  index_hydro_location_distance(positions, hydro_locations, hy(x))
}

#' @name index_hydro_location_distance
#' @export
index_hydro_location_distance.hy <- function(positions, hydro_locations, x) {
  hy_classify_and_redispatch(x, "index_hydro_location_distance",
    "hy_topo or hy_node", hy_guidance_topo,
    positions = positions, hydro_locations = hydro_locations)
}

#' @name index_hydro_location_distance
#' @export
index_hydro_location_distance.hy_topo <- function(positions, hydro_locations, x) {
  index_hydro_location_dist_impl(positions, hydro_locations, x,
    aggregate_flowpath_axis(x, "index_hydro_location_distance"))
}

#' @name index_hydro_location_distance
#' @export
index_hydro_location_distance.hy_flownetwork <- function(positions, hydro_locations, x) {

  hy_representation_error("index_hydro_location_distance() needs one downstream ",
    "flowline per flowline, and this network gives these flowlines more than one ",
    "toid, one per path below a divergence (a place where a river splits): ",
    paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
    ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
    "call again.", call. = FALSE)
}

#' @name index_hydro_location_distance
#' @export
index_hydro_location_distance.hy_node <- function(positions, hydro_locations, x) {
  index_hydro_location_dist_impl(positions, hydro_locations, x,
    aggregate_flowpath_axis(x, "index_hydro_location_distance"))
}

#' Read positions or hydro_locations for index_hydro_location_distance
#' @description Names aligned (RULES B-4), geometry dropped, and the columns
#' read checked (remedies.json key distance_placement_columns_missing).
#' @param tbl data.frame
#' @param argument name of the argument, for the stop text
#' @param needed hydroloom names read
#' @returns data.frame with names aligned
#' @noRd
distance_placement_table <- function(tbl, argument, needed) {

  if (inherits(tbl, "sf")) tbl <- sf::st_drop_geometry(tbl)

  tbl <- align_names(as.data.frame(tbl))

  missing <- setdiff(needed, names(tbl))
  if (length(missing))
    stop(argument, " lacks ", paste(missing, collapse = ", "), ", which ",
      "index_hydro_location_distance() reads. positions carries aggregate_id, ",
      "hydro_location_id, and distance_km, a distance from a hydro location ",
      "(a named point on a flowline, such as a confluence get_confluences() ",
      "returns), as add_hydro_location_distance() returns; hydro_locations ",
      "carries hydro_location_id, id, and id_measure, as get_confluences() ",
      "returns. Pass a table with these columns, then call again.",
      call. = FALSE)

  tbl
}

#' Shared body for index_hydro_location_distance
#' @noRd
index_hydro_location_dist_impl <- function(positions, hydro_locations, x, axis) {

  rec_in <- distance_placement_table(positions, "positions",
    c(aggregate_id, hydro_location_id, distance_km))
  ref_in <- distance_placement_table(hydro_locations, "hydro_locations",
    c(hydro_location_id, id, id_measure))

  rec_in <- hydro_location_distance_number(rec_in, "positions", distance_km,
    hydro_location_id)
  ref_in <- hydro_location_measure_number(ref_in)

  # the hydro locations are on x; the positions are not read against x's ids
  # (remedies.json keys distance_placement_id_unknown and
  # hydro_location_distance_measure_outside)
  hydro_location_distance_check(ref_in, "hydro_locations", x$id, placing = TRUE)

  # a record that names a hydro location with no id or id_measure could not
  # be placed, and one with no hydro_location_id could not be named (RULES
  # B-1, B-4: the table add_hydro_location_distance reads, read the same way;
  # remedies.json key distance_placement_value_missing)
  no_value <- is.na(ref_in[[hydro_location_id]]) | is.na(ref_in[[id]]) |
    is.na(ref_in[[id_measure]])
  if (any(no_value))
    stop("These rows of hydro_locations have no id, id_measure, or ",
      "hydro_location_id: ", paste(which(no_value), collapse = ", "), ". A ",
      "record names its hydro location (a named point on a flowline, such as ",
      "a confluence get_confluences() returns) by aggregate_id and ",
      "hydro_location_id, and one that cannot be named or placed on x leaves ",
      "the records that name it with no position. Drop the listed rows or ",
      "fill their values, then call again.", call. = FALSE)

  ref <- position_to_km(ref_in[[id]], pmin(pmax(ref_in[[id_measure]], 0), 100), axis)

  # a hydro location's aggregate flowpath is its flowline's on the axis, as
  # add_hydro_location_distance reads it; an aggregate_id column of
  # hydro_locations is not read. Pairs compared as text (SPEC I-1)
  ref_agg <- as.character(ref$aggregate_id)
  key_ref <- paste(ref_agg, as.character(ref_in[[hydro_location_id]]), sep = "\r")
  key_ref[is.na(ref_agg)] <- NA

  # one pair on two rows gives no one km, and which row a record took would
  # follow row order (RULES B-1, SPEC D-7; remedies.json key
  # distance_placement_pair_repeated)
  repeated <- !is.na(key_ref) &
    (duplicated(key_ref) | duplicated(key_ref, fromLast = TRUE))
  if (any(repeated))
    stop("These rows of hydro_locations share a hydro_location_id on one ",
      "aggregate flowpath (the mainstem or other run of linked flowlines that ",
      "share an aggregate_id; an aggregate feature is that grouping read by ",
      "its from- and to-measures) of x, the aggregate_id of their flowlines: ",
      paste(which(repeated), collapse = ", "), ". A record names its hydro ",
      "location (a named point on a flowline, such as a confluence ",
      "get_confluences() returns) by its aggregate_id and hydro_location_id, ",
      "so each pair must be on one row. Keep one row of each pair, or give ",
      "the hydro locations distinct hydro_location_id values, then call again.",
      call. = FALSE)

  rec_agg <- as.character(rec_in[[aggregate_id]])
  key_in <- paste(rec_agg, as.character(rec_in[[hydro_location_id]]), sep = "\r")
  key_in[is.na(rec_agg) | is.na(rec_in[[hydro_location_id]])] <- NA

  m <- match(key_in, key_ref, incomparables = NA)
  ref_km <- ref$km[m]

  dist <- rec_in[[distance_km]]

  target_km <- ref_km + dist

  placed <- km_to_position(rec_agg, target_km, axis)

  # a record whose pair names no hydro location on x gives
  # hydro_location_not_in_x, overriding the km mapping's own status
  missing_ref <- is.na(ref_km)
  placed$status[missing_ref] <- "hydro_location_not_in_x"
  placed$id[missing_ref] <- NA
  placed$id_measure[missing_ref] <- NA
  placed$past_end_km[missing_ref] <- NA

  # a record with no distance_km has no position and no status, and neither
  # it nor a record naming no hydro location has an end to be past (RULES B-1)
  no_distance <- !missing_ref & is.na(dist)
  placed$status[no_distance] <- NA
  placed$id[no_distance] <- NA
  placed$id_measure[no_distance] <- NA
  placed$past_end_km[no_distance] <- NA

  # each column goes where align_names reads its term, under the caller's
  # name (COMID), else appended under the hydroloom name (RULES B-4, B-1)
  aligned <- names(suppressWarnings(align_names(as.data.frame(positions)[0, , drop = FALSE])))
  column <- function(term) {
    j <- match(term, aligned)
    if (is.na(j)) term else names(positions)[j]
  }

  positions[[column(id)]] <- placed$id
  positions[[column(id_measure)]] <- placed$id_measure
  positions[[column(past_end_km)]] <- placed$past_end_km
  positions[[column("status")]] <- placed$status

  positions
}
