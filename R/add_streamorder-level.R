#' @title Add Streamorder
#' @description Adds a strahler stream order.
#'
#' Algorithm: If more than one upstream flowline has an order equal to the
#' maximum upstream order then the downstream flowline is assigned the maximum
#' upstream order plus one. Otherwise it is assigned the maximum upstream order.
#'
#' To match the NHDPlus algorithm, non-dendritic network connectivity must
#' be included. All secondary paths will have the `stream_order` of upstream
#' primary paths and a `stream_calculator` value of 0. Secondary paths have
#' no affect on the order of downstream paths.
#'
#' @inheritParams hy
#' @param status boolean if status updates should be printed.
#' @details
#'
#' Required attributes: `id` and `toid` or `fromnode`, `tonode`, and `divergence`
#'
#' @returns data.frame containing added `stream_order` and `stream_calculator` attribute.
#' @export
#' @name add_streamorder
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' x <- dplyr::select(x, COMID, FromNode, ToNode, Divergence)
#'
#' x <- add_streamorder(x)
#'
#' plot(sf::st_geometry(x), lwd = x$stream_order, col = "blue")
#' plot(sf::st_geometry(x), lwd = x$stream_calculator, col = "blue")
#'
add_streamorder <- function(x, status = TRUE) {
  UseMethod("add_streamorder")
}

#' @name add_streamorder
#' @export
add_streamorder.data.frame <- function(x, status = TRUE) {
  hy_as_dataframe(x, "add_streamorder", status = status)
}

#' @name add_streamorder
#' @export
add_streamorder.hy <- function(x, status = TRUE) {
  hy_classify_and_redispatch(x, "add_streamorder", "hy_topo", hy_guidance_topo,
    status = status)
}

#' @name add_streamorder
#' @export
add_streamorder.hy_node <- function(x, status = TRUE) {

  join_stream_order(x, stream_order_values(node_connections(x), x))
}

#' @name add_streamorder
#' @export
add_streamorder.hy_flownetwork <- function(x, status = TRUE) {
  add_streamorder.hy_topo(x, status)
}

#' @name add_streamorder
#' @export
add_streamorder.hy_topo <- function(x, status = TRUE) {

  # node columns are read wherever the table carries them (RULES B-1)
  net <- x
  if (all(c(fromnode, tonode) %in% names(x))) net <- node_connections(x)

  join_stream_order(x, stream_order_values(net, x))
}

# Every downstream connection the nodes give, as an id/toid table, so a minor
# path takes the order of the flowline above it. Converting with add_toids()'s
# dendritic default kept only the main path and made each minor path a
# headwater (RULES B-1, B-3). add_toids.hy_node() is the route
# to_flownetwork() takes; the deprecation warning is on the data.frame method.
node_connections <- function(x) {

  nodes <- distinct(data.frame(id = x[[id]], fromnode = x[[fromnode]],
    tonode = x[[tonode]]))
  class(nodes) <- c("hy", class(nodes))

  net <- add_toids(new_hy_node(nodes), return_dendritic = FALSE)

  data.frame(id = net$id, toid = net$toid)
}

# Replaces any input stream_order and stream_calculator (RULES B-4) with the
# computed values, one per flowline, on every input row in input row order.
join_stream_order <- function(x, values) {

  x <- select(x, -any_of(c(stream_order, stream_calculator)))

  x <- left_join(x, values, by = "id")

  classify_hy(x)
}

# One row per flowline: id, stream_order, stream_calculator (integer, I-9).
# net holds the connections (id, toid); x the input rows, whose divergence is
# read once per flowline.
stream_order_values <- function(net, x = net) {

  net <- select(st_drop_geometry(net), all_of(c(id, toid)))

  attrs <- NULL
  if (divergence %in% names(x))
    attrs <- distinct(select(st_drop_geometry(x), all_of(c(id, divergence))))

  check_stream_order_divergence(net, attrs,
    accumulate_column_name(divergence, attr(x, "orig_names")))

  out_val <- get_outlet_value(net)

  net$toid <- replace_na(net$toid, out_val)

  # First sort so we have upstream first and outlets last.
  net <- sort_network(net)

  # Now generate a working index against the sorted data.
  index_ids <- make_index_ids(net, mode = "both")

  # will fill in order as we go in this
  order <- rep(1, length(index_ids$from$lengths))
  calc <- rep(1, length(order))

  if (!is.null(attrs)) {
    # a minor path (divergence 2) starts at stream calc 0, carried down it; a
    # missing value no split reads is not a minor path
    div <- attrs$divergence[match(index_ids$to$to_list$id, attrs$id)]
    calc[!is.na(div) & div == 2] <- 0
  }

  for (i in seq_along(index_ids$from$lengths)) {

    l <- index_ids$from$lengths[i]

    # nothing to do if nothing upstream
    if (l > 0) {

      # these are the upstream orders
      orders <- order[index_ids$from$froms[1:l, i]]
      calcs <- calc[index_ids$from$froms[1:l, i]]

      # need to know if all upstream catchments are on a minor path
      # all used to reset calc to order downstream of a confluence with a minor path
      all_calc_zero <- all(calcs == 0)
      # any used to decide whether calc-0 upstream orders are dropped
      any_calc_zero <- any(calcs == 0)
      # calc was set to zero already so can just move on if it's set
      cur_calc <- calc[i]

      # only consider non calc-0 upstream flowlines!
      # this means a large order flowline that is downstream of a
      # diversion will be ignored
      if (any_calc_zero && !all_calc_zero) {
        orders <- orders[!calcs == 0]
      }

      # Need the max upstream order for this work
      # note this is max upstream order that is not
      # downstream of a diversion
      max_order <- max(orders)

      # the core stream order algorithm:
      # if more than one upstream order is the same
      # as the max upstream order, increment by one.
      # otherwise use the max upstream order.
      # calc-0 orders were dropped above, so they never count toward a tie;
      # where every calc is 0 nothing was dropped and there is no increment
      #
      # if current catchment is set as calc 0, we won't mess with incoming order
      if (cur_calc == 0) {
        order[i] <- max_order
        # If combining two of the same max order on the main path
      } else if (length(orders[orders == max_order]) > 1 && !all_calc_zero) {
        order[i] <- max_order + 1
        calc[i] <- order[i]
        # If we are not on a minor path
      } else if (!all_calc_zero) {
        order[i] <- max_order
        calc[i] <- order[i]
        # if we are on a minor path just pass downstream
      } else {
        order[i] <- max_order
        calc[i] <- 0
      }

    }
  }

  tibble(id = index_ids$to$to_list$id, stream_order = as.integer(order),
    stream_calculator = as.integer(calc))
}

# Checks divergence where add_streamorder() reads it, in this order. Text of
# remedies.json keys stream_order_divergence_required,
# flownetwork_attribute_inconsistent, divergence_value_invalid,
# stream_order_divergence_missing, and divergence_coding_invalid (A-10).
# A split is a flowline with more than one downstream connection; only the
# flowlines in the table that leave it carry a divergence, and a connection
# out of the table is the main path where none inside is (RULES B-1).
check_stream_order_divergence <- function(net, attrs, column = divergence) {

  split_row <- net$id %in% net$id[duplicated(net$id)]

  if (any(split_row) && is.null(attrs)) {
    stop("The network has flowlines with more than one downstream flowline and ",
      "no divergence column. add_streamorder() tells the main channel from a ",
      "minor channel (divergence 2) below a divergence (a place where a river ",
      "splits) by reading divergence. A minor channel keeps the order of the ",
      "flowline above it and does not raise the order where it rejoins the ",
      "main channel. Compute divergence with add_divergence(), passing the ids ",
      "of the network's end flowlines as coastal_outlet_ids or ",
      "inland_outlet_ids, and call again.", call. = FALSE)
  }

  if (is.null(attrs)) return(invisible(NULL))

  if (anyDuplicated(attrs$id)) {
    bad <- attrs$id[duplicated(attrs$id)]
    stop_flownetwork_attribute_inconsistent(column,
      unique(attrs$id[attrs$id %in% bad]))
  }

  invalid <- !is.na(attrs$divergence) & !attrs$divergence %in% c(0, 1, 2)

  if (any(invalid)) {
    stop("Column divergence holds a value other than 0, 1, or 2 on these ",
      "flowlines: ", paste(attrs$id[invalid], collapse = ", "), ". The column ",
      "holds 0 on a flowline not below a divergence (a place where a river ",
      "splits), 1 on the main channel below one, and 2 on a minor channel; ",
      "add_streamorder() reads no other value. Recompute divergence with ",
      "add_divergence(), passing the ids of the network's end flowlines as ",
      "coastal_outlet_ids or inland_outlet_ids, and call again.", call. = FALSE)
  }

  inside <- net$toid %in% net$id
  leaving <- net$toid[split_row & inside]

  missing <- attrs$id %in% leaving & is.na(attrs$divergence)

  if (any(missing)) {
    stop("Column divergence has no value on these flowlines, each one of two ",
      "or more flowlines leaving the flowline above it: ",
      paste(attrs$id[missing], collapse = ", "), ". add_streamorder() tells ",
      "the main channel from a minor channel (divergence 2) below a divergence ",
      "(a place where a river splits) by reading divergence. A minor channel ",
      "keeps the order of the flowline above it and does not raise the order ",
      "where it rejoins the main channel. Compute divergence with ",
      "add_divergence(), passing the ids of the network's end flowlines as ",
      "coastal_outlet_ids or inland_outlet_ids, and call again.", call. = FALSE)
  }

  div <- attrs$divergence[match(net$toid, attrs$id)]

  key <- as.character(net$id)
  n_main <- as.vector(tapply(split_row & inside & div != 2, key, sum)[key])
  n_out <- as.vector(tapply(split_row & !inside, key, sum)[key])

  bad <- split_row & (n_main > 1 | (n_main == 0 & n_out == 0))

  if (any(bad)) {
    stop_divergence_coding_invalid(unique(net$toid[bad & inside]))
  }

  invisible(NULL)
}

#' @title Add Streamlevel
#' @description Applies a topological sort and calculates stream level.
#' Algorithm: Terminal level paths are assigned level 1.
#' Paths that terminate at a level 1 are assigned level 2. This pattern is
#' repeated until no paths remain.
#'
#' If a TRUE/FALSE coastal attribute is included, coastal terminal paths
#' begin at 1 and internal terminal paths begin at 4 as is implemented by
#' the NHD stream leveling rules.
#' @inheritParams hy
#' @details
#'
#' Required attributes: `levelpath` and one of `dn_levelpath`, `toid` (`downmain` if `id` repeats), or node topology
#'
#' @param coastal character attribute name containing a logical flag
#' indicating if a given terminal catchment flows to the coast or is an
#' inland sink. If no coastal flag is included, all terminal paths are
#' assumed to be coastal.
#'
#' @returns data,frame containing added `stream_level` attribute
#' @export
#' @name add_streamlevel
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' x <- add_toids(x)
#'
#' x <- dplyr::rename(x, orig_stream_level = StreamLeve)
#'
#' y <- add_streamlevel(x)
#'
#' plot(sf::st_geometry(y), lwd = y$stream_level, col = "blue")
#'
#' x$coastal <- rep(FALSE, nrow(x))
#'
#' y <- add_streamlevel(x, coastal = "coastal")
#'
#' unique(y$stream_level)
#'
#' x$coastal[!x$Hydroseq == min(x$Hydroseq)] <- TRUE
#'
#' y <- add_streamlevel(x)
#'
#' unique(y$stream_level)
#'
add_streamlevel <- function(x, coastal = NULL) {
  UseMethod("add_streamlevel")
}

#' @name add_streamlevel
#' @export
add_streamlevel.data.frame <- function(x, coastal = NULL) {
  hy_as_dataframe(x, "add_streamlevel", coastal = coastal)
}

#' @name add_streamlevel
#' @export
add_streamlevel.hy <- function(x, coastal = NULL) {

  # levelpath and dn_levelpath are read wherever the table carries them
  if (all(c(levelpath, dn_levelpath) %in% names(x))) {
    return(stream_level_values(x, coastal))
  }

  hy_classify_and_redispatch(x, "add_streamlevel", "hy_leveled",
    hy_guidance_leveled, coastal = coastal)
}

# The hy_node and hy_flownetwork methods are registered with no Rd page, so
# docstrings.json gains no entries for them.
#' @export
#' @noRd
add_streamlevel.hy_node <- function(x, coastal = NULL) {

  if (all(c(levelpath, dn_levelpath) %in% names(x))) {
    return(stream_level_values(x, coastal))
  }

  # without dn_levelpath, toid gives it (RULES B-3, via add_toids)
  if (levelpath %in% names(x)) {
    return(hy_node_to_topo(x, "add_streamlevel", coastal = coastal))
  }

  stop_needs_leveled("add_streamlevel", x)
}

#' @name add_streamlevel
#' @export
add_streamlevel.hy_topo <- function(x, coastal = NULL) {

  if (!levelpath %in% names(x)) {
    stop_needs_leveled("add_streamlevel", x)
  }

  stream_level_values(x, coastal)
}

#' @name add_streamlevel
#' @export
add_streamlevel.hy_leveled <- function(x, coastal = NULL) {

  add_streamlevel.hy_topo(x, coastal)
}

#' @export
#' @noRd
add_streamlevel.hy_flownetwork <- function(x, coastal = NULL) {

  # Text of remedies.json key dn_levelpath_required (A-10). With downmain,
  # dn_levelpath is the levelpath of the downmain toid (RULES B-1).
  if (levelpath %in% names(x) && !any(c(dn_levelpath, downmain) %in% names(x))) {
    stop("add_streamlevel() reads dn_levelpath, the levelpath of each ",
      "flowline's main downstream flowline, and the network has neither ",
      "dn_levelpath nor downmain to take it from. Some flowlines have more ",
      "than one toid at a divergence (a place where a river splits), so toid ",
      "does not say which is the main channel. Add dn_levelpath (NHDPlus ",
      "DnLevelPat, the levelpath, or main river path, downstream) from the ",
      "source data; or, if this table came from to_flownetwork(), call ",
      "add_streamlevel() on the table before that call.",
      call. = FALSE)
  }

  add_streamlevel.hy_topo(x, coastal)
}

# Writes stream_level (integer, I-9) on every input row from its levelpath,
# replacing an input stream_level (RULES B-4), in input row order (D-14).
# dn_levelpath is read where the table carries it; otherwise it is the
# levelpath of each flowline's toid, a toid outside the table being terminal
# (I-4). A levelpath's downstream levelpath is the one value its rows give
# other than itself; a value that is not a levelpath in the table, or a
# missing one, is terminal (I-4, I-5), and a levelpath whose rows give only
# itself is terminal, as where a table ends partway along a level path
# (RULES B-1). Input columns are returned unchanged (RULES B-2).
stream_level_values <- function(x, coastal = NULL) {

  coastal_given <- coastal

  if (!is.null(coastal)) {
    coastal <- align_name_char(coastal)

    if (!coastal %in% names(x)) {
      stop("coastal attribute ", coastal_given, " must be in x", call. = FALSE)
    }
  }

  x <- select(x, -any_of(stream_level))

  if (nrow(x) == 0) {
    x[[stream_level]] <- integer()
    return(classify_hy(x))
  }

  net <- st_drop_geometry(x)

  ids <- if (id %in% names(net)) net[[id]] else seq_len(nrow(net))

  lp <- net[[levelpath]]

  dn <- if (dn_levelpath %in% names(net)) {
    net[[dn_levelpath]]
  } else if (downmain %in% names(net)) {
    # the toid of each flowline's downmain row (RULES B-1)
    main <- net[[downmain]] %in% TRUE
    main_toid <- net[[toid]][main][match(net[[id]], net[[id]][main])]
    lp[match(main_toid, net[[id]])]
  } else {
    lp[match(net[[toid]], net[[id]])]
  }

  is_coastal <- NULL
  if (!is.null(coastal)) {
    is_coastal <- check_coastal_flag(net[[coastal]], ids, coastal_given)
  }

  # rows that leave their levelpath; TRUE in out_row where they leave the
  # table (terminal)
  out_row <- is.na(dn) | !dn %in% lp
  leave <- out_row | dn != lp

  check_stream_level_levelpath(lp, dn, ids, out_row, leave)

  paths <- unique(lp)

  down <- paths
  down[] <- NA
  hit <- leave & !out_row
  down[match(lp[hit], paths)] <- dn[hit]

  start <- rep(1L, length(paths))

  if (!is.null(is_coastal)) {
    # a terminal levelpath reads the flag on its rows that reach the
    # terminal, or on every row where none does; where those rows disagree
    # the call stops, naming the levelpath (RULES B-2)
    read <- lp %in% paths[is.na(down)] & (out_row | !lp %in% lp[out_row])
    coast <- tapply(is_coastal[read], as.character(lp[read]), any)
    inland <- tapply(!is_coastal[read], as.character(lp[read]), any)

    check_coastal_agree(paths, names(coast)[coast & inland], coastal_given,
      ids, lp, read)

    start[!coast[as.character(paths)] %in% TRUE] <- 4L
  }

  l <- data.frame(id = paths, toid = down)
  l$toid[is.na(l$toid)] <- get_outlet_value(l)

  # Text of remedies.json key levelpath_cycle (A-10): levelpaths that drain
  # back into themselves through dn_levelpath, by value in the order of each
  # one's first row (RULES B-2).
  cycle <- check_cycles_internal(l)

  if (!isTRUE(cycle)) {
    stop("These levelpaths drain back into themselves: following dn_levelpath ",
      "from one returns to it, so add_streamlevel() cannot give them a stream ",
      "level: ", paste(unique(cycle$id), collapse = ", "), ". Correct ",
      "dn_levelpath on their flowlines, or recompute levelpath with ",
      "add_levelpaths() on the network without its dn_levelpath column, and ",
      "call again.", call. = FALSE)
  }

  # each levelpath takes the level of the one it drains to plus 1, one stream
  # level per pass; no sort, whose index grows with the largest tributary
  # count (issue 113)
  d <- match(down, paths)
  level <- start
  todo <- which(!is.na(d))
  level[todo] <- NA

  while (length(todo)) {
    set <- !is.na(level[d[todo]])
    level[todo[set]] <- level[d[todo[set]]] + 1L
    todo <- todo[!set]
  }

  x[[stream_level]] <- as.integer(level[match(lp, paths)])

  classify_hy(x)
}

# Text of remedies.json key flag_value_not_binary (A-10): coastal is a flag
# (RULES B-1, B-4), read as 0/1 or TRUE/FALSE on every row.
check_coastal_flag <- function(v, ids, column) {

  bad <- if (is.logical(v) || is.numeric(v)) {
    which(is.na(v) | !v %in% c(0, 1))
  } else {
    seq_along(v)
  }

  if (length(bad)) {
    stop("Flag column ", column,
      " holds a value other than 0 or 1 (TRUE or FALSE) on these rows: ",
      paste(unique(ids[bad]), collapse = ", "),
      ". A flag is true or false on every row, and a missing value is neither. ",
      "Recode those values and call again.", call. = FALSE)
  }

  v == 1
}

# Text of remedies.json key coastal_flag_inconsistent (A-10): the coastal
# flag read for one terminal levelpath holds one value (RULES B-2), the
# levelpaths named by value in the order of each one's first row.
check_coastal_agree <- function(paths, mixed, column, ids, lp, read) {

  bad <- paths[as.character(paths) %in% mixed]

  if (length(bad)) {
    rows <- unique(ids[read & as.character(lp) %in% mixed])

    stop("Flag column ", column, " is true on some and false on other ",
      "flowlines read for each of these terminal levelpaths: ",
      paste(bad, collapse = ", "), " (flowlines ", paste(rows, collapse = ", "),
      "). A terminal levelpath (a main river path ",
      "that drains to no other levelpath in the table) starts at stream level ",
      "1 where it reaches the coast and 4 where it ends inland. The flag is ",
      "read on its flowlines whose dn_levelpath is missing or names no ",
      "levelpath in the table, or on all its flowlines where none is, so ",
      "those flowlines carry one value. Set the flag to one value on the ",
      "flowlines read for each listed levelpath, or correct the missing or ",
      "wrong dn_levelpath that makes a flowline partway along it read as ",
      "terminal, and call again.",
      call. = FALSE)
  }

  invisible(NULL)
}

# Text of remedies.json keys stream_level_levelpath_missing and
# dn_levelpath_inconsistent (A-10), naming the flowlines by id (RULES B-1,
# B-2). A missing dn_levelpath, and one naming no levelpath in the table, read
# as terminal (I-4, I-5), so they are one reading. out_row and leave come from
# stream_level_values().
check_stream_level_levelpath <- function(lp, dn, ids, out_row, leave) {

  no_lp <- is.na(lp)

  if (any(no_lp)) {
    stop("Column levelpath has no value on these flowlines: ",
      paste(unique(ids[no_lp]), collapse = ", "), ". add_streamlevel() gives every ",
      "flowline the stream level (1 on a river reaching the coast, rising by 1 ",
      "into each tributary) of the levelpath (main river path) it lies on, so ",
      "each flowline needs a levelpath. Compute levelpath with ",
      "add_levelpaths() and call again.", call. = FALSE)
  }

  to <- as.character(dn)
  to[out_row] <- NA_character_

  pairs <- unique(data.frame(lp = as.character(lp[leave]), to = to[leave]))
  bad <- leave & as.character(lp) %in% pairs$lp[duplicated(pairs$lp)]

  if (any(bad)) {
    stop("Each main river path (levelpath) drains into one other levelpath or ",
      "ends. On these flowlines, one levelpath drains into more than one: ",
      paste(unique(ids[bad]), collapse = ", "), ". Recompute levelpath with ",
      "add_levelpaths() on the network without dn_levelpath, then call again.",
      call. = FALSE)
  }

  invisible(NULL)
}
