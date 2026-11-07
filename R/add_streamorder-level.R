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

  check_stream_order_divergence(net, attrs)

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
      # any used to control whether to increment or not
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
      # do not increment if one or more calcs are 0
      #
      # if current catchment is set as calc 0, we won't mess with incoming order
      if (cur_calc == 0) {
        order[i] <- max_order
        # If combining two of the same max order AND we are not below a minor path
      } else if (length(orders[orders == max_order]) > 1 && !any_calc_zero) {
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
check_stream_order_divergence <- function(net, attrs) {

  split_row <- net$id %in% net$id[duplicated(net$id)]

  if (any(split_row) && is.null(attrs)) {
    stop("The network has flowlines with more than one downstream flowline and ",
      "no divergence column. add_streamorder() tells the main channel from a ",
      "minor channel (divergence 2) below a divergence (a place where a river ",
      "splits) by reading divergence. A minor channel keeps the order of the ",
      "flowline above it and does not raise the order where it rejoins the ",
      "main channel. Compute divergence with add_divergence() and call again.",
      call. = FALSE)
  }

  if (is.null(attrs)) return(invisible(NULL))

  if (anyDuplicated(attrs$id)) {
    stop("These flowlines carry more than one value of divergence or ",
      "levelpath across their rows: ",
      paste(unique(attrs$id[duplicated(attrs$id)]), collapse = ", "),
      ". Both describe a flowline, so every row of one id holds the same ",
      "value. Correct those rows and call again.", call. = FALSE)
  }

  invalid <- !is.na(attrs$divergence) & !attrs$divergence %in% c(0, 1, 2)

  if (any(invalid)) {
    stop("Column divergence holds a value other than 0, 1, or 2 on these ",
      "flowlines: ", paste(attrs$id[invalid], collapse = ", "), ". The column ",
      "codes a flowline not below a divergence (a place where a river splits) ",
      "0, the main channel below one 1, and a minor channel 2; ",
      "add_streamorder() reads no other value. Recompute divergence with ",
      "add_divergence() and call again.", call. = FALSE)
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
      "add_divergence() and call again.", call. = FALSE)
  }

  div <- attrs$divergence[match(net$toid, attrs$id)]

  key <- as.character(net$id)
  n_main <- as.vector(tapply(split_row & inside & div != 2, key, sum)[key])
  n_out <- as.vector(tapply(split_row & !inside, key, sum)[key])

  bad <- split_row & (n_main > 1 | (n_main == 0 & n_out == 0))

  if (any(bad)) {
    stop("Where a flowline splits, exactly one downstream flowline is the main ",
      "path (divergence other than 2) and the rest are minor paths (divergence ",
      "2). On these rows the split has no main path or more than one: ",
      paste(unique(net$toid[bad & inside]), collapse = ", "),
      ". Recompute divergence with add_divergence() and call again.",
      call. = FALSE)
  }

  invisible(NULL)
}

#' @title Add Streamlevel
#' @description Applies a topological sort and calculates stream level.
#' Algorithm: Terminal level paths are assigned level 1 (see note 1).
#' Paths that terminate at a level 1 are assigned level 2. This pattern is
#' repeated until no paths remain.
#'
#' If a TRUE/FALSE coastal attribute is included, coastal terminal paths
#' begin at 1 and internal terminal paths begin at 4 as is implemented by
#' the NHD stream leveling rules.
#' @inheritParams hy
#' @details
#'
#' Required attributes: `levelpath`, `dn_levelpath`
#'
#' @param coastal character attribute name containing a logical flag
#' indicating if a given terminal catchment flows to the coast of is an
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

  if (all(c(levelpath, dn_levelpath) %in% names(x)))
    return(add_streamlevel.hy_leveled(x, coastal))

  hy_classify_and_redispatch(x, "add_streamlevel", "hy_leveled",
    hy_guidance_leveled, coastal = coastal)
}

#' @name add_streamlevel
#' @export
add_streamlevel.hy_topo <- function(x, coastal = NULL) {

  if (all(c(levelpath, dn_levelpath) %in% names(x)))
    return(add_streamlevel.hy_leveled(x, coastal))

  hy_dispatch_error("add_streamlevel", "hy_leveled", x,
    "Use add_levelpaths() to add levelpath attributes.")
}

#' @name add_streamlevel
#' @export
add_streamlevel.hy_leveled <- function(x, coastal = NULL) {

  check_names(x, c(levelpath, dn_levelpath), "add_streamlevel")

  x$dn_levelpath <- replace_na(x$dn_levelpath, 0)

  net <- select(st_drop_geometry(x), any_of(c(levelpath, dn_levelpath, coastal)))

  l <- net |>
    filter(.data$levelpath != .data$dn_levelpath) |>
    rename(id = "levelpath",
      toid = "dn_levelpath") |>
    sort_network() |>
    distinct()

  l <- l[rev(seq_len(nrow(l))), ]

  l$level <- rep(0, nrow(l))

  l$level[is_outlet(l)] <- 1

  if (!is.null(coastal) && coastal %in% names(l)) {
    l$level[l$level == 1 & !l[[coastal]]] <- 4
  }

  id <- l$id
  toid <- l$toid
  level <- l$level

  toids <- match(toid, id)

  # walk the network from bottom path up
  for (i in seq_along(id)) {
    if (!is.na(toids[i])) {

      level[i] <- # level at current
        level[toids[i]] + 1 # level of downstream + 1

    }
  }

  x <- left_join(x, tibble(levelpath = id, stream_level = level), by = "levelpath")

  classify_hy(x)

}
