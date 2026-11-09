#' @title Make Node Topology from Edge Topology
#' @description creates a node topology table from an edge topology
#' @inheritParams hy
#' @details
#'
#' Required attributes: `id`, `toid`
#'
#' @param add_div A table, or TRUE. A table of diverted paths to add;
#' its first two columns are read as id and toid, whatever their names. If TRUE, the network will be interpreted as
#' a directed acyclic graph with downstream diversions included in the edge
#' topology. In R, the table is a data.frame.
#' @param add logical if TRUE, node topology will be added to the network in
#' return.
#' @returns data.frame containing id, fromnode, and tonode attributes or all
#' attributes provided with fromnode and tonode added. With `add_div` TRUE,
#' toid, upmain, and downmain, which describe connections rather than
#' flowlines, are dropped. In R, id is the first column and fromnode and
#' tonode follow it, after toid where toid is kept.
#'
#' If `add_div` is a data.frame, will also add a `divergence` attribute where the
#' provided diverted paths are assigned value 2, existing main paths that
#' emanate from a divergence are assigned value 1, and all other paths
#' are assigned value 0.
#'
#' @seealso [hy_topo], [hy_node], [add_toids()]
#' @export
#' @name make_node_topology
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' y <- dplyr::select(add_toids(x), -ToNode, -FromNode)
#'
#' y <- make_node_topology(y)
#'
#' # just the divergences which have unique fromids in x but don't in new hope.
#' div <- add_toids(dplyr::select(x, COMID, FromNode, ToNode),
#'   return_dendritic = FALSE)
#' div <- div[div$toid %in%
#'   x$COMID[x$Divergence == 2], ]
#'
#' y <- dplyr::select(add_toids(x), -ToNode, -FromNode)
#'
#' y <- make_node_topology(y, add_div = div)
#'
make_node_topology <- function(x, add_div = NULL, add = TRUE) {
  UseMethod("make_node_topology")
}

#' @name make_node_topology
#' @export
make_node_topology.data.frame <- function(x, add_div = NULL, add = TRUE) {

  x <- hy(x)

  orig_names <- attr(x, "orig_names")

  x <- make_node_topology(x, add_div, add)

  if (inherits(x, "hy")) {
    attr(x, "orig_names") <- orig_names
    if (!inherits(x, "hy")) class(x) <- c("hy", class(x))
    hy_reverse(x)
  } else {
    x
  }

}

#' @name make_node_topology
#' @export
make_node_topology.hy <- function(x, add_div = NULL, add = TRUE) {
  hy_classify_and_redispatch(x, "make_node_topology", "hy_topo",
    hy_guidance_topo, add_div = add_div, add = add)
}

#' @name make_node_topology
#' @export
make_node_topology.hy_node <- function(x, add_div = NULL, add = TRUE) {
  stop_node_topology_present(x)
}

#' @name make_node_topology
#' @export
make_node_topology.hy_flownetwork <- function(x, add_div = NULL, add = TRUE) {
  make_node_topology.hy_topo(x, add_div, add)
}

#' @name make_node_topology
#' @importFrom dplyr coalesce if_else
#' @export
make_node_topology.hy_topo <- function(x, add_div = NULL, add = TRUE) {

  check_names(x, c(id, toid), "make_node_topology")

  if (isFALSE(add_div)) add_div <- NULL

  if (any(c(fromnode, tonode) %in% names(x))) stop_node_topology_present(x)

  hy_g <- get_hyg(x, add, id)

  orig_names <- attr(x, "orig_names")

  x <- st_drop_geometry(x)

  if (length(unique(x$id)) != nrow(x) || isTRUE(add_div)) {
    if (!isTRUE(add_div)) {
      stop("This network repeats id, one row per downstream connection, and ",
        "add_div is not TRUE. make_node_topology() reads such a table only ",
        "as a network that keeps every downstream connection. Call again ",
        "with add_div = TRUE.", call. = FALSE)
    }

    out <- make_nondendritic_topology(x)

    if (add) {

      # toid, upmain, and downmain describe a connection, not a flowline;
      # every other column holds one value per flowline.
      x <- select(x, -any_of(c(toid, upmain, downmain))) |>
        distinct()

      # named in output row order, the order of each id's first row, with
      # the first column in input order whose rows disagree (remedies.json
      # key node_topology_rows_differ, A-10)
      if (anyDuplicated(x$id)) {
        for (col in setdiff(names(x), id)) {
          one <- distinct(x[c(id, col)])
          bad <- one$id[duplicated(one$id)]
          if (!length(bad)) next

          column <- accumulate_column_name(col, orig_names)

          stop("These flowlines carry more than one value of ", column,
            " across their rows: ", paste(unique(one$id[one$id %in% bad]), collapse = ", "),
            ". The result has one row per flowline, so every row of one id ",
            "must hold the same value. Give every row of each listed id the ",
            "same ", column, ", from the source data, or drop the column, and ",
            "call again.", call. = FALSE)
        }
      }

      x <- left_join(out, x, by = "id")

      rm(out)

      if (!is.null(hy_g)) {
        x <- sf::st_sf(left_join(x, hy_g, by = id))
      }

      orig_names <- attr(x, "orig_names")

      x <- x[, c(id, fromnode, tonode,
        names(x)[!names(x) %in% c(id, fromnode, tonode)])]

      attr(x, "orig_names") <- orig_names

      x <- classify_hy(x)

      return(x)
    }

    return(classify_hy(out))

  } else {

    # NA toid and toid-not-in-id are valid outlet markers under the
    # is_outlet() rule, so no validation of toid values is needed here.
    x <- sort_network(x)

    head_count <- nrow(x)
    head_nodes <- seq_len(head_count)

    x$fromnode <- head_nodes

    x <- left_join(x, select(x, all_of(c(id = id, tonode = fromnode))),
      by = c(toid = id))

    outlets <- is_outlet(x)

    # seed outlet tonodes above every assigned node, else they collide with fromnodes
    if (any(outlets)) {
      nxt <- max(c(x$fromnode, x$tonode), na.rm = TRUE)
      x$tonode[outlets] <- seq(nxt + 1L, nxt + sum(outlets))
    }

    if (!is.null(add_div)) {
      # we need to get the node the divergences upstream neighbor goes to
      # first get the new outlet nodes for our old ids
      add_div <- st_drop_geometry(add_div[, 1:2])
      names(add_div)[1:2] <- c(id, toid)
      add_div <- left_join(select(add_div, all_of(c(id, toid))),
        select(x, all_of(c(id, tonode))), by = id)

      # A diverted flowline d starts where its upstream flowlines end. They
      # must all end at one node, and every flowline ending there must drain
      # to d, else no fromnode keeps every connection to d and adds none.
      known <- add_div[!is.na(add_div$tonode) & add_div$toid %in% x$id, ]
      ups <- distinct(rbind(
        data.frame(id = known$id, toid = known$toid),
        data.frame(id = x$id, toid = x$toid)[x$toid %in% known$toid, ]))
      ups$tonode <- x$tonode[match(ups$id, x$id)]
      cand <- distinct(ups[, c(toid, tonode)])
      ends <- merge(cand, data.frame(end_id = x$id, tonode = x$tonode), by = tonode)
      extra <- ends$toid[!paste(ends$end_id, ends$toid, sep = "\u001f") %in%
        paste(ups$id, ups$toid, sep = "\u001f")]
      conflict <- x$id[x$id %in% c(cand$toid[duplicated(cand$toid)], extra)]
      if (length(conflict)) stop_add_div_unrepresentable(conflict)

      # A row toid already holds is a main connection, not a diverted one, so
      # it neither codes its downstream flowline 2 nor makes a divergence.
      held <- paste(add_div$id, add_div$toid, sep = "\u001f") %in%
        paste(x$id, x$toid, sep = "\u001f")
      div2 <- add_div$toid[!held]
      div1 <- x$toid[x$id %in% add_div$id[!held]]

      # now join upstream renaming the tonode to fromnode
      x <- left_join(x, select(add_div, all_of(c(toid = toid, new_fromnode = tonode))),
        by = c(id = toid))

      x <- mutate(x, fromnode = coalesce(.data$new_fromnode, .data$fromnode))

      x <- select(x, -all_of("new_fromnode"))

      x <- distinct(x)

      x <- mutate(x, divergence = if_else(.data$id %in% div2, 2L,
        if_else(.data$id %in% div1, 1L, 0L)))
    }
  }
  if (add && !isTRUE(add_div)) {

    if (!is.null(hy_g)) {
      x <- sf::st_sf(left_join(x, hy_g, by = id))
    }

    x <- x[, c(id, toid, fromnode, tonode,
      names(x)[!names(x) %in% c(id, toid, fromnode, tonode)])]

    classify_hy(x)

  } else {

    x <- select(x, all_of(c(id, fromnode, tonode)))

    x

  }
}

#' @param unrepresentable function called with the ids no fromnode can start;
#' each caller stops with the text of its own remedies.json key (A-10).
#' @importFrom data.table setorderv
#' @noRd
make_nondendritic_topology <- function(x,
  unrepresentable = stop_node_topology_unrepresentable) {

  ids <- unique(x$id)
  ids_chr <- as.character(ids)

  # Connections inside the table (toid an id, I-4), compared as text so the
  # grouping below is the same for integer and character identifiers.
  dt <- data.table(fromid = as.character(x$id), toid = as.character(x$toid))
  dt <- dt[!is.na(dt$toid) & dt$toid %in% ids_chr]

  # Flowlines that drain to the same set of flowlines end at one node. The
  # set is keyed by its members in byte order (D-1); the separator cannot
  # occur in an identifier read from a table.
  setorderv(dt, c("fromid", "toid"))
  keyed <- dt[, list(key = paste(toid, collapse = "\u001f")), by = "fromid"]

  key <- keyed$key[match(ids_chr, keyed$fromid)]

  # A flowline whose every connection leaves the table ends at a node of its
  # own, so two terminal flowlines never share one.
  key[is.na(key)] <- paste0("\u001e", ids_chr[is.na(key)])

  # Nodes are numbered from 1 in the order their first flowline takes in
  # identifier byte order, so the numbers do not depend on row order (D-7).
  ord <- order(id_byte_rank(ids))

  tonode <- integer(length(ids))
  tonode[ord] <- match(key[ord], unique(key[ord]))

  # Every flowline that drains to one flowline must end at the same node,
  # else no fromnode keeps every connection to it and adds none.
  ends <- unique(data.table(id = dt$toid, node = tonode[match(dt$fromid, ids_chr)]))
  conflict <- ids[ids_chr %in% ends$id[duplicated(ends$id)]]
  if (length(conflict)) unrepresentable(conflict)

  fromnode <- ends$node[match(ids_chr, ends$id)]

  # Headwaters start at nodes of their own, numbered after every tonode in
  # identifier byte order.
  hw <- ord[is.na(fromnode[ord])]
  fromnode[hw] <- max(c(0L, tonode)) + seq_along(hw)

  out <- data.frame(id = ids, fromnode = as.integer(fromnode),
    tonode = as.integer(tonode))

  if (inherits(x, "hy")) {
    class(out) <- c("hy", class(out))
    attr(out, "orig_names") <- attr(x, "orig_names")
  }

  out
}

stop_node_topology_present <- function(x) {

  hy_representation_error("This network already gives each flowline the ",
    "junction points (nodes) at its upstream and downstream ends in fromnode ",
    "and tonode; make_node_topology() only builds them from toid. Use the ",
    "network as it is, or drop fromnode and tonode to rebuild them from toid.",
    call. = FALSE)
}

stop_node_topology_unrepresentable <- function(ids) {

  stop("No junction point (node) can start these flowlines without dropping ",
    "a connection to them or adding one: ", paste(ids, collapse = ", "),
    ". A node joins every flowline that ends at it to every flowline that ",
    "starts at it, and the flowlines draining to each listed flowline also ",
    "drain to different other flowlines, so a node table cannot hold these ",
    "connections, though the network may be a true account of the river. ",
    "Keep the network as an id/toid table: sort_network() takes it as is, and ",
    "add_levelpaths() and accumulate_downstream() take it once it has a ",
    "divergence column, accumulate_downstream() with total left at its default.",
    call. = FALSE)
}

stop_add_div_unrepresentable <- function(ids) {

  stop("No junction point (node) can start these flowlines without dropping ",
    "a connection to them or adding one: ", paste(ids, collapse = ", "),
    ". A node joins every flowline that ends at it to every flowline that ",
    "starts at it, so the flowlines draining to a listed flowline, through ",
    "toid or add_div, must end at one node, and every flowline ending there ",
    "must drain to it. Where add_div leaves out a flowline that ends at the ",
    "same junction as one it lists, add that row, as to_flownetwork() gives ",
    "it from fromnode and tonode; otherwise correct the toid or add_div rows ",
    "into the listed flowlines. Then call again.",
    call. = FALSE)
}
