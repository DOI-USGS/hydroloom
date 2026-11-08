#' Subset Network
#' @description Subsets a network to features upstream of a given outlet.
#' For non-dendritic networks, the function identifies flowpaths connected
#' to the upstream basin via fromnode/tonode that are not reachable by
#' upstream navigation alone. This is useful for networks where an upstream
#' navigation returns a basin that contains a nested basin (closed or intersecting)
#' connected through diversions. If \code{only_up} is \code{FALSE}, those
#' nested basins are captured by navigating downstream from missed diversions
#' to find their outlets, then navigating upstream from those outlets.
#'
#' Note: If a diversion leaves a basin entirely, the subset will include the
#' entire basin upstream of where the diversion terminates. this function
#' will return both closed basins and intersecting basins.
#'
#' @inheritParams hy
#' @param outlet identifier of the outlet flowpath, or several, to subset
#' upstream from. With several, the subset holds every flowpath that any one
#' of them returns alone.
#' @param only_up logical if \code{TRUE}, only upstream navigation is used and
#' any missed diversion connections are disconnected. If \code{FALSE} (default),
#' nested endorheic basins reachable through diversions are also included.
#' @details
#'
#' Required attributes: `id`, `fromnode`, `tonode`
#'
#' @returns data.frame subset of \code{x} containing flowpaths upstream of
#' the outlet.
#'
#' Note: if "toid" is included in the input, it will be returned without modification.
#' This may result in one or more "toid" entries that contain ids that are not part
#' of the subset.
#'
#' @name subset_network
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' sub <- subset_network(x, 8893420)
#'
#' nrow(sub)
#'
subset_network <- function(x, outlet, only_up = FALSE) {
  UseMethod("subset_network")
}

#' @name subset_network
#' @export
subset_network.data.frame <- function(x, outlet, only_up = FALSE) {
  hy_as_dataframe(x, "subset_network", outlet = outlet, only_up = only_up)
}

#' @name subset_network
#' @export
subset_network.hy <- function(x, outlet, only_up = FALSE) {

  # not hy_classify_and_redispatch(): its guidance text gives way to the
  # catalog key needs_node_topology (A-10)
  x <- classify_hy(x)

  if (identical(hy_network_type(x), "hy"))
    stop_needs_node_topology("subset_network", x)

  subset_network(x, outlet, only_up)
}

#' @name subset_network
#' @export
subset_network.hy_topo <- function(x, outlet, only_up = FALSE) {

  # not hy_topo_to_node(): its guidance text gives way to the catalog key
  # needs_node_topology (A-10)
  x <- as_hy_node(x)

  if (!inherits(x, "hy_node"))
    stop_needs_node_topology("subset_network", x)

  subset_network.hy_node(x, outlet, only_up)
}

# A flownetwork that carries fromnode and tonode runs the node body on its
# own toid, as a hy_topo that carries them does.
#' @name subset_network
#' @export
subset_network.hy_flownetwork <- function(x, outlet, only_up = FALSE) {

  if (!all(c(fromnode, tonode) %in% names(x)))
    stop_needs_node_topology("subset_network", x)

  subset_network.hy_node(x, outlet, only_up)
}

#' @name subset_network
#' @export
subset_network.hy_node <- function(x, outlet, only_up = FALSE) {

  check_names(x, c(id, fromnode, tonode), "subset_network")

  absent <- unique(outlet[!outlet %in% x$id])
  if (length(absent)) {
    stop("These outlets are not ids in the network: ", paste(absent, collapse = ", "),
      ". Every outlet must be the id of a flowline in it; pass values of id as outlets.",
      call. = FALSE)
  }

  hy_g <- get_hyg(x, add = TRUE, id = id)

  x <- st_drop_geometry(x)

  leave_toid <- toid %in% names(x)

  # every connection the nodes give, divergence or not
  if (!leave_toid) x <- add_toids(x, return_dendritic = FALSE)

  index_ids <- make_index_ids(x, mode = "both")

  # each outlet alone, then together: an outlet upstream of another does not
  # take the flowlines starting where it ends from the other's subset
  each <- lapply(unique(outlet), subset_kept, x = x, index_ids = index_ids,
    only_up = only_up)

  kept <- unique(unlist(lapply(each, `[[`, "kept")))

  if (only_up) {

    missed <- unique(unlist(lapply(each, `[[`, "missed")))

    message("disconnecting ", sum(!missed %in% kept), " missed diversion(s)")

  }

  result <- x[x$id %in% kept, ]

  if (!leave_toid)
    result <- select(result, -all_of(toid))

  result <- distinct(result)

  result <- put_hyg(result, hy_g)

  result
}

# The kept flowlines of one outlet and the missed diversions of its first
# pass (algorithms/subset_network.md, Postconditions).
subset_kept <- function(outlet, x, index_ids, only_up) {

  outlet_tonode <- x$tonode[x$id %in% outlet]

  # a missing fromnode starts at no node, as in add_toids()
  missed_of <- function(kept) {
    in_kept <- x$id %in% kept
    unique(x$id[!in_kept &
                  !is.na(x$fromnode) &
                  x$fromnode %in% x$tonode[in_kept] &
                  !x$fromnode %in% outlet_tonode])
  }

  kept <- unlist(navigate_network_dfs(index_ids$from, outlet, "up"))

  first_missed <- missed <- missed_of(kept)

  while (!only_up && length(missed) > 0) {

    down <- unlist(navigate_network_dfs(index_ids$to, missed, "down"))

    terminals <- unique(x$id[is_outlet(x) & x$id %in% down])

    kept <- union(kept, unlist(navigate_network_dfs(index_ids$from, terminals, "up")))

    missed <- missed_of(kept)
  }

  list(kept = kept, missed = first_missed)
}

# Representation stop for subset_network(), add_divergence(), and
# add_return_divergence(): text from remedies.json key needs_node_topology
# (A-10).
stop_needs_node_topology <- function(fn_name, x) {

  hy_representation_error(fn_name, "() follows the junction points (nodes) at ",
    "the upstream and downstream ends of each flowline, fromnode and tonode, ",
    "and this network (class: ", hy_network_type(x), ") has no such columns, ",
    "or gives a flowline more than one row without toid. All rows are ",
    "affected. Build fromnode and tonode from toid with make_node_topology() ",
    "(add_div = TRUE where an id repeats), or add them from the source data; ",
    "where a node table repeats a flowline's row, keep one row per id. Then ",
    "call again.",
    call. = FALSE)
}
