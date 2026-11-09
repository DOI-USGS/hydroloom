#' Sort Network
#' @description given a network with an id and and toid, returns a sorted
#' and potentially split set of output. Sort is from top to bottom so
#' traversing the response from top to bottom will go from upstream to
#' downstream.
#'
#' Can also be used as a very fast implementation of upstream
#' with tributaries navigation. The full network from each
#' outlet is returned in sorted order.
#'
#' If a network includes diversions, all flowlines downstream of
#' the diversion are visited prior to continuing upstream. See
#' note on the `outlets` parameter for implications of this
#' implementation detail.
#'
#' @export
#' @inheritParams hy
#' @details
#'
#' Required attributes: `id`, `toid`
#'
#' @param split logical if TRUE, the result will be split into
#' independent networks identified by the id of their outlet. The
#' outlet id of each independent network is added as a "terminal_id"
#' attribute.
#' @param outlets the same type as `id`. if specified, only the network
#' emanating from these outlets will be considered and returned.
#' NOTE: If outlets does not include all outlets from a given
#' network containing diversions, a partial network may be returned.
#' @returns data.frame containing a topologically sorted version
#' of the requested network and optionally a terminal id.
#' @name sort_network
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' g <- add_toids(x)
#'
#' head(g <- sort_network(g))
#'
#' g$topo_sort <- nrow(g):1
#'
#' plot(g['topo_sort'])
#'
#' g <- add_toids(x, return_dendritic = FALSE)
#'
#' g <- sort_network(g)
#'
#' g$topo_sort <- nrow(g):1
#'
#' plot(g['topo_sort'])
#'
sort_network <- function(x, split = FALSE, outlets = NULL) {
  UseMethod("sort_network")
}

#' @name sort_network
#' @export
#'
sort_network.data.frame <- function(x, split = FALSE, outlets = NULL) {
  hy_as_dataframe(x, "sort_network", split = split, outlets = outlets)
}

#' @name sort_network
#' @export
sort_network.hy <- function(x, split = FALSE, outlets = NULL) {
  hy_classify_and_redispatch(x, "sort_network", "hy_topo", hy_guidance_topo,
    split = split, outlets = outlets)
}

#' @name sort_network
#' @export
sort_network.hy_node <- function(x, split = FALSE, outlets = NULL) {
  hy_node_to_topo(x, "sort_network", split = split, outlets = outlets)
}

#' Topological sort implementation
#' @description Shared algorithm body for sort_network. Works on any data.frame
#' with id and toid columns (including non-unique id). Uses make_index_ids_impl()
#' to avoid S3 dispatch loops.
#' @param x data.frame with id, toid columns (geometry already dropped)
#' @param split logical
#' @param outlets optional outlet ids
#' @returns sorted data.frame (no class stamp, no geometry)
#' @noRd
sort_network_impl <- function(x, split = FALSE, outlets = NULL) {

  # D3-154: every outlet must be an id, zero-row input included
  absent <- unique(outlets[!outlets %in% x$id])
  if (length(absent)) {
    stop("These outlets are not ids in the network: ", paste(absent, collapse = ", "),
      ". Every outlet must be the id of a flowline in it; pass values of id as outlets.")
  }

  # index for fast traversal (no dispatch, no validation)
  index_ids <- make_index_ids_impl(x, mode = "both")

  # D-4: rank each dense position by identifier byte order (C locale, D-1)
  byte_rank <- id_byte_rank(index_ids$to$to_list$id)

  # upstream lists in ascending byte order; NA padding stays last
  index_ids$from$froms <- sort_froms_by_rank(index_ids$from$froms, byte_rank)

  if (!is.null(outlets)) {
    starts <- which(index_ids$to$to_list$id %in% outlets)
  } else {
    # All the start nodes -- outlets are rows whose toid does not refer to
    # any id in the network (tolerates any reserved-value convention).
    starts <- which(index_ids$to$to_list$id %in% x$id[is_outlet(x)])
  }

  # D-4: starts in descending byte order, so outlets come out ascending
  starts <- starts[order(byte_rank[starts], decreasing = TRUE)]

  # Some vectors to track results
  to_visit <- out <- rep(0, length(index_ids$to$to_list$id))

  # Use to track if a node is ready to be visited.
  # will subtract from this and not visit the upstream until ready element = 1
  ready <- index_ids$to$lengths

  if (split) {
    set <- out
    out_list <- rep(list(list()), length(starts))
  }

  # output order tracker
  o <- 1
  set_id <- 1

  # A later walk visits again what an earlier walk visited, and a node
  # whose countdown an earlier walk spent is ready from each of its
  # downstream nodes. So each walk first finds the nodes it visits, each
  # once (seen), then visits them with a countdown of their downstream
  # nodes in that set (cnt): each node once, after all of them.
  seen <- cnt <- integer(length(ready))
  upstream_starts <- integer()
  stk <- integer(length(ready))
  w <- 0

  for (s in starts) {

    w <- w + 1

    stk[1] <- s
    k <- 1
    m <- 0
    seen[s] <- w

    while (k > 0) {
      node <- stk[k]
      k <- k - 1
      m <- m + 1
      to_visit[m] <- node

      for (next_node in index_ids$from$froms[seq_len(index_ids$from$lengths[node]), node]) {
        if (is.na(next_node) || seen[next_node] == w) next

        if (ready[next_node] == 1) {
          k <- k + 1
          stk[k] <- next_node
          seen[next_node] <- w
        } else {
          ready[next_node] <- ready[next_node] - 1
        }
      }
    }

    nodes <- to_visit[seq_len(m)]

    # outlets this walk reaches from another outlet (split_outlets_overlap)
    if (split) upstream_starts <- c(upstream_starts, setdiff(intersect(nodes, starts), s))
    tos <- index_ids$to$to[, nodes, drop = FALSE]
    in_walk <- !is.na(tos) & tos != 0
    in_walk[in_walk] <- seen[tos[in_walk]] == w
    cnt[nodes] <- colSums(in_walk)

    # Set up the starting node
    node <- s

    # within set node tracker for split = TRUE
    n <- 1
    # v is a pointer into the to_visit vector
    v <- 1

    trk <- 1

    while (v > 0) {

      # track the order that nodes were visited
      out[node] <- o
      # increment to the next node
      o <- o + 1

      if (split) {
        set[n] <- node
        n <- n + 1
      }

      # loop over upstream catchments
      # does nothing if froms_l[node] == 0

      for (from in seq_len(index_ids$from$lengths[node])) {

        # grab the next upstream node
        next_node <- index_ids$from$froms[from, node]

        # check if we have a node to visit
        if (!is.na(next_node) && seen[next_node] == w) {

          if (cnt[next_node] == 1) {
            # Add the next node to visit to the tracking vector
            to_visit[v] <- next_node

            v <- v + 1
          } else {
            # we don't want to visit an upstream neighbor until all its
            # downstream neighbors in this walk have been visited. cnt is
            # set to their number and provides a check.
            cnt[next_node] <- cnt[next_node] - 1
          }

        }
      }

      # go to the last element added in to_visit
      v <- v - 1
      node <- to_visit[v]

      trk <- trk + 1

      if (trk > length(index_ids$to$to_list$id) * 2) {
        stop("The sort did not finish after visiting more than twice as many ",
          "flowlines as the network holds, which happens where flowlines drain ",
          "back into themselves (a cycle). Run check_hy_graph() to list the ",
          "flowlines in the cycle, correct their toid, and call again.")
      }

    }

    if (split) {
      out_list[[set_id]] <- index_ids$to$to_list$id[set[1:(n - 1)]]
      set_id <- set_id + 1
    }
  }

  if (split) names(out_list) <- index_ids$to$to_list$id[starts]

  ### rewrites x into the correct order. ###
  id_order <- unique(x$id)[which(out != 0)]
  out <- out[out != 0]

  # Text of remedies.json key split_outlets_overlap (A-10), the outlets named
  # in the order given (RULES B-2).
  if (split && o - 1 != length(id_order)) {
    up <- index_ids$to$to_list$id[unique(upstream_starts)]
    if (!is.null(outlets)) up <- unique(outlets[outlets %in% up])

    stop("These outlets lie upstream of another outlet passed: ",
      paste(up, collapse = ", "), ". With split true each outlet gets its own ",
      "group of upstream flowlines, so the flowlines above them would belong to ",
      "two groups. Remove them from outlets, or sort with split false, and call ",
      "again.")
  }

  x <- filter(x, .data$id %in% id_order) |>
    left_join(tibble(id = id_order, sorter = out), by = "id") |>
    arrange(desc(.data$sorter), as.character(.data$toid)) |>
    select(-"sorter")

  if (split) {

    # this is only two columns
    ids <- as(names(out_list), class(pull(x[1, 1])))

    out_list <- data.frame(ids = ids) |>
      mutate(set = out_list) |>
      unnest("set")

    names(out_list) <- c(terminal_id, id)

    ### adds grouping terminalID to x ###
    x <- left_join(x, out_list, by = names(x)[1])

  }

  x

}

#' Rank identifiers by byte order
#' @description rank of each identifier in C-locale byte order of its
#' string form (SPEC D-1, D-4). Identifiers are unique.
#' @param ids integer or character identifiers
#' @returns integer rank, 1 for the first in byte order
#' @noRd
id_byte_rank <- function(ids) {

  dt <- data.table(id_chr = as.character(ids), pos = seq_along(ids))

  setorderv(dt, "id_chr")

  rank <- integer(length(ids))
  rank[dt$pos] <- seq_along(ids)

  rank
}

#' Sort upstream lists by rank
#' @description reorders each column of the padded upstream matrix so its
#' entries are in ascending `rank`; the NA padding stays at the end.
#' @param froms integer matrix of dense positions, one column per node
#' @param rank integer rank of each dense position
#' @returns froms with each column sorted
#' @noRd
sort_froms_by_rank <- function(froms, rank) {

  pos <- as.integer(froms)

  dt <- data.table(col = rep(seq_len(ncol(froms)), each = nrow(froms)),
    pos = pos,
    rank = rank[pos])

  setorderv(dt, c("col", "rank"), na.last = TRUE)

  froms[] <- dt$pos

  froms
}

#' @name sort_network
#' @export
sort_network.hy_flownetwork <- function(x, split = FALSE, outlets = NULL) {

  hy_g <- get_hyg(x, add = TRUE, id = id)

  x <- check_hy_outlets(x, fix = FALSE)

  cycle <- check_cycles_internal(x)

  if (!isTRUE(cycle)) {
    stop_network_cycle(cycle)
  }

  x <- select(st_drop_geometry(x), id, toid, everything())

  x <- sort_network_impl(x, split, outlets)

  put_hyg(x, hy_g)

}

#' @name sort_network
#' @export
sort_network.hy_topo <- function(x, split = FALSE, outlets = NULL) {

  hy_g <- get_hyg(x, add = TRUE, id = id)

  x <- check_hy_outlets(x, fix = FALSE)

  cycle <- check_cycles_internal(x)

  if (!isTRUE(cycle)) {
    stop_network_cycle(cycle)
  }

  x <- select(st_drop_geometry(x), id, toid, everything())

  x <- sort_network_impl(x, split, outlets)

  x <- put_hyg(x, hy_g)

  classify_hy(x)

}

#' Add topo_sort
#' @description calls \link{sort_network} without support for splitting the network
#' and adds a topo_sort attribute numbered from the number of distinct `id`
#' values down to 1.
#' @inheritParams hy
#' @param outlets the same type as `id`. if specified, only the network
#' emanating from these outlets will be considered and returned.
#' @details
#'
#' Required attributes: `id`, `toid`
#'
#' @returns data.frame containing a topo_sort attribute.
#' @name add_topo_sort
#' @export
add_topo_sort <- function(x, outlets = NULL) {
  UseMethod("add_topo_sort")
}

#' @name add_topo_sort
#' @export
#'
add_topo_sort.data.frame <- function(x, outlets = NULL) {
  hy_as_dataframe(x, "add_topo_sort", outlets = outlets)
}

#' @name add_topo_sort
#' @export
add_topo_sort.hy <- function(x, outlets = NULL) {
  hy_classify_and_redispatch(x, "add_topo_sort", "hy_topo", hy_guidance_topo,
    outlets = outlets)
}

#' @name add_topo_sort
#' @export
add_topo_sort.hy_node <- function(x, outlets = NULL) {
  hy_node_to_topo(x, "add_topo_sort", outlets = outlets)
}

#' @name add_topo_sort
#' @export
add_topo_sort.hy_flownetwork <- function(x, outlets = NULL) {

  out <- sort_network(x, outlets = outlets)

  ids <- unique(out$id)

  # D3-51: the computed topo_sort replaces an input one, as integer
  dplyr::left_join(select(out, -any_of("topo_sort")),
    data.frame(id = ids, topo_sort = rev(seq_along(ids))),
    by = "id")

}

#' @name add_topo_sort
#' @export
add_topo_sort.hy_topo <- function(x, outlets = NULL) {

  out <- sort_network(x, outlets = outlets)

  ids <- unique(out$id)

  # D3-51: the computed topo_sort replaces an input one, as integer
  out <- dplyr::left_join(select(out, -any_of("topo_sort")),
    data.frame(id = ids, topo_sort = rev(seq_along(ids))),
    by = "id")

  classify_hy(out)

}
