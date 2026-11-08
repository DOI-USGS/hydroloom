required_atts_add_divergence <- c("id", "fromnode", "tonode")

#' Add Divergence Attribute
#' @description Given a non-dendritic flow network and required attributes,
#' adds a divergence attribute according to NHDPlus data model methods.
#' @inheritParams hy
#' @param coastal_outlet_ids vector of identifiers for network outlets that
#' terminate at the coast.
#' @param inland_outlet_ids vector of identifiers for network outlets that
#' terminate inland.
#' @param name_attr character attribute name of attribute containing a feature
#' name or name identifier.
#' @param type_attr character attribute name of attribute containing a feature
#' type indicator.
#' @param major_types vector of values of `type_attr` that should be interpreted
#' as being "major". e.g. river might be major and canal might be minor.
#' @returns returns x with a `divergence` attribute appended
#' @details
#'
#' Required attributes: `id`, `fromnode`, `tonode`
#'
#' When considering downstream connections with diversions, there are three
#' factors considered to determine which is primary.<br>
#' 1a) same name<br>
#' 1b) is named<br>
#' 2) feature type (type_attr controls this)<br>
#' 3) flows to coast (has a coastal connection is preferred)<br>
#'
#'  The following list describes the order of precedence for tests<br>
#' 1: 1a, 2, 3<br>
#' 2: 1a, 2<br>
#' 3: The NHDPlus uses diverted fraction this is not used currently.<br>
#' 4: 1b, 2, 3<br>
#' 5: not 1b, 2, 3<br>
#' 6: 1b, 3<br>
#' 7: 3,<br>
#' 8: 1b, 2<br>
#' 9: 2<br>
#' 10: 1b<br>
#'
#' If all checks return and no primary connection has been identified, the
#' connection first in identifier byte order (the identifier compared as
#' text) is chosen.
#'
#' In the case that there are two or more upstream connections, the upstream
#' name to use is chosen 1) if there is only one upstream flowline with a name
#' 2) if one of the upstream flowlines with a name matches the downstream line,
#' 3) if one of the upstream flowlines is of a "major" type and others are not,
#' 4) if two or more are named, the one whose name the most flowlines in the
#' network carry, and, 5) if no criteria exist to select one, the first in
#' identifier byte order otherwise.
#'
#' @name add_divergence
#' @export
#' @examples
#'
#' f <- system.file("extdata/coastal_example.gpkg", package = "hydroloom")
#'
#' g <- sf::read_sf(f)
#' g <- g[g$FTYPE != "Coastline", ]
#'
#' outlets <- g$COMID[!g$ToNode %in% g$FromNode]
#'
#' g <- dplyr::select(g, COMID, gnis_id, FTYPE,
#'   FromNode, ToNode)
#'
#' add_divergence(g,
#'   coastal_outlet_ids = outlets,
#'   inland_outlet_ids = c(),
#'   name_attr = "gnis_id",
#'   type_attr = "FTYPE",
#'   major_types = c("StreamRiver", "ArtificialPath", "Connector"))
#'
add_divergence <- function(x, coastal_outlet_ids, inland_outlet_ids,
                           name_attr, type_attr, major_types) {
  UseMethod("add_divergence")
}

#' @name add_divergence
#' @export
add_divergence.data.frame <- function(x, coastal_outlet_ids, inland_outlet_ids,
                                      name_attr, type_attr, major_types) {
  hy_as_dataframe(x, "add_divergence",
    coastal_outlet_ids = coastal_outlet_ids,
    inland_outlet_ids = inland_outlet_ids,
    name_attr = name_attr, type_attr = type_attr,
    major_types = major_types)
}

#' @name add_divergence
#' @export
add_divergence.hy <- function(x, coastal_outlet_ids, inland_outlet_ids,
                              name_attr, type_attr, major_types) {

  # not hy_classify_and_redispatch(): its guidance text gives way to the
  # catalog key needs_node_topology (A-10)
  x <- classify_hy(x)

  if (identical(hy_network_type(x), "hy"))
    stop_needs_node_topology("add_divergence", x)

  add_divergence(x, coastal_outlet_ids = coastal_outlet_ids,
    inland_outlet_ids = inland_outlet_ids,
    name_attr = name_attr, type_attr = type_attr,
    major_types = major_types)
}

#' @name add_divergence
#' @export
add_divergence.hy_topo <- function(x, coastal_outlet_ids, inland_outlet_ids,
                                   name_attr, type_attr, major_types) {

  # not hy_topo_to_node(): its guidance text gives way to the catalog key
  # needs_node_topology (A-10)
  x <- as_hy_node(x)

  if (!inherits(x, "hy_node"))
    stop_needs_node_topology("add_divergence", x)

  add_divergence.hy_node(x, coastal_outlet_ids = coastal_outlet_ids,
    inland_outlet_ids = inland_outlet_ids,
    name_attr = name_attr, type_attr = type_attr,
    major_types = major_types)
}

#' @name add_divergence
#' @export
add_divergence.hy_node <- function(x, coastal_outlet_ids, inland_outlet_ids,
                                   name_attr, type_attr, major_types) {

  # a toid kept with the nodes holds one downstream flowline per split, the
  # main path this function recomputes, so it is dropped
  x <- select(x, -any_of("toid"))

  x$divergence <- divergence_values(x, coastal_outlet_ids, inland_outlet_ids,
    name_attr, type_attr, major_types)

  result <- classify_hy(x)
  attr(result, "dendritic") <- FALSE

  result

}

#' @export
#' @noRd
add_divergence.hy_flownetwork <- function(x, coastal_outlet_ids, inland_outlet_ids,
  name_attr, type_attr, major_types) {

  # node columns are read wherever the table carries them (RULES B-1)
  if (!all(c(fromnode, tonode) %in% names(x)))
    stop_needs_node_topology("add_divergence", x)

  name_attr <- align_name_char(name_attr)
  type_attr <- align_name_char(type_attr)

  check_divergence_columns(x, name_attr, type_attr)

  # one row per flowline; its rows hold one pair of nodes, one name, and one
  # type (RULES B-2)
  flowlines <- as.data.frame(st_drop_geometry(x))
  flowlines <- distinct(flowlines[unique(c(id, fromnode, tonode, name_attr, type_attr))])

  nodes <- distinct(flowlines[c(id, fromnode, tonode)])
  class(nodes) <- c("hy", class(nodes))
  new_hy_node(nodes)

  check_divergence_flowline_rows(flowlines)

  class(flowlines) <- c("hy", class(flowlines))

  values <- divergence_values(new_hy_node(flowlines), coastal_outlet_ids,
    inland_outlet_ids, name_attr, type_attr, major_types)

  x$divergence <- values[match(x$id, flowlines$id)]

  x

}

# divergence of each row of a node table, one row per flowline: 0 not below a
# split, 1 the main path, 2 a minor path (integer, I-9).
divergence_values <- function(x, coastal_outlet_ids, inland_outlet_ids,
  name_attr, type_attr, major_types) {

  name_attr <- align_name_char(name_attr)
  type_attr <- align_name_char(type_attr)

  check_names(x, required_atts_add_divergence, "add_divergence")
  check_divergence_columns(x, name_attr, type_attr)

  if (nrow(x) == 0) return(integer())

  # the name and type columns are read, not rewritten (RULES B-2); a name
  # that is missing or only white space is no name
  net <- data.frame(id = x$id, fromnode = x$fromnode, tonode = x$tonode)
  net$name_att <- as.character(x[[name_attr]])
  net$name_att[grepl("^\\s*$", net$name_att)] <- NA
  net$type_att <- x[[type_attr]]

  # a missing fromnode is no node; a flowline whose tonode no flowline
  # leaves is a terminal
  nodes <- net$fromnode[!is.na(net$fromnode)]
  terminal <- !net$tonode %in% nodes

  check_divergence_outlets(net$id[terminal], coastal_outlet_ids,
    inland_outlet_ids)

  # a cycle stops (network_cycle), as the sort of every connection finds it
  conn <- net[c("id", "fromnode", "tonode")]
  class(conn) <- c("hy", class(conn))
  conn <- add_toids(new_hy_node(conn), return_dendritic = FALSE)
  invisible(sort_network(select(conn, -all_of(c(fromnode, tonode)))))

  coastal <- divergence_coastal(net, terminal, coastal_outlet_ids)

  name_count <- table(net$name_att)

  splits <- lapply(unique(nodes[duplicated(nodes)]), function(n) {

    j <- winnow_upstream(n, net, major_types, name_count)

    j$coastal <- coastal[match(j$toid, net$id)]
    j$major_type <- j$dn_type_att %in% major_types

    list(main = down_level(j), leaving = j$toid)
  })

  main <- unlist(lapply(splits, `[[`, "main"))
  leaving <- unlist(lapply(splits, `[[`, "leaving"))

  out <- rep(0L, nrow(net))
  out[net$id %in% leaving] <- 2L
  out[net$id %in% main] <- 1L

  out

}

# TRUE for each flowline that reaches a terminal listed in coastal_outlet_ids
# along any downstream connection. One walk from every coastal terminal, so
# the answer does not depend on row order (D-7).
divergence_coastal <- function(net, terminal, coastal_outlet_ids) {

  reach <- terminal & net$id %in% coastal_outlet_ids

  # the flowlines that end at each node
  ends_at <- split(seq_len(nrow(net)), as.character(net$tonode))

  queue <- which(reach)

  while (length(queue)) {

    up_nodes <- unique(as.character(net$fromnode[queue]))
    up_nodes <- up_nodes[!is.na(up_nodes)]

    nxt <- unique(unlist(ends_at[up_nodes], use.names = FALSE))
    nxt <- nxt[!reach[nxt]]

    reach[nxt] <- TRUE
    queue <- nxt
  }

  reach

}

# name_attr and type_attr name columns of x (RULES B-2): R's own text, no
# catalog key.
check_divergence_columns <- function(x, name_attr, type_attr) {

  if (!name_attr %in% names(x))
    stop("name_attr column ", name_attr, " must be in x", call. = FALSE)

  if (!type_attr %in% names(x))
    stop("type_attr column ", type_attr, " must be in x", call. = FALSE)

}

# Text of remedies.json keys divergence_outlets_unlisted and
# divergence_outlets_overlap (A-10): every terminal is listed coastal or
# inland, and not both (RULES B-2), named by id in input row order.
check_divergence_outlets <- function(term, coastal_outlet_ids, inland_outlet_ids) {

  unlisted <- term[!term %in% c(coastal_outlet_ids, inland_outlet_ids)]

  if (length(unlisted)) {
    stop("These terminal flowlines are in neither coastal_outlet_ids nor ",
      "inland_outlet_ids: ", paste(unlisted, collapse = ", "), ". Whether a ",
      "downstream flowline reaches the coast decides some splits in ",
      "add_divergence(), so every terminal, a flowline whose downstream ",
      "junction (tonode) no flowline leaves, is listed as coastal or inland. ",
      "Add each listed id to one of the two arguments and call again.",
      call. = FALSE)
  }

  both <- term[term %in% coastal_outlet_ids & term %in% inland_outlet_ids]

  if (length(both)) {
    stop("These terminal flowlines are in both coastal_outlet_ids and ",
      "inland_outlet_ids: ", paste(both, collapse = ", "), ". A terminal ",
      "reaches the coast or ends inland, not both. Remove each listed id ",
      "from one of the two arguments and call again.", call. = FALSE)
  }

  invisible(NULL)

}

# Text of remedies.json key divergence_attribute_inconsistent (A-10): the
# rows of one flowline in a flownetwork hold one name and one type (RULES
# B-2), the ids named in the order of each one's first row.
check_divergence_flowline_rows <- function(flowlines) {

  bad <- unique(flowlines$id[duplicated(flowlines$id)])

  if (length(bad)) {
    stop("These flowlines carry more than one name or type across their ",
      "rows: ", paste(unique(flowlines$id[flowlines$id %in% bad]), collapse = ", "),
      ". The name and type describe a flowline, so every row of one id ",
      "holds the same value. Correct those rows and call again.",
      call. = FALSE)
  }

  invisible(NULL)

}

# takes a group of upstream lines and figures out which one should be used
# as the primary for downstream divergence checks.
winnow_upstream <- function(n, x_orig, major_types, name_count) {

  ups <- filter(x_orig, tonode == n)
  dns <- filter(x_orig, fromnode == n)

  if (nrow(ups) > 1 &&
    any(sum(!is.na(ups$name_att)) == 1)) {
    # use the one that is named.
    ups <- filter(ups, !is.na(.data$name_att))
  }

  # if that didn't get us there,
  if (nrow(ups) > 1 &&
    # if one name matches; a missing name matches nothing
    sum(!is.na(ups$name_att) & ups$name_att %in% dns$name_att) == 1) {
    ups <- filter(ups, !is.na(.data$name_att) & .data$name_att %in% dns$name_att)
  }

  # if one major type and one not
  if (nrow(ups) > 1 &&
    sum(ups$type_att %in% major_types) == 1) {
    ups <- filter(ups, .data$type_att %in% major_types)
  }

  # pick the name the most flowlines carry, then identifier byte order
  if (nrow(ups) > 1) {
    if (sum(!is.na(ups$name_att)) > 1) {

      counts <- name_count[names(name_count) %in% ups$name_att]

      pick <- names(counts)[which(counts == max(counts))]

      if (length(pick) == 1) {
        ups <- filter(ups, .data$name_att == pick)
      }

    }

    if (nrow(ups) > 1) {

      # identifier byte order is the only fallthrough (D-9)
      ups <- ups[id_byte_rank(ups$id) == 1, ]

    }

  }

  # a split no flowline reaches has no upstream name or type
  if (nrow(ups) == 0)
    ups <- data.frame(id = NA, name_att = NA_character_, type_att = NA)

  data.frame(id = rep(ups$id, nrow(dns)),
    name_att = rep(ups$name_att, nrow(dns)),
    type_att = rep(ups$type_att, nrow(dns)),
    toid = dns$id,
    dn_name_att = dns$name_att,
    dn_type_att = dns$type_att)

}

# there are three factors considered
# 1a) same name -- 1b) is named
# 2) feature type (canal/ditch and underground conduit are less preferred)
# 3) flows to coast (has a coastal connection is preferred)
#  The following are the order of precedence for tests
# 1: 1a, 2, 3
# 2: 1a, 2
# 3: uses divfrac -- skip
# 4: 1b, 2, 3
# 5: not 1b, 2, 3 (the manual repeats 9 here; read as flows to coast)
# 6: 1b, 3
# 7: 3,
# 8: 1b, 2
# 9: 2
# 10: 1b
# 11:
down_level <- function(x) {

  # 460 Stream River
  # 558 Artificial Path
  # 334 Connector
  # 336 Canal Ditch
  # 420 Underground Conduit

  named <- !is.na(x$dn_name_att)
  same_name <- named & !is.na(x$name_att[1]) & x$dn_name_att == x$name_att[1]

  # the rules of the NHDPlusV2 User Guide Appendix A, "Main path at a flow
  # split", in its order; 3, the diverted fraction, is skipped. The first
  # rule any downstream flowline matches decides.
  rules <- list(
    same_name & x$major_type & x$coastal, # 1
    same_name & x$major_type, # 2
    named & x$major_type & x$coastal, # 4
    !named & x$major_type & x$coastal, # 5
    named & x$coastal, # 6
    x$coastal, # 7
    named & x$major_type, # 8
    x$major_type, # 9
    named) # 10

  for (pass in rules) {

    if (any(pass)) {
      # among the flowlines that match, identifier byte order in place of
      # the guide's lowest ComID (D-9)
      pick <- x$toid[pass]

      return(pick[id_byte_rank(pick) == 1])
    }

  }

  # identifier byte order is the only fallthrough (D-9)
  x$toid[id_byte_rank(x$toid) == 1]

}

#' Add Return Divergence
#' @description Adds a return divergence attribute to the provided network.
#' The method implemented matches that of the NHDPlus except
#' in the rare case that a diversion includes more than one secondary path.
#'
#' See \link{add_divergence} and \link{make_node_topology}.
#'
#' @details
#'
#' Required attributes: `id`, `fromnode`, `tonode`, `divergence`
#'
#' Algorithm:
#'
#' All network connections with more than one downstream feature
#' are considered.
#'
#' \link{navigate_network_dfs} is used to find all downstream
#' features emanating from the primary (`divergence == 1`) outlet of the
#' diversion in question and secondary (`divergence == 2`) outlet(s) starting
#' with the primary outlet.
#'
#' \link{navigate_network_dfs} is called with `reset = FALSE` such that the
#' secondary diversion paths terminate where they combine with a previously
#' visited feature.
#'
#' If the diverted paths result in only one outlet, the feature it flows to
#' is marked as a return divergence.
#'
#' If the diverted paths result in more than one outlet, the one that flows to
#' the most upstream feature in the set of features downstream of the primary
#' outlet of the diversion is marked as the return divergence.
#'
#' @inheritParams hy
#' @param status boolean if status updates should be printed.
#' @returns data.frame containing `return_divergence` attribute
#' @export
#' @name add_return_divergence
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' x <- hy(x)
#'
#' x <- add_return_divergence(x)
#'
#' sum(x$return_divergence == x$RtnDiv)
#'
#' # see description for documentation of one that does not match
#'
add_return_divergence <- function(x, status = TRUE) {
  UseMethod("add_return_divergence")
}

#' @name add_return_divergence
#' @export
add_return_divergence.data.frame <- function(x, status = TRUE) {
  hy_as_dataframe(x, "add_return_divergence", status = status)
}

#' @name add_return_divergence
#' @export
add_return_divergence.hy <- function(x, status = TRUE) {

  # not hy_classify_and_redispatch(): its guidance text gives way to the
  # catalog key needs_node_topology (A-10)
  x <- classify_hy(x)

  if (identical(hy_network_type(x), "hy"))
    stop_needs_node_topology("add_return_divergence", x)

  add_return_divergence(x, status = status)
}

#' @name add_return_divergence
#' @export
add_return_divergence.hy_topo <- function(x, status = TRUE) {

  # not hy_topo_to_node(): its guidance text gives way to the catalog key
  # needs_node_topology (A-10)
  x <- as_hy_node(x)

  if (!inherits(x, "hy_node"))
    stop_needs_node_topology("add_return_divergence", x)

  add_return_divergence.hy_node(x, status = status)
}

#' @export
#' @noRd
add_return_divergence.hy_flownetwork <- function(x, status = TRUE) {

  # node columns are read wherever the table carries them (RULES B-1)
  if (!all(c(fromnode, tonode) %in% names(x)))
    stop_needs_node_topology("add_return_divergence", x)

  required_atts <- c(id, fromnode, tonode, divergence)

  check_names(x, required_atts, "add_return_divergence")

  # one row per flowline; its rows hold one pair of nodes and one divergence
  # (RULES B-2)
  flowlines <- distinct(as.data.frame(st_drop_geometry(x))[required_atts])

  nodes <- distinct(flowlines[c(id, fromnode, tonode)])
  class(nodes) <- c("hy", class(nodes))
  # raises node_id_repeated where one id has two pairs of nodes
  new_hy_node(nodes)

  if (anyDuplicated(flowlines$id)) {
    bad <- unique(flowlines$id[duplicated(flowlines$id)])

    # Text of remedies.json key flownetwork_attribute_inconsistent (A-10), as
    # to_flownetwork() and add_streamorder() type it; no shared helper yet.
    stop("These flowlines carry more than one value of divergence or ",
      "levelpath across their rows: ",
      paste(unique(flowlines$id[flowlines$id %in% bad]), collapse = ", "),
      ". Both describe a flowline, so every row of one id holds the same ",
      "value. Correct those rows and call again.", call. = FALSE)
  }

  class(flowlines) <- c("hy", class(flowlines))

  values <- add_return_divergence.hy_node(new_hy_node(flowlines))$return_divergence

  x$return_divergence <- values[match(x$id, flowlines$id)]

  x

}

#' @name add_return_divergence
#' @export
add_return_divergence.hy_node <- function(x, status = TRUE) {

  required_atts <- c(id, fromnode, tonode, divergence)

  check_names(x, required_atts, "add_return_divergence")

  net <- select(st_drop_geometry(x), all_of(required_atts))

  # a split is a fromnode two or more flowlines leave; a missing fromnode is
  # no node
  fn <- net$fromnode
  leaving <- !is.na(fn) & (duplicated(fn) | duplicated(fn, fromLast = TRUE))

  check_return_divergence_coding(net, leaving)

  # get all the divergence groups
  all_div <- net[leaving, ] |>
    distinct() |>
    group_by(fromnode) |>
    group_split()

  # get a dendritic network to traverse
  net <- add_toids(net, return_dendritic = FALSE) |>
    add_topo_sort()

  outlets <- lapply(all_div, function(d, g, net) {
    # the one flowline not coded 2 is the main path, a 0 included
    main <- d$id[d$divergence != 2]
    divs <- d$id[d$divergence == 2]

    # need to pass main as the first start
    starts <- c(main, divs)

    paths <- navigate_network_dfs_internal(g, starts, reset = FALSE, main = FALSE)

    out <- unlist(lapply(paths[2:length(paths)], function(x) {
      lapply(x, function(x2) tail(unlist(x2, recursive = TRUE, use.names = FALSE), 1))
    }))

    if (length(out) > 1) {
      main <- unlist(paths[1], recursive = TRUE, use.names = FALSE)

      out_net <- net |>
        filter(.data$id %in% out & .data$toid %in% main) |>
        left_join(select(net, all_of(c(id, to_topo_sort = topo_sort))),
          by = c("toid" = "id"))

      # diverted paths that reach no flowline of the main path return nowhere
      out_net <- filter(out_net, .data$to_topo_sort == max(c(-Inf, .data$to_topo_sort)))

      out <- unique(out_net$id)
    }

    out

  }, g = make_index_ids(net), net = net)

  outlets <- unlist(outlets)

  return <- net$toid[net$id %in% outlets]

  # the one flowline not coded 2 at a split was read as the main path. Text of
  # remedies.json key divergence_zero_main_path (A-10).
  zero_main <- leaving & x$divergence == 0

  if (any(zero_main)) {
    warning("Where a flowline splits, the main path is coded divergence 1 and ",
      "the minor paths 2. On these rows a downstream flowline at a split is ",
      "coded 0 and was read as the main path: ",
      paste(x$id[zero_main], collapse = ", "),
      ". Recompute divergence with add_divergence() so the main path is coded 1.",
      call. = FALSE)
  }

  # a flag (RULES B-4)
  x$return_divergence <- x$id %in% return

  classify_hy(x)

}

# Checks divergence on the flowlines that leave a split, in this order. Text
# of remedies.json keys divergence_split_unreadable and
# divergence_coding_invalid (A-10). A value on a flowline that leaves no split
# is not read (RULES B-2).
check_return_divergence_coding <- function(net, leaving) {

  div <- net$divergence

  unreadable <- leaving & (is.na(div) | !div %in% c(0, 1, 2))

  if (any(unreadable)) {
    stop("Where a flowline splits, add_return_divergence() reads divergence ",
      "on each downstream flowline to tell the main path (divergence other ",
      "than 2) from the minor paths (divergence 2). On these downstream ",
      "flowlines at a split, divergence has no value or a value other than ",
      "0, 1, or 2: ", paste(net$id[unreadable], collapse = ", "), ". ",
      "Compute divergence with add_divergence() and call again.",
      call. = FALSE)
  }

  fn <- as.character(net$fromnode)
  n_main <- tapply(div[leaving] != 2, fn[leaving], sum)
  bad <- leaving & fn %in% names(n_main)[n_main != 1]

  if (any(bad)) {
    stop("Where a flowline splits, exactly one downstream flowline is the main ",
      "path (divergence other than 2) and the rest are minor paths (divergence ",
      "2). On these rows the split has no main path or more than one: ",
      paste(net$id[bad], collapse = ", "),
      ". Recompute divergence with add_divergence() and call again.",
      call. = FALSE)
  }

  invisible(NULL)

}
