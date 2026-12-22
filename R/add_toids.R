#' @title Add Downstream IDs
#' @description Generates a toid attribute from node topology by joining
#' tonode and fromnode attributes.
#' @inheritParams hy
#' @param return_dendritic logical remove non dendritic paths if TRUE. Requires
#' a "divergence" flag where 1 is main and 2 is secondary.
#' @details
#'
#' Required attributes: `fromnode`, `tonode`
#'
#' Conditionally: `divergence` (if `return_dendritic = TRUE`)
#'
#' @returns hy object with toid attribute
#' @seealso [hy_node], [hy_topo], [make_node_topology()]
#' @name add_toids
#' @export
#' @examples
#' g <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' x <- add_toids(hy(g))
#'
#' y <- add_toids(g)
#'
#' names(g)[1:4]
#'
#' names(x)[1:4]
#'
#' names(y)[1:4]
#'
add_toids <- function(x, return_dendritic = TRUE) {
  UseMethod("add_toids")
}

#' @name add_toids
#' @export
add_toids.data.frame <- function(x, return_dendritic = TRUE) {

  if (!return_dendritic)
    warning("return_dendritic = FALSE is deprecated: it keeps every downstream ",
      "connection where a flowline splits (a divergence). Call to_flownetwork() ",
      "instead, which keeps both the main and minor channels.",
      call. = FALSE)

  x <- hy(x)

  orig_names <- attr(x, "orig_names")

  x <- add_toids(x, return_dendritic)

  attr(x, "orig_names") <- orig_names
  class(x) <- c("hy", class(x))

  hy_reverse(x)
}

#' @name add_toids
#' @export
add_toids.hy <- function(x, return_dendritic = TRUE) {
  hy_classify_and_redispatch(x, "add_toids", "hy_node", hy_guidance_node,
    return_dendritic = return_dendritic)
}

#' @name add_toids
#' @export
add_toids.hy_topo <- function(x, return_dendritic = TRUE) {
  hy_representation_error("This network already has toid. add_toids() converts ",
    "fromnode/tonode to toid.", call. = FALSE)
}

#' @name add_toids
#' @export
add_toids.hy_flownetwork <- function(x, return_dendritic = TRUE) {
  hy_representation_error("This network already has toid. add_toids() converts ",
    "fromnode/tonode to toid.", call. = FALSE)
}

#' @name add_toids
#' @export
add_toids.hy_node <- function(x, return_dendritic = TRUE) {

  if ("toid" %in% names(x)) hy_representation_error("This network already has toid. ",
    "add_toids() converts fromnode/tonode to toid.", call. = FALSE)

  # nolint start
  # joiner_fun <- function(x) {
  #   select(
  #     left_join(select(st_drop_geometry(x), "id", "tonode"),
  #               select(st_drop_geometry(x), toid = "id", "fromnode"),
  #               by = c("tonode" = "fromnode")), -"tonode")
  # }
  # nolint end

  # slightly faster data.table
  # rows with a missing fromnode are never targets; a missing tonode matches
  # nothing, so its row keeps its position and takes the outlet value
  joiner_fun <- function(x) {
    keep <- !is.na(x$fromnode)
    as.data.frame(
      data.table(toid = x$id[keep],
        node = x$fromnode[keep])[data.table(id = x$id,
        node = x$tonode),
      on = "node"]
    )[, c("id", "toid")]
  }

  if (return_dendritic) {
    if (!"divergence" %in% names(x)) {
      stop("add_toids() keeps only the main channel where a flowline splits ",
        "into two or more downstream flowlines (a divergence), which needs ",
        "the divergence column, and the network has none. All rows are ",
        "affected. Compute divergence with add_divergence(), passing the ids ",
        "of the network's outlet flowlines as coastal_outlet_ids or ",
        "inland_outlet_ids, and call again.", call. = FALSE)
    }

    miss <- is.na(x$divergence)

    if (any(miss))
      stop("add_toids() keeps only the main channel where a flowline splits ",
        "and reads divergence on every flowline to do it, and divergence has ",
        "no value on these flowlines: ",
        paste(unique(x$id[miss]), collapse = ", "), ". divergence is 0 not ",
        "below a divergence, 1 on the main channel, 2 on a minor channel. ",
        "Compute it with add_divergence(), passing the ids of the network's ",
        "outlet flowlines as coastal_outlet_ids or inland_outlet_ids, and ",
        "call again. add_divergence() recodes every divergence, NHDPlus ",
        "Divergence included; to keep the source coding, give the listed ",
        "flowlines their value from the source data instead.", call. = FALSE)

    # a split is a node that is some flowline's tonode and the fromnode of two
    # or more flowlines; exactly one of those must not be coded 2
    fn <- x$fromnode
    at_split <- !is.na(fn) & fn %in% x$tonode &
      (duplicated(fn) | duplicated(fn, fromLast = TRUE))

    n_main <- tapply(x$divergence[at_split] != 2, fn[at_split], sum)
    bad <- at_split & as.character(fn) %in% names(n_main)[n_main != 1]

    if (any(bad))
      stop_divergence_coding_invalid(unique(x$id[bad]))

    # the one flowline not coded 2 at a split is the main path, 0 included
    zero_main <- at_split & x$divergence == 0

    if (any(zero_main))
      warn_divergence_zero_main_path(x$id[zero_main])

    # a flowline coded 2 that is the only one leaving a reached node is kept
    # connected so the flowline above it is not left a terminal
    lone_minor <- !is.na(fn) & fn %in% x$tonode & !at_split & x$divergence == 2

    if (any(lone_minor))
      warn_divergence_minor_only_path(x$id[lone_minor])

    x <- mutate(x,
      orig_fromnode = fromnode,
      fromnode = ifelse(.data$divergence == 2 & !lone_minor, NA, fromnode))

  }

  out_val <- get_outlet_value(x)

  x <- left_join(x, joiner_fun(x), by = c("id")) |>
    mutate(toid = replace_na(toid, out_val))

  sf_t <- inherits(x, "sf")

  as.data.frame(
    x <- x[, c("id", "toid",
      names(x)[!names(x) %in% c("id", "toid")])]
  )

  if (sf_t)
    x <- st_sf(x)

  if (return_dendritic) {
    x <- select(x, -fromnode)
    x <- rename(x, fromnode = "orig_fromnode")
  }

  classify_hy(x)

}

#' add toids
#' given an hy object, adds toids. If flownetwork is TRUE,
#' a flownetwork with id, toid, upmain and downmain is returned.
#' @param x data.frame network compatible with hydroloom_names.
#' @return data.frame containing toid
#' @noRd
try_add_toids <- function(x, flownetwork = FALSE) {
  if (!toid %in% names(x) && # if we can create a flow network
    fromnode %in% names(x) &&
    flownetwork) { # and main is the goal
    x <- to_flownetwork(x)
  } else if (!toid %in% names(x) && fromnode %in% names(x)) {
    # otherwise make sure we have toids
    x <- add_toids(x, return_dendritic = FALSE)
  }
  x
}

# Text of remedies.json keys divergence_coding_invalid, divergence_zero_main_path,
# divergence_minor_only_path, and flownetwork_attribute_inconsistent (A-10),
# shared by add_toids(), add_levelpaths(), add_streamorder(),
# add_return_divergence(), and to_flownetwork(). ids are the flowlines to
# name, by id (RULES B-2).
stop_divergence_coding_invalid <- function(ids) {

  stop("Where a flowline splits, exactly one downstream flowline is the main ",
    "channel (divergence other than 2) and the rest are minor channels ",
    "(divergence 2). These downstream flowlines leave a split where no ",
    "downstream flowline, or more than one, is coded as the main channel: ",
    paste(ids, collapse = ", "), ". Recompute divergence with ",
    "add_divergence(), passing the ids of the network's outlet flowlines as ",
    "coastal_outlet_ids or inland_outlet_ids, and call again. ",
    "add_divergence() recodes every divergence, NHDPlus Divergence included; ",
    "to keep the source coding, give the listed flowlines their value from ",
    "the source data instead.", call. = FALSE)
}

warn_divergence_zero_main_path <- function(ids) {

  warning("Where a flowline splits, the main channel is coded divergence 1 and ",
    "the minor channels 2. On these rows a downstream flowline at a split is ",
    "coded 0 and was read as the main channel: ", paste(ids, collapse = ", "),
    ". Recompute divergence with add_divergence(), passing the ids of the ",
    "network's end flowlines as coastal_outlet_ids or inland_outlet_ids, so the ",
    "main channel is coded 1.", call. = FALSE)
}

warn_divergence_minor_only_path <- function(ids) {

  warning("These flowlines are coded divergence 2, a minor channel, and each is ",
    "the only flowline downstream of the flowline above it: ",
    paste(ids, collapse = ", "), ". Each was connected to as the main channel, ",
    "so the flowline above it is not left as an end of the network with ",
    "nowhere to drain. Recompute divergence with add_divergence(), passing the ",
    "ids of the network's end flowlines as coastal_outlet_ids or ",
    "inland_outlet_ids, so the only downstream flowline is not coded 2.",
    call. = FALSE)
}

stop_flownetwork_attribute_inconsistent <- function(column, ids) {

  stop("These flowlines carry more than one value of ", column, " across their ",
    "rows: ", paste(ids, collapse = ", "), ". ", column, " describes a ",
    "flowline, not a connection, so every row of one id holds the same value. ",
    "Give every row of each listed id the same ", column, ", from the source ",
    "data, then call again.", call. = FALSE)
}
