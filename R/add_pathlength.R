#' Add Path Length
#' @description Generates the main path length to a basin's terminal path.
#' @inheritParams hy
#' @details
#'
#' Required attributes: `id`, `toid`, `length_km`
#'
#' @name add_pathlength
#' @export
#' @returns data.frame containing pathlength_km
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' x <- add_toids(x)
#'
#' x <- add_pathlength(x)
#'
#' plot(x["Pathlength"])
#'
add_pathlength <- function(x) {

  UseMethod("add_pathlength")

}

#' @name add_pathlength
#' @export
add_pathlength.data.frame <- function(x) {
  hy_as_dataframe(x, "add_pathlength")
}

#' @name add_pathlength
#' @export
add_pathlength.hy <- function(x) {
  hy_classify_and_redispatch(x, "add_pathlength", "hy_topo", hy_guidance_topo)
}

#' @name add_pathlength
#' @export
add_pathlength.hy_node <- function(x) {
  hy_node_to_topo(x, "add_pathlength")
}

# A path length follows one downstream flowline from each flowline, so a
# flownetwork stops with the representation guidance (needs_topo).
#' @name add_pathlength
#' @export
add_pathlength.hy_flownetwork <- function(x) {
  hy_dispatch_error("add_pathlength", "hy_topo", x, hy_guidance_topo)
}

#' @name add_pathlength
#' @export
add_pathlength.hy_topo <- function(x) {

  check_names(x, c(id, toid, length_km), "add_pathlength")

  orig_order <- select(x, id)

  x <- sort_network(st_drop_geometry(x))[rev(seq_len(nrow(x))), ]

  pathlength_km <- rep(0, nrow(x))
  length_km <- x$length_km

  # a toid that is not an id is an outlet, whatever its value (I-4)
  toids <- match(x$toid, x$id)

  for (i in seq_along(toids)) {
    if (!is.na(toids[i])) {

      pathlength_km[i] <- length_km[toids[i]] + pathlength_km[toids[i]]

    }
    if (i %% 10000 == 0) message(i)
  }

  x$pathlength_km <- pathlength_km

  x <- left_join(orig_order, x, by = id)

  classify_hy(x)
}
