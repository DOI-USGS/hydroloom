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
# flownetwork stops: text of remedies.json key needs_one_toid (A-10), the
# flowlines named by id in the order of each one's first row (RULES B-2).
#' @name add_pathlength
#' @export
add_pathlength.hy_flownetwork <- function(x) {

  hy_representation_error("add_pathlength() needs one downstream flowline per ",
    "flowline, and this network gives these flowlines more than one toid, one ",
    "per path below a divergence (a place where a river splits): ",
    paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
    ". Keep each listed flowline's main path, its row with downmain TRUE, and ",
    "call again.", call. = FALSE)
}

#' @name add_pathlength
#' @export
add_pathlength.hy_topo <- function(x) {

  check_names(x, c(id, toid, length_km), "add_pathlength")

  check_length_missing(x)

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

# Text of remedies.json key length_missing (A-10): every flowline needs a
# length, listed by id in input row order (B-1, S-6), the column as the
# caller gave it (B-2). check_weight_missing() is not reused because its text
# speaks of the weight that decides a confluence.
check_length_missing <- function(x) {

  missing <- is.na(x$length_km)
  if (!any(missing)) return(invisible(NULL))

  orig_names <- attr(x, "orig_names")
  column <- names(orig_names)[match(length_km, orig_names)]
  if (length(column) == 0 || is.na(column)) column <- length_km

  stop("Column ", column, " has no value on these flowlines: ",
    paste(x$id[missing], collapse = ", "), ". add_pathlength() adds up the ",
    "length of every flowline downstream to the outlet, so a flowline with no ",
    "length leaves every flowline upstream of it without a path length. Take ",
    "each listed flowline's length in km from the source data (NHDPlus ",
    "LENGTHKM, 3DHP lengthkm), then call again.",
    call. = FALSE)
}
