#' To Flownetwork
#' @description
#' converts an `hy` object into a flownetwork with "id", "toid",
#' "upmain" and "downmain" attributes.
#'
#' @inheritParams hy
#' @param warn_dendritic logical if TRUE and a dendritic `toid` attribute is
#' provided, a warning will be emitted as toid is expected to be non-dendritic
#' for any `downmain` to be `FALSE`.
#' @details
#'
#' Required attributes: `id` and `toid` or `fromnode` and `tonode`, `divergence`, `levelpath`
#'
#' `divergence` holds 0, 1, or 2: 0 where there is only one downstream
#' connection, 1 for the main connection downstream of a diversion, and 2 for
#' a secondary connection downstream of a diversion. `levelpath` is an
#' identifier, integer or, beyond 32 bits, character, with one and only one
#' matching value upstream at each confluence.
#'
#' @return data.frame "id", "toid", "upmain" and "downmain" attributes. A check
#' is run to ensure upmain and downmain are valid with at most one upmain
#' and at most one downmain from any given network element.
#'
#' @seealso [hy_flownetwork], [hy_leveled], [hy_node], [add_levelpaths()]
#' @export
#' @name to_flownetwork
#' @examples
#' f <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' to_flownetwork(f)
#'
to_flownetwork <- function(x, warn_dendritic = TRUE) {
  UseMethod("to_flownetwork")
}

#' @name to_flownetwork
#' @export
to_flownetwork.data.frame <- function(x, warn_dendritic = TRUE) {

  x <- hy(x, clean = TRUE)

  to_flownetwork(x, warn_dendritic)
}

#' @name to_flownetwork
#' @export
to_flownetwork.hy <- function(x, warn_dendritic = TRUE) {
  hy_classify_and_redispatch(x, "to_flownetwork", "hy_leveled",
    hy_guidance_leveled, warn_dendritic = warn_dendritic)
}

#' @name to_flownetwork
#' @export
to_flownetwork.hy_node <- function(x, warn_dendritic = TRUE) {

  if (all(c(divergence, levelpath) %in% names(x)))
    return(to_flownetwork.hy_leveled(x, warn_dendritic))

  warning("fromnode and tonode alone do not say which flowline continues the ",
    "main path at a divergence or confluence, so the converted network ",
    "carries no upmain or downmain. Call add_divergence(), given the coastal ",
    "and inland outlets, then add_levelpaths(), before to_flownetwork() to set ",
    "them.", call. = FALSE)

  # flownetwork carries topology only; the source hy_node remains
  # intact in the caller's environment with its full attribute set.
  nodes <- data.frame(
    id = x[[id]],
    fromnode = x[[fromnode]],
    tonode = x[[tonode]]
  )
  class(nodes) <- c("hy", class(nodes))
  nodes <- new_hy_node(nodes)

  edges <- add_toids(nodes, return_dendritic = FALSE)

  new_hy_flownetwork(data.frame(id = edges$id, toid = edges$toid))
}

#' @name to_flownetwork
#' @export
to_flownetwork.hy_topo <- function(x, warn_dendritic = TRUE) {

  # with levelpath, the body runs and stops on a missing divergence itself
  # (flownetwork_divergence_required, B-2)
  if (levelpath %in% names(x))
    return(to_flownetwork.hy_leveled(x, warn_dendritic))

  stop_needs_leveled("to_flownetwork", x)
}

# A non-dendritic id/toid table with divergence and levelpath, the input the
# function took before the hy class split (RULES B-3: it recursed without end).
#' @name to_flownetwork
#' @export
to_flownetwork.hy_flownetwork <- function(x, warn_dendritic = TRUE) {

  to_flownetwork.hy_leveled(x, warn_dendritic)
}

#' @name to_flownetwork
#' @export
to_flownetwork.hy_leveled <- function(x, warn_dendritic = TRUE) {

  # Condition text is the remedies.json text of each key (A-10).
  if (toid %in% names(x) && warn_dendritic && !any(duplicated(x$id)))
    warning("toid gives each flowline one downstream flowline, so the minor ",
      "channels (divergence 2) where a flowline splits are not in the table and ",
      "downmain, the flag on the row that follows the main channel, cannot mark ",
      "them. Pass the network with fromnode and tonode, ",
      "or as an id/toid table that keeps every downstream connection, to ",
      "mark them.", call. = FALSE)

  if (fromnode %in% names(x) && !toid %in% names(x))
    x <- add_toids(as_hy_node(x), return_dendritic = FALSE)

  if (!divergence %in% names(x))
    stop("to_flownetwork() sets downmain from divergence, which marks the ",
      "main channel 1 and minor channels 2 where a flowline splits; the network ",
      "has no divergence column. Compute it with add_divergence(), passing the ",
      "ids of the network's end flowlines as coastal_outlet_ids or ",
      "inland_outlet_ids, and call again.", call. = FALSE)

  if (!levelpath %in% names(x))
    stop("to_flownetwork() sets upmain from levelpath, the identifier of the ",
      "main river each flowline lies on; the network has no levelpath column. ",
      "Compute it with add_levelpaths() and call again.", call. = FALSE)

  orig_names <- attr(x, "orig_names")

  x <- select(st_drop_geometry(x), all_of(c(id, toid, divergence, levelpath)))

  attrs <- distinct(select(x, all_of(c(id, divergence, levelpath))))

  # the first of divergence and levelpath whose rows disagree within one id
  if (anyDuplicated(attrs$id)) {
    for (col in c(divergence, levelpath)) {
      one <- distinct(attrs[c(id, col)])
      bad <- one$id[duplicated(one$id)]
      if (length(bad)) {
        stop_flownetwork_attribute_inconsistent(
          accumulate_column_name(col, orig_names), unique(one$id[one$id %in% bad]))
      }
    }
  }

  x <- x |>
    left_join(select(attrs, toid = id, toid_divergence = divergence),
      by = "toid") |>
    left_join(select(attrs, all_of(c(toid = id, toid_level = levelpath))),
      by = "toid")

  # A connection to a flowline outside the table (I-4) has no divergence or
  # levelpath to read.
  inside <- x$toid %in% x$id

  read <- unique(c(x$id[inside], x$toid[inside]))
  lp_missing <- unique(x$id[is.na(x$levelpath) & x$id %in% read])

  if (length(lp_missing))
    stop("Column levelpath has no value on these flowlines: ",
      paste(lp_missing, collapse = ", "),
      ". upmain marks the upstream flowline that continues the levelpath of ",
      "the flowline it drains to, so every connection needs levelpath at ",
      "both ends. Compute it with add_levelpaths() and call again.",
      call. = FALSE)

  dv_missing <- unique(x$id[is.na(x$divergence) & x$id %in% x$toid[inside]])

  if (length(dv_missing))
    stop("Column divergence has no value on these flowlines: ",
      paste(dv_missing, collapse = ", "),
      ". downmain marks the main channel where a flowline splits, read from the ",
      "divergence of each downstream flowline (0 not below a divergence, 1 ",
      "the main channel, 2 a minor channel), so every flowline a connection ",
      "drains to needs divergence. Compute it with add_divergence(), passing ",
      "the ids of the network's end flowlines as coastal_outlet_ids or ",
      "inland_outlet_ids, and call again.", call. = FALSE)

  dm_inside <- inside & x$toid_divergence != 2

  # A connection leaving the table is the main path only when no connection
  # inside is and it is the flowline's only connection leaving the table.
  out_repeat <- x$id[!inside][duplicated(x$id[!inside])]

  x$downmain <- dm_inside |
    (!inside & !x$id %in% x$id[dm_inside] & !x$id %in% out_repeat)
  x$upmain <- inside & x$toid_level == x$levelpath

  x <- distinct(select(x, id, toid, upmain, downmain))

  dm <- x[x$downmain, ]
  um <- x[x$upmain, ]

  dm_repeat <- unique(dm$id[duplicated(dm$id)])

  if (length(dm_repeat))
    stop("These downstream flowlines leave a split where more than one is ",
      "coded as the main channel (divergence other than 2): ",
      paste(dm$toid[dm$id %in% dm_repeat], collapse = ", "),
      ". Where a flowline splits, one downstream flowline is the main channel ",
      "and the rest are minor channels (divergence 2). Recompute divergence ",
      "with add_divergence(), passing the ids of the network's end flowlines as ",
      "coastal_outlet_ids or inland_outlet_ids, and call again.",
      call. = FALSE)

  um_repeat <- unique(um$toid[duplicated(um$toid)])

  if (length(um_repeat))
    stop("These upstream flowlines each continue the levelpath of the ",
      "flowline they drain to: ", paste(um$id[um$toid %in% um_repeat], collapse = ", "),
      ". Where flowlines join, one upstream flowline carries the downstream ",
      "flowline's levelpath, the main river, and the rest join it. Recompute ",
      "levelpath with add_levelpaths() and call again.", call. = FALSE)

  # to_flownetwork() is the user-facing producer: drop hy round-trip
  # metadata so the result is a topology-only junction table.
  attr(x, "orig_names") <- NULL
  attr(x, "dendritic")  <- NULL

  new_hy_flownetwork(x)
}
