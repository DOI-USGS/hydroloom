#' Accumulate Variable Downstream
#' @description given a variable, accumulate according to network topology.
#' See details for additional information.
#'
#' @inheritParams hy
#' @param var variable to accumulate.
#' @param total logical if TRUE, accumulation will use "total" apportionment
#' if FALSE, divergence or dendritic apportionment will apply ( see details).
#' @param quiet logical if TRUE, no message or progress bar is shown.
#' @details
#'
#' Required attributes: `id` and `toid`, or `id`, `fromnode`, and `tonode`; `divergence` where flow splits, `total` is `FALSE`, and there is no `divergence_fraction`.
#'
#' Conditionally: `divergence_fraction`
#' (if divergence apportioned routing is desired).
#'
#' Accumulation Methods:
#'
#'    Divergence apportioned (divergence routing): Where upstream values are passed with
#'    fractional apportionment such that each downstream connection gets between
#'    0 and 100 percent of the upstream value. Requires a "divergence_fraction"
#'    attribute and the "total" parameter to be `FALSE`.
#'
#'    Dendritic apportionment (no divergence routing): Where upstream values are not passed to
#'    secondary paths at all -- this is essentially a special case of divergence
#'    apportioned where no diversion fraction value is provided and 0 is
#'    assumed for all divergences. Do not include a "divergence_fraction" and
#'    set "total" to `FALSE`.
#'
#'    No apportionment (total upstream): where upstream values are passed without being
#'    apportioned such that each downstream connection gets the full upstream
#'    value and there is special handling where diversions join back to the main
#'    flow to avoid double counting. This is also referred to as
#'    "total upstream routing". Set "total" to TRUE.
#'
#' "No apportionment" (total upstream) routing includes considerably more logic
#' and requires a notable amount more computation to avoid double counting
#' through systems of diverted channels. The implementation has been tested
#' to match the total drainage area calculations of NHDPlusV2.
#'
#' When flow splits at a diversion, the duplicated part is tracked until it
#' recombines with the non-duplicated part. In this tracking, both nested
#' diversions and diversions that have two or more flow splits in one place
#' are supported. For this algorithm to work, it is critical that the supplied
#' data be a directed acyclic graph. Where flow splits, dendritic and
#' divergence apportioned routing need a divergence
#' attribute where 0 indicates no diversion, 1 indicates the main catchment downstream
#' of a diversion and 2 indicates a secondary (one or more) downstream of a
#' diversion.
#'
#' @name accumulate_downstream
#' @returns values of `var` accumulated downstream, one per row of the
#' network, in row order. In R, a double vector with one element per row.
#' In Python, a float64 Series with the input's index.
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' net <- navigate_network_dfs(x, 8893236, "up")
#'
#' x <- x[x$COMID %in% unlist(net), ]
#'
#' # All default gives dendritic routing
#' x$dend_totdasqkm <- accumulate_downstream(add_toids(x), "AreaSqKM")
#' x$diff <- x$TotDASqKM - x$dend_totdasqkm
#'
#' # notice that diversions reset as if they were headwaters
#' plot(x['dend_totdasqkm'], lwd = x$dend_totdasqkm / 20)
#'
#' # add a diversion_fraction that splits flow evenly
#' # max(dplyr::n()) is the number of flowlines in a FromNode group.
#' y <- x |>
#'   dplyr::group_by(FromNode) |>
#'   dplyr::mutate(divergence_fraction = 1 / max(dplyr::n())) |>
#'   dplyr::ungroup()
#'
#' y$div_totdasqkm <- accumulate_downstream(y, "AreaSqKM")
#'
#' # notice that diversions don't reset -- they carry a fraction of area
#' plot(y['div_totdasqkm'], lwd = y$div_totdasqkm / 20)
#'
#' # total upstream routing
#' z <- x |>
#'   dplyr::select(COMID, FromNode, ToNode, Divergence, AreaSqKM, TotDASqKM)
#'
#' z$tot_totdasqkm <- accumulate_downstream(z, "AreaSqKM", total = TRUE)
#'
#' plot(z['tot_totdasqkm'], lwd = z$tot_totdasqkm / 20)
#'
#' # equivalent values from the nhdplusv2 match!
#'
#' any(abs(z$tot_totdasqkm - z$TotDASqKM) > 0.001)
#'
accumulate_downstream <- function(x, var, total = FALSE, quiet = FALSE) {

  if (!var %in% names(x)) stop(var, " must be in x")

  UseMethod("accumulate_downstream")

}

#' @name accumulate_downstream
#' @export
accumulate_downstream.data.frame <- function(x, var, total = FALSE, quiet = FALSE) {
  x <- hy(x)

  accumulate_downstream(x, var = attr(x, "orig_names")[var], total = total, quiet = quiet)
}

#' @name accumulate_downstream
#' @export
accumulate_downstream.hy <- function(x, var, total = FALSE, quiet = FALSE) {
  hy_classify_and_redispatch(x, "accumulate_downstream", "hy_topo",
    hy_guidance_topo, var = var, total = total, quiet = quiet)
}

#' @name accumulate_downstream
#' @export
accumulate_downstream.hy_node <- function(x, var, total = FALSE, quiet = FALSE) {

  accumulate_downstream.hy_topo(x, var, total, quiet)
}

#' @name accumulate_downstream
#' @export
accumulate_downstream.hy_flownetwork <- function(x, var, total = FALSE, quiet = FALSE) {
  accumulate_downstream.hy_topo(x, var, total, quiet)
}

#' @name accumulate_downstream
#' @export
accumulate_downstream.hy_topo <- function(x, var, total = FALSE, quiet = FALSE) {

  if (nrow(x) == 0) return(numeric())

  var <- as.character(var)

  required_atts <- c(id, toid, var)

  net <- add_toids_internal(x, c(var, divergence_fraction, required_atts))

  dendritic <- length(unique(net$id)) == nrow(net)

  # divergence and divergence_fraction are read only where flow splits and
  # is apportioned (total = FALSE); total routing needs neither (B-2, B-3).
  # divergence is read only where there is no divergence_fraction; with one,
  # f(i) is the fraction, so the divergence column is not required (B-2)
  if (!dendritic && !total) {

    error_context <- "accumulate_downstream for a non-dendritic network"

    if (divergence_fraction %in% names(net)) {
      required_atts <- c(required_atts, divergence_fraction)
    } else {
      required_atts <- c(required_atts, divergence)
    }

  } else {

    error_context <- "accumulate_downstream"
  }

  check_names(net, required_atts, error_context)

  # the columns whose values are read: var, and where flow splits and is
  # apportioned (total = FALSE) divergence_fraction, or divergence where
  # there is no divergence_fraction; divergence beside the fraction passes
  # through untouched (B-2)
  read_atts <- if (dendritic || total) var else setdiff(required_atts, c(id, toid))

  divergence_read <- divergence %in% read_atts

  check_accumulate_values(x, read_atts, attr(x, "orig_names"), divergence_read)

  # divergence beside divergence_fraction is not selected, so rows of one
  # flowline that disagree in it keep one row per flowline below
  net <- select(net, all_of(as.character(required_atts)))

  # a text divergence that reads as a decimal number is that number (B-2,
  # B-4); text with no numeric reading stopped in check_accumulate_values()
  if (divergence_read)
    net[[divergence]] <- number_or_text(net[[divergence]])$value

  net[[var]] <- as.double(net[[var]])

  x <- select(st_drop_geometry(x), id)

  net[["toid"]] <- replace_na(net[["toid"]], get_outlet_value(net))

  # without a divergence attribute here the network is dendritic, total
  # routing is asked for, or divergence_fraction is read in its place, none
  # of which reads it, so all are 0
  if (!divergence %in% names(net)) net[[divergence]] <- 0

  # if no divergence fraction or total is true, we can set 1 for divergence = 1 and 0 for 2
  if (!divergence_fraction %in% names(net)) {
    if (!total && !quiet)
      message("Dendritic routing will be applied. Diversions are assumed to have 0 flow fraction.")
    net[[divergence_fraction]] <- ifelse(net$divergence == 2, 0, 1)
    required_atts <- unique(c(required_atts, divergence_fraction))
  }

  net <- net |>
    select(all_of(required_atts)) |>
    distinct() |>
    # First sort so we have upstream first and outlets last.
    sort_network()

  # Now generate a working index against the sorted data.
  # Find fromids from the working index.
  # columns of the included matrix correspond to the index ids.
  # rows of the matrix correspond to adjacent upstream ids
  froms <- make_index_ids(net, mode = "from")

  out <- select(net, any_of(c(id, as.character(var), divergence_fraction, divergence))) |>
    distinct()

  prog <- pbapply::dopb() & !quiet & length(froms$lengths) > 10000

  if (prog) {
    pb = txtProgressBar(0, length(froms$lengths), style = 3)
    on.exit(close(pb))
  }

  if (total) {
    # Step 1: identify bridges (Tarjan's, O(V+E)), by id, so a stop from
    # get_bridge_flowlines() names the flowlines by id (B-2).
    bridge_ids <- bridge_flowlines(hy(select(net, all_of(c(id, toid)))), quiet,
      "accumulate_downstream")

    is_bridge <- out$id %in% bridge_ids

    # Step 2: topological sort already applied above via sort_network().
    # Step 3: accumulate in topological order.

    # w(e) preserved; acc[i] is overwritten with T(e) as we go.
    #
    # acc is a hoisted plain numeric vector, not out[[var]]. Writing
    # `out[[var]][i] <- ...` inside the loop re-assigns the whole tibble
    # column on every iteration, which makes the accumulation quadratic in
    # nrow(out): measured on synthetic dendritic networks, 1.6 s at 25k
    # rows, 4.3 s at 50k, 11.6 s at 100k, 31.8 s at 200k. Hoisting and
    # writing back once is linear and gives identical results -- 0.02 s,
    # 0.02 s, 0.05 s, 0.09 s for the same four sizes. At CONUS scale
    # (6.3M rows) this is the difference between hours and seconds.
    w   <- out[[var]]
    acc <- out[[var]]

    # rename for the dfs helper's contract
    names(froms)[names(froms) == "froms"] <- "to"

    for (i in seq_along(froms$lengths)) {
      if (!i %% 100 && prog)
        setTxtProgressBar(pb, i)

      l <- froms$lengths[i]
      if (l == 0) next

      upstream <- froms$to[seq_len(l), i]

      if (all(is_bridge[upstream])) {
        # Dendritic fast path: U = {i}, B_U = upstream bridges.
        # Each acc[u] already holds T(u) by topological order.
        acc[i] <- w[i] + sum(acc[upstream])

      } else {
        # General case: local upstream DFS on non-bridge edges, halt at bridges.
        dfs <- dfs_upstream_nonbridge(froms, start = i, is_bridge = is_bridge)
        acc[i] <- sum(w[dfs$U]) + sum(acc[dfs$B_U])
      }
    }

    out[[var]] <- acc

    } else {

    # Hoisted for the same reason as the `total` branch above -- see the
    # comment there for the measured cost of writing into the tibble
    # column inside the loop.
    acc   <- out[[var]]
    dfrac <- out[[divergence_fraction]]

    for (i in seq_along(froms$lengths)) {

      if (!i %% 100 && prog)
        setTxtProgressBar(pb, i)

      l <- froms$lengths[i]

      # nothing to do if nothing upstream
      if (l > 0) {

        # sum the current value with the fraction of upstream flows coming in
        acc[i] <- sum(acc[i], acc[froms$froms[1:l, i]] * dfrac[i])

      }
    }

    out[[var]] <- acc
  }

  if (prog)
    setTxtProgressBar(pb, i)

  left_join(x, out, by = "id")[[var]]

}

# Upstream DFS from `start`, traversing only non-bridge edges, halting at
# bridges. Returns list(U, B_U):
#   U   = indices visited via non-bridge edges, including `start` itself
#   B_U = indices of the boundary bridges encountered as halt points
# froms: list with $to (matrix: rows = upstream slots, cols = nodes) and
#        $lengths (integer vector: valid slot count per node).
# is_bridge: logical vector aligned with node indices.
#' @noRd
dfs_upstream_nonbridge <- function(froms, start, is_bridge) {

  n <- length(froms$lengths)

  visited <- logical(n)
  stack <- integer(n)
  sp <- 0L

  U_buf <- integer(n)
  U_n <- 0L
  BU_buf <- integer(n)
  BU_n <- 0L

  sp <- sp + 1L
  stack[sp] <- start

  while (sp > 0L) {
    node <- stack[sp]
    sp <- sp - 1L

    if (visited[node]) next
    visited[node] <- TRUE

    U_n <- U_n + 1L
    U_buf[U_n] <- node

    l <- froms$lengths[node]
    if (l == 0L) next

    for (k in seq_len(l)) {
      a <- froms$to[k, node]
      if (a == 0L || visited[a]) next

      if (is_bridge[a]) {
        visited[a] <- TRUE
        BU_n <- BU_n + 1L
        BU_buf[BU_n] <- a
      } else {
        sp <- sp + 1L
        stack[sp] <- a
      }
    }
  }

  list(U = U_buf[seq_len(U_n)], B_U = BU_buf[seq_len(BU_n)])
}

# The column as the caller named it (B-2): the source name hy() read as the
# hydroloom name, or the hydroloom name where there is none.
accumulate_column_name <- function(col, orig_names) {

  name <- names(orig_names)[match(col, orig_names)]
  if (length(name) == 0 || is.na(name)) name <- col

  name
}

# Every flowline needs a value, and one value, in each column the
# accumulation reads (B-1, S-6): the first column, in `cols` order, with a
# missing value stops with accumulate_value_missing; then the first whose
# rows disagree within one id stops with accumulate_value_inconsistent. Ids
# are listed each once, in the order of each one's first row in the input.
check_accumulate_values <- function(x, cols, orig_names, divergence_read) {

  ids <- x$id

  for (col in cols) {
    missing <- is.na(x[[col]])
    if (any(missing)) {
      stop_accumulate_value_missing(accumulate_column_name(col, orig_names),
        unique(ids[missing]))
    }
  }

  # a divergence with no numeric reading after SPEC I-16, such as "Minor",
  # would be read as not 2 and route the full total down a minor path (B-1,
  # B-2; remedies.json key accumulate_divergence_not_number); not checked
  # where divergence_fraction is present, since divergence is not read there
  if (divergence_read) {
    text <- number_or_text(x[[divergence]])$text
    if (any(text)) {
      stop_accumulate_divergence_not_number(
        accumulate_column_name(divergence, orig_names), unique(ids[text]))
    }
  }

  for (col in cols) {
    pairs <- unique(data.frame(id = ids, value = x[[col]]))
    bad <- unique(pairs$id[duplicated(pairs$id)])
    if (length(bad)) {
      stop_accumulate_value_inconsistent(accumulate_column_name(col, orig_names),
        unique(ids[ids %in% bad]))
    }
  }

  invisible(NULL)
}

# Text of remedies.json key accumulate_value_missing (A-10).
stop_accumulate_value_missing <- function(column, ids) {

  stop("Column ", column, " has no value on these flowlines: ",
    paste(ids, collapse = ", "), ". accumulate_downstream() carries each ",
    "flowline's value of var into the flowlines downstream of it; with ",
    "total = FALSE, divergence_fraction, or divergence where the table has ",
    "no fraction, decides how a split divides that value. A flowline with no value in the column leaves ",
    "every flowline downstream of it without a total. ",
    "Give each listed flowline a value in the column, then call again.",
    call. = FALSE)
}

# Text of remedies.json key accumulate_divergence_not_number (A-10).
stop_accumulate_divergence_not_number <- function(column, ids) {

  stop("Column ", column, " holds a value that is not a number on these ",
    "flowlines: ", paste(ids, collapse = ", "), ". Where flow splits and ",
    "total = FALSE, accumulate_downstream() reads divergence to divide the ",
    "value above the split: a flowline with divergence 2 is a minor path ",
    "and, with no divergence_fraction, starts again from its own value, so ",
    "a text value read as not 2 would carry the full total down a minor ",
    "path. The labels none, main, and minor are read as 0, 1, and 2; ",
    "another form, such as Minor, is not. Recompute divergence with ",
    "add_divergence(), passing the ids of the network's outlet flowlines as ",
    "coastal_outlet_ids or inland_outlet_ids, or give the listed flowlines ",
    "their number from the source data, or add divergence_fraction, which ",
    "accumulate_downstream() reads in its place, then call again. ",
    "add_divergence() recodes every divergence, NHDPlus Divergence ",
    "included.", call. = FALSE)
}

# Text of remedies.json key accumulate_value_inconsistent (A-10).
stop_accumulate_value_inconsistent <- function(column, ids) {

  stop("These flowlines carry more than one value of ", column,
    " across their rows: ", paste(ids, collapse = ", "), ". ", column,
    " describes a flowline, not a connection, so every row of one id holds ",
    "the same value. Give every row of each listed id the same ", column,
    ", from the source data, then call again.", call. = FALSE)
}
