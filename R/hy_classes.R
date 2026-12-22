##### hy_classes.R -- S3 class hierarchy constructors, query helpers, and print methods #####

# ---- class documentation pages ----

#' @title hy_topo: self-referencing edge list
#'
#' @description
#' A `hy_topo` object is a self-referencing edge list representing either
#' a catchment topology or a flowline topology: one row per feature,
#' carrying an `id` and a `toid` that points at the immediately downstream
#' feature. This is the main representation for downstream traversal,
#' topological sorting, and most accumulation algorithms in hydroloom.
#'
#' Catchment topology and flowline topology are functionally separate
#' graphs. A catchment carries a known local drainage area and is 1:1
#' with its flowpath (the linear realization of the catchment). A
#' flowline is a linear feature without a committed local drainage area
#' — it may coincide with a catchment's flowpath, but that relationship
#' is not guaranteed. `hy_topo` represents either graph; the two are
#' practically related but should not be conflated.
#'
#' `hy_topo` inherits from `hy`. The enriched subclass `hy_leveled` extends
#' `hy_topo` with topo-sort and levelpath columns, so methods written for
#' `hy_topo` apply to `hy_leveled` objects without modification.
#'
#' @details
#' `hy_topo` requires unique `id`. A divergence would need two downstream
#' connections from the same upstream feature — that is, two rows with
#' the same `id` — and `hy_topo` does not permit that. Networks with
#' divergences belong in [hy_node] (a bipartite graph through
#' `fromnode`/`tonode`) or in [hy_flownetwork] (a junction table that
#' annotates main and diverted paths). When the internal classifier called
#' from [hy()] sees a duplicated `id` in an `id`/`toid` table, it produces
#' an `hy_flownetwork` rather than an `hy_topo`.
#'
#' For the authoritative, programmatic view of which functions are callable
#' on a particular object, use [hy_capabilities()].
#'
#' @section Required columns:
#' \itemize{
#'   \item `id` — catchment or flowline identifier, unique across rows
#'   \item `toid` — `id` of the immediately downstream feature; network
#'     outlets carry the reserved outlet value (`0` for numeric ids,
#'     `""` for character)
#' }
#'
#' See [hydroloom_name_definitions] for the canonical column definitions
#' and accepted aliases.
#'
#' @section Functions that operate on hy_topo:
#' \itemize{
#'   \item Topology and sorting: [sort_network()], [add_topo_sort()],
#'     [check_hy_graph()]
#'   \item Path enrichment: [add_levelpaths()], [add_pathlength()],
#'     [add_streamorder()]
#'   \item Accumulation and traversal: [accumulate_downstream()],
#'     [navigate_hydro_network()], [navigate_network_dfs()],
#'     [make_index_ids()]
#' }
#'
#' Call [hy_capabilities()] on a specific object to see which functions
#' are callable on it given its current columns.
#'
#' @section Conversions to other representations:
#' \itemize{
#'   \item To [hy_node] (bipartite graph): [make_node_topology()]
#'   \item To [hy_leveled] (enriched edge list): [add_levelpaths()],
#'     which adds `topo_sort`, `levelpath`, and `levelpath_outlet_id`
#'   \item To [hy_flownetwork] (junction table): [add_levelpaths()] then
#'     [to_flownetwork()]
#' }
#'
#' @seealso
#' [hy], [hy_leveled], [hy_node], [hy_flownetwork],
#' [hy_capabilities()], [hy_network_type()], [is_dendritic()],
#' [add_toids()], [sort_network()], [make_node_topology()]
#'
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' z <- add_toids(hy(x))
#'
#' hy_network_type(z)
#'
#' z
#'
#' @name hy_topo
NULL

#' @title hy_leveled: enriched self-referencing edge list
#'
#' @description
#' A `hy_leveled` object is a `hy_topo` carrying the additional columns
#' produced by stream leveling: `topo_sort`, `levelpath`, and
#' `levelpath_outlet_id`. These columns are what mainstem-aware operations
#' (Pfafstetter coding, stream level, junction-table conversion) need in
#' order to run.
#'
#' `hy_leveled` is a strict subclass of `hy_topo`, so every function that
#' accepts a `hy_topo` accepts a `hy_leveled` as well.
#'
#' @details
#' `hy_leveled` exists to mark a `hy_topo` as having been through
#' [add_levelpaths()] so downstream functions can dispatch on the presence
#' of leveling without re-checking column names. The leveling columns
#' encode mainstem path identity (`levelpath`), the outlet that closes
#' that path (`levelpath_outlet_id`), and the topological order along
#' the network (`topo_sort`).
#'
#' Like `hy_topo`, `hy_leveled` requires unique `id` and cannot represent
#' divergences as duplicated rows. Convert to [hy_flownetwork] via
#' [to_flownetwork()] to preserve main and diverted paths in junction-table
#' form.
#'
#' @section Required columns:
#' \itemize{
#'   \item `id` — catchment or flowline identifier, unique across rows
#'   \item `toid` — `id` of the immediately downstream feature
#'   \item `topo_sort` — topological sort order (NHDPlus hydrosequence)
#'   \item `levelpath` — mainstem path identifier
#'   \item `levelpath_outlet_id` — outlet `id` that closes each levelpath
#' }
#'
#' See [hydroloom_name_definitions] for the canonical column definitions.
#'
#' @section Functions that operate on hy_leveled:
#' All `hy_topo` methods, plus the leveling-aware operations:
#' \itemize{
#'   \item Mainstem coding: [add_pfafstetter()], [add_streamlevel()]
#'   \item Junction-table conversion: [to_flownetwork()]
#' }
#'
#' Call [hy_capabilities()] on a specific object for the authoritative
#' list given its current columns.
#'
#' @section Conversions to other representations:
#' \itemize{
#'   \item To [hy_node] (bipartite graph): [make_node_topology()]
#'   \item To [hy_flownetwork] (junction table): [to_flownetwork()],
#'     which uses `levelpath` to decide which connection at a divergence
#'     is the main path
#' }
#'
#' @seealso
#' [hy], [hy_topo], [hy_node], [hy_flownetwork],
#' [hy_capabilities()], [hy_network_type()],
#' [add_levelpaths()], [add_pfafstetter()], [to_flownetwork()]
#'
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' z <- add_levelpaths(add_toids(hy(x)),
#'                     name_attribute = "GNIS_ID",
#'                     weight_attribute = "arbolate_sum")
#'
#' hy_network_type(z)
#'
#' @name hy_leveled
NULL

#' @title hy_node: bipartite feature-and-nexus graph
#'
#' @description
#' A `hy_node` object is a bipartite graph over catchments or flowlines
#' and nexuses: each catchment (or flowline) is one row, carrying a
#' `fromnode` (the upstream nexus it leaves) and a `tonode` (the
#' downstream nexus it enters). Connectivity is recovered by matching
#' `tonode` to `fromnode` across rows. This is the representation that
#' natively supports divergences without duplicating rows — a divergence
#' is simply a nexus with more than one outgoing feature.
#'
#' As with `hy_topo`, a `hy_node` represents either a catchment topology
#' or a flowline topology. Catchments carry a known local drainage area
#' and are 1:1 with their flowpaths; flowlines are linear features
#' without a committed local drainage area. The two graphs are
#' practically related but functionally distinct.
#'
#' `hy_node` inherits from `hy`.
#'
#' @details
#' Because divergences are encoded through shared node identifiers
#' rather than row duplication, `hy_node` requires unique `id` even on
#' non-dendritic networks. The `fromnode`/`tonode` pair carries the
#' connectivity that an `id`/`toid` edge list cannot.
#'
#' `hy_node` is the entry point for hydroloom's divergence-aware
#' operations: [add_divergence()] flags main and diverted paths from
#' geometry, [add_return_divergence()] marks where diverted paths return
#' to the main, and [subset_network()] walks the bipartite graph during
#' subsetting.
#'
#' @section Required columns:
#' \itemize{
#'   \item `id` — catchment or flowline identifier, unique across rows
#'   \item `fromnode` — upstream nexus identifier
#'   \item `tonode` — downstream nexus identifier
#' }
#'
#' See [hydroloom_name_definitions] for the canonical column definitions.
#'
#' @section Functions that operate on hy_node:
#' \itemize{
#'   \item Divergence handling: [add_divergence()], [add_return_divergence()]
#'   \item Subsetting: [subset_network()]
#'   \item Edge-list construction: [add_toids()]
#' }
#'
#' Call [hy_capabilities()] on a specific object for the authoritative
#' list given its current columns.
#'
#' @section Conversions to other representations:
#' \itemize{
#'   \item To [hy_topo] (self-referencing edge list): [add_toids()].
#'     With `return_dendritic = TRUE` (the default) the resulting `toid`
#'     drops secondary paths at divergences; set the option to `FALSE`
#'     and route through [to_flownetwork()] to keep them.
#' }
#'
#' @seealso
#' [hy], [hy_topo], [hy_leveled], [hy_flownetwork],
#' [hy_capabilities()], [hy_network_type()],
#' [make_node_topology()], [add_toids()], [add_divergence()],
#' [subset_network()]
#'
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' z <- hy(x)
#'
#' hy_network_type(z)
#'
#' z
#'
#' @name hy_node
NULL

#' @title hy_flownetwork: non-dendritic junction table
#'
#' @description
#' A `hy_flownetwork` object is a junction table — a non-dendritic edge
#' list of `id` and `toid` rows where `id` may repeat. Each row records
#' one connection between an upstream catchment or flowline and a
#' downstream one, and optional `upmain`/`downmain` logical columns
#' annotate which of the connections at a divergence is the main path.
#' This is the only edge-list-shaped representation in hydroloom that
#' preserves divergences directly.
#'
#' Unlike the other class pages on this index, `hy_flownetwork` does
#' **not** inherit from `hy` — `id` is not guaranteed to be a primary
#' key, and a `hy_flownetwork` passes [is.hy()] only when it carries
#' `orig_names`. The user-facing
#' producer [to_flownetwork()] drops the `orig_names` round-trip
#' metadata that `hy` carries; a `hy_flownetwork` produced by [hy()] or
#' `classify_hy()` from a non-dendritic data.frame may still have
#' `orig_names` attached internally so name-aligned dispatch can
#' restore the user's column names on return.
#'
#' @details
#' `hy_flownetwork` is what hydroloom's internal classifier produces
#' (via [hy()]) when an `id`/`toid` table has duplicated `id` values,
#' and what [to_flownetwork()] produces from a `hy_leveled` input. The `upmain`/`downmain` annotation, when
#' present, lets divergence-aware operations choose a main path without
#' having to re-derive it from levelpath identity each time.
#'
#' Several hydroloom operations that were originally written against
#' `hy_topo` accept `hy_flownetwork` directly through delegate methods,
#' because the underlying algorithm already tolerates non-dendritic
#' input: [add_streamorder()], [accumulate_downstream()],
#' [get_bridge_flowlines()], [add_levelpaths()], and
#' [make_node_topology()] all work on `hy_flownetwork` without
#' conversion.
#'
#' @section Required columns:
#' \itemize{
#'   \item `id` — catchment or flowline identifier; may be non-unique
#'   \item `toid` — downstream `id`
#' }
#'
#' Optional:
#' \itemize{
#'   \item `upmain` — logical, `TRUE` for the main upstream connection
#'     at each junction
#'   \item `downmain` — logical, `TRUE` for the main downstream
#'     connection at each junction
#' }
#'
#' See [hydroloom_name_definitions] for the canonical column definitions.
#'
#' @section Functions that operate on hy_flownetwork:
#' \itemize{
#'   \item Native operations: [navigate_network_dfs()], [make_index_ids()]
#'   \item Delegated to the `hy_topo` algorithm: [add_streamorder()],
#'     [accumulate_downstream()], [get_bridge_flowlines()],
#'     [add_levelpaths()], [make_node_topology()]
#' }
#'
#' Call [hy_capabilities()] on a specific object for the authoritative
#' list given its current columns.
#'
#' @section Conversions to other representations:
#' \itemize{
#'   \item To [hy_node] (bipartite graph): [make_node_topology()]
#' }
#'
#' Going the other direction — from `hy_node` or `hy_leveled` into
#' `hy_flownetwork` — is what [to_flownetwork()] is for.
#'
#' @seealso
#' [hy], [hy_topo], [hy_leveled], [hy_node],
#' [hy_capabilities()], [hy_network_type()], [is_dendritic()],
#' [to_flownetwork()], [navigate_network_dfs()], [make_index_ids()]
#'
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#'
#' z <- to_flownetwork(x)
#'
#' hy_network_type(z)
#'
#' z
#'
#' @name hy_flownetwork
NULL

# ---- internal constructors (not exported) ----

#' Create hy_topo from hy
#' @description self-referencing edge list: id, toid (unique id)
#' @param x hy object
#' @returns hy_topo object
#' @noRd
new_hy_topo <- function(x) {

  stopifnot(inherits(x, "hy"))

  check_names(x, c(id, toid), "hy_topo")

  if (any(duplicated(x$id)))
    hy_representation_error("hy_topo requires unique id. This self-referencing edge list ",
         "cannot have duplicated rows.\n",
         "  For non-dendritic connectivity, use:\n",
         "  - make_node_topology() for fromnode/tonode (hy_node)\n",
         "  - to_flownetwork() for junction table (hy_flownetwork)")

  class(x) <- unique(c("hy_topo", class(x)))

  x
}

#' Create hy_leveled from hy_topo
#' @description enriched edge list: + topo_sort, levelpath, levelpath_outlet_id
#' @param x hy object (promoted to hy_topo if needed)
#' @returns hy_leveled object
#' @noRd
new_hy_leveled <- function(x) {

  if (!inherits(x, "hy_topo")) x <- new_hy_topo(x)

  check_names(x, c(topo_sort, levelpath, levelpath_outlet_id), "hy_leveled")

  class(x) <- unique(c("hy_leveled", class(x)))

  x
}

#' Create hy_node from hy
#' @description fromnode/tonode graph: id, fromnode, tonode (unique id)
#' @param x hy object
#' @returns hy_node object
#' @noRd
new_hy_node <- function(x) {

  stopifnot(inherits(x, "hy"))

  check_names(x, c(id, fromnode, tonode), "hy_node")

  # Text of remedies.json key node_id_repeated (A-10); add_streamorder()
  # reaches it through node_connections() where an id's rows differ in nodes.
  if (any(duplicated(x$id)))
    hy_representation_error("These flowlines are given more than one pair of ",
      "fromnode and tonode, the identifiers of the points at their upstream and ",
      "downstream ends, across their rows: ",
      paste(unique(x$id[x$id %in% x$id[duplicated(x$id)]]), collapse = ", "),
      ". A flowline has one pair of ends. Give every row of each listed flowline ",
      "the same fromnode and tonode, from the source data, then call again.")

  class(x) <- unique(c("hy_node", class(x)))

  x
}

#' Create hy_flownetwork
#' @description Non-dendritic edge list. At minimum requires id and toid
#' (where id may be non-unique). Optionally includes upmain and downmain
#' logical columns that annotate main-path connectivity.
#' @param x data.frame with required columns
#' @returns hy_flownetwork object
#' @noRd
new_hy_flownetwork <- function(x) {

  check_names(x, c(id, toid), "hy_flownetwork")

  if (all(c(upmain, downmain) %in% names(x))) {

    dm <- x[x$downmain, ]

    # Text of remedies.json keys flownetwork_multiple_downmain and
    # flownetwork_multiple_upmain (A-10), named in order of first row.
    if (any(duplicated(dm$id)))
      stop("These flowlines have more than one row with downmain TRUE, so each ",
        "has more than one main downstream channel: ",
        paste(unique(dm$id[dm$id %in% dm$id[duplicated(dm$id)]]), collapse = ", "),
        ". downmain marks the one row that follows the main channel where a ",
        "river splits, since a flowline continues the main channel into one ",
        "downstream flowline. Set downmain TRUE on one row of each listed ",
        "flowline and call again.")

    um <- x[x$upmain, ]

    if (any(duplicated(um$toid)))
      stop("These flowlines receive more than one row with upmain TRUE, so each ",
        "has more than one main upstream path: ",
        paste(unique(um$toid[um$toid %in% um$toid[duplicated(um$toid)]]), collapse = ", "),
        ". upmain marks the one row that continues the main river into a ",
        "flowline where rivers join, since one upstream flowline continues the ",
        "main river into each flowline. Set upmain TRUE on one of those rows for ",
        "each listed flowline and call again.")

  }

  # hy_flownetwork is a separate junction table -- not a subclass of hy.
  # Strip any hy/hy_* classes that may have leaked in. orig_names may
  # remain attached when classify_hy() routes here from hy(), so that
  # internal .data.frame patterns can round-trip user column names.
  # The user-facing to_flownetwork() drops orig_names at its boundary.
  class(x) <- class(x)[!class(x) %in%
    c("hy", "hy_topo", "hy_leveled", "hy_node")]

  class(x) <- unique(c("hy_flownetwork", class(x)))

  x
}

# ---- internal classification helper ----

#' Re-classify a hy object based on its columns
#' @param x data.frame that should be a hy subclass
#' @returns x with appropriate hy subclass restored
#' @noRd
classify_hy <- function(x) {

  # ensure base hy class
  if (!inherits(x, "hy")) class(x) <- c("hy", class(x))

  # strip any stale hy subclasses before re-classifying
  class(x) <- class(x)[!class(x) %in%
    c("hy_topo", "hy_leveled", "hy_node", "hy_flownetwork")]

  has_id    <- "id" %in% names(x)
  has_toid  <- "toid" %in% names(x)
  has_nodes <- all(c("fromnode", "tonode") %in% names(x))
  unique_id <- has_id && !any(duplicated(x$id))

  if (has_id && has_toid && unique_id) {
    x <- new_hy_topo(x)
    if (all(c("topo_sort", "levelpath", "levelpath_outlet_id") %in% names(x)))
      x <- new_hy_leveled(x)
  } else if (has_id && has_toid && !unique_id) {
    # non-dendritic edge list -> flownetwork
    x <- new_hy_flownetwork(x)
  } else if (has_id && has_nodes && unique_id) {
    x <- new_hy_node(x)
  }

  x
}

#' Try to downcast hy_topo to hy_node
#' @description When data has both toid and fromnode/tonode, classify_hy
#' prioritizes toid (hy_topo). Node-based functions need this helper to
#' re-classify as hy_node when node columns are present.
#' @param x hy_topo object
#' @returns hy_node object if fromnode/tonode exist, otherwise unchanged x
#' @noRd
as_hy_node <- function(x) {

  if (all(c(fromnode, tonode) %in% names(x)) && !any(duplicated(x$id))) {
    class(x) <- class(x)[!class(x) %in% c("hy_topo", "hy_leveled")]
    class(x) <- unique(c("hy_node", class(x)))
  }

  x
}

#' Generate a guided dispatch error message
#' @description The text of remedies.json key needs_leveled where
#' required_class is hy_leveled, otherwise the function name followed by
#' guidance: needs_topo (hy_guidance_topo) or needs_node (hy_guidance_node).
#' @param fn_name character. Name of the function that was called.
#' @param required_class character. The class the function dispatches on.
#' @param x object that was passed.
#' @param guidance character. Instruction on how to convert.
#' @noRd
hy_dispatch_error <- function(fn_name, required_class, x, guidance) {

  if (identical(required_class, "hy_leveled")) stop_needs_leveled(fn_name, x)

  hy_representation_error(fn_name, guidance, call. = FALSE)
}

# The levelpath and topo_sort columns each function reads (remedies.json key
# needs_leveled).
leveled_reads <- list(
  add_pfafstetter = c("topo_sort", "levelpath"),
  navigate_hydro_network = c("topo_sort", "levelpath"),
  add_streamlevel = "levelpath",
  to_flownetwork = "levelpath")

#' Stop with the text of remedies.json key needs_leveled; needs_topo where the
#' network has every column the function reads, one row per id, and no toid or
#' fromnode/tonode; needs_one_row_per_id where it has the columns otherwise
#' @param fn_name character. Name of the function that was called.
#' @param x object that was passed.
#' @noRd
stop_needs_leveled <- function(fn_name, x) {

  reads <- leveled_reads[[fn_name]]
  if (is.null(reads)) reads <- c("topo_sort", "levelpath")

  absent <- setdiff(reads, names(x))

  # One row per id and no toid or fromnode/tonode: the table has no downstream
  # connections (remedies.json key needs_topo, RULES B-2).
  if (!length(absent) && !toid %in% names(x) &&
      !all(c(fromnode, tonode) %in% names(x)) &&
      id %in% names(x) && !anyDuplicated(x[[id]]))
    hy_representation_error(fn_name, hy_guidance_topo, call. = FALSE)

  # A flownetwork, or a table with id absent or repeated, can carry them all
  # (remedies.json key needs_one_row_per_id).
  if (!length(absent))
    hy_representation_error(fn_name, "() reads one row per id, and the ",
      "network repeats id or has none. Pass the table add_levelpaths() ",
      "returns, one row per flowline.", call. = FALSE)

  hy_representation_error(fn_name, "() reads ", paste(reads, collapse = ", "),
    ", and the network has no ", paste(absent, collapse = ", "),
    hy_guidance_leveled, call. = FALSE)
}

#' Signal an error of class hydroloom_representation_error
#' @description Used where the input is not the representation a function
#' needs (SPEC A-10). Message parts and `call.` behave as in `stop()`.
#' @param ... message parts, pasted together as `stop()` does.
#' @param call. logical. Include the calling function's call in the error.
#' @noRd
hy_representation_error <- function(..., call. = TRUE) {

  call <- if (call.) sys.call(-1) else NULL

  cond <- structure(list(message = .makeMessage(...), call = call),
    class = c("hydroloom_representation_error", "error", "condition"))

  stop(cond)
}

# ---- guidance constants ----

# Text of remedies.json key needs_topo after the function name (A-10).
hy_guidance_topo <- paste0(
  "() needs toid, each flowline's downstream flowline, and the network has ",
  "none. All rows are affected. Add a toid column from the source data, or, ",
  "where the network has fromnode and tonode, the identifiers of the points at ",
  "each end of every flowline, build it with add_toids(); then call again.")

# Text of remedies.json key needs_leveled after the missing columns (A-10).
hy_guidance_leveled <- paste0(
  ". levelpath, the identifier of the main river each flowline lies on, and ",
  "topo_sort, the upstream-to-downstream order, come from add_levelpaths(). ",
  "All rows are affected. Compute them with add_levelpaths(), building toid ",
  "first with add_toids() where the network has none, and call again.")

# Text of remedies.json key needs_node after the function name (A-10).
hy_guidance_node <- paste0(
  "() requires hy_node.\n  Supply data with fromnode/tonode columns, ",
  "or use make_node_topology() to build them.")

# ---- dispatch helpers (reduce boilerplate in S3 methods) ----

#' Classify a bare hy and re-dispatch, or error with guidance
#' @param x hy object
#' @param fn_name character. Name of the calling function.
#' @param required_class character. Class the function needs.
#' @param guidance character. How to convert.
#' @param ... arguments forwarded to the re-dispatched call.
#' @noRd
hy_classify_and_redispatch <- function(x, fn_name, required_class,
  guidance, ...) {

  x <- classify_hy(x)

  net_type <- hy_network_type(x)

  if (!identical(net_type, "hy")) {

    # check that a method exists for this type to avoid infinite recursion
    method <- utils::getS3method(fn_name, net_type, optional = TRUE)

    if (!is.null(method))
      return(method(x, ...))

  }

  hy_dispatch_error(fn_name, required_class, x, guidance)
}

#' Standard .data.frame method: hy() -> dispatch -> hy_reverse()
#' @param x data.frame
#' @param fn_name character. Name of the function to call.
#' @param ... arguments forwarded to fn_name.
#' @noRd
hy_as_dataframe <- function(x, fn_name, ...) {

  x <- hy(x)

  orig_names <- attr(x, "orig_names")

  x <- match.fun(fn_name)(x, ...)

  # Restore user column names. hy outputs reach here with orig_names
  # preserved through dispatch; hy_flownetwork outputs reach here
  # without it (flownetwork is not an hy subclass and strips the
  # attr), so we use the captured value to do the rename inline.
  if (!is.null(orig_names)) {
    rep_names <- names(orig_names)[match(names(x), orig_names)]
    names(x)[which(names(x) %in% orig_names)] <-
      rep_names[!is.na(rep_names)]
  }

  attr(x, "orig_names") <- NULL
  attr(x, "dendritic")  <- NULL
  class(x) <- class(x)[!class(x) %in% hy_classes]

  if (inherits(x, "sf") && !is.null(orig_names)) {
    sf_col <- attr(x, "sf_column")
    if (!is.null(sf_col) && sf_col %in% orig_names) {
      attr(x, "sf_column") <- names(orig_names)[orig_names == sf_col]
      x <- sf::st_sf(x)
    }
  }

  x
}

#' Convert hy_node to hy_topo and re-dispatch
#' @param x hy_node object
#' @param fn_name character. Function to call after conversion.
#' @param ... arguments forwarded.
#' @noRd
hy_node_to_topo <- function(x, fn_name, ...) {

  message("converting hy_node to hy_topo via add_toids(). ",
    "For large networks, call add_toids() explicitly ",
    "to avoid repeated conversion.")

  match.fun(fn_name)(add_toids(x), ...)
}

#' Convert hy_node to hy_flownetwork and re-dispatch
#' @description For functions that operate on the non-dendritic edge set.
#' Calls to_flownetwork() (which warns about dropped main-path info) then
#' re-dispatches.
#' @param x hy_node object
#' @param fn_name character. Function to call after conversion.
#' @param ... arguments forwarded.
#' @noRd
hy_node_to_flownetwork <- function(x, fn_name, ...) {

  match.fun(fn_name)(to_flownetwork(x), ...)
}

#' Try to downcast hy_topo to hy_node, then re-dispatch or error
#' @param x hy_topo object
#' @param fn_name character. Function to call after downcast.
#' @param guidance character. Guidance if downcast fails.
#' @param ... arguments forwarded.
#' @noRd
hy_topo_to_node <- function(x, fn_name, guidance = hy_guidance_node,
  ...) {

  x <- as_hy_node(x)

  if (inherits(x, "hy_node"))
    return(match.fun(fn_name)(x, ...))

  hy_dispatch_error(fn_name, "hy_node", x, guidance)
}

# ---- exported query helpers ----

#' What representation pattern does this network use?
#'
#' @description Returns the representation pattern of a network: the layout
#' its columns follow once \code{hy()} has aligned their names. In R, the
#' pattern is the most specific hydroloom S3 class the object carries, so
#' \code{x} is the output of \code{hy()}. The pattern names map to database /
#' graph representation patterns:
#' \itemize{
#'   \item \code{"hy_leveled"}: enriched edge list (+ topo_sort, levelpath)
#'   \item \code{"hy_topo"}: self-referencing edge list (id/toid, dendritic)
#'   \item \code{"hy_node"}: fromnode/tonode graph (id/fromnode/tonode)
#'   \item \code{"hy_flownetwork"}: junction table (id/toid/upmain/downmain)
#'   \item \code{"hy"}: name-aligned base object
#' }
#' @param x data.frame. A table of flowlines or catchments; columns hydroloom
#' knows by another name come from NHDPlusV2, NHDPlusHR, 3DHP, or elsewhere
#' (such as NHDPlus `COMID`, `ToCOMID`). In Python, columns hydroloom knows by
#' another name are renamed to hydroloom names first. In R,
#' \link{hydroloom_names} gives the source names hydroloom knows.
#' @returns character. One of \code{"hy_leveled"}, \code{"hy_topo"},
#' \code{"hy_node"}, \code{"hy_flownetwork"}, or \code{"hy"}. In R, the value
#' is \code{"not a hydroloom object"} when \code{x} carries no hydroloom
#' class.
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' hy_network_type(hy(x))
#'
hy_network_type <- function(x) {

  known <- c("hy_leveled", "hy_topo", "hy_node",
             "hy_flownetwork", "hy")

  found <- intersect(class(x), known)

  if (length(found) == 0) return("not a hydroloom object")

  found[1]
}

#' Is the network dendritic?
#'
#' @description Checks whether the network contains any divergences.
#' Returns \code{FALSE} if a \code{divergence} column exists with any
#' value of 2, if the table has a \code{toid} column and duplicated
#' \code{id} values (indicating row duplication from divergences), or if
#' the table has \code{fromnode} and \code{tonode} columns and two
#' flowlines leaving one \code{fromnode}.
#' Otherwise returns \code{TRUE}.
#' @param x data.frame or hy object to test.
#' @param validate_data logical. If \code{TRUE} (default), also checks
#' for duplicated ids and for flowlines that share a \code{fromnode}. In R,
#' if \code{FALSE}, only checks the \code{divergence} column (fast).
#' @returns logical. TRUE if the network is dendritic.
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' is_dendritic(hy(x))
#'
is_dendritic <- function(x, validate_data = TRUE) {

  # hy() output is aligned and checked already. Other input is aligned first
  # (RULES B-4); then the ingest conditions stop as in hy(): no id column
  # (no_id_column), a fractional or infinite identifier, a missing id, a flag
  # value other than 0 or 1, and a repeated (id, toid) pair (RULES B-1, B-3);
  # a divergence label is read as its code (SPEC I-16).
  if (!inherits(x, c("hy", "hy_flownetwork"))) {
    if (inherits(x, "sf")) x <- st_drop_geometry(x)

    in_names <- names(x)

    x <- align_names(x)

    stop_no_id_column(x)

    x <- ingest_ids(x, in_names)

    x <- ingest_flags(x, in_names)

    x <- ingest_codes(x)

    stop_repeated_pairs(x)
  }

  if (divergence %in% names(x) && any(x[[divergence]] == 2, na.rm = TRUE)) {
    return(FALSE)
  }

  if (validate_data && toid %in% names(x) && any(duplicated(x[[id]]))) {
    return(FALSE)
  }

  # With no divergence value of 2, a node table shows a divergence as two
  # flowlines leaving one fromnode, whether or not it has a divergence column;
  # a missing fromnode is no node, and rows repeating one flowline's fromnode
  # are one flowline (RULES B-1).
  if (validate_data && all(c(fromnode, tonode) %in% names(x))) {
    leaving <- unique(as.data.frame(x)[intersect(c(id, fromnode), names(x))])

    if (anyDuplicated(leaving[[fromnode]], incomparables = NA)) return(FALSE)
  }

  TRUE
}

#' What operations are available for this network?
#'
#' @description Returns a data.frame indicating which hydroloom
#' functions can operate on the input object given its current representation
#' and columns.
#'
#' Functions marked TRUE are directly callable. In R, use
#' \code{include_conversions = TRUE} to see what becomes available after
#' a single representation conversion.
#'
#' @param x object to query.
#' @param include_conversions logical. If TRUE, also marks functions reachable
#' via a single representation conversion.
#' @returns data.frame with one row per function and columns `function`
#' (character), `available` (logical), and `via` (character: the one
#' conversion function that makes an unavailable function callable, `""`
#' when the function is directly callable or no single conversion reaches it).
#' @export
#' @examples
#' x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
#' hy_capabilities(hy(x))
#'
hy_capabilities <- function(x, include_conversions = FALSE) {

  fns <- names(hy_requires)

  direct <- vapply(hy_requires, function(r) {
    hy_satisfies(x, r$pattern) && all(vapply(r$columns, function(col) {
      if (col == "geom") inherits(x, "sf") else col %in% names(x)
    }, logical(1)))
  }, logical(1))

  via <- vapply(hy_requires, function(r) {
    hit <- names(r$via)[vapply(names(r$via), function(p) inherits(x, p), logical(1))]
    if (length(hit) == 0) "" else unname(r$via[hit[1]])
  }, character(1))

  via[direct] <- ""

  available <- if (include_conversions) direct | via != "" else direct

  data.frame(`function` = fns, available = unname(available), via = unname(via),
    stringsAsFactors = FALSE, check.names = FALSE)
}

# TRUE when x has a representation the pattern names. "any" matches every
# object; hy_leveled satisfies hy_topo by inheritance.
hy_satisfies <- function(x, pattern) {

  "any" %in% pattern || inherits(x, pattern)
}

# Code table behind hy_capabilities(): one entry per function, in output
# order, holding the representation pattern, the columns read beyond those
# that define the pattern ("geom" for an sf geometry), and the one conversion
# call per representation (via). An entry for a function in the conformance
# manifest equals that function's `requires` front matter; see
# tests/testthat/test-conformance-capabilities.R.
hy_requires <- local({

  topo <- function(pattern = "hy_topo", columns = character()) {
    list(pattern = pattern, columns = columns, via = c(hy_node = "add_toids"))
  }

  node <- function(columns = character()) {
    list(pattern = "hy_node", columns = columns,
      via = c(hy_topo = "make_node_topology", hy_flownetwork = "make_node_topology"))
  }

  none <- function(pattern, columns = character()) {
    list(pattern = pattern, columns = columns, via = character())
  }

  fn_topo <- c("hy_topo", "hy_flownetwork")
  aggregate_flowpath <- c("aggregate_id", "length_km")

  list(
    # representation conversions
    add_toids               = none("hy_node"),
    make_node_topology      = none(fn_topo),
    to_flownetwork          = none(c("hy_topo", "hy_node", "hy_flownetwork"),
      c("divergence", "levelpath")),

    # topology operations (edge list)
    sort_network            = topo(fn_topo),
    add_topo_sort           = topo(fn_topo),
    add_levelpaths          = topo(fn_topo),
    add_pathlength          = topo(columns = "length_km"),
    add_streamorder         = none(c("hy_topo", "hy_node", "hy_flownetwork")),
    accumulate_downstream   = topo(fn_topo),
    check_hy_graph          = topo(fn_topo),
    get_bridge_flowlines    = list(pattern = fn_topo, columns = character(),
      via = c(hy_node = "to_flownetwork")),
    navigate_hydro_network  = none(c("hy_topo", "hy_node", "hy"), c("topo_sort", "levelpath")),
    add_pfafstetter         = topo(columns = c("topo_sort", "levelpath", "total_da_sqkm")),
    add_streamlevel         = topo(fn_topo, columns = "levelpath"),

    # fromnode/tonode operations (node identifiers)
    add_divergence          = node(),
    add_return_divergence   = node("divergence"),
    subset_network          = node(),

    # junction table operations
    navigate_network_dfs    = topo(fn_topo),
    make_index_ids          = topo(fn_topo),

    # geometry operations
    make_attribute_topology = none("any", "geom"),
    index_points_to_lines   = none("any", "geom"),

    # mainstem confluence distances and subpaths
    get_confluences               = none(c("hy_topo", "hy_node"), aggregate_flowpath),
    add_hydro_location_distance   = none(c("hy_topo", "hy_node"), aggregate_flowpath),
    index_hydro_location_distance = none(c("hy_topo", "hy_node"), aggregate_flowpath),
    get_subpath                   = none(c("hy_topo", "hy_node"), aggregate_flowpath)
  )
})

# ---- print methods ----

#' @export
print.hy_topo <- function(x, ...) {

  tier <- if (inherits(x, "hy_leveled")) "leveled edge list" else "edge list"
  dend <- if (is_dendritic(x, validate_data = FALSE)) "dendritic" else "non-dendritic"
  sorted <- if (topo_sort %in% names(x)) ", sorted" else ""

  cat(sprintf(
    "# hydroloom %s %s (self-referencing): %d features%s\n",
    dend, tier, length(unique(x$id)), sorted))

  NextMethod()
}

#' @export
print.hy_node <- function(x, ...) {

  dend <- if (is_dendritic(x, validate_data = FALSE)) "dendritic" else "non-dendritic"
  n_nodes <- length(unique(c(x$fromnode, x$tonode)))

  cat(sprintf(
    "# hydroloom %s fromnode/tonode graph: %d features, %d nexuses\n",
    dend, length(unique(x$id)), n_nodes))

  NextMethod()
}

#' @export
print.hy_flownetwork <- function(x, ...) {

  if ("downmain" %in% names(x)) {
    n_div <- sum(!x$downmain, na.rm = TRUE)
    cat(sprintf(
      "# hydroloom flow network (junction table): %d connections, %d diversions\n",
      nrow(x), n_div))
  } else {
    n_div <- sum(duplicated(x$id))
    cat(sprintf(
      "# hydroloom flow network: %d connections, %d non-dendritic edges\n",
      nrow(x), n_div))
  }

  NextMethod()
}
