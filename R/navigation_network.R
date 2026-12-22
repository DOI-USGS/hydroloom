required_atts_navigate <- function(mode, distance) {
  required_atts <- list(UM = c(id, levelpath, topo_sort),
    DM = c(id, levelpath, dn_levelpath,
      topo_sort, dn_topo_sort),
    UT = c(id, levelpath,
      topo_sort, dn_topo_sort),
    DD = c(id, levelpath, dn_levelpath,
      topo_sort, dn_topo_sort, dn_minor_topo_sort))

  if (!is.null(distance)) required_atts <-
    sapply(required_atts, function(x) c(x, c(pathlength_km, length_km)))

  required_atts[[mode]]
}

resolve_nav_mode <- function(mode) {
  mode_map <- c(upmain = "UM", downmain = "DM", up = "UT", down = "DD")
  if (mode %in% names(mode_map)) mode_map[[mode]] else mode
}

get_start_row <- function(x, id) {
  start_row <- x[x$id == id, ]

  if (nrow(start_row) > 1) {
    stop("Found duplicate id for starting catchment. Duplicate rows in network?")
  }

  start_row
}

#' @title Navigate Hydro Network
#' @description Navigates a network of connected catchments using NHDPlus style
#' network attributes.
#' @inheritParams hy
#' @param start character or numeric to match identifier attribute. The
#' starting catchment is included.
#' @param mode character chosen from c(UM, DM, UT, DD) or equivalently
#' c(upmain, downmain, up, down).
#'
#' \enumerate{
#'   \item UM / upmain: upstream mainstem
#'   \item DM / downmain: downstream mainstem
#'   \item UT / up: upstream with tributaries
#'   \item DD / down: downstream with diversions
#' }
#'
#' @param distance numeric distance in km to limit navigation. The first
#' catchment that exceeds the provided distance is included. A number without
#' units is taken as km with a warning; a value with units is converted to km.
#' In R, a value with units is a units object, as
#' `units::set_units(10, "mi")`. In Python, a value with units is an object
#' with `.to()` and `.magnitude`, such as a pint Quantity.
#' @details In R, if only `mode` is supplied, the network attributes the mode
#' requires are displayed.
#'
#' NOTE: for "Upstream with tributaries" navigation, if a tributary emanates from
#' a diversion and is the minor path downstream of that diversion, it will be
#' included. This can have a very large impact when a diversion between two
#' large river systems. To strictly follow the dendritic network, set the
#' "dn_minor_topo_sort" attribute to all 0 in x. In Python, UT navigation
#' requires `dn_minor_topo_sort`.
#'
#' @returns vector of identifiers found along navigation, each once, in input
#' row order.
#' @name navigate_hydro_network
#' @export
#' @examples
#'
#' plot_fun <- function(x, s, n) {
#'   plot(sf::st_geometry(x), col = "grey")
#'   plot(sf::st_geometry(x[x$id %in% n, ]), add = TRUE)
#'   plot(sf::st_geometry(x[x$id %in% s, ]), col = "red", lwd = 3, add = TRUE)
#' }
#'
#' x <- hy(sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom")))
#'
#' start <- 8891126
#' dm <- navigate_hydro_network(x, start, "DM")
#'
#' plot_fun(x, start, dm)
#'
#' dd <- navigate_hydro_network(x, start, "DD")
#'
#' plot_fun(x, start, dd)
#'
#' start <- 8894356
#'
#' um <- navigate_hydro_network(x, start, "UM")
#'
#' plot_fun(x, start, um)
#'
#' ut <- navigate_hydro_network(x, start, "UT")
#'
#' plot_fun(x, start, ut)
#'
navigate_hydro_network <- function(x, start, mode, distance = NULL) {
  if (!missing(mode) && length(mode) == 1) mode <- resolve_nav_mode(mode)

  # remedies.json key navigation_mode_invalid (A-10)
  if (missing(mode) || length(mode) != 1 || !mode %in% c("UM", "DM", "UT", "DD")) {
    stop("must choose mode input from: 'UM', 'DM', 'UT', 'DD' (or 'upmain', 'downmain', 'up', 'down')")
  }

  if (missing(x)) {
    check_names(c(), required_atts_navigate(mode, distance), mode)
  }

  check_navigation_start(start)

  UseMethod("navigate_hydro_network")
}

#' @name navigate_hydro_network
#' @export
navigate_hydro_network.data.frame <- function(x, start, mode, distance = NULL) {
  navigate_hydro_network(hy(x), start, mode, distance)
}

#' @name navigate_hydro_network
#' @export
navigate_hydro_network.hy <- function(x, start, mode, distance = NULL) {

  # The walk reads attributes, not toid or fromnode/tonode, so any table with
  # one row per id and the pattern columns runs (A-4: hy_topo, hy_node, hy).
  if (all(c(id, levelpath, topo_sort) %in% names(x)) && !any(duplicated(x$id)))
    return(navigate_hydro_network.hy_leveled(x, start, mode, distance))

  hy_classify_and_redispatch(x, "navigate_hydro_network", "hy_leveled",
    hy_guidance_leveled, start = start, mode = mode, distance = distance)
}

#' @name navigate_hydro_network
#' @export
navigate_hydro_network.hy_topo <- function(x, start, mode, distance = NULL) {

  if (all(c(levelpath, topo_sort) %in% names(x)))
    return(navigate_hydro_network.hy_leveled(x, start, mode, distance))

  stop_needs_leveled("navigate_hydro_network", x)
}

#' @name navigate_hydro_network
#' @export
navigate_hydro_network.hy_node <- function(x, start, mode, distance = NULL) {

  if (all(c(levelpath, topo_sort) %in% names(x)))
    return(navigate_hydro_network.hy_leveled(x, start, mode, distance))

  stop_needs_leveled("navigate_hydro_network", x)
}

# The walk reads one row per flowline, and add_levelpaths() returns the
# dendritic part of a flownetwork (RULES B-3: an evaluation-depth error).
#' @name navigate_hydro_network
#' @export
navigate_hydro_network.hy_flownetwork <- function(x, start, mode, distance = NULL) {

  stop_needs_leveled("navigate_hydro_network", x)
}

#' @name navigate_hydro_network
#' @export
navigate_hydro_network.hy_leveled <- function(x, start, mode, distance = NULL) {
  mode <- resolve_nav_mode(mode)
  distance <- navigation_distance(distance)

  required_atts <- required_atts_navigate(mode, distance)

  fun <- switch(mode,
    "UT" = get_UT,
    "UM" = get_UM,
    "DM" = get_DM,
    "DD" = get_DD
  )

  if (mode == "UT") {
    if (dn_minor_topo_sort %in% names(x)) {
      required_atts <- c(required_atts, dn_minor_topo_sort)
    } else {
      # TODO: for a future release, remove this and add dn_minor_topo_sort to required at top of this file
      # remedies.json key ut_dn_minor_topo_sort_missing (A-10)
      warning("UT navigation without dn_minor_topo_sort (the topo_sort of the ",
        "minor channel below a split) follows main connections only. Add it ",
        "from the source data (NHDPlus DnMinorHyd), or as 0 on every flowline ",
        "to keep this result; it will be required in a future release.")
    }
  }

  check_navigation_columns(x, required_atts, mode)

  check_navigation_values(x, required_atts, attr(x, "orig_names"))

  # remedies.json key start_not_in_network (A-10; RULES B-1)
  if (!start %in% x$id) stop_start_not_in_network(start, x$id, call. = FALSE)

  found <- fun(select(st_drop_geometry(x), all_of(required_atts)),
    start, if (is.null(distance)) NULL else as.numeric(distance))

  # Each identifier once, in input row order and the type of id (SPEC D-14,
  # I-1; RULES B-4).
  x$id[x$id %in% found]

}

# start is one identifier with a value (RULES B-1); remedies.json keys
# start_not_single and start_not_in_network, whose second r_text this is
# (A-10).
check_navigation_start <- function(start) {

  if (length(start) != 1)
    stop("start must be one identifier, a value of id: navigate_hydro_network() ",
      "walks the network from one flowline. Pass one value of id as start, ",
      "calling once for each start.", call. = FALSE)

  if (is.na(start)) stop_start_not_in_network(start, character())
}

# distance in km (SPEC G-3). NULL is no limit. A value with units is converted
# to km with no warning; a dimension mismatch is the units package's own
# error. A bare number is taken as km with the classed warning
# distance_units_assumed, raised in the one method body a call reaches, so
# it warns once (RULES B-2). One number, 0 or more, or distance_invalid
# (RULES B-1).
navigation_distance <- function(distance) {

  if (is.null(distance)) return(NULL)

  if (!inherits(distance, "units")) {
    check_navigation_distance(distance)

    warning(warningCondition(paste0("distance has no units and is taken as km, ",
      "the unit of pathlength_km and length_km. Give distance with units, as ",
      "units::set_units(10, \"mi\"), to convert it and not warn."),
      class = "hydroloom_units_assumed_warning", call = NULL))

    return(units::set_units(as.numeric(distance), "km", mode = "standard"))
  }

  distance <- units::set_units(distance, "km", mode = "standard")

  check_navigation_distance(as.numeric(distance))

  distance
}

# Text of remedies.json key distance_invalid (A-10).
check_navigation_distance <- function(distance) {

  if (!is.numeric(distance) || length(distance) != 1 || is.na(distance) || distance < 0)
    stop("distance must be one number, 0 or more: the distance in km, along ",
      "pathlength_km, to navigate from the start. Pass one distance, or none ",
      "for no limit, then call again.", call. = FALSE)
}

# Text of remedies.json key navigation_columns_required (A-10): the columns
# the mode reads beyond id, by hydroloom name.
check_navigation_columns <- function(x, required_atts, mode) {

  reads <- setdiff(required_atts, id)
  missing <- setdiff(reads, names(x))

  if (length(missing))
    stop("navigate_hydro_network() mode ", mode, " reads ",
      paste(vapply(reads, accumulate_column_name, "", attr(x, "orig_names")),
        collapse = ", "), ", and the network has no ",
      paste(missing, collapse = ", "), ". topo_sort (NHDPlus Hydroseq) and ",
      "levelpath (LevelPathI) come from add_levelpaths(), pathlength_km ",
      "(Pathlength) from add_pathlength(), and length_km (LENGTHKM) from the ",
      "source data; dn_topo_sort, dn_levelpath, and dn_minor_topo_sort are read ",
      "as given, as NHDPlus DnHydroseq, DnLevelPat, and DnMinorHyd (3DHP ",
      "dnhydrosequence and dnlevelpath): hydroloom does not compute these, so ",
      "take them from the source data. Add the missing columns, then call ",
      "again.", call. = FALSE)
}

# The columns the walk reads, in the order the missing-value check takes them
# (navigate_hydro_network.md Preconditions).
navigation_check_order <- c(levelpath, dn_levelpath, topo_sort, dn_topo_sort,
  dn_minor_topo_sort, pathlength_km, length_km)

# Text of remedies.json key navigation_value_missing (A-10): every flowline
# needs a value in every column the mode reads, listed by id in input row
# order (RULES B-1, B-2; SPEC S-6), the column as the caller gave it.
check_navigation_values <- function(x, required_atts, orig_names) {

  for (col in intersect(navigation_check_order, required_atts)) {
    miss <- is.na(x[[col]])
    if (!any(miss)) next

    column <- names(orig_names)[match(col, orig_names)]
    if (length(column) == 0 || is.na(column)) column <- col

    stop("Column ", column, " has no value on these flowlines: ",
      paste(unique(x$id[miss]), collapse = ", "), ". navigate_hydro_network() ",
      "reads that column on every flowline to decide which flowlines the walk ",
      "reaches, so a missing value would leave the result wrong. Recompute ",
      "levelpath and topo_sort with add_levelpaths() and pathlength_km with ",
      "add_pathlength(); take the dn_ columns and length_km from the source ",
      "data. Then call again.", call. = FALSE)
  }
}

get_UT <- function(x, id, distance) {

  start_row <- get_start_row(x, id)

  if (!is.null(distance)) {
    if (distance < start_row$length_km) return(id)

    return(get_UT_distance(x, id,
      start_row$pathlength_km + distance))
  }

  all <- private_get_UT(x, id)

  if (dn_minor_topo_sort %in% names(x)) {
    incoming_div <- filter(x, !id %in% all &
      dn_minor_topo_sort %in% x$topo_sort[x$id %in% all])

    extra <- lapply(incoming_div$id, \(i) get_UT(x, i, distance))

    all <- c(all, unique(unlist(extra)))
  }

  all

}

# With a distance, UT walks up the main and minor connections from the start
# and reaches a flowline only where its pathlength_km is at or below the stop,
# the start's pathlength_km plus distance, and the flowline it drains to is
# reached, as the NLDI does (navigate_hydro_network.md Definition).
get_UT_distance <- function(x, id, stop_pathlength_km) {

  near <- filter(x, .data$pathlength_km <= stop_pathlength_km)

  minor <- if (dn_minor_topo_sort %in% names(near)) {
    near$dn_minor_topo_sort
  } else {
    rep(0, nrow(near))
  }

  found <- id

  repeat {
    ts <- x$topo_sort[x$id %in% found]

    add <- near$id[!near$id %in% found &
      (near$dn_topo_sort %in% ts | (minor != 0 & minor %in% ts))]

    if (length(add) == 0) break

    found <- c(found, add)
  }

  found
}

private_get_UT <- function(x, id) {

  # expect multiples
  main <- x[x$id %in% id, ]

  if (length(main$topo_sort) == 1) {
    full_main <- filter(x,
      levelpath %in% main$levelpath &
        topo_sort >= main$topo_sort)

    trib_lpid <- filter(x, dn_topo_sort %in% full_main$topo_sort &
      !levelpath %in% main$levelpath &
      topo_sort >= main$topo_sort)$levelpath
  } else {
    full_main <- filter(x, levelpath %in% main$levelpath)

    trib_lpid <- filter(x, dn_topo_sort %in% full_main$topo_sort &
      !levelpath %in% main$levelpath)$levelpath
  }

  trib_id <- filter(x, levelpath %in% trib_lpid)$id

  if (length(trib_id) > 0) {
    c(full_main$id, private_get_UT(x, trib_id))
  } else {
    full_main$id
  }
}

get_UM <- function(x, id, distance = NULL) {

  main <- get_start_row(x, id)

  main_us <- filter(x, .data$levelpath %in% main$levelpath &
    .data$topo_sort >= main$topo_sort)

  if (!is.null(distance)) {

    if (length(main$length_km) == 1) {
      if (main$length_km > distance) {
        return(main$id)
      }
    }

    # A flowline is reached when its downstream end lies within distance of
    # the start's downstream end, so the first flowline the distance ends in
    # is included (navigate_hydro_network.md Definition; the NLDI rule).
    stop_pathlength_km <- main$pathlength_km + distance

    main_us <- filter(main_us, .data$pathlength_km <= stop_pathlength_km)

  }

  main_us$id
}

get_DM <- function(x, id, distance = NULL) {

  start_row <- get_start_row(x, id)

  if (!is.null(distance)) {
    if (distance < start_row$length_km) {
      return(id)
    }
  }

  main_ds <- private_get_DM(x, id,
    if (is.null(distance)) NULL else start_row$pathlength_km + start_row$length_km - distance)

  if (!is.null(distance)) {

    stop_pathlength_km <- start_row$pathlength_km + start_row$length_km - distance

    main_ds <- x |>
      filter(id %in% main_ds$id, (pathlength_km + length_km) >= stop_pathlength_km)
  }

  main_ds$id
}

private_get_DM <- function(x, id, stop_pathlength_km = NULL) {

  main <- ds_main <- x[x$id %in% id, ]

  if (length(main$topo_sort) == 1) {
    ds_main <- x |>
      filter(levelpath %in% main$levelpath &
        topo_sort <= main$topo_sort)
  }

  # With a distance, the walk goes on below a flowline only where its
  # downstream end lies within the distance, as in DD.
  exits <- ds_main
  if (!is.null(stop_pathlength_km))
    exits <- filter(ds_main, .data$pathlength_km >= stop_pathlength_km)

  ds_hs <- exits |>
    filter(!dn_levelpath %in% main$levelpath) |>
    select(dn_topo_sort)

  if (nrow(ds_hs) > 0) {

    ds_lpid <- x |>
      filter(topo_sort == ds_hs$dn_topo_sort) |>
      select(levelpath)

    if (nrow(ds_lpid) > 0) {
      ds_id <- x |>
        filter(levelpath == ds_lpid$levelpath & topo_sort <= ds_hs$dn_topo_sort) |>
        select(id)

      return(bind_rows(
        select(ds_main, id, topo_sort),
        private_get_DM(x, id = ds_id$id, stop_pathlength_km)
      ))
    }
  }

  select(ds_main, id, topo_sort)
}

get_DD <- function(x, id, distance = NULL) {

  start_row <- get_start_row(x, id)

  stop_pathlength_km <- 0

  if (!is.null(distance)) {
    if (distance < start_row$length_km) return(id)

    stop_pathlength_km <- start_row$pathlength_km +
      start_row$length_km -
      distance
  }
  all <- private_get_DD(x, id, stop_pathlength_km)

  if (!is.null(distance)) {
    x <- filter(x, id %in% unique(all))

    filter(x, (pathlength_km + length_km) >= stop_pathlength_km)$id
  } else {
    unique(all)
  }
}

private_get_DD <- function(x, id, stop_pathlength_km = 0) {

  main <- ds_main <- x[x$id %in% id, ]

  if (length(main$topo_sort) == 1) {
    ds_main <- filter(x,
      .data$levelpath %in% main$levelpath &
        .data$topo_sort <= main$topo_sort)
  }

  # Each flowline that leaves its level path is an exit, so a walk that
  # reaches two level paths at once follows both downstream (RULES B-1).
  # With a distance, the walk goes on below a flowline only where its
  # downstream end lies within the distance (navigate_hydro_network.md
  # Definition).
  exits <- ds_main
  if ("pathlength_km" %in% names(ds_main))
    exits <- filter(ds_main, .data$pathlength_km >= stop_pathlength_km)

  ds_hs <- c(filter(exits, .data$dn_levelpath != .data$levelpath)$dn_topo_sort,
    filter(exits, !.data$dn_minor_topo_sort == 0)$dn_minor_topo_sort)

  ds_lpid <- filter(x, .data$topo_sort %in% ds_hs)$levelpath

  if (length(ds_lpid) > 0) {
    if (length(ds_hs) == 1) {
      # Same as DM
      ds_id <- filter(x,
        .data$levelpath %in% ds_lpid &
          .data$topo_sort <= ds_hs)$id
    } else {
      # Works for divergent paths.
      ds_hs <- filter(x, .data$topo_sort %in% ds_hs)
      ds_id <- filter(x, .data$levelpath %in% ds_lpid) |>
        left_join(select(ds_hs, levelpath, max_topo_sort = topo_sort),
          by = "levelpath", relationship = "many-to-many") |>
        filter(.data$topo_sort <= .data$max_topo_sort)
      ds_id <- ds_id$id
    }

    c(ds_main$id, private_get_DD(x, ds_id, stop_pathlength_km))
  } else {
    ds_main$id
  }
}
