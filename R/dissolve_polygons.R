#' @title Dissolve Polygons
#' @description Dissolves (unions) a set of polygons, optionally by group,
#'   fills interior holes below a configurable area threshold, and returns
#'   clean, valid polygon geometry. Designed for merging catchments, HUC
#'   boundaries, or other polygon coverages where sliver gaps and pinhole
#'   holes are artifacts rather than real features.
#' @param polys sf data.frame or sfc geometry. Input polygons with POLYGON or
#'   MULTIPOLYGON geometry. When sfc is provided, the return value is sfc.
#'   In R, \code{group_id} is ignored for sfc input.
#' @param ... additional arguments passed to methods.
#' @returns sf data.frame or sfc (matching input class) with dissolved,
#'   hole-filled polygon(s).
#' @note For very large inputs (10,000+ polygons), pre-dissolving with
#'   \code{terra::aggregate()} may be faster. The \code{geos} package is
#'   used automatically when installed for faster union operations.
#' @export
#' @examples
#' # Three adjacent squares
#' p1 <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
#' p2 <- sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 1), c(1, 1), c(1, 0))))
#' p3 <- sf::st_polygon(list(rbind(c(2, 0), c(3, 0), c(3, 1), c(2, 1), c(2, 0))))
#' polys <- sf::st_sf(
#'   grp = c("a", "a", "b"),
#'   geometry = sf::st_sfc(p1, p2, p3, crs = 5070)
#' )
#'
#' # Dissolve all into one polygon
#' dissolve_polygons(polys, work_crs = NULL)
#'
#' # Dissolve by group
#' dissolve_polygons(polys, group_id = "grp", work_crs = NULL)
#'
#' # sfc input returns sfc
#' dissolve_polygons(sf::st_geometry(polys), work_crs = NULL)
#'
#' # Dissolve tributary basins with attribute summarisation
#' cats <- sf::read_sf(system.file("extdata/walker_cats.gpkg", package = "hydroloom"))
#' flines <- sf::read_sf(system.file("extdata/walker.gpkg", package = "hydroloom"))
#'
#' # chosen manually for demonstration
#' outlets <- c(5329365, 5329313, 5329303)
#' 
#' # Navigate upstream from each outlet to define basins
#' basins <- navigate_network_dfs(flines, outlets, reset = FALSE, direction = "up")
#'
#' # Label each catchment with its basin outlet
#' cats$basin <- NA_character_
#' for (i in seq_along(basins)) {
#'   cats$basin[cats$featureid %in% unlist(basins[[i]])] <- as.character(outlets[i])
#' }
#' cats <- cats[!is.na(cats$basin), ]
#'
#' # Join stream names for summarisation
#' cats <- dplyr::left_join(cats,
#'   sf::st_drop_geometry(dplyr::select(flines, COMID, GNIS_NAME)),
#'   by = c("featureid" = "COMID"))
#'
#' # Most common non-empty name in a group
#' most_common <- function(x) {
#'   x <- x[!is.na(x) & x != " "]
#'   if (length(x) == 0) return(NA_character_)
#'   names(sort(table(x), decreasing = TRUE))[1]
#' }
#'
#' result <- dissolve_polygons(cats, group_id = "basin",
#'   .fns = list(areasqkm = sum, GNIS_NAME = most_common), work_crs = 5070)
#' dplyr::select(result, basin, GNIS_NAME, areasqkm)
#'
#' plot(sf::st_geometry(result), col = sf::sf.colors(nrow(result)))
#'
dissolve_polygons <- function(polys, ...) {
  UseMethod("dissolve_polygons")
}

#' @export
dissolve_polygons.default <- function(polys, ...) {

  # remedies.json key dissolve_geometry_required
  hy_representation_error("dissolve_polygons() unions the polygons of an sf ",
    "table or an sfc geometry list, and polys is neither. Pass the polygons ",
    "with their geometry, as sf::read_sf() reads them, then call again.",
    call. = FALSE)
}

#' @rdname dissolve_polygons
#' @param group_id character or NULL. Column name to dissolve by. When NULL,
#'   all polygons are dissolved into a single geometry. In R, ignored for sfc
#'   input. Default NULL.
#' @param .fns named list of summary functions, or NULL. When non-NULL,
#'   each element name must match a column in \code{polys} and the
#'   corresponding function is applied to that column within each group
#'   (or across all rows when \code{group_id} is NULL). Requires
#'   \code{group_id} when more than one group is desired.
#'   Example: \code{list(AreaSqKM = sum)}.
#'   Default NULL (geometry only).
#' @param max_hole_area numeric. Maximum hole area (in square meters) below
#'   which holes are removed. Use \code{0} to
#'   keep all holes, or \code{Inf} to remove all holes. Default \code{Inf}.
#' @param gap_tolerance numeric. Buffer distance (in meters) for the
#'   expand-contract step that absorbs sliver gaps between
#'   input polygons. Use \code{0} to skip. Default \code{0}.
#' @param single_polygon logical. If TRUE, extract the largest polygon from
#'   each MULTIPOLYGON result, guaranteeing single POLYGON output per row.
#'   Default FALSE.
#' @param work_crs anything accepted by \code{\link[sf]{st_crs}}, or NULL.
#'   When non-NULL, input is transformed to this CRS for processing and back
#'   to the original CRS on return. When NULL, the input CRS is used as-is.
#'   In R, the default is \code{5070} (CONUS Albers Equal Area), and leaving
#'   \code{work_crs} unset warns; a later release will require it.
#' @export
dissolve_polygons.sf <- function(polys,
                                 group_id = NULL,
                                 .fns = NULL,
                                 max_hole_area = Inf,
                                 gap_tolerance = 0,
                                 single_polygon = FALSE,
                                 work_crs = 5070,
                                 ...) {

  if (missing(work_crs)) warn_work_crs_default()

  if (!is.null(group_id)) {
    if (!group_id %in% names(polys))
      stop("group_id column '", group_id, "' not found in polys")
  }

  if (!is.null(.fns)) {
    # remedies.json key dissolve_fns_invalid
    if (!is.list(.fns) || is.null(names(.fns)))
      stop(".fns must be a named list of functions, one per column of polys ",
        "to summarise, as list(areasqkm = sum) is. Build .fns in that form, ",
        "then call again.", call. = FALSE)

    missing_cols <- setdiff(names(.fns), names(polys))
    if (length(missing_cols))
      stop(".fns column(s) not found in polys: ",
           paste(missing_cols, collapse = ", "))

    # remedies.json key dissolve_fns_name_taken: the result holds the group
    # column and the geometry under these names (RULES B-1)
    taken <- intersect(names(.fns), c(group_id, attr(polys, "sf_column")))
    if (length(taken))
      stop("A .fns entry is called ", paste(taken, collapse = ", "),
        ", the same as the group_id ",
        "column or the geometry column of polys, and the result holds those ",
        "columns under the same names, so the summary would replace one of ",
        "them. Summarise a copy of the column under another name, as ",
        "polys$n <- polys$grp with .fns = list(n = length) does, then call ",
        "again.", call. = FALSE)
  }

  groups <- if (!is.null(group_id)) polys[[group_id]] else NULL

  geom <- dissolve_polygons.sfc(
    sf::st_geometry(polys),
    max_hole_area = max_hole_area,
    gap_tolerance = gap_tolerance,
    single_polygon = single_polygon,
    work_crs = work_crs,
    groups = groups)

  names(geom) <- NULL

  # one row per group, in the order each group value first appears, the
  # group column with its input type (algorithms/dissolve_polygons.md)
  ugroups <- if (!is.null(group_id)) unique(groups)

  if (!is.null(.fns)) {

    attrs <- summarise_attrs(polys, group_id, .fns, ugroups)
    out <- sf::st_sf(attrs, geometry = geom)

  } else if (is.null(group_id)) {

    out <- sf::st_sf(geometry = geom)

  } else {

    attrs <- data.frame(ugroups, stringsAsFactors = FALSE)
    names(attrs) <- group_id
    out <- sf::st_sf(attrs, geometry = geom)

  }

  # SPEC G-14: the geometry column keeps its input name
  gname <- attr(polys, "sf_column")
  if (!identical(gname, "geometry")) out <- rename_geometry(out, gname)

  out
}

#' @rdname dissolve_polygons
#' @param groups character or factor vector, or NULL. Optional grouping vector
#'   the same length as \code{polys}. When non-NULL, polygons are dissolved
#'   per group and the result has one geometry per unique group value. Typically
#'   passed internally by the sf method; users should use \code{group_id}
#'   instead.
#' @export
dissolve_polygons.sfc <- function(polys,
                                  max_hole_area = Inf,
                                  gap_tolerance = 0,
                                  single_polygon = FALSE,
                                  work_crs = 5070,
                                  ...,
                                  groups = NULL) {

  if (missing(work_crs)) warn_work_crs_default()

  use_s2 <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(use_s2)))

  check_dissolve_geometry(polys)

  check_dissolve_number(max_hole_area, "max_hole_area")
  check_dissolve_number(gap_tolerance, "gap_tolerance")

  # gap_tolerance in meters, as the working CRS's units (SPEC G-2, G-5)
  meters <- dissolve_crs_meters(polys, work_crs)
  gap_tolerance <- gap_tolerance / meters

  orig_crs <- sf::st_crs(polys)

  if (length(polys) == 0) return(sf::st_sfc(crs = orig_crs))

  if (!is.null(work_crs)) {
    work_crs <- sf::st_crs(work_crs)
    polys <- sf::st_transform(polys, work_crs)
  }

  use_geos <- requireNamespace("geos", quietly = TRUE)
  out_prj <- if (!is.null(work_crs)) orig_crs else sf::st_crs(polys)

  if (is.null(groups)) {

    polys <- dissolve_impl(
      union_geom(polys, use_geos),
      gap_tolerance, max_hole_area, single_polygon, out_prj)

  } else {

    # a missing group value is a group of its own, matched by match()
    ugroups <- unique(groups)
    members <- split(seq_along(polys),
      factor(match(groups, ugroups), levels = seq_along(ugroups)))
    # one union per group, then the rest of the work once over every group's
    # union: each step of dissolve_impl() treats a geometry on its own, and a
    # call per group paid sf's fixed cost per call, a multiple of the union
    # itself for a small group
    #
    # the unions run on coordinates with the CRS set aside and put back once:
    # sf::st_union() looks up the CRS's parameters on every call, which took
    # longer than the union of a small group
    crs <- sf::st_crs(polys)
    bare <- sf::st_set_crs(polys, NA)
    unions <- lapply(unname(members), function(i) union_geom(bare[i], use_geos))
    polys <- dissolve_impl(
      sf::st_set_crs(do.call(c, unions), crs),
      gap_tolerance, max_hole_area, single_polygon, out_prj)
    names(polys) <- ugroups

  }

  polys
}

#' R 1.3.0 worked in EPSG:5070 when work_crs was not given; for this release it
#' still does, with a warning (remedies.json key dissolve_work_crs_default),
#' and a later release stops with dissolve_work_crs_required, as Python does
#' (SPEC G-5; ROADMAP section 4; RULES B-5).
#' @noRd
warn_work_crs_default <- function() {

  warning("work_crs was not given, so dissolve_polygons() works in EPSG:5070, ",
    "NAD83 / Conus Albers, as before. A later release will require ",
    "work_crs. Pass work_crs = 5070 for the conterminous United States, ",
    "another projected coordinate reference system in meters, or NULL to work ",
    "in the coordinate reference system of polys, then call again.",
    call. = FALSE)
}

#' Every feature a non-empty POLYGON or MULTIPOLYGON (remedies.json keys
#' dissolve_not_polygon, dissolve_geometry_empty; SPEC G-13).
#' @noRd
check_dissolve_geometry <- function(polys) {

  types <- as.character(sf::st_geometry_type(polys, by_geometry = TRUE))
  bad <- !types %in% c("POLYGON", "MULTIPOLYGON")

  if (any(bad))
    stop("dissolve_polygons() unions polygons, and polys holds features that ",
      "are not polygons: ", paste(unique(types[bad]), collapse = ", "), ". ",
      "Every feature must be a POLYGON or MULTIPOLYGON. Remove the other ",
      "features, as polys[sf::st_geometry_type(polys) %in% c(\"POLYGON\", ",
      "\"MULTIPOLYGON\"), ] does, then call again.", call. = FALSE)

  empty <- sf::st_is_empty(polys)

  if (any(empty))
    stop("Polygons with empty geometry in polys: ", sum(empty), ". An empty ",
      "polygon, such as one check_valid() returned for a polygon of no area, ",
      "has nothing to union. Remove them, as polys[!sf::st_is_empty(polys), ] ",
      "does, then call again.", call. = FALSE)

  invisible(NULL)
}

#' A missing max_hole_area or gap_tolerance (NULL, NA of any type, or NaN) has
#' no reading as an area or a distance (remedies.json key
#' dissolve_number_missing; RULES B-1); one that is not one number stops with
#' dissolve_number_invalid, as a text would be compared with hole areas as
#' text (RULES B-1, B-3).
#' @noRd
check_dissolve_number <- function(x, argument) {

  if (is.null(x) || anyNA(x))
    stop(argument, " is missing (NULL, NA, or NaN), and dissolve_polygons() ",
      "reads max_hole_area as an area in square meters and gap_tolerance as ",
      "a distance in meters. Pass a number, as max_hole_area = 0 keeps every ",
      "hole and gap_tolerance = 0 skips the gap step, then call again.",
      call. = FALSE)

  if (!is.numeric(x) || length(x) != 1)
    stop(argument, " is not one number, and dissolve_polygons() reads ",
      "max_hole_area as an area in square meters and gap_tolerance as a ",
      "distance in meters. A character string, a logical, or more than one ",
      "value is not read as a number. Pass one number, as max_hole_area = 0 ",
      "keeps every ",
      "hole and gap_tolerance = 0 skips the gap step, then call again.",
      call. = FALSE)

  invisible(NULL)
}

#' Meters per unit of the working CRS, work_crs or that of polys (SPEC G-2,
#' G-4, G-5). No CRS with a work_crs stops (dissolve_crs_missing). For this
#' release, R reads as 1.3.0 did and warns where Python stops: no CRS and no
#' work_crs reads meters (dissolve_crs_missing_meters); a geographic working
#' CRS reads gap_tolerance in degrees (dissolve_crs_geographic_degrees)
#' (ROADMAP section 4; RULES B-5).
#' @noRd
dissolve_crs_meters <- function(polys, work_crs) {

  if (crs_undefined(polys)) {
    if (!is.null(work_crs))
      stop("polys has no coordinate reference system with a unit of length, ",
        "so dissolve_polygons() cannot transform it to work_crs or read ",
        "gap_tolerance and max_hole_area in meters. Set the coordinate ",
        "reference system the coordinates are in, with sf::st_set_crs() and ",
        "the EPSG code of those coordinates, then call again.", call. = FALSE)

    warning("polys has no coordinate reference system with a unit of length, ",
      "and work_crs is NULL, so gap_tolerance and max_hole_area are read as ",
      "meters and square meters. For this release that is done as before; a ",
      "later release will stop. Set the coordinate reference system the ",
      "coordinates are in, as sf::st_set_crs(polys, 5070) does, then call again.",
      call. = FALSE)

    return(1)
  }

  crs <- if (is.null(work_crs)) sf::st_crs(polys) else sf::st_crs(work_crs)

  if (isTRUE(crs$IsGeographic)) {
    warning("dissolve_polygons() works in ", crs$input, ", a geographic ",
      "coordinate reference system in degrees, so gap_tolerance is read in ",
      "degrees and the polygons are unioned on the plane of longitude and ",
      "latitude. For this release that is done as before; a later release ",
      "will stop. Pass a projected work_crs, as work_crs = 5070 does for the ",
      "conterminous United States, then call again.", call. = FALSE)

    return(1)
  }

  meters <- tryCatch(as.numeric(set_units(crs$ud_unit, "m")),
    error = function(e) NULL)

  if (length(meters) != 1 || !is.finite(meters) || meters <= 0) return(1)

  meters
}

#' Planar area in square meters: sf::st_area() gives the CRS's units squared
#' for a projected CRS, converted here by the exact factor (SPEC G-2).
#' @noRd
area_square_meters <- function(x) {

  a <- sf::st_area(x)

  if (inherits(a, "units")) a <- set_units(a, "m^2", mode = "standard")

  as.numeric(a)
}

#' Post-union dissolve pipeline: validate, gap fill, hole fill, single poly
#' @noRd
dissolve_impl <- function(geom, gap_tolerance, max_hole_area,
                          single_polygon, out_prj) {

  geom <- check_valid(geom)

  if (gap_tolerance > 0) {
    # 30 segments per quarter circle, sf's default, binds
    # (algorithms/dissolve_polygons.md)
    geom <- sf::st_buffer(geom, gap_tolerance, nQuadSegs = 30)
    geom <- sf::st_buffer(geom, -gap_tolerance, nQuadSegs = 30)
    geom <- check_valid(geom)
  }

  if (max_hole_area > 0) {
    crs <- sf::st_crs(geom)
    geom <- sf::st_sfc(
      lapply(geom, remove_small_holes,
             max_hole_area = max_hole_area, crs = crs),
      crs = crs)
  }

  if (single_polygon) {
    crs <- sf::st_crs(geom)
    geom <- sf::st_sfc(
      lapply(geom, keep_largest_polygon, crs = crs),
      crs = crs)
  }

  check_valid(geom, out_prj = out_prj)
}

#' Union an sfc geometry collection
#' @noRd
union_geom <- function(geom, use_geos = FALSE) {

  if (use_geos) {
    g <- geos::as_geos_geometry(geom)
    g <- geos::geos_make_collection(g)
    g <- geos::geos_unary_union(g)
    sf::st_as_sfc(g)
  } else {
    sf::st_sfc(sf::st_union(geom), crs = sf::st_crs(geom))
  }
}

#' Remove holes from a single geometry below an area threshold
#' @noRd
remove_small_holes <- function(geom, max_hole_area, crs) {

  if (sf::st_is_empty(geom)) return(geom)

  # Handle MULTIPOLYGON: process each component
  if (inherits(geom, "MULTIPOLYGON")) {
    parts <- lapply(geom, function(p) {
      remove_holes_from_polygon(p, max_hole_area, crs)
    })
    return(sf::st_multipolygon(parts))
  }

  # Single POLYGON
  sf::st_polygon(remove_holes_from_polygon(geom, max_hole_area, crs))
}

#' Remove holes from a single polygon ring list
#' @param rings list of coordinate matrices (outer ring + hole rings)
#' @noRd
remove_holes_from_polygon <- function(rings, max_hole_area, crs) {

  if (length(rings) <= 1) return(rings)

  # Fast path: remove all holes
  if (is.infinite(max_hole_area)) return(rings[1])

  # Build sfc of hole-ring polygons for batch area computation
  hole_polys <- sf::st_sfc(
    lapply(rings[-1], function(r) sf::st_polygon(list(r))),
    crs = crs)

  areas <- area_square_meters(hole_polys)

  keep <- c(TRUE, areas >= max_hole_area)

  rings[keep]
}

#' Summarise attributes using .fns within groups
#' @param ugroups unique group values, in the order each first appears (the
#'   order of the sfc result), or NULL without group_id. A missing value is a
#'   group of its own.
#' @noRd
summarise_attrs <- function(polys, group_id, .fns, ugroups = NULL) {

  df <- sf::st_drop_geometry(polys)

  # row indices of each group in group order; no group_id is one group of
  # every row, and zero rows are zero groups
  members <- if (!is.null(group_id)) {
    split(seq_len(nrow(df)),
      factor(match(df[[group_id]], ugroups), levels = seq_along(ugroups)))
  } else if (nrow(df)) {
    list(seq_len(nrow(df)))
  } else {
    list()
  }

  summaries <- lapply(names(.fns), function(col) {
    fn <- .fns[[col]]
    vals <- lapply(unname(members), function(i) fn(df[[col]][i]))

    # zero groups: a column of the type fn returns for an empty column (I-11)
    if (length(vals) == 0) return(fn(df[[col]][0])[0])

    if (all(lengths(vals) == 1)) return(do.call(c, vals))

    I(vals)
  })

  names(summaries) <- names(.fns)

  out <- data.frame(summaries, stringsAsFactors = FALSE)
  names(out) <- names(.fns)

  if (!is.null(group_id)) {

    out[[group_id]] <- ugroups
    out <- out[, c(group_id, names(.fns)), drop = FALSE]

  }

  rownames(out) <- NULL

  out
}

#' Extract the largest polygon from a geometry
#' @noRd
keep_largest_polygon <- function(geom, crs) {

  if (sf::st_is_empty(geom)) return(geom)

  # Already a single POLYGON
  if (inherits(geom, "POLYGON")) return(geom)

  # MULTIPOLYGON: find largest component
  parts <- sf::st_cast(sf::st_sfc(geom, crs = crs), "POLYGON")

  if (length(parts) == 1) return(parts[[1]])

  # the largest area; among parts of exactly equal area, the smallest xmin of
  # the bounding box, then the smallest ymin (algorithms/dissolve_polygons.md)
  areas <- as.numeric(sf::st_area(parts))
  bb <- vapply(parts, function(p) as.numeric(sf::st_bbox(p)[c("xmin", "ymin")]),
    numeric(2))

  parts[[order(-areas, bb[1, ], bb[2, ])[1]]]
}
