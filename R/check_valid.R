#' @title Check and Repair Geometry Validity
#' @description Validates sf geometry, repairs invalid features, unifies
#'   geometry types, and optionally reprojects. Handles GEOMETRYCOLLECTION
#'   artifacts from \code{st_make_valid()} by keeping the parts of each
#'   feature's own geometry dimension.
#' @param x sf data.frame, sfc geometry, or NULL.
#' @param ... additional arguments passed to methods.
#' @returns Same class as input: sf data.frame, sfc, or NULL.
#' @export
#' @examples
#' library(sf)
#' p1 <- st_polygon(list(
#'   rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0)),
#'   rbind(c(2, 2), c(2, 8), c(8, 8), c(8, 2), c(2, 2))
#' ))
#' x <- st_sf(geometry = st_sfc(p1, crs = 5070))
#' result <- check_valid(x)
#'
check_valid <- function(x, ...) {
  UseMethod("check_valid")
}

# remedies.json key check_valid_geometry_required (algorithms/check_valid.md).
#' @export
check_valid.default <- function(x, ...) {
  if (is.null(x)) return(NULL)
  hy_representation_error("check_valid() repairs the geometry of an sf table ",
    "or an sfc geometry list, and x is neither. Pass the table or its geometry, ",
    "as sf::read_sf() reads it, then call again.", call. = FALSE)
}

#' @rdname check_valid
#' @param out_prj crs. Target CRS for the output, passed to
#'   \code{\link[sf]{st_transform}}. Defaults to the CRS of \code{x}.
#' @export
check_valid.sf <- function(x, out_prj = sf::st_crs(x), ...) {

  sf::st_geometry(x) <- check_valid(sf::st_geometry(x), out_prj = out_prj)

  x
}

# Every row kept; validity and repair on the plane with GEOS whatever the CRS
# (algorithms/check_valid.md; RULES B-1, B-3; ROADMAP section 4).
#' @rdname check_valid
#' @export
check_valid.sfc <- function(x, out_prj = sf::st_crs(x), ...) {

  transform <- !crs_undefined(out_prj) && sf::st_crs(x) != sf::st_crs(out_prj)

  # remedies.json key check_valid_crs_missing
  if (transform && crs_undefined(x))
    stop("x has no coordinate reference system, so check_valid() cannot ",
      "transform it to out_prj. Set the coordinate reference system the ",
      "coordinates of x are in, with sf::st_set_crs() and the EPSG code of ",
      "those coordinates, then call again.", call. = FALSE)

  use_s2 <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(use_s2)), add = TRUE)

  crs <- sf::st_crs(x)
  x <- sf::st_zm(x)

  if (length(x)) {

    # validity read with the CRS set aside (s2 is off, so the test is planar
    # either way): with a CRS that has no EPSG code, sf looks the code up once
    # per geometry, about 1.5 ms each
    bad <- !(sf::st_is_valid(sf::st_set_crs(x, NA)) %in% TRUE)

    geoms <- unclass(x)

    if (any(bad)) {
      if (interactive())
        message("Found invalid geometry, attempting to fix.")

      geoms[bad] <- unclass(sf::st_make_valid(x[bad],
        geos_method = "valid_structure", geos_keep_collapsed = TRUE))
    }

    # each feature keeps its own input dimension; one with none (an empty
    # collection) is left as it is (REVIEW_12092026-M6h-run1 item 5)
    dims <- vapply(unclass(x), geom_dim, integer(1))

    geoms <- lapply(seq_along(geoms), function(i) {
      if (dims[i] < 0) geoms[[i]] else keep_dim(geoms[[i]], dims[i])
    })

    poly <- dims == 2

    if (any(poly)) suppressMessages(suppressWarnings(
      geoms[poly] <- unclass(sf::st_buffer(sf::st_sfc(geoms[poly], crs = crs), 0))))

    x <- sf::st_sfc(geoms, crs = crs)
  }

  if (transform) x <- sf::st_transform(x, out_prj)

  suppressWarnings(
    x <- sf::st_simplify(x, preserveTopology = FALSE, dTolerance = 0))

  x
}

# Dimension of a feature by its type: 0 points, 1 lines, 2 polygons; a
# collection the highest of its parts, -1 where it has none.
#' @noRd
geom_dim <- function(g) {

  type <- class(g)[2]

  if (type == "GEOMETRYCOLLECTION")
    return(max(c(-1L, vapply(g, geom_dim, integer(1)))))

  switch(type,
    POINT = , MULTIPOINT = 0L,
    LINESTRING = , MULTILINESTRING = 1L,
    POLYGON = , MULTIPOLYGON = 2L,
    -1L)
}

# A feature of dimension dim as it is; a collection as its non-empty parts of
# dimension dim, at any depth and in stored order, one part as itself and
# more as their multipart type; any other feature as an empty geometry.
#' @noRd
keep_dim <- function(g, dim) {

  type <- class(g)[2]
  single <- c("POINT", "LINESTRING", "POLYGON")[dim + 1]

  if (type != "GEOMETRYCOLLECTION")
    return(if (geom_dim(g) == dim) g else get_empty(single))

  parts <- Filter(function(p) geom_dim(p) == dim && !sf::st_is_empty(p),
    simple_parts(g))

  if (!length(parts)) return(get_empty(single))

  if (length(parts) == 1) return(parts[[1]])

  sf::st_combine(sf::st_sfc(parts))[[1]]
}

# Single-part members of a feature, depth first.
#' @noRd
simple_parts <- function(g) {

  switch(class(g)[2],
    GEOMETRYCOLLECTION = do.call(c, c(list(list()), lapply(g, simple_parts))),
    MULTIPOLYGON = lapply(g, sf::st_polygon),
    MULTILINESTRING = lapply(g, sf::st_linestring),
    MULTIPOINT = lapply(seq_len(nrow(g)), function(i) sf::st_point(g[i, ])),
    list(g))
}

#' @noRd
get_empty <- function(type) {
  switch(type,
    POLYGON          = sf::st_polygon(),
    MULTIPOLYGON     = sf::st_multipolygon(),
    LINESTRING       = sf::st_linestring(),
    MULTILINESTRING  = sf::st_multilinestring(),
    POINT            = sf::st_point(),
    MULTIPOINT       = sf::st_multipoint(),
    stop("unexpected geometry type"))
}
