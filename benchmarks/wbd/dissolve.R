# WBD dissolve benchmark, R side (VERIFICATION section 5).
#
# Usage, from the repository root: Rscript benchmarks/wbd/dissolve.R [region ...]
#
# Reads the EPSG:5070 HUC12 GeoPackages benchmarks/wbd/wbd_data.py caches (it
# runs that script through pixi to fetch them and learn the cache directory
# unless HYDROLOOM_WBD_CACHE is set) and loads hydroloom from the checkout.
#
# Dissolve: each region's HUC12 polygons to HUC8 and HUC4 with sf::st_union,
# the geos path of union_geom() in R/dissolve_polygons.R (the one 1.3.0 takes
# when geos is installed), and geos::geos_coverage_union, with s2 off as
# dissolve_polygons() runs; then dissolve_polygons() end to end with its
# defaults and with gap_tolerance = 1. Counted: wall time, results not valid,
# holes and holes under 1 ha, multipart results and their parts. Where
# geos_coverage_union raises, the group is counted and the geos path used.
#
# check_valid: the HUC12 polygons through check_valid() as it stands in the
# checkout: rows not valid, what their repair gives, rows that come back
# empty. The result goes to check_valid_r_<region>.gpkg in the cache, which
# benchmarks/wbd/check_valid.py compares row by row.
#
# Tables are printed as markdown and written to dissolve_r.md in the cache.

suppressMessages(pkgload::load_all(".", quiet = TRUE, export_all = TRUE))

regions <- commandArgs(trailingOnly = TRUE)
if (!length(regions)) regions <- c("01", "09", "13", "18")

cache <- Sys.getenv("HYDROLOOM_WBD_CACHE")
if (!nzchar(cache)) {
  out <- system2("pixi", c("run", "python", "benchmarks/wbd/wbd_data.py"),
    stdout = TRUE)
  cache <- trimws(utils::tail(out, 1))
}

small_hole <- 1e4

suppressMessages(sf::sf_use_s2(FALSE))

table_md <- function(df) {

  head <- paste0("| ", paste(names(df), collapse = " | "), " |")
  rule <- paste0("|", strrep(" --- |", ncol(df)))
  body <- apply(df, 1, function(r) paste0("| ", paste(trimws(r), collapse = " | "), " |"))

  paste(c(head, rule, body), collapse = "\n")
}

# Areas of every interior ring of every polygon in an sfc.
hole_areas <- function(geom) {

  rings <- unlist(lapply(geom, function(g) {
    polys <- switch(class(g)[2],
      POLYGON = list(g),
      MULTIPOLYGON = lapply(g, sf::st_polygon),
      list())
    unlist(lapply(polys, function(p) {
      if (length(p) > 1) lapply(p[-1], function(r) sf::st_polygon(list(r))) else list()
    }), recursive = FALSE)
  }), recursive = FALSE)

  if (!length(rings)) return(numeric(0))

  as.numeric(sf::st_area(sf::st_sfc(rings, crs = sf::st_crs(geom))))
}

counts <- function(geom) {

  holes <- hole_areas(geom)
  types <- vapply(geom, function(g) class(g)[2], character(1))
  nparts <- vapply(geom, function(g) {
    if (sf::st_is_empty(g)) 0L
    else if (class(g)[2] %in% c("MULTIPOLYGON", "GEOMETRYCOLLECTION")) length(g)
    else 1L
  }, integer(1))

  data.frame(
    invalid = sum(!(sf::st_is_valid(geom) %in% TRUE)),
    empty = sum(sf::st_is_empty(geom)),
    collections = sum(types == "GEOMETRYCOLLECTION"),
    holes = length(holes),
    holes_lt_1ha = sum(holes < small_hole),
    multipart = sum(nparts > 1),
    parts = sum(nparts),
    check.names = FALSE)
}

per_group <- function(fn, geom, groups, codes) {

  raised <- 0L
  t <- system.time(out <- lapply(codes, function(g) {
    tryCatch(fn(geom[groups == g]), error = function(e) {
      raised <<- raised + 1L
      union_geom(geom[groups == g], use_geos = TRUE)
    })
  }))
  geoms <- lapply(out, function(s) s[[1]])

  list(geom = sf::st_sfc(geoms, crs = sf::st_crs(geom)),
    seconds = t[["elapsed"]], raised = raised)
}

methods <- list(
  `sf::st_union` = function(x) sf::st_union(x),
  `geos path (union_geom)` = function(x) union_geom(x, use_geos = TRUE),
  `geos::geos_coverage_union` = function(x) {
    g <- geos::geos_make_collection(geos::as_geos_geometry(x))
    sf::st_as_sfc(geos::geos_coverage_union(g))
  })

union_rows <- list()
fill_rows <- list()
cv_rows <- list()

for (region in regions) {

  hu12 <- sf::read_sf(file.path(cache, paste0("hu12_", region, ".gpkg")), "hu12")
  geom <- sf::st_geometry(hu12)

  for (level in c("huc8", "huc4")) {

    groups <- hu12[[level]]
    codes <- sort(unique(groups))

    for (m in names(methods)) {
      res <- per_group(methods[[m]], geom, groups, codes)
      union_rows[[length(union_rows) + 1]] <- cbind(
        data.frame(region = region, level = level, method = m,
          groups = length(codes), seconds = round(res$seconds, 2),
          `raised, geos path used` = res$raised, check.names = FALSE),
        counts(res$geom))
      message(region, " ", level, " ", m, " done")
    }

    for (gap in c(0, 1)) {
      t <- system.time(
        out <- dissolve_polygons(hu12[, level], group_id = level,
          gap_tolerance = gap))
      fill_rows[[length(fill_rows) + 1]] <- cbind(
        data.frame(region = region, level = level,
          call = paste0("dissolve_polygons(gap_tolerance = ", gap, ")"),
          seconds = round(t[["elapsed"]], 2)),
        counts(sf::st_geometry(out)))
      message(region, " ", level, " dissolve_polygons gap ", gap, " done")
    }
  }

  # check_valid on the HUC12 input as it stands.
  invalid <- !(sf::st_is_valid(geom) %in% TRUE)
  repair <- sf::st_make_valid(geom[invalid], geos_method = "valid_structure",
    geos_keep_collapsed = TRUE)
  repair_type <- vapply(repair, function(g) class(g)[2], character(1))
  from_collection <- hu12$huc12[invalid][repair_type == "GEOMETRYCOLLECTION"]

  t <- system.time(out <- check_valid(hu12[, "huc12"]))
  out_geom <- sf::st_geometry(out)
  out_type <- vapply(out_geom, function(g) class(g)[2], character(1))
  empty <- sf::st_is_empty(out_geom)
  in_collection <- out$huc12 %in% from_collection

  cv_rows[[length(cv_rows) + 1]] <- data.frame(
    region = region,
    rows = nrow(hu12),
    seconds = round(t[["elapsed"]], 2),
    invalid = sum(invalid),
    `repair types` = paste(names(table(repair_type)), table(repair_type),
      collapse = ", "),
    `from a collection` = length(from_collection),
    `collection rows out` = paste(names(table(out_type[in_collection])),
      table(out_type[in_collection]), collapse = ", "),
    empty = sum(empty),
    `invalid out` = sum(!(sf::st_is_valid(out_geom) %in% TRUE)),
    `types out` = paste(names(table(out_type)), table(out_type), collapse = ", "),
    check.names = FALSE)

  sf::write_sf(out, file.path(cache, paste0("check_valid_r_", region, ".gpkg")),
    layer = "hu12", delete_dsn = TRUE)
  message(region, " check_valid done")
}

text <- paste(
  paste0("R ", getRversion(), ", sf ", utils::packageVersion("sf"), " (GEOS ",
    sf::sf_extSoftVersion()[["GEOS"]], "), geos ", utils::packageVersion("geos"),
    " (GEOS ", geos::geos_version(), ")"),
  "Union results",
  table_md(do.call(rbind, union_rows)),
  "dissolve_polygons() end to end (max_hole_area = Inf)",
  table_md(do.call(rbind, fill_rows)),
  "check_valid() on the HUC12 input",
  table_md(do.call(rbind, cv_rows)),
  sep = "\n\n")

cat(text, "\n")
writeLines(text, file.path(cache, "dissolve_r.md"))
