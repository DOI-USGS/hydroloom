# The input files of the step 3b timing cases (PLAN.md), built with hydroloom
# from a network and what fetch_extras.R downloaded beside it, by the recipes
# of the New Hope conformance fixtures
# (inst/extdata/conformance/fixtures/make/).
#
# Usage, from the repository root, after fetch_extras.R <network>:
#   Rscript benchmarks/rock_river/build_extras.R <network>
# with <network> new_hope or rock_river. Writes data/extras/<network>/x_*.gpkg
# and extras_<network>.json, a record of what they hold.

network <- commandArgs(trailingOnly = TRUE)[1]

suppressMessages(pkgload::load_all(".", quiet = TRUE, export_all = FALSE))

here <- file.path("benchmarks", "rock_river")
out_dir <- file.path(here, "data", "extras", network)
raw <- file.path(out_dir, "raw")

# the network the harness reads, and the same flowlines with REACHCODE, which
# the conformance copy of New Hope leaves out
net_file <- c(
  new_hope = file.path("inst", "extdata", "conformance", "fixtures", "new_hope.gpkg"),
  rock_river = file.path(here, "data", "rock_river.gpkg"))[[network]]
reach_file <- c(
  new_hope = file.path("inst", "extdata", "new_hope.gpkg"),
  rock_river = net_file)[[network]]

net <- sf::read_sf(net_file)
reach <- sf::read_sf(reach_file)
stopifnot(identical(as.numeric(reach$COMID), as.numeric(net$COMID)))

# point_id is written as text, the type the comparison reads an identifier
# in: a table read back from a file passes it through as the file holds it
write <- function(x, name) {

  if ("point_id" %in% names(x)) x$point_id <- as.character(x$point_id)

  file <- file.path(out_dir, paste0(name, ".gpkg"))
  unlink(file)
  sf::st_write(x, file, layer = name, quiet = TRUE)

  nrow(x)
}

rows <- list()

# flowlines with reach measures, LINESTRING with no Z or M, EPSG:5070
lines <- reach[, c("COMID", "REACHCODE", "LENGTHKM", "FromMeas", "ToMeas")]
lines <- sf::st_transform(sf::st_zm(sf::st_cast(lines, "LINESTRING", warn = FALSE)), 5070)
stopifnot(nrow(lines) == nrow(net))
rows$x_lines <- write(lines, "x_lines")

rows$x_network_attributes <- write(as.data.frame(sf::st_drop_geometry(
  reach[, c("COMID", "REACHCODE", "FromMeas", "ToMeas", "LENGTHKM")])), "x_network_attributes")

# the NWIS sites upstream of the outlet, as points
gages <- sf::st_transform(readRDS(file.path(raw, "gages.rds")), 5070)
points <- sf::st_sf(geom = sf::st_geometry(gages))
rows$x_points <- write(points, "x_points")

# their indexes on the reach-measure lines, one match and up to five
indexes <- index_points_to_lines(lines, sf::st_geometry(points))
rows$x_indexes <- write(indexes, "x_indexes")

indexes5 <- index_points_to_lines(lines, sf::st_geometry(points), max_matches = 5)
rows$x_indexes5 <- write(indexes5, "x_indexes5")

# names to choose among the five by: the flowline's and the site's
rows$x_flowline_names <- write(data.frame(COMID = reach$COMID,
  GNIS_NAME = reach$GNIS_NAME), "x_flowline_names")
rows$x_point_names <- write(data.frame(point_id = seq_len(nrow(gages)),
  name = gages$name), "x_point_names")

# each site's position as a reach code and measure
rows$x_locations <- write(data.frame(comid = indexes$COMID,
  reachcode = indexes$REACHCODE, reach_meas = indexes$REACHCODE_measure), "x_locations")

# on the network as the harness reads it: its confluences, the sites indexed
# on it, and the middle of every flowline
rows$x_confluences <- write(as.data.frame(get_confluences(net)), "x_confluences")

net_points <- sf::st_transform(sf::st_geometry(points), sf::st_crs(net))
rows$x_net_indexes <- write(index_points_to_lines(net, net_points), "x_net_indexes")

rows$x_midpoints <- write(data.frame(COMID = net$COMID, id_measure = 50), "x_midpoints")

# the midpoints with their distance from the nearest confluence, which
# index_hydro_location_distance() reads back into positions
rows$x_midpoint_distances <- write(as.data.frame(add_hydro_location_distance(
  data.frame(COMID = net$COMID, id_measure = 50), as.data.frame(get_confluences(net)), net)),
  "x_midpoint_distances")

# a subpath along every flowline that is on an aggregate flowpath, bottom to top
axis <- hydroloom:::aggregate_flowpath_axis(hy(net))
rows$x_from <- write(data.frame(line_id = paste0("w", seq_along(axis$id)),
  COMID = axis$id, id_measure = 0), "x_from")
rows$x_to <- write(data.frame(COMID = as.character(axis$id), id_measure = 100), "x_to")

# waterbodies in the bounding box
waterbodies <- readRDS(file.path(raw, "waterbodies.rds"))
waterbodies <- sf::st_sf(comid = waterbodies$comid, gnis_name = waterbodies$gnis_name,
  geom = sf::st_geometry(sf::st_transform(waterbodies, 5070)))
rows$x_waterbodies <- write(waterbodies, "x_waterbodies")

# the catchment of each flowline, with its HUC8 and its level path
pieces <- list.files(file.path(raw, "catchments"), full.names = TRUE)
catchments <- do.call(rbind, lapply(pieces, function(f) readRDS(f)[, "featureid"]))
catchments <- catchments[!duplicated(catchments$featureid), ]
at <- match(catchments$featureid, reach$COMID)
catchments <- sf::st_sf(featureid = catchments$featureid,
  huc8 = substr(reach$REACHCODE[at], 1, 8),
  levelpath = as.character(reach$LevelPathI[at]),
  geom = sf::st_geometry(sf::st_transform(catchments, 5070)))
catchments <- catchments[!is.na(at), ]
rows$x_catchments <- write(catchments, "x_catchments")

record <- list(
  network = network,
  built = format(Sys.Date()),
  hydroloom = as.character(utils::packageVersion("hydroloom")),
  rows = rows,
  catchment_groups = list(huc8 = length(unique(catchments$huc8)),
    levelpath = length(unique(catchments$levelpath))))

jsonlite::write_json(record, file.path(here, paste0("extras_", network, ".json")),
  auto_unbox = TRUE, pretty = TRUE)

cat(network, ":", paste(names(rows), unlist(rows), collapse = ", "), "\n")
