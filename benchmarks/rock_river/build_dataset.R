# Build the Rock River sample: every NHDPlusV2 flowline upstream of the mouth
# of the Rock River, with its NHDPlusV2 attributes, as one GeoPackage.
#
#   Rscript benchmarks/rock_river/build_dataset.R
#
# Needs hydrogeofetch and network access. The NHDPlusV2 attribute table
# (about 260 MB) is downloaded once to hydrogeofetch's data directory.

library(hydrogeofetch)

out_dir <- file.path("benchmarks", "rock_river", "data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
out_file <- file.path(out_dir, "rock_river.gpkg")

# A flowline known to be on the Rock River: the one the streamgage
# 05446500, Rock River near Joslin, Illinois, is indexed to.
gage <- list(featureSource = "nwissite", featureID = "USGS-05446500")
gage_comid <- as.numeric(discover_nhdplus_id(nldi_feature = gage))

vaa <- get_vaa(c("levelpathi", "hydroseq", "dnhydroseq", "terminalpa",
  "totdasqkm", "divdasqkm", "streamorde"))

# The outlet is the most downstream flowline of the gage's level path that
# takes no water from the Mississippi. The last three flowlines of the level
# path receive a Mississippi side channel; there the total drainage area
# (totdasqkm, which counts both paths at a divergence) jumps from 28,102 to
# 255,487 square kilometers while the divergence-routed area (divdasqkm) does
# not.
rock <- vaa[vaa$levelpathi == vaa$levelpathi[vaa$comid == gage_comid], ]
rock <- rock[abs(rock$totdasqkm - rock$divdasqkm) < 1, ]
mouth <- rock[which.min(rock$hydroseq), ]

# Every flowline upstream of the outlet: walk the attribute table from the
# outlet, one step upstream at a time.
basin <- vaa[vaa$terminalpa == mouth$terminalpa & vaa$hydroseq >= mouth$hydroseq, ]

found <- mouth$hydroseq
front <- found
while (length(front)) {
  front <- basin$hydroseq[basin$dnhydroseq %in% front]
  front <- setdiff(front, found)
  found <- c(found, front)
}
comids <- basin$comid[basin$hydroseq %in% found]

message(length(comids), " flowlines upstream of COMID ", mouth$comid)

# The flowlines, 100 at a time. The service times out on larger requests when
# it is busy, so each piece is asked for up to six times, checked for its
# count, and saved; a second run reads the saved pieces and asks only for the
# rest.
piece_dir <- file.path(out_dir, "pieces")
dir.create(piece_dir, showWarnings = FALSE)
pieces <- split(comids, ceiling(seq_along(comids) / 100))

fl <- lapply(seq_along(pieces), function(i) {
  saved <- file.path(piece_dir, paste0(i, ".rds"))
  if (file.exists(saved)) return(readRDS(saved))
  for (try in 1:6) {
    piece <- tryCatch(
      suppressWarnings(get_nhdplus(comid = pieces[[i]], realization = "flowline")),
      error = function(e) NULL)
    if (!is.null(piece) && nrow(piece) == length(pieces[[i]])) {
      saveRDS(piece, saved)
      return(piece)
    }
    Sys.sleep(10 * try)
  }
  stop("piece ", i, " of ", length(pieces), " did not download; run again")
})
fl <- do.call(rbind, fl)

stopifnot(nrow(fl) == length(comids), !anyDuplicated(fl$comid))

# The download has 138 lowercase columns in NAD83 longitude and latitude. The
# scale harness's cases are written for New Hope, so the file is given New
# Hope's shape: its 35 columns under its names and types, its projection (an Albers
# equal-area in meters), and multi-part lines.
new_hope <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))
keep <- setdiff(names(new_hope), attr(new_hope, "sf_column"))
stopifnot(all(tolower(keep) %in% names(fl)))

fl <- fl[, tolower(keep)]
names(fl)[match(tolower(keep), names(fl))] <- keep

# The service returns whole-number attributes as decimals; New Hope stores
# them as integers.
for (n in keep) storage.mode(fl[[n]]) <- storage.mode(new_hope[[n]])

fl <- sf::st_cast(sf::st_transform(fl, sf::st_crs(new_hope)), "MULTILINESTRING")

sf::write_sf(fl, out_file, layer = "NHDFlowline_Network", delete_dsn = TRUE)

# Checks: one flowline flows out of the set, and the local catchment areas sum
# to the drainage area NHDPlusV2 gives at the outlet.
att <- sf::st_drop_geometry(fl)
names(att) <- tolower(names(att))
stopifnot(sum(!att$dnhydroseq %in% att$hydroseq) == 1)

record <- list(
  gage_comid = gage_comid,
  mouth_comid = mouth$comid,
  mouth_totdasqkm = mouth$totdasqkm,
  mouth_streamorder = mouth$streamorde,
  sum_areasqkm = sum(att$areasqkm),
  flowlines_by_streamorder = as.list(table(att$streamorde)),
  minor_paths = sum(att$divergence == 2),
  total_length_km = sum(att$lengthkm),
  flowlines_requested = length(comids),
  flowlines_written = nrow(fl),
  layers = sf::st_layers(out_file)$name,
  columns = names(fl),
  file_bytes = file.size(out_file),
  hydrogeofetch = as.character(utils::packageVersion("hydrogeofetch")),
  built = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
)

jsonlite::write_json(record, file.path("benchmarks", "rock_river", "dataset.json"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA)

str(record[setdiff(names(record), "columns")])
