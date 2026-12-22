# Fetch what step 3b reads beside a network (PLAN.md): the NWIS sites upstream
# of its outlet, the waterbodies in its bounding box, and its catchments.
#
# Usage, from the repository root: Rscript benchmarks/rock_river/fetch_extras.R <network>
# with <network> new_hope or rock_river. Each download is saved as it came
# under data/extras/<network>/raw and is not fetched again while its file is
# there, so a run that a service failure stops is started again as it is.

network <- commandArgs(trailingOnly = TRUE)[1]

here <- file.path("benchmarks", "rock_river")

net_file <- c(
  new_hope = file.path("inst", "extdata", "conformance", "fixtures", "new_hope.gpkg"),
  rock_river = file.path(here, "data", "rock_river.gpkg"))[[network]]

outlet <- c(new_hope = 8897784, rock_river = 10609468)[[network]]

raw <- file.path(here, "data", "extras", network, "raw")
dir.create(file.path(raw, "catchments"), recursive = TRUE, showWarnings = FALSE)

net <- sf::read_sf(net_file)

# a download tried up to six times, saved when it comes back with rows
fetch <- function(file, get) {

  if (file.exists(file)) return(invisible(readRDS(file)))

  for (try in 1:6) {
    out <- tryCatch(get(), error = function(e) NULL)
    if (!is.null(out) && NROW(out) > 0) {
      saveRDS(out, file)
      return(invisible(out))
    }
    Sys.sleep(5 * try)
  }

  stop("no result after six tries: ", basename(file))
}

gages <- fetch(file.path(raw, "gages.rds"), function() {
  out <- hydrogeofetch::navigate_nldi(
    list(featureSource = "comid", featureID = as.character(outlet)),
    mode = "UT", data_source = "nwissite", distance_km = 9999)
  if (inherits(out, "sf")) out else out[[grep("nwissite", names(out))[1]]]
})

waterbodies <- fetch(file.path(raw, "waterbodies.rds"), function() {
  hydrogeofetch::get_waterbodies(AOI = sf::st_as_sfc(sf::st_bbox(net)))
})

pieces <- split(net$COMID, ceiling(seq_along(net$COMID) / 100))

for (i in seq_along(pieces)) {
  fetch(file.path(raw, "catchments", paste0(i, ".rds")), function() {
    hydrogeofetch::get_nhdplus(comid = pieces[[i]], realization = "catchment")
  })
}

cat(network, ":", nrow(gages), "sites,", nrow(waterbodies), "waterbodies,",
  length(pieces), "catchment pieces\n")
