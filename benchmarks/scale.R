# The R side of the scale harness (benchmarks/scale.py; VERIFICATION 5).
#
# Usage: Rscript benchmarks/scale.R <plan.json>
#
# Loads the package from the checkout and the conformance harness converters,
# derives the scale fixtures from the base network into the plan's fixtures
# directory, runs each planned case, and writes each result as the layer the
# conformance harness would write (helper-conformance-harness.R) to a scratch
# GeoPackage the Python side reads and compares. Nothing is written under
# inst/; the scratch files are deleted with the plan's temporary directory.

args <- commandArgs(trailingOnly = TRUE)
plan <- jsonlite::read_json(args[1], simplifyVector = FALSE)

suppressMessages(pkgload::load_all(plan$repo, quiet = TRUE, export_all = FALSE))
source(file.path(plan$repo, "tests", "testthat", "helper-conformance-harness.R"))

dir <- plan$dir
fixtures <- file.path(dir, "fixtures")

# Each conformance fixture the scale cases read, as derived from the base
# network (the recipes in fixtures/make_fixtures.R and fixtures/index.yaml,
# with identifier types kept as hy() gives them, so they hold for an
# identifier beyond 32 bits). The base network itself is copied by scale.py.
id_toid <- function(x) {

  out <- as.data.frame(sf::st_drop_geometry(x))[, c("id", "toid")]
  if (is.integer(out$id)) out$toid <- as.integer(out$toid)

  out
}

derive <- list(
  new_hope_toids_not_dendritic.gpkg = function(x) {
    id_toid(suppressWarnings(add_toids(hy(x), return_dendritic = FALSE)))
  },
  new_hope_flownetwork.gpkg = function(x) {
    out <- as.data.frame(to_flownetwork(x))[, c("id", "toid", "upmain", "downmain")]
    if (is.integer(out$id)) out$toid <- as.integer(out$toid)

    out
  },
  make_node_topology_new_hope.gpkg = function(x) {
    id_toid(add_toids(hy(x)))
  },
  make_node_topology_new_hope_add_div.gpkg = function(x) {
    h <- hy(x)
    out <- id_toid(suppressWarnings(add_toids(h, return_dendritic = FALSE)))

    out[out$toid %in% h$id[h$divergence == 2], ]
  },
  subset_network_new_hope.gpkg = function(x) {
    h <- as.data.frame(sf::st_drop_geometry(hy(x)))

    h[, c("id", "fromnode", "tonode", "divergence")]
  }
)

base <- read_fixture(file.path(fixtures, plan$base))

for (name in unlist(plan$derived)) {
  out <- suppressMessages(derive[[name]](base))
  rownames(out) <- NULL
  sf::st_write(out, file.path(fixtures, name), quiet = TRUE)
}

meta <- list(
  versions = list(
    r = R.version$version.string,
    hydroloom = as.character(utils::packageVersion("hydroloom")),
    sf = as.character(utils::packageVersion("sf")),
    data.table = as.character(utils::packageVersion("data.table")),
    dplyr = as.character(utils::packageVersion("dplyr")),
    geos = unname(sf::sf_extSoftVersion()[["GEOS"]]),
    gdal = unname(sf::sf_extSoftVersion()[["GDAL"]])),
  cases = list())

# One case: the input as case_input() builds it (fixture, then prepare), the
# call timed alone, then the layer as run_conformance_case() writes it.
run_case <- function(case) {

  fun <- get(case[["function"]], envir = asNamespace("hydroloom"))
  call_args <- case_args(case$args, dir)
  if (!is.null(case$fixture)) call_args <- c(list(case_input(case, dir)), call_args)

  # Sys.time(), not proc.time(): elapsed proc.time() counts in 10 ms steps on
  # Windows, which rounds a New Hope call to zero. The call is timed
  # plan$repeats times (once when the plan gives none; the timing study,
  # benchmarks/rock_river/timing.py, gives five); the first result is the
  # layer.
  repeats <- if (is.null(plan$repeats)) 1L else as.integer(plan$repeats)
  elapsed <- numeric(repeats)
  for (i in seq_len(repeats)) {
    start <- Sys.time()
    out <- suppressMessages(suppressWarnings(do.call(fun, call_args)))
    elapsed[i] <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    if (i == 1) result <- out
  }

  # a case the plan marks not_compared is timed and no layer is written
  if (is.null(case$not_compared)) {
    layer <- to_layer(result, case$returns, case_args(case$args, dir))
    if (!isTRUE(case$geometry) && inherits(layer, "sf")) layer <- sf::st_drop_geometry(layer)
    if (!is.null(case$columns)) layer <- layer[, unlist(case$columns), drop = FALSE]

    write_layer(layer, plan$r_out, case$id)
  }

  list(wall_time_s = elapsed[1], wall_times_s = as.list(elapsed))
}

for (case in plan$cases) {
  meta$cases[[case$id]] <- tryCatch(run_case(case),
    error = function(e) list(error = conditionMessage(e)))
}

jsonlite::write_json(meta, plan$r_meta, auto_unbox = TRUE, digits = NA, null = "null")
