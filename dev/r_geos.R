# pixi run r-geos: installs the geos package into the pixi R library.
#
# geos is in Suggests and clean_coverage() needs it to node on a grid, so R
# conformance for the clean_coverage, coverage_log and coverage_gaps cases
# runs only where it is installed. conda-forge has no r-geos, so it and
# libgeos, which bundles its own GEOS, come from CRAN: a binary on Windows and
# macOS, a source build on Linux with the compilers r-base brings. wk, their
# other dependency, is already in the environment. Does nothing where geos
# loads.

if (requireNamespace("geos", quietly = TRUE)) {
  message("geos ", utils::packageVersion("geos"), " is installed.")
  quit(save = "no", status = 0L)
}

utils::install.packages(c("libgeos", "geos"), lib = .libPaths()[1],
  repos = "https://cloud.r-project.org", dependencies = FALSE)

ok <- requireNamespace("geos", quietly = TRUE)

if (ok)
  message("geos ", utils::packageVersion("geos"), " with GEOS ",
    geos::geos_version(), " installed.")

quit(save = "no", status = if (ok) 0L else 1L)
