#nolint start
# source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch"))
#
# x <- sf::st_drop_geometry(sample_flines[, 1:40])
#
# x <- dplyr::select(x, COMID, LevelPathI, Hydroseq, Pathlength,
#                    DnHydroseq, DnMinorHyd, DnLevelPat, LENGTHKM, TerminalFl,
#                    Divergence, FromNode, ToNode, AreaSqKM, TotDASqKM, StreamOrde,
#                    StreamCalc)
#
# saveRDS(x, "tests/testthat/data/network.rds")
# nolint end
x <- readRDS(list.files(pattern = "network.rds", recursive = TRUE, full.names = TRUE))

test_that("get_DM works normal", {
  expect_error(navigate_hydro_network(dplyr::select(x, -COMID), 1234, mode = "DM"),
    "the network repeats id or has none")

  expect_error(navigate_hydro_network(mode = "BK"),
    "must choose mode input from:")

  expect_error(navigate_hydro_network(dplyr::select(x, -COMID),
    1234, mode = "DD"), "the network repeats id or has none")

  result <- navigate_hydro_network(x, 11689050, "DM")
  expect_equal(length(result), 26)
})

test_that("long-form mode names work", {
  expect_equal(
    navigate_hydro_network(x, 11689050, "downmain"),
    navigate_hydro_network(x, 11689050, "DM"))
  expect_equal(
    navigate_hydro_network(x, 11690570, "upmain"),
    navigate_hydro_network(x, 11690570, "UM"))
  expect_equal(
    navigate_hydro_network(x, 11687224, "up"),
    navigate_hydro_network(x, 11687224, "UT"))
  expect_equal(
    navigate_hydro_network(x, 11688810, "down"),
    navigate_hydro_network(x, 11688810, "DD"))
})

test_that("get_DM works short", {
  result <- navigate_hydro_network(x, 11690570, "DM")
  expect_equal(length(result), 6)
})

test_that("get_DM works for no divergence", {
  result <- navigate_hydro_network(x, 11688810, "DM")
  expect_true(!11688828 %in% result)
  expect_equal(length(result), 35)
})

test_that("get_DM works upstream of diversion", {
  result <- navigate_hydro_network(x, 11689280, "DM")
  expect_true(!11689758 %in% result)
  expect_true(11689286 %in% result)
  expect_equal(length(result), 29)
})

test_that("get_DM with distance 0 returns 1 comid", {
  result <- navigate_hydro_network(x, 11688810, "DM", distance = units::set_units(0, "km"))
  expect_equal(length(result), 1)
})

test_that("get_DM with distance 2 returns specific COMIDs", {
  result <- navigate_hydro_network(x, 11688810, "DM", distance = units::set_units(2, "km"))
  expect_equal(length(result), 3)
  expect_true(all(c(11688810, 11688826, 11688884) %in% result))

})

test_that("get_DM with distance big returns specific same as no distance", {
  result <- navigate_hydro_network(x, 11688810, "DM", distance = units::set_units(999, "km"))
  result2 <- navigate_hydro_network(x, 11688810, "DM")
  expect_equal(result, result2)
})

test_that("get_DM works upstream of diversion", {
  result <- navigate_hydro_network(x, 11689280, "DM")
  expect_true(!11689758 %in% result)
  expect_true(11689286 %in% result)
  expect_equal(length(result), 29)
})

test_that("get_UM works short", {
  result <- navigate_hydro_network(x, 11689050, "UM")
  expect_equal(length(result), 18)
})

test_that("get_UM works long", {
  result <- navigate_hydro_network(x, 11690570, "UM")
  expect_equal(length(result), 80)
})

test_that("get_UM returns 1 for distance 0", {
  result <- navigate_hydro_network(x, 11690570, "UM", distance = units::set_units(0, "km"))
  expect_equal(length(result), 1)
})

test_that("get_UM returns a certain length for given distance", {
  result <- navigate_hydro_network(x, 11690570, "UM", distance = units::set_units(10, "km"))
  expect_equal(length(result), 12)
})

test_that("get_UT works", {
  result <- navigate_hydro_network(x, 11687180, "UT")
  expect_equal(length(result), 5)
  result <- navigate_hydro_network(x, 11687224, "UT")
  expect_equal(length(result), 7)

  test_error <- rbind(x, x)

  expect_error(navigate_hydro_network(test_error, 11687224, "UT"),
    "the network repeats id or has none")
})

test_that("get_UT works with distance", {
  result <- navigate_hydro_network(x, 11689276, "UT", distance = units::set_units(0, "km"))
  expect_equal(result, 11689276)
  # The stop is the start's pathlength_km plus distance, and minor
  # connections are followed within it, as the NLDI does; R 1.3.0 subtracted
  # the start's length_km and gave 6 here and 3 below.
  result <- navigate_hydro_network(x, 11689276, "UT", distance = units::set_units(3, "km"))
  expect_equal(length(result), 13)
})

test_that("get_UT works with distance specific", {
  result <- navigate_hydro_network(x, 11687180, "UT", distance = units::set_units(2, "km"))
  expect_equal(length(result), 4)
})

test_that("get_UT returns diverted paths.", {
  result <- navigate_hydro_network(x, 11690184, "UT")
  expect_true(all(c(11689276, 11690200) %in% result),
    "missing a diverted or main path")
})

test_that("get_DD works with two divergences", {
  result <- navigate_hydro_network(x, 11689316, "DD")
  expect_true(all(c(11689294, 11690224, 11689268, 11689758, 11689276) %in% result))
  # 11689282 lies below a flowline whose level path the walk reached at two
  # places; it was missed before every exit was followed (RULES B-1).
  expect_true(11689282 %in% result)
  expect_equal(length(result), 44)
})

test_that("get_DD works", {
  result <- navigate_hydro_network(x, 11688810, "DD")
  expect_true(11688810 %in% result)
  expect_true(11688828 %in% result)
  expect_equal(length(result), 36)
})

test_that("get_DD works upstream of diversion", {
  result <- navigate_hydro_network(x, 11689280, "DD")
  expect_true(11689758 %in% result)
  expect_true(11689286 %in% result)
  expect_equal(length(result), 33)
})

test_that("get_DD with distance 0.2 returns 3", {
  result <- navigate_hydro_network(x, 11688810, "DD", distance = units::set_units(0.5, "km"))
  expect_equal(length(result), 3)

  result <- navigate_hydro_network(x, 11688810, "DD", distance = units::set_units(0.1, "km"))
  expect_equal(length(result), 1)
})

test_that("get_DD with distance 2 returns 4 specific", {
  result <- navigate_hydro_network(x, 11688810, "DD", distance = units::set_units(2, "km"))
  expect_equal(length(result), 4)
  expect_true(all(c(11688810, 11688826, 11688828, 11688884) %in% result))
})

test_that("get_DM works if missing the outlet", {
  x_borkd <- dplyr::filter(x, TerminalFl == 0)
  result <- navigate_hydro_network(x_borkd, 11688810, "DM")
  expect_equal(length(result), 34)

  expect_error(navigate_hydro_network(x_borked, NA, "DM"), "These starts are not ids in the network: NA\\.")
})

test_that("distance with units does not warn; a bare number does (SPEC G-3)", {
  expect_warning(navigate_hydro_network(x, 11688810, "DD", distance = 2),
    class = "hydroloom_units_assumed_warning")
  expect_no_warning(navigate_hydro_network(x, 11688810, "DD",
    distance = units::set_units(2, "km")))
  expect_no_warning(navigate_hydro_network(x, 11688810, "DD",
    distance = units::set_units(2000, "m")))
})

test_that("a bare distance warns once per call through the data.frame route", {
  n <- 0
  withCallingHandlers(navigate_hydro_network(x, 11688810, "DM", distance = 2),
    hydroloom_units_assumed_warning = function(w) {
      n <<- n + 1
      invokeRestart("muffleWarning")
    })
  expect_equal(n, 1)
})

test_that("mode alone lists the attributes the mode reads", {
  expect_error(navigate_hydro_network(mode = "DD"),
    "DD requires id, levelpath, dn_levelpath, topo_sort, dn_topo_sort, dn_minor_topo_sort")
})
