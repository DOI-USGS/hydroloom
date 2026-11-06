# The subsets are conformance cases (algorithms/subset_network.md); these
# tests hold what a case cannot express.

worked_example <- function() {
  data.frame(
    id = 1:10,
    fromnode = c(10L, 20L, 20L, 25L, 30L, 50L, 40L, 45L, 70L, 90L),
    tonode = c(20L, 30L, 40L, 30L, 50L, 60L, 70L, 70L, 80L, 95L),
    divergence = c(0L, 1L, 2L, 0L, 0L, 0L, 0L, 0L, 0L, 0L))
}

test_that("subset_network only_up reports the missed diversions it leaves out", {

  # R-only message (SPEC A-12)
  expect_message(
    subset_network(worked_example(), outlet = 5, only_up = TRUE),
    "disconnecting 1 missed diversion")

})

test_that("subset_network keeps the hy class and names on hy input", {

  x <- sf::read_sf(system.file("extdata/new_hope.gpkg", package = "hydroloom"))

  sub <- subset_network(hy(x), 8893420)

  expect_s3_class(sub, "hy")
  expect_s3_class(sub, "sf")
  expect_true(all(c("id", "fromnode", "tonode") %in% names(sub)))
  expect_false("toid" %in% names(sub))

})

test_that("subset_network names the outlets that are not ids, in the order given", {

  expect_error(subset_network(worked_example(), c(99, 5, 98, 99)),
    "not ids in the network: 99, 98\\.")

})
