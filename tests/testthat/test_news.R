# Every exported function is named in NEWS.md. A function added to both
# packages gets a NEWS.md entry and a changelog.d fragment (CONTRIBUTING.md);
# tests/python/test_api.py holds the Python half. The exports in `before`
# predate the rule and are named nowhere in NEWS.md.

test_that("NEWS.md names every export", {

  news <- testthat::test_path("..", "..", "NEWS.md")
  skip_if_not(file.exists(news), "NEWS.md absent (installed package)")

  before <- c("align_names", "get_hydro_location", "get_node", "hy_reverse",
    "hydroloom_name_definitions", "is.hy", "rename_geometry", "st_compatibalize")

  text <- paste(readLines(news, warn = FALSE), collapse = "\n")
  exports <- sort(setdiff(getNamespaceExports("hydroloom"), before))
  named <- vapply(exports, grepl, TRUE, x = text, fixed = TRUE, USE.NAMES = FALSE)

  expect_equal(exports[!named], character())
})
