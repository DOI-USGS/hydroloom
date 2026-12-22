# pixi run r-test [filter]: devtools::test() with output an agent can read.
#
# Prints one line of counts and the failing expectations only, through
# testthat's check reporter, instead of a progress line per file. An optional
# argument is the devtools::test() filter, e.g. `pixi run r-test conformance`.
# As in dev/validate.R, the tests run in a callr child that writes its failure
# count to a file, so a jsonvalidate crash at process exit does not decide the
# status.

args <- commandArgs(trailingOnly = TRUE)
filter <- if (length(args)) args[1] else NULL

s <- tempfile()

invisible(try(
  callr::r(
    function(s, filter) {
      r <- as.data.frame(devtools::test(filter = filter,
        reporter = testthat::CheckReporter$new()))
      writeLines(as.character(sum(r[["failed"]]) + sum(r[["error"]])), s)
    },
    list(s, filter),
    show = TRUE
  ),
  silent = TRUE
))

ok <- file.exists(s) && identical(readLines(s), "0")

quit(save = "no", status = if (ok) 0L else 1L)
