test_that("string_score is 1 - Levenshtein / longer length, 0 for an empty name (SPEC G-16)", {

  s <- hydroloom:::string_score(
    c("big river", "elk fork", "pine creek", "", "", "a"),
    c("big river", "elk creek", "pine fork", "creek", "", "b"))

  expect_equal(s, c(1, 1 - 4 / 9, 0.6, 0, 0, 0))

  # d / max = 2 / 5 gives exactly 0.6, which the 0.6 rule reads with >=
  expect_true(s[3] >= 0.6)

  expect_identical(hydroloom:::string_score(character(), character()), double())
})

test_that("names are lowercased, stripped of punctuation, collapsed, and expanded (SPEC G-16)", {

  nm <- hydroloom:::normalize_names

  expect_identical(nm(c("Big Rv.", "Clear Ck", "  Mill's \t Creek (upper) ", NA, "",
    "UNT to Deer Br.", "Ckx Creek")),
  c("big river", "clear creek", "mill s creek upper", "", "",
    "unnamed tributary to deer branch", "ckx creek"))
})

test_that("abbreviations.json is the hydrolink clean_water_name table", {

  expect_identical(unlist(hydroloom:::hy_abbreviations()),
    c(st = "stream", str = "stream", rv = "river", unt = "unnamed tributary",
      trib = "tributary", ck = "creek", br = "branch"))
})

test_that("disambiguate_indexes keeps the nearest name match, else the nearest, byte-order ties", {

  idx <- data.frame(point_id = c(1L, 1L, 2L, 2L, 2L), COMID = c(12L, 11L, 4L, 30L, 23L),
    id_measure = 50, offset = c(30, 10, 20, 20, 5))

  fp <- data.frame(a = c(11L, 12L, 23L, 30L, 4L),
    b = c("Mill Creek", "Big River", "Fox Run", "Deer Creek", "Deer Creek"))

  hl <- data.frame(x = c(1, 2), y = c("Big Rv.", "Deer Creek"))

  r <- disambiguate_indexes(idx, fp, hl)

  expect_s3_class(r, "data.frame")
  expect_false(inherits(r, "tbl_df"))
  expect_identical(names(r), names(idx))
  expect_identical(r$COMID, c(12L, 30L))

  # identifiers join as text: character flowline ids against integer COMID
  fp$a <- as.character(fp$a)
  expect_identical(disambiguate_indexes(idx, fp, hl)$COMID, c(12L, 30L))

  # a first column that is not an id alias is read by position, without warning
  expect_silent(disambiguate_indexes(idx, setNames(fp, c("x", "y")), hl))
})

test_that("disambiguate_indexes by magnitude leaves out a missing value and breaks ties by byte order", {

  idx <- data.frame(point_id = c(1L, 1L, 2L, 2L, 3L), id = c(4L, 30L, 7L, 8L, 9L),
    offset = c(1, 2, 1, 2, 1))

  fp <- data.frame(id = c(4L, 30L, 7L, 8L, 9L), da = c(40, 60, NA, 12, 5))
  hl <- data.frame(id = 1:3, da = c(50, 11, NA))

  r <- disambiguate_indexes(idx, fp, hl)

  expect_identical(r$point_id, c(1L, 2L))
  expect_identical(r$id, c(30L, 8L))

  # aggregate_id and aggregate_id_measure are not required
  expect_false(any(c("aggregate_id", "aggregate_id_measure") %in% names(r)))
})

test_that("disambiguate_indexes puts a point at a confluence on the lower flowline (SPEC G-9)", {

  # 120 tributary and 121 upper end at the point's vertex, 122 starts there
  idx <- data.frame(point_id = c(1L, 1L, 1L, 2L, 2L), id = c(120L, 121L, 122L, 7L, 8L),
    id_measure = c(0, 0, 100, 0, 100), offset = c(10, 10, 10, 3, 9))

  nm_fp <- data.frame(id = c(120L, 121L, 122L, 7L, 8L), nm = c("", "Big River", "Big River", "A", "A"))
  nm_hl <- data.frame(id = 1:2, nm = c("Big River", "A"))

  expect_identical(disambiguate_indexes(idx, nm_fp, nm_hl)$id, c(122L, 7L))

  # the fallback below 0.6 and a tie in difference
  expect_identical(disambiguate_indexes(idx, nm_fp, transform(nm_hl, nm = "Zzz"))$id, c(122L, 7L))

  da_fp <- data.frame(id = c(120L, 121L, 122L, 7L, 8L), da = c(10, 90, 110, 5, 5))
  da_hl <- data.frame(id = 1:2, da = c(100, 5))

  expect_identical(disambiguate_indexes(idx, da_fp, da_hl)$id, c(122L, 7L))

  # without id_measure, byte order alone
  expect_identical(disambiguate_indexes(idx[, -3], nm_fp, nm_hl)$id, c(121L, 7L))
})

test_that("disambiguate_indexes stops with the catalog texts", {

  idx <- data.frame(point_id = c(1L, 1L), id = c(1L, 2L), offset = c(1, 2))
  fp <- data.frame(id = 1:2, nm = c("a", "b"))
  hl <- data.frame(id = 1L, nm = "a")

  expect_error(disambiguate_indexes(idx[, 1:2], fp, hl),
    "^indexes must carry point_id, id, and offset .* it lacks offset\\.")

  expect_error(disambiguate_indexes(transform(idx, offset = c(1, NA)), fp, hl),
    "^These rows of indexes have no point_id, id, or offset: 2, by position")

  expect_error(disambiguate_indexes(idx, cbind(fp, x = 1), cbind(hl, x = 1)),
    "^flowpath and hydro_location must have two columns")

  expect_error(disambiguate_indexes(idx, rbind(fp, data.frame(id = 2L, nm = "c")), hl),
    "^These flowlines appear more than once in flowpath: 2\\.")

  expect_error(disambiguate_indexes(idx, fp, rbind(hl, data.frame(id = 1L, nm = "c"))),
    "^These points appear more than once in hydro_location: 1\\.")
})
