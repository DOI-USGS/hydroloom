#' @title Disambiguate Flowline Indexes
#' @description Given a set of flowline indexes and numeric or ascii criteria,
#' return closest match. If numeric criteria are used, the minimum difference
#' in the numeric attribute is used for disambiguation. If ascii criteria are used,
#' names are lowercased, punctuation is replaced by spaces, white space is
#' collapsed, and common abbreviations (such as "ck" for creek) are expanded;
#' the \link[utils]{adist} function is then used with the following algorithm:
#' `1 - adist_score / max_string_length`, and an empty name scores 0. The
#' nearest index whose name matches exactly (a score of 1) is returned, else
#' the nearest scoring 0.6 or more, or the nearest index if none does.
#' @param indexes data.frame as output from \link{index_points_to_lines} with more than
#' one hydrologic location per indexed point.
#' @param flowpath data.frame with two columns. The first should join to the id
#' field of the indexes and the second should be the numeric or ascii metric such as drainage
#' area or Name. Names of this data.frame are not used.
#' @param hydro_location data.frame with two columns. The first should join to the
#' point_id field of the indexes and the second should be the numeric or ascii metric such as drainage
#' area or GNIS Name. Names of this data.frame are not used.
#' @returns data.frame indexes deduplicated according to the minimum difference
#' between the values in the metric columns. If two or more result in the same "minimum"
#' value, the index whose flowline id comes first compared as text is returned,
#' except that where the tied indexes include one at the start of its flowline
#' (id_measure 100) and one at the end of another (id_measure 0), as at a
#' confluence, the one at the start is returned.
#' @export
#' @examples
#' \donttest{
#' if (require(hydrogeofetch)) {
#'   try(source(system.file("extdata", "sample_flines.R", package = "hydrogeofetch")))
#'
#'   if (exists("sample_flines")) {
#'     hydro_location <- sf::st_sf(id = c(1, 2, 3),
#'       geom = sf::st_sfc(list(sf::st_point(c(-76.86934, 39.49328)),
#'         sf::st_point(c(-76.91711, 39.40884)),
#'         sf::st_point(c(-76.88081, 39.36354))),
#'       crs = 4326),
#'       totda = c(23.6, 7.3, 427.9),
#'       nameid = c("Patapsco", "", "Falls Run River"))
#'
#'     indexes <- index_points_to_lines(sample_flines,
#'       hydro_location,
#'       search_radius = units::set_units(0.2, "degrees"),
#'       max_matches = 10)
#'
#'     disambiguate_indexes(indexes,
#'       dplyr::select(sample_flines, COMID, TotDASqKM),
#'       dplyr::select(hydro_location, id, totda))
#'
#'     result <- disambiguate_indexes(indexes,
#'       dplyr::select(sample_flines, COMID, GNIS_NAME),
#'       dplyr::select(hydro_location, id, nameid))
#'
#'     result[result$point_id == 1, ]
#'
#'     result[result$point_id == 2, ]
#'
#'     result[result$point_id == 3, ]
#'   }
#' }
#' }
#'
disambiguate_indexes <- function(indexes, flowpath, hydro_location) {

  aligned <- align_names(indexes)

  lacking <- setdiff(c(point_id, id, offset), names(aligned))

  if (length(lacking)) {
    stop("indexes must carry point_id, id, and offset to choose among each ",
      "point's flowlines, and it lacks ", paste(lacking, collapse = ", "), ". ",
      "Pass the output of index_points_to_lines(), then call again.", call. = FALSE)
  }

  # 1.3.0: an hy flowpath returns the hydroloom names of indexes
  call_rename <- !is.hy(flowpath, silent = TRUE)

  flowpath <- as.data.frame(st_drop_geometry(flowpath))
  hydro_location <- as.data.frame(st_drop_geometry(hydro_location))

  two <- c(flowpath = ncol(flowpath) == 2, hydro_location = ncol(hydro_location) == 2)

  if (!all(two)) {
    stop(paste(names(two)[!two], collapse = " and "), " must have two columns ",
      "besides any geometry, the identifier and the value to compare. Select ",
      "those two columns, then call again.", call. = FALSE)
  }

  fp_value <- flowpath[[2]]
  hl_value <- hydro_location[[2]]

  by_number <- is.numeric(fp_value) && is.numeric(hl_value)

  if (!by_number && !(is.character(fp_value) && is.character(hl_value))) {
    stop("The values compared, the second column of flowpath and of ",
      "hydro_location, must both be numbers or both be text. Convert one to ",
      "match the other, then call again.", call. = FALSE)
  }

  gap <- is.na(aligned$point_id) | is.na(aligned$id) | is.na(aligned$offset)

  if (any(gap)) {
    stop("These rows of indexes have no point_id, id, or offset: ",
      paste(which(gap), collapse = ", "), ", by position in indexes. Each ",
      "candidate needs all three to be compared. Remove those rows, then call ",
      "again.", call. = FALSE)
  }

  fp_key <- key_text(flowpath[[1]])
  hl_key <- key_text(hydro_location[[1]])

  stop_repeated(fp_key, "These flowlines appear more than once in flowpath: ",
    paste0("Each flowline needs one value to compare. Keep one row per ",
      "flowline, then call again."))

  stop_repeated(hl_key, "These points appear more than once in hydro_location: ",
    paste0("Each point needs one value to compare. Keep one row per point, ",
      "then call again."))

  point_key <- id_text(aligned$point_id)
  line_key <- id_text(aligned$id)

  fp_value <- fp_value[match(line_key, fp_key, incomparables = NA)]
  hl_value <- hl_value[match(point_key, hl_key, incomparables = NA)]

  rank <- round(aligned$offset / index_tie_tol)
  measure <- if (id_measure %in% names(aligned)) aligned$id_measure else NULL

  # SPEC G-16: candidates are ordered, and the first of each point kept; rows
  # equal on every key keep input order (radix order is stable). SPEC G-9:
  # at a shared vertex the inlet candidate comes before the outlet one.
  if (by_number) {

    diff <- abs(fp_value - hl_value)
    rows <- which(!is.na(diff))
    b <- inlet_first(list(point_key[rows], diff[rows], rank[rows]), measure[rows], line_key[rows])
    rows <- rows[order(diff[rows], b$key, b$after, line_key[rows], method = "radix")]

  } else {

    score <- string_score(normalize_names(fp_value), normalize_names(hl_value))
    # 0 an exact match, 1 a score of 0.6 or more, 2 the rest. string_score
    # returns exactly 1 only for equal names that are not empty.
    match_class <- ifelse(score == 1, 0L, ifelse(score >= 0.6, 1L, 2L))
    b <- inlet_first(list(point_key, match_class, rank), measure, line_key)
    rows <- order(match_class, rank, b$key, b$after, line_key, method = "radix")

  }

  keep <- sort(rows[!duplicated(point_key[rows])])

  out <- if (call_rename) indexes[keep, , drop = FALSE] else aligned[keep, , drop = FALSE]

  rownames(out) <- NULL

  out
}

# Join key as text (I-1): an identifier as its decimal string, a missing
# value missing so it matches nothing.
key_text <- function(x) {

  key <- id_text(x)
  key[is.na(x)] <- NA_character_

  key
}

# SPEC G-9 at an exact tie on a shared vertex, read from id_measure since
# indexes carry no geometry: a candidate at its flowline's outlet
# (id_measure 0) tied with a candidate of the same point at its flowline's
# inlet (id_measure 100), on every key before byte order and on rank, sorts
# just after that inlet candidate, the first in byte order where more than one
# ties. Every other candidate keeps its own key.
inlet_first <- function(tie, measure, key) {

  after <- integer(length(key))
  sort_key <- key

  if (is.null(measure)) return(list(key = sort_key, after = after))

  inlet <- which(!is.na(measure) & measure == 100)
  outlet <- which(!is.na(measure) & measure == 0)

  if (length(inlet) == 0 || length(outlet) == 0) {
    return(list(key = sort_key, after = after))
  }

  group <- tie_group(tie)

  m <- merge(data.frame(b = outlet, g = group[outlet]),
    data.frame(g = group[inlet], key = key[inlet]), by = "g")

  if (nrow(m) == 0) return(list(key = sort_key, after = after))

  m <- m[order(m$b, m$key, method = "radix"), , drop = FALSE]
  m <- m[!duplicated(m$b), , drop = FALSE]

  sort_key[m$b] <- m$key
  after[m$b] <- 1L

  list(key = sort_key, after = after)
}

# Group number of each row, rows equal on every vector of tie sharing one.
tie_group <- function(tie) {

  o <- do.call(order, c(unname(tie), list(method = "radix")))
  n <- length(o)

  new <- rep(TRUE, n)

  if (n > 1) {
    same <- Reduce(`&`, lapply(tie, function(k) k[o][-1] == k[o][-n]))
    new[-1] <- !same
  }

  group <- integer(n)
  group[o] <- cumsum(new)

  group
}

stop_repeated <- function(key, lead, fix) {

  rep <- unique(key[duplicated(key) & !is.na(key)])

  if (length(rep)) stop(lead, paste(rep, collapse = ", "), ". ", fix, call. = FALSE)

  invisible(NULL)
}

# Name normalization for string_score (SPEC G-16): lowercase; each ASCII
# punctuation character replaced by a space; runs of ASCII white space
# collapsed to one space and trimmed; each word found in abbreviations.json
# replaced by its expansion. A missing name is empty.
normalize_names <- function(x) {

  x <- as.character(x)
  x[is.na(x)] <- ""

  x <- tolower(x)

  punct <- "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"
  x <- chartr(punct, strrep(" ", nchar(punct)), x)
  x <- chartr("\t\n\v\f\r", "     ", x)
  x <- gsub(" +", " ", x)
  x <- gsub("^ | $", "", x)

  abbreviations <- hy_abbreviations()

  if (length(abbreviations) == 0) return(x)

  vapply(strsplit(x, " ", fixed = TRUE), function(w) {
    hit <- w %in% names(abbreviations)
    w[hit] <- unlist(abbreviations[w[hit]], use.names = FALSE)
    paste(w, collapse = " ")
  }, "", USE.NAMES = FALSE)
}

#' @importFrom jsonlite read_json
#' @noRd
hy_abbreviations <- function() {

  abbreviations <- get0("hy_abbreviations", envir = hydroloom_env, inherits = FALSE)

  if (is.null(abbreviations)) {
    f <- system.file("extdata", "abbreviations.json", package = "hydroloom")

    if (!nzchar(f)) stop("hydroloom abbreviations file abbreviations.json not found")

    abbreviations <- read_json(f, simplifyVector = FALSE)$abbreviations

    assign("hy_abbreviations", abbreviations, envir = hydroloom_env)
  }

  abbreviations
}
