# Conformance harness (SPEC S-4, S-7, D-13, D-14, I-1; VERIFICATION 2).
#
# One converter per manifest `returns` kind turns an R return value into an
# expectation layer: frame, graph, traversal, scalar. Layers are written to and
# read from GeoPackage with sf, which handles aspatial layers and keeps integer,
# double, character, and logical columns. Identifier columns are stored as
# their decimal string and compared as text (S-7, I-1). Every other column is
# coerced to the R type its vocabulary type declares before comparison.

# Vocabulary term for a column, by hydroloom name and then by alias. NULL for a
# column the vocabulary does not name.
vocab_term <- function(name) {

  terms <- hydroloom:::vocab_columns()
  if (name %in% names(terms)) return(c(terms[[name]], list(hy_name = name)))

  alias <- unname(hydroloom:::vocab_alias_map()[tolower(name)])
  if (is.na(alias)) return(NULL)

  c(terms[[alias]], list(hy_name = alias))
}

# Exact decimal string of an identifier column (S-7).
id_to_text <- function(x) {

  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) return(x)
  if (inherits(x, "integer64")) return(as.character(x))

  if (is.double(x)) {
    if (any(!is.na(x) & x != round(x)))
      stop("identifier column holds non-integer values")

    out <- sprintf("%.0f", x)
    out[is.na(x)] <- NA_character_

    return(out)
  }

  as.character(x)
}

# Coerce one column to the R type of its vocabulary type (I-15 table).
# id_cols names extra identifier columns that are not vocabulary terms. A flag
# column keeps its type, so logical from hy() and a number passed through
# compare as stored (D3-171).
coerce_column <- function(x, name, id_cols = character()) {

  if (name %in% id_cols) return(id_to_text(x))

  type <- vocab_term(name)$type
  if (is.null(type)) return(x)

  switch(type,
    id = id_to_text(x),
    flag = x,
    count = ,
    code = whole_to_integer(x),
    text = as.character(x),
    as.double(x))
}

# Integer when every value fits the 32-bit range; otherwise double, so a
# count or code beyond that range (NHDPlus HR hydrosequence) is kept rather
# than turned into NA. A text column holding a value with no number reading
# stays text, so a code column that keeps text after hy() (SPEC I-16, a label
# beside other text) is stored as the function returned it.
whole_to_integer <- function(x) {

  if (is.numeric(x) && any(abs(x) > .Machine$integer.max, na.rm = TRUE))
    return(as.double(x))

  if (is.character(x) || is.factor(x)) {
    x <- as.character(x)
    num <- suppressWarnings(as.numeric(x))
    if (any(!is.na(x) & is.na(num))) return(x)
  }

  as.integer(x)
}

# Plain column list of a table with every column coerced; geometry dropped.
layer_columns <- function(x, id_cols = character()) {

  if (inherits(x, "sf")) x <- sf::st_drop_geometry(x)

  cols <- lapply(names(x), function(n) {
    col <- x[[n]]
    if (is.list(col)) stop("column ", n, " is a list column; a layer holds atomic columns")
    coerce_column(as.vector(col), n, id_cols)
  })

  # nrow kept for a table whose one column was its geometry (get_node), which
  # list2DF() would otherwise give zero rows
  list2DF(stats::setNames(cols, names(x)), nrow = nrow(x))
}

# A named atomic vector as a two-column frame in vector order (D3-13): a
# hydroloom_names vector gives name, definition; any other gives name, value.
named_vector_frame <- function(x) {

  value_col <- if (inherits(x, "hydroloom_names")) "definition" else "value"
  value <- as.vector(unclass(x))
  if (value_col == "definition") value <- as.character(value)

  list2DF(stats::setNames(list(names(x), unname(value)), c("name", value_col)))
}

# A bare unnamed length-one logical (check_hy_graph's TRUE on a clean network)
# is written as the scalar value layer, so one `returns: frame` covers both
# outcomes (D3-53). An unnamed double vector is one value per input row
# (accumulate_downstream), written as one value column in vector order. Any
# other unnamed atomic vector is a vector of identifiers
# (get_bridge_flowlines), written as one id column in vector order.
frame_to_layer <- function(x) {

  # a geometry list of lines (fix_flowdir) is its geometry, one feature per
  # element in element order, kept under geometry: true
  # (algorithms/fix_flowdir.md Signature)
  if (inherits(x, "sfc") &&
    any(as.character(sf::st_geometry_type(x)) %in% c("LINESTRING", "MULTILINESTRING")))
    return(sf::st_sf(geom = x))

  if (inherits(x, "sfc")) return(points_to_layer(x))

  if (is.data.frame(x) && is.list(x[["path"]])) return(paths_to_layer(x))

  if (is.atomic(x) && is.null(names(x)) && is.logical(x) && length(x) == 1)
    return(scalar_to_layer(x))

  if (is.double(x) && is.null(names(x)) && is.null(dim(x)))
    return(list2DF(list(value = as.vector(x))))

  if (is.atomic(x) && is.null(names(x))) x <- list2DF(list(id = as.vector(x)))

  if (is.atomic(x) && !is.null(names(x))) x <- named_vector_frame(x)

  out <- layer_columns(x)

  if (inherits(x, "sf")) out <- sf::st_sf(out, geom = sf::st_geometry(x))

  out
}

# A frame with a list column path of identifier vectors
# (navigate_connected_paths) as one row per element: each path as the decimal
# strings of its identifiers joined by "," in path order, "" for an empty one,
# and id_1 and id_2 as text (S-7, I-1; algorithms/navigate_connected_paths.md
# Signature). A layer holds atomic columns, and a long table of one row per
# identifier would drop the rows whose path is empty.
paths_to_layer <- function(x) {

  x[["path"]] <- vapply(x[["path"]], function(p) paste(id_to_text(p), collapse = ","), "")
  for (n in intersect(c("id_1", "id_2"), names(x))) x[[n]] <- id_to_text(x[[n]])

  layer_columns(x)
}

# A geometry list of points (get_hydro_location) as an x and a y column, one
# row per element in element order, missing for an empty point (RULES B-4,
# algorithms/get_hydro_location.md Signature). The coordinates compare as
# doubles at a case's atol, which a WKB comparison cannot do.
points_to_layer <- function(x) {

  if (length(x) && !all(as.character(sf::st_geometry_type(x)) == "POINT"))
    stop("a geometry return converts to a layer only when every element is a POINT")

  xy <- matrix(NA_real_, length(x), 2)
  full <- !sf::st_is_empty(x)
  if (any(full)) xy[full, ] <- sf::st_coordinates(x[full])[, c("X", "Y"), drop = FALSE]

  list2DF(list(x = xy[, 1], y = xy[, 2]))
}

# Graph layer (S-7): id, position (0-based rank in the neighbor list as R
# returns it), neighbor, and main or edge_id when present. Terminals have no
# rows. mode = "both" is one layer with a mode column.
graph_to_layer <- function(g) {

  if (all(c("to", "from") %in% names(g)) && !is.matrix(g$to)) {
    to <- graph_to_layer(g$to)
    from <- graph_to_layer(g$from)

    return(rbind(
      cbind(list2DF(list(mode = rep("to", nrow(to)))), to),
      cbind(list2DF(list(mode = rep("from", nrow(from)))), from)))
  }

  lst <- if ("to_list" %in% names(g)) g$to_list else g$froms_list
  nb_col <- intersect(c("toindid", "fromindid"), names(lst))

  nb <- lst[[nb_col]]
  row <- rep(seq_len(nrow(lst)), lengths(nb))
  flat <- unlist(nb, use.names = FALSE)
  keep <- !is.na(flat) & flat != 0

  row <- row[keep]
  ids <- lst[["id"]]

  out <- list(
    id = id_to_text(ids[row]),
    position = sequence(rle(row)$lengths) - 1L,
    neighbor = id_to_text(ids[match(flat[keep], lst[["indid"]])]))

  if ("main" %in% names(lst))
    out$main <- as.logical(unlist(lst$main, use.names = FALSE)[keep])

  if ("edge_id" %in% names(lst))
    out$edge_id <- as.integer(unlist(lst$edge_id, use.names = FALSE)[keep])

  list2DF(out)
}

# Inverse view of a graph layer: one row per node with neighbors, a list
# column ordered by position. A list of two such tables when a mode column is
# present.
graph_from_layer <- function(layer) {

  if ("mode" %in% names(layer)) {
    return(lapply(c(to = "to", from = "from"), function(m)
      graph_from_layer(layer[layer$mode == m, setdiff(names(layer), "mode"), drop = FALSE])))
  }

  layer <- layer[order(layer$id, layer$position, method = "radix"), , drop = FALSE]
  ids <- unique(layer$id)

  out <- data.frame(id = ids)
  out$neighbor <- I(unname(split(layer$neighbor, factor(layer$id, levels = ids))))

  if ("main" %in% names(layer))
    out$main <- I(unname(split(layer$main, factor(layer$id, levels = ids))))

  out
}

# Traversal layer (S-7): start, path (0-based index of the path within that
# start's result, as navigate_network_dfs splits paths at divergences), order
# (0-based visit position across the start's paths), id. navigate_network_dfs
# returns one element per unique start; a start with nothing left to visit
# has no rows.
traversal_to_layer <- function(r, starts) {

  starts <- unique(starts)
  if (length(r) != length(starts))
    stop("traversal result has ", length(r), " elements for ", length(starts), " unique starts")

  per_start <- lapply(seq_along(r), function(k) {
    len <- lengths(r[[k]])
    n <- sum(len)

    list(
      start = id_to_text(rep(starts[k], n)),
      path = rep(seq_along(len) - 1L, len),
      order = seq_len(n) - 1L,
      id = id_to_text(unlist(r[[k]], use.names = FALSE)))
  })

  cols <- c("start", "path", "order", "id")
  list2DF(stats::setNames(lapply(cols, function(n) {
    v <- lapply(per_start, `[[`, n)
    if (length(v)) do.call(c, v) else if (n %in% c("path", "order")) integer() else character()
  }), cols))
}

# Inverse of traversal_to_layer: one element per unique start, each a list of
# paths of identifier strings. Path names are not reconstructed; R names them
# with a counter that runs across starts and is not contract.
traversal_from_layer <- function(layer, starts) {

  lapply(id_to_text(unique(starts)), function(s) {
    rows <- layer[layer$start == s, , drop = FALSE]
    rows <- rows[order(rows$order), , drop = FALSE]

    unname(split(rows$id, factor(rows$path, levels = sort(unique(rows$path)))))
  })
}

# Scalar layer (S-7): one row, one column named value, in the R type returned.
scalar_to_layer <- function(v) {

  if (!is.atomic(v) || length(v) != 1)
    stop("a scalar return must be an atomic vector of length one")

  list2DF(list(value = unname(as.vector(v))))
}

scalar_from_layer <- function(layer) layer$value[[1]]

layer_id_cols <- c("start", "neighbor")

to_layer <- function(result, returns, args = list()) {

  switch(returns,
    frame = frame_to_layer(result),
    graph = graph_to_layer(result),
    traversal = traversal_to_layer(result, args$starts),
    scalar = scalar_to_layer(result),
    stop("unknown returns kind: ", returns))
}

# Expectation files written to or with a layer deleted in this session; write
# mode VACUUMs them at the end so freed pages leave the file (D3-163).
touched_expected <- new.env()

write_layer <- function(layer, path, name) {

  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)

  exists <- file.exists(path) && name %in% sf::st_layers(path)$name

  sf::st_write(layer, path, layer = name, delete_layer = exists, quiet = TRUE)
  assign(normalizePath(path), TRUE, envir = touched_expected)

  invisible(path)
}

delete_layer <- function(path, name) {

  sf::st_delete(path, layer = name, quiet = TRUE)
  assign(normalizePath(path), TRUE, envir = touched_expected)

  invisible(path)
}

# Write mode, after every case has run: delete each expectation layer no
# manifest case stores (an error or warning case, or a case gone from the
# manifest), then VACUUM the files touched. VACUUM goes through GDAL's
# ogrinfo, which opens the file for update (GDAL >= 3.7).
tidy_expected <- function(manifest, dir = conformance_dir()) {

  stores <- Filter(function(x) is.null(x$raises), manifest$cases)
  owner_file <- vapply(stores, function(x)
    if (is.null(x$expected)) paste0(x[["function"]], ".gpkg") else x$expected, "")
  owner_id <- vapply(stores, `[[`, "", "id")

  for (path in list.files(file.path(dir, "expected"), pattern = "\\.gpkg$", full.names = TRUE)) {
    stale <- setdiff(sf::st_layers(path)$name, owner_id[owner_file == basename(path)])

    for (l in stale) {
      message("conformance ", l, ": stale layer deleted from ", basename(path))
      delete_layer(path, l)
    }
  }

  for (path in Filter(file.exists, ls(touched_expected))) {
    tryCatch(sf::gdal_utils("ogrinfo", path, options = c("-q", "-sql", "VACUUM")),
      error = function(e) message("VACUUM of ", basename(path), " failed: ", conditionMessage(e)))
    rm(list = path, envir = touched_expected)
  }

  invisible(NULL)
}

# promote_to_multi off here and in read_fixture(): a layer that mixes POLYGON
# and MULTIPOLYGON (check_valid) reads back with each feature's type, as
# Python reads it.
read_layer <- function(path, name) {

  x <- sf::st_read(path, layer = name, quiet = TRUE, stringsAsFactors = FALSE,
    int64_as_string = TRUE, optional = TRUE, promote_to_multi = FALSE)

  rownames(x) <- NULL

  x
}

has_layer <- function(path, name) {
  file.exists(path) && name %in% sf::st_layers(path)$name
}

sort_layer_rows <- function(df, cols) {

  if (nrow(df) < 2 || length(cols) == 0) return(seq_len(nrow(df)))

  do.call(order, c(unname(as.list(df[cols])), list(method = "radix")))
}

# Per-row absolute tolerance for a double column (D-13). A case atol or rtol
# overrides the vocabulary default; a column the vocabulary does not type
# defaults to exact.
column_tolerance <- function(name, expected, layer, atol = NULL, rtol = NULL) {

  if (!is.null(atol) || !is.null(rtol)) {
    a <- if (is.null(atol)) 0 else atol
    r <- if (is.null(rtol)) 0 else rtol

    return(a + r * abs(expected))
  }

  term <- vocab_term(name)
  if (is.null(term)) return(0)

  switch(term$type,
    length = if (identical(term$unit, "m")) 1 else 1e-3,
    area = 1e-6,
    measure = {
      len <- Filter(function(n) identical(vocab_term(n)$hy_name, "length_km"), names(layer))
      if (length(len)) 100 / (as.double(layer[[len[1]]]) * 1000) else 0
    },
    0)
}

column_problem <- function(name, a, e, tol = NULL) {

  if (!identical(class(a), class(e)))
    return(sprintf("column %s: type %s, expected %s", name,
      paste(class(a), collapse = "/"), paste(class(e), collapse = "/")))

  same_na <- is.na(a) == is.na(e)
  both <- !is.na(a) & !is.na(e)

  ok <- if (is.double(e) && !is.null(tol)) {
    same_na & (!both | abs(a - e) <= tol)
  } else {
    same_na & (!both | a == e)
  }

  bad <- which(!ok)
  if (length(bad) == 0) return(character())

  sprintf("column %s: %d of %d rows differ (first at row %d: %s, expected %s)",
    name, length(bad), length(e), bad[1], format(a[bad[1]]), format(e[bad[1]]))
}

# Compare an actual layer to an expected layer (S-7, D-13, D-14). Columns
# compare by name, not position; rows compare in order unless order is
# "ignore", when both are sorted on key (all columns by name when key is
# NULL), byte order. Returns a character vector of problems.
compare_layers <- function(actual, expected, compare = "exact", order = "exact",
  key = NULL, atol = NULL, rtol = NULL, id_cols = layer_id_cols, geometry_compare = NULL) {

  a_geom <- if (inherits(actual, "sf")) sf::st_geometry(actual)
  e_geom <- if (inherits(expected, "sf")) sf::st_geometry(expected)

  a <- layer_columns(actual, id_cols)
  e <- layer_columns(expected, id_cols)

  e <- e[, setdiff(names(e), "fid"), drop = FALSE]

  problems <- character()

  extra <- setdiff(names(a), names(e))
  missing <- setdiff(names(e), names(a))
  if (length(extra)) problems <- c(problems, paste("unexpected column:", extra))
  if (length(missing)) problems <- c(problems, paste("missing column:", missing))
  if (is.null(a_geom) != is.null(e_geom)) problems <- c(problems, "geometry presence differs")
  if (nrow(a) != nrow(e))
    problems <- c(problems, sprintf("%d rows, expected %d", nrow(a), nrow(e)))

  if (length(problems)) return(problems)

  ia <- ie <- seq_len(nrow(e))
  if (order == "ignore") {
    cols <- if (is.null(key)) sort(names(e), method = "radix") else unlist(key)
    ia <- sort_layer_rows(a, cols)
    ie <- sort_layer_rows(e, cols)
  }

  a <- a[ia, , drop = FALSE]
  e <- e[ie, , drop = FALSE]

  for (n in names(e)) {
    av <- a[[n]]
    ev <- e[[n]]
    tol <- NULL

    if (compare == "tolerance" && is.double(ev)) {
      # D-13: aggregate_id_measure, rounded to four decimals, compares
      # exactly; a case atol is for the other measures
      if (identical(vocab_term(n)$hy_name, "aggregate_id_measure")) {
        av <- round(av, 4)
        ev <- round(ev, 4)
      } else {
        tol <- column_tolerance(n, ev, e, atol, rtol)
      }
    }

    problems <- c(problems, column_problem(n, av, ev, tol))
  }

  if (!is.null(e_geom)) {
    if (sf::st_crs(a_geom) != sf::st_crs(e_geom)) problems <- c(problems, "geometry crs differs")

    ga <- sf::st_geometry(a_geom)[ia]
    ge <- sf::st_geometry(e_geom)[ie]

    # S-4: under compare tolerance a feature's type and coordinate count
    # compare exactly and its coordinates within atol, in the units of the CRS
    # (transformed coordinates need not agree to the last bit across PROJ
    # builds; st_compatibalize); otherwise the WKB compares exactly. Under
    # geometry_compare area a feature's type, part count, and hole count
    # compare exactly and the planar area of its symmetric difference with
    # the expected feature within atol, in the square units of the CRS
    # (dissolve_polygons, whose vertex order does not bind).
    same <- if (identical(geometry_compare, "area")) {
      tol <- if (is.null(atol)) 0 else atol
      pa <- sf::st_set_crs(ga, NA)
      pe <- sf::st_set_crs(ge, NA)
      function(i) {
        identical(class(ga[[i]]), class(ge[[i]])) &&
          identical(polygon_counts(ga[[i]]), polygon_counts(ge[[i]])) &&
          as.numeric(sf::st_area(sf::st_sym_difference(pa[i], pe[i]))) <= tol
      }
    } else if (compare == "tolerance") {
      tol <- if (is.null(atol)) 0 else atol
      function(i) {
        ca <- sf::st_coordinates(ga[[i]])
        ce <- sf::st_coordinates(ge[[i]])
        identical(class(ga[[i]]), class(ge[[i]])) && identical(dim(ca), dim(ce)) &&
          all(abs(ca - ce) <= tol)
      }
    } else {
      wa <- sf::st_as_binary(ga)
      we <- sf::st_as_binary(ge)
      function(i) identical(wa[[i]], we[[i]])
    }

    bad <- which(!vapply(seq_along(ge), same, TRUE))

    if (length(bad))
      problems <- c(problems, sprintf("geometry: %d rows differ (first at row %d)", length(bad), bad[1]))
  }

  problems
}

# Parts and holes of a polygon feature, for geometry_compare area (S-4): a
# POLYGON is one part, a MULTIPOLYGON its members, holes its rings after the
# first of each part; any other feature has none.
polygon_counts <- function(g) {

  parts <- if (inherits(g, "MULTIPOLYGON")) unclass(g) else if (inherits(g, "POLYGON")) list(g) else list()
  parts <- Filter(length, parts)

  c(length(parts), sum(vapply(parts, function(p) length(p) - 1L, 0L)))
}

# Read a fixture: one layer per file (S-5).
read_fixture <- function(path) {

  layers <- sf::st_layers(path)$name
  if (length(layers) != 1) stop("fixture ", basename(path), " must hold exactly one layer")

  sf::read_sf(path, layer = layers, promote_to_multi = FALSE)
}

# Case args (S-4): literal values, a sequence becomes an atomic vector (a
# null element becomes NA, so `[null]` is a missing value rather than an
# empty vector), a sequence of sequences becomes a list of atomic vectors
# (navigate_connected_paths' froms and tos), a map of `value` and `unit` is a
# value with units (G-3), any other map is a named list (fix_flowdir's
# fn_list), and a string naming a file under fixtures/ is read
# as a second table.
case_args <- function(args, dir = conformance_dir()) {

  if (is.null(args)) return(list())

  atomic <- function(v) {
    v[vapply(v, is.null, TRUE)] <- list(NA)
    unlist(v)
  }

  lapply(args, function(v) {
    if (is.list(v) && setequal(names(v), c("value", "unit")))
      return(units::set_units(v$value, v$unit, mode = "standard"))

    if (is.list(v) && length(v) && all(vapply(v, is.list, TRUE)))
      return(lapply(v, atomic))

    # a map of literals and fixture paths (fix_flowdir's fn_list) is a named
    # list, each fixture path read as its table
    if (is.list(v) && !is.null(names(v)))
      return(lapply(v, function(e) case_args(list(e), dir)[[1]]))

    if (is.list(v)) v <- atomic(v)

    if (is.character(v) && length(v) == 1 && grepl("\\.gpkg$", v)) {
      f <- file.path(dir, "fixtures", v)
      if (file.exists(f)) return(read_fixture(f))
    }

    v
  })
}

# The case's fixture with its prepare step applied when present (D3-11). One
# level only: prepare takes literal args and has no prepare of its own.
case_input <- function(case, dir = conformance_dir()) {

  x <- read_fixture(file.path(dir, "fixtures", case$fixture))
  if (is.null(case$prepare)) return(x)

  prep <- get(case$prepare[["function"]], envir = asNamespace("hydroloom"), mode = "function")

  suppressMessages(suppressWarnings(
    do.call(prep, c(list(x), case_args(case$prepare$args, dir)))))
}

write_expected_mode <- function() identical(Sys.getenv("HYDROLOOM_WRITE_EXPECTED"), "1")

# remedies.json keys whose R condition class is hydroloom_representation_error
# (A-10, D3-90).
representation_keys <- function() {

  remedies <- jsonlite::read_json(
    system.file("extdata", "remedies.json", package = "hydroloom"))$remedies

  names(Filter(function(r) identical(r$r_class, "hydroloom_representation_error"), remedies))
}

# Regular expressions matching a remedies.json key's R text, one per r_text
# entry: the text literal, each <placeholder> a wildcard (D3-182). NULL for a
# key remedies.json does not hold.
remedy_patterns <- function(key) {

  remedies <- jsonlite::read_json(
    system.file("extdata", "remedies.json", package = "hydroloom"))$remedies

  if (!key %in% names(remedies)) return(NULL)

  vapply(unlist(remedies[[key]]$r_text), function(t) {
    t <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", t)
    paste0("^", gsub("<[^<>]+>", "(?s:.*)", t), "$")
  }, "", USE.NAMES = FALSE)
}

# TRUE when any warning message matches any pattern of the key.
warning_matches_key <- function(messages, key) {

  patterns <- remedy_patterns(key)
  if (is.null(patterns)) return(FALSE)

  any(vapply(patterns, function(p) any(grepl(p, messages, perl = TRUE)), TRUE))
}

# Calls a case's function. Without `raises`, warnings and messages are
# suppressed; they are not part of the expectation layer. With `raises`
# ("error" or "warning", S-6) the condition is captured and asserted with a
# testthat expectation, and the case has no layer (D3-182). An error case
# whose `raises_key` (a remedies.json key, A-10) is a representation error
# must raise hydroloom_representation_error. A warning case with a
# `raises_key` must raise a warning whose message matches that key's r_text,
# placeholders as wildcards; without one, any warning passes.
# Returns list(result, raised), raised TRUE for an error or warning case.
call_case_function <- function(fun, call_args, raises = NULL, id = "", raises_key = NULL) {

  if (is.null(raises))
    return(list(result = suppressMessages(suppressWarnings(do.call(fun, call_args))),
      raised = FALSE))

  if (identical(raises, "error")) {
    err <- tryCatch({
      suppressMessages(suppressWarnings(do.call(fun, call_args)))
      NULL
    }, error = function(e) e)

    testthat::expect(!is.null(err), paste0("case ", id, " was expected to raise an error"))

    if (!is.null(err) && !is.null(raises_key) && raises_key %in% representation_keys())
      testthat::expect(inherits(err, "hydroloom_representation_error"),
        paste0("case ", id, " (", raises_key, ") was expected to raise ",
          "hydroloom_representation_error"))

    return(list(result = NULL, raised = TRUE))
  }

  warnings <- character()
  withCallingHandlers(suppressMessages(do.call(fun, call_args)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })

  if (is.null(raises_key)) {
    testthat::expect(length(warnings) > 0, paste0("case ", id, " was expected to warn"))
  } else {
    testthat::expect(length(warnings) > 0 && warning_matches_key(warnings, raises_key),
      paste0("case ", id, " was expected to warn ", raises_key, "; it warned: ",
        if (length(warnings)) paste(warnings, collapse = " | ") else "nothing"))
  }

  list(result = NULL, raised = TRUE)
}

# Runs one manifest case. In write mode the expectation layer is written
# first when it is missing or any value changed from the previous layer; a
# change is reported with message(). A case with `raises` ("error" or
# "warning") asserts the condition and has no layer (D3-182); write mode's
# tidy_expected() deletes a layer left from before.
# A case with no fixture calls the function with args only; a manifest
# function that names a non-function export is read by value and takes no
# fixture, args, or raises (D3-12). Returns the comparison problems; empty
# when the case passes.
run_conformance_case <- function(case, fn_entry, dir = conformance_dir(),
  write = write_expected_mode()) {

  fn <- case[["function"]]
  args <- case_args(case$args, dir)

  obj <- get(fn, envir = asNamespace("hydroloom"))

  if (is.function(obj)) {
    call_args <- args
    if (!is.null(case$fixture)) call_args <- c(list(case_input(case, dir)), args)

    called <- call_case_function(obj, call_args, case$raises, case$id, case$raises_key)
    if (called$raised) return(character())

    result <- called$result
  } else {
    if (length(args) || !is.null(case$fixture) || !is.null(case$raises))
      stop("case ", case$id, ": ", fn, " is a value, not a function; ",
        "it takes no fixture, args, or raises")

    result <- obj
  }

  layer <- to_layer(result, fn_entry$returns, args)

  # Attributes only unless the case checks geometry pass-through (S-5, G-14,
  # D3-79): the fixture holds the geometry.
  if (!isTRUE(case$geometry) && inherits(layer, "sf")) layer <- sf::st_drop_geometry(layer)

  # Only the listed columns when the case names them (D3-163): a real-network
  # layer keeps id, toid, and what the function writes.
  if (!is.null(case$columns)) {
    keep <- unlist(case$columns)
    absent <- setdiff(keep, names(layer))
    if (length(absent)) return(paste("listed column not in the result:", absent))

    layer <- layer[, keep, drop = FALSE]
  }

  id_problems <- if (fn != "align_names") id_type_problems(result) else character()

  id_problems <- c(id_problems, geometry_name_problems(result, case$geometry_name))

  expected <- if (is.null(case$expected)) paste0(fn, ".gpkg") else case$expected
  path <- file.path(dir, "expected", expected)

  cmp <- function(old) compare_layers(layer, old, compare = case$compare,
    order = case$order, key = fn_entry$key, atol = case$atol, rtol = case$rtol,
    geometry_compare = case$geometry_compare)

  # A layer is written only when it is missing or its values differ, so an
  # expectation file whose layers all match is left untouched (D2-20).
  if (write) {
    if (has_layer(path, case$id)) {
      diff <- cmp(read_layer(path, case$id))
      if (length(diff)) {
        message("conformance ", case$id, " changed:\n  ", paste(diff, collapse = "\n  "))
        write_layer(layer, path, case$id)
      }
    } else {
      message("conformance ", case$id, ": new expectation layer in ", expected)
      write_layer(layer, path, case$id)
    }
  }

  if (!has_layer(path, case$id))
    return(paste0("no expectation layer ", case$id, " in expected/", expected,
      "; run with HYDROLOOM_WRITE_EXPECTED=1"))

  c(id_problems, cmp(read_layer(path, case$id)))
}

# The name of the result's active geometry column (G-14), where the case gives
# geometry_name (S-4). Checked on the result, since the layer stores the
# geometry under geom whatever the result calls it.
geometry_name_problems <- function(result, expected) {

  if (is.null(expected)) return(character())

  actual <- if (inherits(result, "sf")) attr(result, "sf_column")

  if (is.null(actual) || !identical(actual, expected) || !actual %in% names(result) ||
    !inherits(result[[actual]], "sfc")) {
    return(sprintf("geometry column named %s, expected %s",
      if (is.null(actual)) "(none)" else paste(actual, collapse = ", "), expected))
  }

  character()
}

# In-memory identifier type (I-1, I-2; D2-10): every identifier column of a
# returned table is integer or character in R. align_names() renames without
# the hy() ingest, so its cases are not checked.
id_type_problems <- function(result) {

  if (!is.data.frame(result)) return(character())

  bad <- Filter(function(n) {
    identical(vocab_term(n)$type, "id") &&
      !(is.integer(result[[n]]) || is.character(result[[n]]))
  }, names(result))

  if (length(bad) == 0) return(character())

  sprintf("identifier column %s: type %s, expected integer or character", bad,
    vapply(bad, function(n) paste(class(result[[n]]), collapse = "/"), ""))
}

# Manifest cases R generates; empty when the suite or a reader is absent.
r_conformance_cases <- function() {

  dir <- conformance_dir()
  if (!dir.exists(dir) || !requireNamespace("yaml", quietly = TRUE)) return(list())

  manifest <- read_manifest(dir)

  cases <- Filter(function(x) "r" %in% unlist(x$generator), manifest$cases)

  lapply(cases, function(x) list(case = x, fn_entry = manifest$functions[[x[["function"]]]]))
}
