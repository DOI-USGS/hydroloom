#' @title Clean a Polygon Coverage
#' @description Turns a set of polygons that overlap and/or leave small gaps into
#'   a feature coverage such that a point that lands within the overall coverage 
#'   falls into one and only one feature. 
#' 
#' @details The boundaries of all features are noded together: each boundary
#'   is cut at every point where it crosses or touches another, so that
#'   afterwards boundaries meet only at their end points, and a stretch two
#'   features share is one line. With \code{precision} above 0, every vertex
#'   and crossing point is rounded to a grid of that spacing while this is
#'   done, so two boundaries closer together than the grid spacing become one
#'   line. The noded boundaries cut the plane into faces,
#'   each one under a fixed set of features.
#'
#'   A face under more than one feature is given to one of them; a face under none,
#'   up to \code{max_gap}, is given to a feature beside it; and each feature is
#'   rebuilt as the union of its faces, so neighbours hold the same coordinates
#'   along a shared edge. Features left as remnants and small stray parts of
#'   multipart features are then merged into a neighbour. Every choice of owner
#'   follows a rule passed as an argument and is recorded in a log.
#' 
#' @param x sf data.frame of POLYGON or MULTIPOLYGON features in a projected
#'   CRS, passed through \code{hy()} so its identifier column is read as
#'   \code{id}. Identifiers must be unique.
#' @param max_gap numeric. Interior gaps of the dissolved coverage up to this
#'   area (square meters) are filled; larger ones are kept and returned by
#'   \code{coverage_gaps()}. With \code{0}, every gap is kept. Default 1e6.
#' @param priority character or NULL. Name of an integer column ranking
#'   features. Where features overlap, the highest rank takes the overlap
#'   before \code{overlap_rule} is consulted. The function uses a rank only
#'   for its order. Default NULL (all equal).
#' @param protect integer rank or NULL. Features with \code{priority} at or
#'   above this are never dropped: they are not merged away as remnants, and one left
#'   with no area is restored by being assigned every piece it covers.
#' @param fixed integer rank, one TRUE or FALSE for each feature, or NULL.
#'   Features with \code{priority} at or above this rank, or, given one TRUE
#'   or FALSE for each feature in row order, the features that are TRUE, keep
#'   their shape. Neighbours are cut around them, and gaps, remnants and
#'   stray parts beside them go to other features. Two fixed
#'   features that overlap by \code{min_area} or more stop the function.
#' @param overlap_rule character. Ordered criteria for which feature takes an
#'   overlap among features of equal priority. Each criterion keeps the
#'   candidates that score best, within a tolerance, and passes ties to the
#'   next. The criteria are \code{"smallest_area"} and \code{"largest_area"}
#'   (input area of the feature, tolerance 1 square meter),
#'   \code{"longest_boundary"} (length of the feature's boundary that runs
#'   along the piece, tolerance 1e-3 meters) and \code{"lowest_id"} (the id
#'   that is first as decimal text in byte order). A tie left after the last
#'   criterion goes to the lowest id.
#' @param gap_rule character. The same criteria, for which bordering feature
#'   takes a filled gap. Defaults to \code{overlap_rule}.
#' @param merge_rule character. The same criteria, for which neighbour takes a
#'   remnant or a stray part. Default \code{"longest_boundary"}.
#' @param erode_frac numeric. A feature left with less than this share of its
#'   input area after overlaps are resolved is a remnant and is merged into a
#'   neighbour. \code{0} skips the step. From 0 to 1. Default 0.5.
#' @param part_max numeric. Parts of a multipart feature other than its main
#'   part, up to this area (square meters), are merged into a touching
#'   neighbour. A part with no neighbour is kept. \code{0} skips the step.
#'   Default 2e5.
#' @param main_part sfc or NULL. One geometry for each feature in row order
#'   (empty where there is none), such as the feature's flowline. The main part of a
#'   feature is the largest part that intersects it, or the largest part when
#'   the geometry intersects none of them or \code{main_part} is NULL. Default
#'   NULL.
#' @param overrides data.frame or NULL with columns \code{id}, \code{other}
#'   and \code{owner}. A row that identifies two features gives every overlap between
#'   them to \code{owner}, ahead of priority and \code{overlap_rule}. A row
#'   with \code{other} and \code{owner} missing deletes feature \code{id}. A
#'   row that identifies a feature not in the input or a pair that does not
#'   overlap stops the function. Default NULL.
#' @param precision numeric. Grid (meters) the boundaries are noded on.
#'   Input coordinates are rounded to it and every vertex of the result is on
#'   it, so every face is at least as wide as the grid spacing; a spike or
#'   crack thinner than the spacing of floating point numbers cannot be
#'   assigned to a feature consistently. In R, a \code{precision} above 0 needs the geos package, and
#'   \code{0} nodes in floating point with sf and can leave such faces as
#'   holes. Default 1e-6.
#' @param min_area numeric. A face smaller than this area (square meters) is
#'   given an owner like any other but is left out of the log, which keeps
#'   floating point differences along shared edges out of it. Two fixed features may share
#'   less than this. Default 1.
#' @returns The polygons with cleaned geometry and without the features that were
#'   dropped. A feature gains a vertex wherever a neighbour's boundary meets
#'   its edge. One that gains none and neither takes nor loses area keeps its
#'   input geometry (rounded to \code{precision}), unless that geometry was
#'   invalid, in which case it is repaired. Each geometry is a POLYGON, or a
#'   MULTIPOLYGON where it has more than one part. Attribute columns are not
#'   recalculated. The log and the kept gaps are stored with the result; read them
#'   with \code{coverage_log()} and \code{coverage_gaps()} before changing
#'   or writing the result, which can drop them. In R, they are attributes of
#'   the result, and a subset by row keeps them.
#' @export
#' @examplesIf requireNamespace("geos", quietly = TRUE)
#' sq <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(
#'   c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
#' x <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(
#'   sq(0, 0, 1000, 1000), sq(900, 0, 2500, 1000), crs = 5070))
#'
#' out <- clean_coverage(x)
#'
#' coverage_log(out)
#'
clean_coverage <- function(x, max_gap = 1e6, priority = NULL, protect = NULL,
                           fixed = NULL,
                           overlap_rule = c("smallest_area", "longest_boundary"),
                           gap_rule = overlap_rule,
                           merge_rule = "longest_boundary",
                           erode_frac = 0.5, part_max = 2e5, main_part = NULL,
                           overrides = NULL, precision = 1e-6,
                           min_area = 1) {

  if (!inherits(x, "sf"))
    # remedies.json key coverage_geometry_required
    hy_representation_error("clean_coverage() cleans the overlaps and gaps ",
      "between the polygons of an sf table, and x has no geometry. Pass the ",
      "polygons with their geometry, as sf::read_sf() reads them, then call ",
      "again.", call. = FALSE)

  # id_missing is raised by hy(); no_id_column only warns there
  h <- hy(x)
  stop_no_id_column(h)
  ids <- h$id

  n <- nrow(x)
  txt <- as.character(ids)

  if (anyDuplicated(ids))
    # remedies.json key coverage_id_repeated
    stop("These ids are given to more than one feature: ",
      paste(unique(ids[duplicated(ids)]), collapse = ", "),
      ". clean_coverage() identifies each feature by its id in the log and in its ",
      "messages, and an id on two features leaves unclear which one a row of ",
      "the log means. Give each listed feature its own id, or merge the ",
      "features that share one, then call again.", call. = FALSE)

  if (isTRUE(sf::st_is_longlat(x)))
    # remedies.json key coverage_crs_geographic
    stop("x is in ", sf::st_crs(x)$input, ", a geographic coordinate ",
      "reference system in degrees, and clean_coverage() measures areas in ",
      "square meters and lengths in meters. Project the polygons first, as ",
      "sf::st_transform(x, 5070) does for the conterminous United States, ",
      "then call again.", call. = FALSE)

  if (crs_undefined(x))
    # remedies.json key coverage_crs_missing
    stop("x has no coordinate reference system with a unit of length, so ",
      "clean_coverage() cannot read max_gap, part_max, min_area and precision ",
      "in meters. Set the coordinate reference system the coordinates are ",
      "in, with sf::st_set_crs() and the EPSG code of those coordinates, ",
      "then call again.", call. = FALSE)

  # meters in one unit of the CRS (SPEC G-2, G-4)
  f <- as.numeric(set_units(sf::st_crs(x, parameters = TRUE)$ud_unit, "m"))
  f2 <- f^2

  cc_check_number(max_gap, "max_gap")
  cc_check_number(part_max, "part_max")
  cc_check_number(min_area, "min_area")
  cc_check_number(erode_frac, "erode_frac")
  cc_check_number(precision, "precision")

  rules <- c("smallest_area", "longest_boundary", "largest_area", "lowest_id")

  for (a in c("overlap_rule", "gap_rule", "merge_rule")) {
    r <- get(a)

    if (!is.character(r) || !length(r) || anyNA(r) || !all(r %in% rules))
      # remedies.json key coverage_rule_invalid
      stop(a, " must give one or more of smallest_area, largest_area, ",
        "longest_boundary and lowest_id, in the order to try them, and it ",
        "holds ", if (length(r)) paste(r, collapse = ", ") else "nothing",
        ". Pass ", a, " one or more of those four names, then call again.",
        call. = FALSE)
  }

  by_row <- is.logical(fixed)

  if (by_row && (length(fixed) != n || anyNA(fixed)))
    # remedies.json key coverage_fixed_rows
    stop("fixed was given as one TRUE or FALSE for each feature, and it has ",
      length(fixed), " values for ", n, " features, or a value is missing. ",
      "Pass fixed with one TRUE or FALSE for each row of the polygons, in ",
      "row order, then call again.", call. = FALSE)

  settings <- list(max_gap = max_gap, priority = priority, protect = protect,
    fixed = if (by_row) sum(fixed) else fixed, overlap_rule = overlap_rule,
    gap_rule = gap_rule, merge_rule = merge_rule, erode_frac = erode_frac,
    part_max = part_max, main_part = !is.null(main_part),
    overrides = overrides, precision = precision, min_area = min_area)

  g0 <- sf::st_geometry(x)
  crs <- sf::st_crs(g0)

  bad <- sf::st_is_empty(g0) |
    !as.character(sf::st_geometry_type(g0)) %in% c("POLYGON", "MULTIPOLYGON")

  if (any(bad))
    # remedies.json key coverage_geometry_invalid
    stop("clean_coverage() cleans polygons, and these features by id have ",
      "empty geometry or a geometry that is not a POLYGON or MULTIPOLYGON: ",
      paste(ids[bad], collapse = ", "), ". Remove those features, or give ",
      "them polygon geometry, as check_valid() does for the polygon parts of ",
      "a collection, then call again.", call. = FALSE)

  pri <- rep(0L, n)

  if (!is.null(priority)) {
    if (!priority %in% names(x)) stop("priority column not found: ", priority)

    pri <- suppressWarnings(as.integer(x[[priority]]))

    if (anyNA(pri))
      # remedies.json key coverage_priority_missing
      stop("The priority column ", priority, " has no value for these ",
        "features by id: ", paste(ids[is.na(pri)], collapse = ", "),
        ". A feature with no rank cannot be placed above or below another. ",
        "Give each of them a rank, then call again.", call. = FALSE)

  } else if (!is.null(protect) || (!is.null(fixed) && !by_row)) {
    # remedies.json key coverage_priority_required
    stop("protect, and fixed given as a rank, are read against the rank of ",
      "each feature, and priority, the column of ranks, was not given. Pass priority ",
      "as the name of an integer column, or give fixed as one TRUE or FALSE ",
      "for each feature, then call again.", call. = FALSE)
  }

  is_fixed <- if (is.null(fixed)) rep(FALSE, n) else if (by_row) fixed else
    pri >= fixed

  is_prot <- is_fixed |
    (if (is.null(protect)) rep(FALSE, n) else pri >= protect)

  if (!is.null(main_part) && (!inherits(main_part, "sfc") ||
    length(main_part) != n))
    # remedies.json key coverage_main_part_invalid
    stop("main_part must be one geometry for each feature, in the order of ",
      "the rows, empty where a feature has none, and it holds ",
      if (inherits(main_part, "sfc")) length(main_part) else
        class(main_part)[1], " for ", n, " features. Pass main_part with one ",
      "geometry for each row of the polygons, as sf::st_sfc() builds a ",
      "column of geometries, then call again.", call. = FALSE)

  if (!is.null(overrides) && nrow(overrides) &&
    !all(c("id", "other", "owner") %in% names(overrides)))
    # remedies.json key coverage_overrides_columns
    stop("overrides must be a table with the columns id, other and owner, ",
      "and it is missing ",
      paste(setdiff(c("id", "other", "owner"), names(overrides)),
        collapse = ", "),
      ". Pass overrides with those three columns, then call again.",
      call. = FALSE)

  if (precision > 0 && !requireNamespace("geos", quietly = TRUE))
    # remedies.json key coverage_geos_required
    stop("precision above 0 rounds the polygons to a grid and nodes them ",
      "there with the geos package, which is not installed. Install the geos ",
      "package, or pass precision = 0 to node in floating point, then call ",
      "again.", call. = FALSE)

  # the grid and the tolerance of the buffer, in the units of the CRS
  grid <- precision / f
  tol <- if (precision > 0) grid else 1e-6 / f

  gaps <- cc_no_gaps(crs)

  empty_log <- data.frame(action = character(0), from = ids[0], to = ids[0],
    area = numeric(0), share = numeric(0), rule = character(0))

  if (n == 0) {
    attr(empty_log, "settings") <- settings
    out <- x
    attr(out, "coverage_log") <- empty_log
    attr(out, "coverage_gaps") <- gaps

    return(out)
  }

  if (precision > 0)
    g0 <- sf::st_as_sfc(sf::st_as_binary(g0, precision = 1 / grid), crs = crs)

  valid <- sf::st_is_valid(g0)
  valid <- !is.na(valid) & valid

  g <- cc_poly_only(g0)

  if (any(bad <- sf::st_is_empty(g)))
    # remedies.json key coverage_geometry_collapsed
    stop("These features by id have no area left once their coordinates are ",
      "rounded to precision and the geometry is repaired: ",
      paste(ids[bad], collapse = ", "), ". A polygon thinner than precision ",
      "becomes a line or a point on that grid. Remove those features, or pass a smaller ",
      "precision, then call again.", call. = FALSE)

  # areas are in square meters, lengths in meters
  oa <- cc_area(g) * f2
  alive <- rep(TRUE, n)
  touched <- rep(FALSE, n)

  log <- list()
  add_log <- function(action, from, to, area, rule) {
    if (!length(area)) return(invisible())

    log[[length(log) + 1L]] <<- data.frame(action = action, from = from,
      to = to, area = area, rule = rule, stringsAsFactors = FALSE)
  }

  if (any(!valid))
    add_log("repaired", which(!valid), NA_integer_, oa[!valid], "invalid")

  # length in meters of each candidate's boundary that runs along a piece
  shared <- function(piece, cand) {
    pb <- sf::st_buffer(piece, tol, nQuadSegs = 30)

    vapply(cand, function(k) {
      f * sum(as.numeric(sf::st_length(suppressWarnings(
        sf::st_intersection(sf::st_boundary(g[k]), pb)))))
    }, numeric(1))
  }

  # one owner from candidate row numbers, and the criterion that decided
  # (algorithms/clean_coverage.md, Algorithm, step 2)
  pick <- function(cand, piece, rule, by_priority) {
    why <- "only_candidate"

    if (by_priority && length(cand) > 1) {
      top <- cand[pri[cand] == max(pri[cand])]
      if (length(top) < length(cand)) why <- "priority"
      cand <- top
    }

    for (r in rule) {
      if (length(cand) == 1) break

      top <- if (r == "lowest_id") {
        cand[order(txt[cand], method = "radix")][1]
      } else if (r == "longest_boundary") {
        s <- shared(piece, cand)
        cand[s >= max(s) - 1e-3]
      } else {
        s <- if (r == "smallest_area") -oa[cand] else oa[cand]
        cand[s >= max(s) - 1]
      }

      if (length(top) < length(cand)) why <- r
      cand <- top
    }

    if (length(cand) > 1) {
      cand <- cand[order(txt[cand], method = "radix")][1]
      why <- "lowest_id"
    }

    list(owner = cand, rule = why)
  }

  # overrides ---------------------------------------------------------------

  ov <- NULL

  if (!is.null(overrides) && nrow(overrides)) {
    i <- match(as.character(overrides$id), txt)
    j <- match(as.character(overrides$other), txt)
    o <- match(as.character(overrides$owner), txt)
    del <- is.na(overrides$other) & is.na(overrides$owner)

    bad <- is.na(i) | (!del & (is.na(j) | is.na(o) | !(o %in% c(i, j) &
      (o == i | o == j))))

    # one pair given to two owners: every row of the pair
    k <- which(!del & !bad)
    key <- paste(pmin(i[k], j[k]), pmax(i[k], j[k]))
    n_owner <- tapply(o[k], key, function(v) length(unique(v)))
    bad[k[n_owner[key] > 1]] <- TRUE

    if (any(bad))
      # remedies.json key coverage_overrides_invalid
      stop("These rows of overrides identify a feature that is not in the ",
        "polygons, an owner that is neither feature of the pair, or one pair ",
        "with two different owners: ", paste(which(bad), collapse = ", "),
        ". Rows count from 1. Correct those rows, or remove them, then call ",
        "again.", call. = FALSE)

    if (any(del)) {
      gone <- unique(i[del])
      alive[gone] <- FALSE
      add_log("deleted", gone, NA_integer_, oa[gone], "override")
    }

    if (any(!del))
      ov <- data.frame(row = which(!del), a = pmin(i, j)[!del],
        b = pmax(i, j)[!del], owner = o[!del])
  }

  # faces of the noded boundaries, and the features over each ---------------

  act <- which(alive)
  fc <- cc_faces(g[act], grid)
  fa <- cc_area(fc) * f2
  cover <- lapply(sf::st_intersects(sf::st_point_on_surface(fc), g[act]),
    function(i) act[i])
  nc <- lengths(cover)

  owner <- rep(NA_integer_, length(fc))
  why <- rep(NA_character_, length(fc))
  owner[nc == 1] <- unlist(cover[nc == 1])

  # one owner for each face under more than one feature ---------------------

  con <- which(nc > 1)

  ff <- con[fa[con] >= min_area &
    vapply(cover[con], function(o) sum(is_fixed[o]) > 1, logical(1))]

  if (length(ff)) {
    # each pair once, the earlier in row order first, the pairs in row order
    fp <- unique(do.call(rbind, lapply(cover[ff], function(o)
      t(utils::combn(sort(o[is_fixed[o]]), 2)))))
    fp <- fp[order(fp[, 1], fp[, 2]), , drop = FALSE]

    # remedies.json key coverage_fixed_overlap
    stop("These pairs of fixed features overlap by min_area or more: ",
      paste(ids[fp[, 1]], ids[fp[, 2]], sep = "-", collapse = ", "),
      ". A fixed feature keeps its shape, so neither can give up the ",
      "overlap. Change the shape of one of each pair in the source, or remove ",
      "fixed from one of them, then call again.", call. = FALSE)
  }

  if (!is.null(ov)) {
    pairs <- unique(unlist(lapply(cover[con], function(o)
      utils::combn(sort(o), 2, paste, collapse = " "))))
    miss <- !paste(ov$a, ov$b) %in% pairs

    if (any(miss))
      # remedies.json key coverage_overrides_no_overlap
      stop("These rows of overrides identify two features that do not overlap: ",
        paste(ov$row[miss], collapse = ", "), ". Rows count from 1. An ",
        "override applies only where its two features overlap. ",
        "Remove those rows, or correct the ids, then call ",
        "again.", call. = FALSE)

    ov$loser <- ifelse(ov$owner == ov$a, ov$b, ov$a)
  }

  for (i in con) {
    cand <- cover[[i]]
    fx <- cand[is_fixed[cand]]

    if (length(fx) == 1) {
      owner[i] <- fx
      why[i] <- "fixed"
      next
    }

    # fixed features that share less than min_area
    if (length(fx)) cand <- fx

    if (!is.null(ov)) {
      lose <- ov$loser[ov$a %in% cand & ov$b %in% cand]
      left <- setdiff(cand, lose)

      # rows that would remove every candidate do not apply to this face
      if (length(left) && length(left) < length(cand)) {
        cand <- left
        why[i] <- "override"
      }
    }

    pk <- pick(cand, fc[i], overlap_rule, by_priority = TRUE)
    owner[i] <- pk$owner
    if (pk$rule != "only_candidate") why[i] <- pk$rule
  }

  # a protected feature left with nothing takes back every face it covers
  restored <- integer(0)

  for (pass in 1:4) {
    lost <- act[is_prot[act] & tabulate(owner, n)[act] == 0]
    if (!length(lost)) break

    for (p in lost) {
      hit <- con[vapply(cover[con], function(o) p %in% o, logical(1))]
      hit <- hit[!is_fixed[owner[hit]]]
      owner[hit] <- p
      why[hit] <- "restore"
    }

    restored <- union(restored, lost)
  }

  lost <- act[is_prot[act] & tabulate(owner, n)[act] == 0]

  if (length(lost))
    # remedies.json key coverage_protected_empty
    stop("These protected features by id are left with no area, since every ",
      "piece they cover belongs to another protected feature: ",
      paste(ids[lost], collapse = ", "), ". A protected feature is never ",
      "dropped. Change protect so that fewer features are protected, or ",
      "remove the duplicate features, then call again.", call. = FALSE)

  if (length(restored))
    add_log("restored", NA_integer_, restored,
      vapply(restored, function(p) sum(fa[which(owner == p)]), numeric(1)),
      "protect")

  lg <- con[fa[con] >= min_area]

  if (length(lg)) {
    from <- lapply(lg, function(i) setdiff(cover[[i]], owner[i]))
    k <- rep(lg, lengths(from))
    add_log("overlap", unlist(from), owner[k], fa[k], why[k])
  }

  gone <- act[tabulate(owner, n)[act] == 0]

  if (length(gone)) {
    alive[gone] <- FALSE
    add_log("dropped", gone, NA_integer_, oa[gone], "covered")
  }

  # gap faces: no feature over them -----------------------------------------

  gp <- which(nc == 0)

  if (length(gp)) {
    fill <- if (max_gap > 0) gp[fa[gp] <= max_gap] else integer(0)

    if (length(fill)) {
      held <- owner

      # the faces a gap shares an edge with
      nb <- sf::st_relate(fc[fill], fc, pattern = "F***1****")

      for (k in seq_along(fill)) {
        cand <- unique(held[nb[[k]]])
        cand <- cand[!is.na(cand)]
        cand <- cand[!is_fixed[cand]]
        if (!length(cand)) next

        pk <- pick(cand, fc[fill[k]], gap_rule, by_priority = FALSE)
        owner[fill[k]] <- pk$owner
        why[fill[k]] <- pk$rule
      }

      lg <- fill[!is.na(owner[fill]) & fa[fill] >= min_area]
      add_log("gap", NA_integer_, owner[lg], fa[lg], why[lg])
    }

    kept <- gp[is.na(owner[gp])]

    if (length(kept))
      gaps <- sf::st_sf(area = fa[kept],
        geometry = sf::st_cast(fc[kept], "MULTIPOLYGON"))
  }

  # each feature is the union of its faces ----------------------------------

  mine <- split(seq_along(fc), factor(owner, levels = seq_len(n)))
  nf <- tabulate(unlist(cover), n)
  act <- which(alive)

  # a feature whose one face is its own alone, with the vertices it came with,
  # keeps its geometry. The faces share their vertices, so they are joined as
  # they are: a union on the grid again can close a face one grid cell wide
  # and leave it as a gap
  same <- vapply(act, function(f) {
    i <- mine[[f]]

    if (nf[f] != 1 || length(i) != 1 || nc[i] != 1) return(FALSE)

    a <- cc_pts(fc[[i]])
    b <- cc_pts(g[[f]])

    length(a) == length(b) && setequal(a, b)
  }, logical(1))

  ch <- act[!same]

  if (length(ch)) {
    g[ch] <- cc_poly_only(sf::st_sfc(lapply(ch, function(f) {
      i <- mine[[f]]
      if (length(i) == 1) fc[[i]] else cc_union(fc[i])[[1]]
    }), crs = crs))

    touched[ch] <- TRUE
  }

  # remnants ----------------------------------------------------------------

  if (erode_frac > 0) {

    chk <- which(alive & touched & !is_prot)
    left <- cc_area(g[chk]) * f2 / oa[chk]
    rem <- chk[left < erode_frac]
    left <- left[left < erode_frac]

    if (length(rem)) {
      cand_idx <- which(alive & !is_fixed & !seq_len(n) %in% rem)
      nb <- sf::st_intersects(sf::st_buffer(g[rem], tol, nQuadSegs = 30),
        g[cand_idx])
      tgt <- rep(NA_integer_, length(rem))
      rrule <- rep("no_neighbour", length(rem))

      for (k in seq_along(rem)) {
        cand <- cand_idx[nb[[k]]]
        if (!length(cand)) next

        pk <- pick(cand, g[rem[k]], merge_rule, by_priority = FALSE)
        tgt[k] <- pk$owner
        rrule[k] <- pk$rule
      }

      got <- !is.na(tgt)

      add_log(ifelse(got, "remnant", "remnant_kept"), rem, tgt,
        cc_area(g[rem]) * f2, rrule)

      own <- unique(tgt[got])
      g <- cc_assign(g, own, function(o)
        cc_join(g[o], g[rem[got & tgt == o]], tol))
      touched[own] <- TRUE

      alive[rem[got]] <- FALSE
    }
  }

  # stray parts -------------------------------------------------------------

  if (part_max > 0) {

    np <- lengths(g)
    mp <- which(alive & !is_fixed & np > 1)

    if (length(mp)) {
      ps <- sf::st_sfc(unlist(lapply(g[mp], function(m)
        lapply(m, sf::st_polygon)), recursive = FALSE), crs = crs)
      src <- rep(mp, np[mp])
      area <- cc_area(ps) * f2

      elig <- rep(TRUE, length(ps))

      if (!is.null(main_part)) {
        for (k in split(seq_along(ps), src)) {
          m <- main_part[src[k[1]]]
          if (sf::st_is_empty(m)) next

          hit <- lengths(sf::st_intersects(ps[k], m)) > 0
          if (any(hit)) elig[k] <- hit
        }
      }

      # the main part: the largest eligible part, and among those within 1 m2
      # of it the one with the smallest minimum x, then minimum y, then the
      # first stored
      xmin <- vapply(ps, function(p) min(p[[1]][, 1]), numeric(1))
      ymin <- vapply(ps, function(p) min(p[[1]][, 2]), numeric(1))
      is_main <- rep(FALSE, length(ps))

      for (k in split(seq_along(ps), src)) {
        k <- k[elig[k]]
        k <- k[area[k] >= max(area[k]) - 1]
        is_main[k[order(xmin[k], ymin[k])][1]] <- TRUE
      }

      small <- which(!is_main & area <= part_max)

      if (length(small)) {
        # neighbours are matched against each feature without its small parts
        g <- cc_assign(g, unique(src[small]), function(f)
          sf::st_combine(ps[src == f & !seq_along(ps) %in% small]))

        cand_idx <- which(alive & !is_fixed)
        nb <- sf::st_intersects(sf::st_buffer(ps[small], tol, nQuadSegs = 30),
          g[cand_idx])
        tgt <- rep(NA_integer_, length(small))
        prule <- rep(NA_character_, length(small))

        for (k in seq_along(small)) {
          cand <- setdiff(cand_idx[nb[[k]]], src[small[k]])
          if (!length(cand)) next

          pk <- pick(cand, ps[small[k]], merge_rule, by_priority = FALSE)
          tgt[k] <- pk$owner
          prule[k] <- pk$rule
        }

        got <- !is.na(tgt)

        # a small part with no neighbour goes back to its feature
        g <- cc_assign(g, unique(src[small[!got]]), function(f)
          sf::st_combine(ps[src == f & !seq_along(ps) %in% small[got]]))

        g <- cc_assign(g, unique(tgt[got]), function(o)
          cc_join(g[o], ps[small[got & tgt == o]], tol))

        if (any(got)) {
          add_log("part", src[small[got]], tgt[got], area[small[got]],
            prule[got])
          touched[c(src[small[got]], tgt[got])] <- TRUE
        }
      }
    }
  }

  # assemble, and confirm every id is kept or logged ------------------------

  log <- cc_log_table(log, ids, oa)
  attr(log, "settings") <- settings

  ch <- which((touched | !valid) & alive)

  geoms <- unclass(sf::st_cast(g0, "MULTIPOLYGON"))
  geoms[ch] <- unclass(g)[ch]

  # a POLYGON, or a MULTIPOLYGON where there is more than one part
  geoms <- lapply(geoms, function(m)
    if (length(m) == 1) sf::st_polygon(unclass(m)[[1]]) else m)

  out_geom <- sf::st_sfc(geoms, crs = crs)

  keep_att <- attributes(x)[intersect(names(attributes(x)),
    c("orig_names", "dendritic"))]
  cls <- class(x)

  out <- x
  sf::st_geometry(out) <- out_geom
  out <- out[alive, ]

  class(out) <- cls
  for (a in names(keep_att)) attr(out, a) <- keep_att[[a]]

  lost <- setdiff(ids, c(ids[alive],
    log$from[log$action %in% c("deleted", "dropped", "remnant")]))

  if (length(lost))
    stop("features lost without a log entry, id: ", paste(lost, collapse = ", "))

  attr(out, "coverage_log") <- log
  attr(out, "coverage_gaps") <- gaps

  out
}

#' @title Coverage Cleaning Log and Kept Gaps
#' @description \code{coverage_log()} returns the record of what
#'   \code{clean_coverage()} changed and \code{coverage_gaps()} the gaps it
#'   left unfilled.
#' @param x the result of \code{clean_coverage()}, before it is rebuilt or
#'   written to a file.
#' @returns \code{coverage_log()}: data.frame with one row for each choice
#'   \code{clean_coverage()} made, in a fixed order. \code{action} is one of:
#'   \itemize{
#'     \item \code{"repaired"}: \code{from} was not valid once rounded, and
#'       was repaired.
#'     \item \code{"deleted"}: \code{from} was deleted by an override.
#'     \item \code{"restored"}: protected feature \code{to} was assigned its
#'       area again.
#'     \item \code{"overlap"}: \code{from} lost a piece to \code{to}.
#'     \item \code{"dropped"}: \code{from} lost all its area to overlaps.
#'     \item \code{"gap"}: \code{to} took a gap.
#'     \item \code{"remnant"}: \code{from} was merged into \code{to} and
#'       dropped.
#'     \item \code{"remnant_kept"}: a remnant with no neighbour.
#'     \item \code{"part"}: a stray part of \code{from} went to \code{to}.
#'   }
#'   \code{area} is the area moved or removed, in square meters. \code{share}
#'   is that area over the input area of the smallest feature involved, where
#'   the action has a share. \code{rule} is the criterion that decided. In R,
#'   the argument values of the run are in \code{attr(, "settings")}.
#'
#'   \code{coverage_gaps()}: sf data.frame of the gaps kept, one row for each,
#'   with \code{area} in square meters and a MULTIPOLYGON geometry.
#'
#'   Each stops where the table holds no log or gaps: one that did not come
#'   from \code{clean_coverage()}, or one that lost them by being rebuilt or
#'   written to a file. In R, a column subset rebuilds the table and drops
#'   them.
#' @export
#' @examplesIf requireNamespace("geos", quietly = TRUE)
#' sq <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(
#'   c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
#' x <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(
#'   sq(0, 0, 1000, 1000), sq(900, 0, 2500, 1000), crs = 5070))
#'
#' out <- clean_coverage(x)
#'
#' coverage_log(out)
#'
#' coverage_gaps(out)
#'
coverage_log <- function(x) {
  cc_attr(x, "coverage_log")
}

#' @rdname coverage_log
#' @export
coverage_gaps <- function(x) {
  cc_attr(x, "coverage_gaps")
}

#' @noRd
cc_attr <- function(x, which) {
  out <- attr(x, which, exact = TRUE)

  if (is.null(out))
    # remedies.json key coverage_result_required
    stop("This table has no ", which, " to read: it is not the result of ",
      "clean_coverage(), or an attribute was dropped when the result was ",
      "subset, copied by a function that does not keep attributes, or ",
      "written to a file. Read ", which, " from the table clean_coverage() ",
      "returned, before it is changed, then call again.", call. = FALSE)

  out
}

#' A count argument of clean_coverage(): missing, not one number, or out of
#' range stops, in that order (remedies.json keys coverage_number_missing,
#' coverage_number_invalid, coverage_number_range)
#' @noRd
cc_check_number <- function(x, argument) {

  if (is.null(x) || anyNA(x))
    # remedies.json key coverage_number_missing
    stop(argument, " is missing (NULL, NA, or NaN), and clean_coverage() ",
      "reads max_gap, part_max and min_area as areas in square meters, ",
      "erode_frac as a share of an input area, and precision as a distance ",
      "in meters. Pass a number, as max_gap = 0 keeps every gap and part_max = ",
      "0 keeps every stray part, then call again.", call. = FALSE)

  if (!is.numeric(x) || length(x) != 1)
    # remedies.json key coverage_number_invalid
    stop(argument, " is not one number, and clean_coverage() reads max_gap, ",
      "part_max and min_area as areas in square meters, erode_frac as a ",
      "share of an input area, and precision as a distance in meters. A ",
      "character string, a logical, or more than one value is not read as a ",
      "number. Pass one number, then call again.", call. = FALSE)

  if (x < 0 || (argument == "erode_frac" && x > 1))
    # remedies.json key coverage_number_range
    stop(argument, " is ", x, ", and clean_coverage() needs ",
      if (argument == "erode_frac") "from 0 to 1" else "0 or more",
      ". Pass a number in that range, as max_gap = 0 keeps every gap and ",
      "erode_frac = 0 keeps every remnant, then call again.", call. = FALSE)

  invisible(x)
}

#' The log as one table: the pieces added up by (action, from, to, rule), the
#' share of each row, and the rows in the order of Algorithm, step 14
#' @noRd
cc_log_table <- function(pieces, ids, oa) {

  out <- data.frame(action = character(0), from = ids[0], to = ids[0],
    area = numeric(0), share = numeric(0), rule = character(0))

  if (!length(pieces)) return(out)

  p <- do.call(rbind, pieces)

  key <- paste(p$action, ifelse(is.na(p$from), 0L, p$from),
    ifelse(is.na(p$to), 0L, p$to), p$rule, sep = "\r")

  total <- rowsum(p$area, key, reorder = FALSE)[, 1]
  p <- p[!duplicated(key), ]
  p$area <- as.numeric(total[unique(key)])

  p$share <- NA_real_

  ov <- p$action == "overlap"
  p$share[ov] <- p$area[ov] / pmin(oa[p$from[ov]], oa[p$to[ov]])

  fr <- p$action %in% c("remnant", "remnant_kept", "part")
  p$share[fr] <- p$area[fr] / oa[p$from[fr]]

  seq_action <- c("repaired", "deleted", "restored", "overlap", "dropped",
    "gap", "remnant", "remnant_kept", "part")

  p <- p[order(match(p$action, seq_action),
    ifelse(is.na(p$from), 0L, p$from), ifelse(is.na(p$to), 0L, p$to),
    p$rule, method = "radix"), ]

  data.frame(action = p$action, from = ids[p$from], to = ids[p$to],
    area = p$area, share = p$share, rule = p$rule, stringsAsFactors = FALSE)
}

#' @noRd
cc_no_gaps <- function(crs) {
  sf::st_sf(area = numeric(0),
    geometry = sf::st_cast(sf::st_sfc(crs = crs), "MULTIPOLYGON"))
}

#' @noRd
cc_area <- function(g) as.numeric(sf::st_area(g))

#' Union an sfc into one geometry, with geos when installed, on the grid
#' `precision` when that is above 0
#' @noRd
cc_union <- function(g, precision = 0) {
  if (length(g) == 1) return(g)

  if (requireNamespace("geos", quietly = TRUE)) {
    u <- geos::geos_make_collection(geos::as_geos_geometry(g))
    u <- if (precision > 0) geos::geos_unary_union_prec(u, precision) else
      geos::geos_unary_union(u)
    sf::st_set_crs(sf::st_as_sfc(u), sf::st_crs(g))
  } else {
    sf::st_sfc(sf::st_union(g), crs = sf::st_crs(g))
  }
}

#' Union of the single geometry `o` and the pieces given to it. A piece cut by
#' an overlay can have a vertex on an edge of `o` where `o` has none, off the
#' edge by a rounding error, and the union then leaves the piece as a part of
#' its own that meets `o` at a point. When the union has more parts than `o`
#' had, it is made again with `o` given the vertices of the pieces within
#' `tol`.
#' @noRd
cc_join <- function(o, pieces, tol, precision = 0) {
  parts <- function(x) sum(vapply(x, function(p)
    if (inherits(p, "MULTIPOLYGON")) length(p) else 1L, integer(1)))

  u <- cc_union(c(o, pieces), precision)

  if (parts(u) > parts(o))
    u <- cc_union(c(sf::st_snap(o, sf::st_combine(pieces), tol), pieces),
      precision)

  u
}

#' Replace `g[idx]` with `fun(i)` for each i in idx, as valid MULTIPOLYGON, in one
#' assignment. Assigning into a long sfc one geometry at a time recomputes its
#' bounding box each time.
#' @noRd
cc_assign <- function(g, idx, fun) {
  if (!length(idx)) return(g)

  g[idx] <- cc_poly_only(do.call(c, lapply(idx, fun)))

  g
}

#' Valid MULTIPOLYGON for each geometry, empty where no polygon is left.
#' st_make_valid() can return a line, point or collection, and a batch
#' st_collection_extract() fails on the whole set when one member holds no
#' polygon, so polygons are pulled per geometry.
#' @noRd
cc_poly_only <- function(g) {
  crs <- sf::st_crs(g)
  empty <- sf::st_sfc(sf::st_multipolygon(), crs = crs)

  ok <- sf::st_is_valid(g)
  bad <- which(is.na(ok) | !ok)
  if (length(bad))
    g[bad] <- sf::st_make_valid(g[bad], geos_method = "valid_structure")

  gt <- as.character(sf::st_geometry_type(g))

  other <- which(!gt %in% c("POLYGON", "MULTIPOLYGON"))

  if (length(other)) g[other] <- do.call(c, lapply(other, function(i) {
    p <- NULL

    if (gt[i] == "GEOMETRYCOLLECTION")
      p <- tryCatch(
        suppressWarnings(sf::st_collection_extract(g[i], "POLYGON")),
        error = function(e) NULL)

    if (!is.null(p)) p <- p[!sf::st_is_empty(p)]

    if (length(p)) sf::st_union(sf::st_combine(p)) else empty
  }))

  sf::st_cast(g, "MULTIPOLYGON")
}

#' Faces of the linework of a set of polygons: their rings noded in one union,
#' on the grid `precision` when that is above 0, and polygonized. Faces do not
#' overlap, and two that meet along an edge hold the same coordinates there.
#' @noRd
cc_faces <- function(g, precision = 0) {
  ln <- cc_union(sf::st_cast(g, "MULTILINESTRING"), precision)

  sf::st_cast(sf::st_collection_extract(sf::st_polygonize(ln), "POLYGON"),
    "POLYGON")
}

#' Vertices of a POLYGON or MULTIPOLYGON as complex numbers
#' @noRd
cc_pts <- function(p) {
  if (inherits(p, "MULTIPOLYGON")) p <- unlist(p, recursive = FALSE)

  m <- do.call(rbind, p)

  complex(real = m[, 1], imaginary = m[, 2])
}
