# Builds the conformance fixtures (SPEC S-5, S-6; VERIFICATION 2.1) and their
# index, index.yaml. Run from the repository root:
#
#   Rscript inst/extdata/conformance/fixtures/make_fixtures.R
#
# Every fixture is one GeoPackage holding one layer named for the file stem.
# Attribute-only fixtures are aspatial tables; geometry fixtures are stored in
# EPSG:5070 except the state-plane copy, whose point is its CRS. Sources are
# read from the checkout (tests/testthat/data, inst/extdata), not from an
# installed package. The 3DHP subset needs the hydrogeofetch sample; when it is
# unavailable the existing fixture and its index entry are kept.
#
# GeoPackage files are not byte-identical across runs (GDAL writes
# timestamps); their contents are.
#
# Fixtures for functions ported after add_return_divergence are in make/<function>.R,
# sourced near the end of this file; read the file for your function, not this one.
#
# To build only some fixtures, name their stems in HYDROLOOM_FIXTURES,
# separated by commas or spaces:
#
#   HYDROLOOM_FIXTURES="hy_worked_example,hy_large_ids" Rscript inst/extdata/conformance/fixtures/make_fixtures.R
#
# Every other fixture file is left as it is and keeps its index entry, so
# existing GeoPackages are not rewritten (D2-20). Unset, every fixture is
# rebuilt.

out_dir <- file.path("inst", "extdata", "conformance", "fixtures")
rds <- function(name) readRDS(file.path("tests", "testthat", "data", paste0(name, ".rds")))

stopifnot(dir.exists(out_dir))

only <- strsplit(Sys.getenv("HYDROLOOM_FIXTURES"), "[,[:space:]]+")[[1]]
only <- only[nzchar(only)]

build <- function(name) length(only) == 0 || name %in% only

index <- list()

# Write one fixture and record its index entry. A fixture not selected by
# HYDROLOOM_FIXTURES is skipped before x is evaluated.
fixture <- function(x, name, source, exercises, rules = character(),
  layer_options = NULL) {

  if (!build(name)) return(invisible(NULL))

  if (!inherits(x, "sf")) x <- as.data.frame(x)
  attr(x, "orig_names") <- NULL
  rownames(x) <- NULL

  f <- file.path(out_dir, paste0(name, ".gpkg"))
  if (file.exists(f)) unlink(f)

  sf::st_write(x, f, layer = name, quiet = TRUE, layer_options = layer_options)

  index[[name]] <<- list(
    file = paste0(name, ".gpkg"),
    source = source,
    rows = nrow(x),
    geometry = if (inherits(x, "sf")) {
      paste0("EPSG:", sf::st_crs(x)$epsg)
    } else {
      "none"
    },
    columns = setdiff(names(x), attr(x, "sf_column")),
    exercises = exercises,
    rules = as.list(rules),
    bytes = as.integer(file.size(f)))

  invisible(f)
}

# The divergence column of x as the labels hy_vocab.json divergence.values
# gives its codes, "none", "main", "minor" for 0, 1, 2 (SPEC I-16).
divergence_labels <- function(x) {

  values <- jsonlite::read_json(file.path("inst", "extdata", "hy_vocab.json"))$terms$divergence$values

  x$divergence <- unlist(values[as.character(x$divergence)], use.names = FALSE)

  x
}

lines_5070 <- function(coords) {
  sf::st_sfc(lapply(coords, function(m) sf::st_linestring(matrix(m, ncol = 2, byrow = TRUE))),
    crs = 5070)
}

# Real subsets (VERIFICATION 2.1) -----------------------------------------

# New Hope, assembled as tests/testthat/helper-mainstems.R does through
# inst/extdata/new_hope_mainstems.R: mainstem URIs joined on as mainstemid
# (the aggregate_id alias), REACHCODE dropped so hy() maps mainstemid rather
# than REACHCODE to aggregate_id, LINESTRING, no Z or M.
nh <- sf::read_sf(file.path("inst", "extdata", "new_hope.gpkg"))
ms <- utils::read.csv(file.path("inst", "extdata", "new_hope_mainstems.csv"))

nh$mainstemid <- ms$mainstem_uri[match(nh$COMID, ms$comid)]
nh$REACHCODE <- NULL
nh <- sf::st_zm(sf::st_cast(nh, "LINESTRING", warn = FALSE))
nh <- sf::st_transform(nh, 5070)

fixture(nh, "new_hope",
  "inst/extdata/new_hope.gpkg with mainstemid from inst/extdata/new_hope_mainstems.csv (helper-mainstems.R read_v2 assembly, before hy())",
  "the default NHDPlusV2 network; nhdplus aliases; mainstemid as aggregate_id; divergences; 32-bit integer identifiers")

fixture(sf::st_transform(nh, 2264), "new_hope_state_plane",
  "new_hope fixture transformed to EPSG:2264, NAD83 / North Carolina (ftUS)",
  "one network duplicated in a feet-based state plane zone; exact-factor unit conversion against the EPSG:5070 copy",
  "G-4")

# NHDPlus HR: tests/testthat/data/hr.rds stores NHDPlusID as COMID; it is
# renamed back so the nhdplushr alias is the one exercised. Columns trimmed to
# the network attributes.
hr <- rds("hr")
hr <- hr[, c("COMID", "Permanent_Identifier", "GNIS_ID", "GNIS_Name", "LENGTHKM", "REACHCODE",
  "FTYPE", "StreamLeve", "StreamOrde", "StreamCalc", "FromNode", "ToNode", "Hydroseq",
  "LevelPathI", "Pathlength", "TerminalPa", "ArbolateSu", "Divergence", "StartFlag",
  "TerminalFl", "UpLevelPat", "UpHydroseq", "DnLevelPat", "DnHydroseq", "DnMinorHyd",
  "AreaSqKM", "TotDASqKM")]
names(hr)[names(hr) == "COMID"] <- "NHDPlusID"

fixture(hr, "nhdplushr",
  "tests/testthat/data/hr.rds (COMID renamed NHDPlusID; network columns only)",
  "identifiers outside 32-bit range (character in R by I-2); nhdplushr aliases",
  c("I-1", "I-2"))

# 3DHP: the hydrogeofetch New Hope sample, toid from dnhydrosequence as
# helper-mainstems.R read_3dhp does, source column names kept.
d3_file <- if (build("new_hope_3dhp")) tryCatch({
  e <- new.env()
  source(system.file("extdata", "new_hope_3dhp.R", package = "hydrogeofetch"), local = e)
  e$sample_new_hope_3dhp
}, error = function(e) NULL)

if (!is.null(d3_file) && file.exists(d3_file)) {
  d3 <- sf::read_sf(d3_file)

  m <- match(d3$dnhydrosequence, d3$hydrosequence)
  d3$toid <- d3$id3dhp[m]
  d3$toid[is.na(d3$toid)] <- ""

  d3 <- sf::st_drop_geometry(d3)
  d3 <- d3[, c("id3dhp", "toid", "mainstemid", "hydrosequence", "dnhydrosequence",
    "lengthkm", "divergence")]

  fixture(d3, "new_hope_3dhp",
    "hydrogeofetch sample_new_hope_3dhp (helper-mainstems.R read_3dhp: toid from dnhydrosequence, outlet toid \"\"); geometry dropped",
    "string identifiers; 3dhp aliases; mainstemid as aggregate_id")
} else if (build("new_hope_3dhp")) {
  message("hydrogeofetch 3DHP sample unavailable; new_hope_3dhp fixture not rebuilt")
}

# Test-suite networks, aspatial as stored.
fixture(rds("network"), "network",
  "tests/testthat/data/network.rds",
  "NHDPlusV2 attribute table with divergences, no geometry; nhdplus aliases")

fixture(rds("coastal"), "coastal",
  "tests/testthat/data/coastal.rds",
  "many coastal terminals with missing tocomid (I-5 toid fill)",
  "I-5")

fixture(rds("loop"), "loop",
  "tests/testthat/data/loop.rds (hy attributes dropped)",
  "non-dendritic network with repeated id and character identifiers; cycles",
  c("I-6", "D-8"))

fixture(rds("loop2"), "loop2",
  "tests/testthat/data/loop2.rds",
  "braced GUID string identifiers; repeated id; cycles",
  c("I-1", "I-6", "D-8"))

fixture(rds("sort_test"), "sort_test",
  "tests/testthat/data/sort_test.rds",
  "integer ID/toNexID with -1 outlet value (foreign reserved toid)",
  "I-4")

fixture(rds("sort_network_dups"), "sort_network_dups",
  "tests/testthat/data/sort_network_dups.rds",
  "nextgen wb-/nex- string identifiers with repeated id",
  c("I-1", "I-6"))

# Synthetic networks (VERIFICATION 2.1) ------------------------------------

# Node topology shared by the two divergence fixtures. Three divergences:
# at node 104 decided by name (1a), at 107 by feature type (2), and at 108 a
# full tie where R's smallest-id rule picks 9 and identifier byte order picks
# "10" (D-9 fallthrough).
div <- data.frame(
  id = 1:13,
  fromnode = c(101, 103, 102, 104, 104, 106, 105, 107, 108, 108, 112, 111, 107),
  tonode = c(102, 102, 104, 105, 106, 105, 107, 108, 111, 112, 111, 113, 110),
  name = c("A", NA, "A", "A", "B", "B", "A", NA, NA, NA, NA, NA, NA),
  ftype = c(rep("StreamRiver", 12), "CanalDitch"),
  length_km = 1,
  da_sqkm = 1)

fixture(div, "divergence_no_attribute",
  "synthetic",
  "divergences without a divergence attribute: name match at node 104, feature type at 107, full tie at 108 between ids 9 and 10",
  "D-9")

div$divergence <- c(0L, 0L, 0L, 2L, 1L, 0L, 0L, 1L, 2L, 1L, 0L, 0L, 2L)

fixture(div, "divergence_attribute",
  "synthetic (divergence_no_attribute with a divergence column)",
  "a divergence attribute that disagrees with the rule sequence at every divergence: the source attribute wins",
  "D-9")

fixture(data.frame(
  id = 1:10,
  fromnode = c(101, 102, 103, 104, 105, 102, 106, 106, 108, 109),
  tonode = c(102, 103, 104, 105, 109, 106, 104, 108, 105, 110),
  divergence = c(0L, 1L, 0L, 0L, 0L, 2L, 1L, 2L, 0L, 0L),
  length_km = 1),
  "return_divergence",
  "synthetic",
  "a minor path leaving at node 102 that returns at 104 (id 7) and, after a second divergence, at 105 (id 9)")

fixture(divergence_labels(data.frame(
  id = 1:10,
  fromnode = c(101, 102, 103, 104, 105, 102, 106, 106, 108, 109),
  tonode = c(102, 103, 104, 105, 109, 106, 104, 108, 105, 110),
  divergence = c(0L, 1L, 0L, 0L, 0L, 2L, 1L, 2L, 0L, 0L),
  length_km = 1)),
  "add_return_divergence_divergence_labels",
  "return_divergence with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: the values of the worked example",
  c("I-16", "B-2"))

# The divergence at node 103: id 3 reaches the inland sink (6), id 4 the
# coast (5), so the coastal rule and the smallest-id rule disagree. Ids 7
# and 8 are a separate network ending inland.
fixture(data.frame(
  id = 1:8,
  fromnode = c(101, 102, 103, 103, 104, 106, 201, 202),
  tonode = c(102, 103, 106, 104, 105, 107, 202, 203),
  name = NA_character_,
  ftype = "StreamRiver"),
  "coastal_inland",
  "synthetic; case args coastal_outlet_ids = 5, inland_outlet_ids = [6, 8]",
  "coastal terminal beside an inland one; coastal_outlet_ids / inland_outlet_ids in add_divergence")

fixture(data.frame(
  id = 1:12,
  toid = c(3, 3, 6, 5, 6, 7, 10, 9, 10, 11, 0, 0),
  fromnode = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
  tonode = c(3, 3, 6, 5, 6, 7, 10, 9, 10, 11, 13, 14),
  length_km = 1,
  da_sqkm = 1),
  "isolated_flowline",
  "synthetic",
  "a flowline (id 12) with no edges inside a larger network")

fixture(data.frame(
  id = 1:7,
  toid = c(3, 3, 4, 0, 6, 5, 5)),
  "reciprocal_pair",
  "synthetic",
  "a two-flowline cycle (ids 5 and 6), labeled reciprocal, beside an acyclic tree",
  "D-8")

fixture(data.frame(
  id = 1:6,
  toid = c(2, 3, 4, 2, 6, 0)),
  "three_cycle",
  "synthetic",
  "a three-flowline cycle (ids 2, 3, 4) the pairwise test could not see",
  "D-8")

fixture(data.frame(
  id = 1:5,
  toid = c(2, 3, 3, 5, 0)),
  "self_loop",
  "synthetic",
  "a self-loop (id 3, toid == id), a size-one component with a self-edge",
  "D-8")

# Four parallel lines in integer coordinates. Ids 20 and 10 are equidistant
# (10 m) from the point at (50, 0); 20 comes first in row order, 10 first in
# identifier byte order.
fixture(sf::st_sf(
  id = c(20L, 10L, 30L, 40L),
  toid = 0L,
  length_km = 0.1,
  geom = lines_5070(list(c(0, 10, 100, 10), c(0, -10, 100, -10),
    c(0, 50, 100, 50), c(0, -50, 100, -50)))),
  "point_index_tie",
  "synthetic; points in point_index_tie_points.gpkg",
  "exact point-indexing tie from integer coordinates: tree order and identifier order disagree",
  c("D-10", "G-7"))

fixture(sf::st_sf(
  point_id = 1L,
  geom = sf::st_sfc(sf::st_point(c(50, 0)), crs = 5070)),
  "point_index_tie_points",
  "synthetic; second table for point_index_tie",
  "the point equidistant from ids 20 and 10",
  c("D-10", "G-7"))

# Boundary fixtures (SPEC S-6) ---------------------------------------------

fixture(sf::st_sf(
  id = 1L, toid = 0L, fromnode = 1L, tonode = 2L,
  name = "A", divergence = 0L, length_km = 1, da_sqkm = 1, total_da_sqkm = 1,
  geom = lines_5070(list(c(0, 1000, 0, 0)))),
  "single_flowline",
  "synthetic",
  "S-6 single-row network: defined values on every n = 1 path (indptr length 2, one-node DFS, level path of one)",
  "S-6")

# Identifiers whose byte order (100, 2, 30, 4, 7) differs from their numeric
# order and from row order.
fixture(sf::st_sf(
  id = c(30L, 4L, 100L, 2L, 7L), toid = 0L,
  fromnode = 1:5, tonode = 6:10,
  name = c("A", "B", "C", "D", "E"),
  length_km = 1, da_sqkm = 1, total_da_sqkm = 1,
  geom = lines_5070(lapply(0:4, function(i) c(i * 2000, 1000, i * 2000, 0)))),
  "all_terminals",
  "synthetic",
  "S-6 all terminals: five flowlines, no edges; identifier order from sort_network, five singleton level paths, zero path length",
  c("S-6", "D-4"))

fixture(data.frame(
  id = c(1L, 1L, 2L),
  toid = c(2L, 2L, 0L)),
  "duplicated_edge",
  "synthetic",
  "S-6 duplicated edge in a flownetwork (the 1 -> 2 row repeated): raises at ingest in R and Python (D3-57), except in check_hy_graph, which returns the pair as one row of its repeated-pair table, one row per distinct pair (D3-209)",
  c("S-6", "I-6"))

fixture(data.frame(
  id = 1:3, toid = c(3L, 3L, 0L),
  fromnode = c(1L, 2L, 3L), tonode = c(3L, 3L, 4L),
  name = c("A", "B", "A"),
  da_sqkm = c(1, NA, 1)),
  "missing_weight",
  "synthetic",
  "S-6 missing value in the weight attribute (da_sqkm, row 2): raises naming the row in accumulate_downstream and add_levelpaths",
  "S-6")

fixture(sf::st_sf(
  id = 1L, toid = 0L, length_km = 0,
  geom = lines_5070(list(c(0, 0, 0, 0)))),
  "zero_length",
  "synthetic; points in zero_length_points.gpkg",
  "S-6 zero-length geometry (both vertices at the origin): measure 0 with a warning",
  "S-6")

fixture(sf::st_sf(
  point_id = 1L,
  geom = sf::st_sfc(sf::st_point(c(0, 0)), crs = 5070)),
  "zero_length_points",
  "synthetic; second table for zero_length",
  "a point on the zero-length line",
  "S-6")

fixture(data.frame(
  id = 1:2,
  name = c("", "New Hope River")),
  "empty_name",
  "synthetic",
  "S-6 empty name in string_score: score 0",
  "S-6")

fixture(data.frame(id = integer(), toid = integer()),
  "empty_network",
  "synthetic",
  "I-11 zero-row input: zero-row output with all computed columns present and typed",
  "I-11")

# Function fixtures: hy (algorithms/hy.md) ---------------------------------

fixture(nh[, setdiff(names(nh), "Divergence")], "new_hope_no_divergence",
  "new_hope fixture with the Divergence column removed",
  "node topology without a divergence attribute: add_topo keeps every downstream connection, so id repeats")

# A fixed row permutation, no seed (D-15): stepping through the rows by 389,
# which shares no factor with 746.
perm <- ((seq_len(nrow(nh)) - 1) * 389) %% nrow(nh) + 1
stopifnot(!anyDuplicated(perm))

fixture(nh[perm, ], "new_hope_shuffled",
  "new_hope fixture with rows permuted: row i is new_hope row ((i - 1) * 389) %% 746 + 1",
  "the same network in a different row order; output values do not depend on row order",
  c("D-3", "D-7", "D-14"))

fixture(data.frame(
  COMID = c(101, 102, 103),
  ToCOMID = c(102, 103, NA),
  Notes = c("a", "b", "c")),
  "hy_worked_example",
  "synthetic; the worked example in algorithms/hy.md",
  "whole-valued REAL identifiers under nhdplus aliases, a missing toid, and a column outside the vocabulary",
  c("I-2", "I-5"))

fixture(data.frame(comid = 1:2, tocomid = c(2L, NA)),
  "hy_toid_missing_integer",
  "synthetic",
  "INTEGER identifiers with a missing toid: filled with 0",
  "I-5")

fixture(data.frame(comid = c("a", "b"), tocomid = c("b", NA)),
  "hy_toid_missing_character",
  "synthetic",
  "TEXT identifiers with a missing toid: filled with \"\"",
  "I-5")

fixture(data.frame(
  nhdplusid = c(5000000001, 5000000002, 2),
  toid = c(5000000002, NA, 5000000002)),
  "hy_large_ids",
  "synthetic",
  "REAL identifiers beyond 32 bits beside a small one in the same column",
  c("I-1", "I-2"))

fixture(data.frame(
  COMID = c(1, 2, 3.5),
  ToCOMID = c(2, 3, NA)),
  "hy_identifier_not_whole",
  "synthetic",
  "REAL identifier with a fractional part (COMID 3.5, row 3): raises identifier_not_whole",
  c("I-1", "I-2"))

fixture(data.frame(
  COMID = c(1, 2, Inf),
  ToCOMID = c(2, 3, NA)),
  "hy_identifier_not_finite",
  "synthetic",
  "REAL identifier that is infinite (COMID Inf, row 3): raises identifier_not_finite",
  c("I-1", "I-2"))

fixture(data.frame(
  COMID = c(10L, NA, 30L),
  ToCOMID = c(30L, 30L, NA)),
  "hy_id_missing",
  "synthetic",
  "INTEGER identifier with one missing value (COMID, row 2): R and Python raise id_missing naming row 2 (B-1, D3-210)",
  c("I-2", "I-12"))

fixture(data.frame(
  COMID = c(10L, NA, NA),
  ToCOMID = c(NA, 10L, 10L)),
  "hy_id_missing_two",
  "synthetic",
  "INTEGER identifier with two missing values carrying toid (COMID, rows 2 and 3): R and Python raise id_missing naming rows 2, 3, ahead of the repeated (id, toid) pair the two rows also hold (B-1, D3-210)",
  c("I-2", "I-12"))

fixture(data.frame(
  COMID = c(10L, 20L, 30L),
  ToCOMID = c(20L, 30L, NA),
  TerminalFl = c(0L, 0L, 2L)),
  "hy_flag_value_not_binary",
  "synthetic",
  "flag column with a value other than 0, 1, or missing (TerminalFl 2 on COMID 30, row 3): warns flag_value_not_binary naming COMID 30",
  c("S-2"))

fixture(data.frame(
  COMID = c(10L, 20L, 30L),
  ToCOMID = c(20L, 30L, NA),
  TerminalFl = c(0L, NA, 1L)),
  "hy_flag_missing",
  "synthetic",
  "flag column coded 0/1 with a missing value (TerminalFl missing on COMID 20, row 2): logical with the value missing; Python nullable boolean",
  c("S-2"))

fixture(data.frame(id = 1:2, toid = c("2", NA)),
  "hy_id_integer_toid_character",
  "synthetic",
  "INTEGER id with TEXT toid and a missing toid: the outlet fill meets two types",
  c("I-2", "I-5"))

fixture(data.frame(ID = 1:2, ToID = c(2L, 0L), MyCol = 3:4),
  "hy_mixed_case_names",
  "synthetic",
  "hy names in mixed case become lowercase; a non-vocabulary name keeps its case")

fixture(data.frame(permanent_identifier = c("a", "b"), comid = 1:2, toid = c(2L, 0L)),
  "hy_permanent_identifier_tie",
  "synthetic",
  "permanent_identifier beside comid: permanent_identifier drops out and keeps its name")

fixture(data.frame(nhdplusid = 1:2, featureid = 3:4, toid = c(2L, 0L)),
  "hy_duplicate_alias_tie",
  "synthetic",
  "two id aliases: the later in alias-map order (featureid) wins, with a warning")

fixture(data.frame(comid = 1:2, id = 1:2, toid = c(2L, 0L)),
  "hy_name_conflict",
  "synthetic",
  "an alias (comid) beside its hy name (id): raises")

fixture(data.frame(id = c(1, 1, 2, 3), toid = c(2, 3, 0, 0)),
  "hy_duplicated_id",
  "synthetic",
  "repeated id with toid and no divergence column: a flownetwork",
  "I-6")

fixture(data.frame(
  id = c(1L, 1L, 2L, 3L),
  toid = c(2L, 3L, 0L, 0L),
  upmain = c(TRUE, FALSE, TRUE, FALSE),
  downmain = c(TRUE, TRUE, TRUE, TRUE)),
  "hy_flownetwork_downmain_conflict",
  "synthetic",
  "flownetwork with two downmain rows for id 1: raises")

fixture(data.frame(
  id = c(1L, 1L, 2L, 3L, 4L),
  toid = c(3L, 4L, 3L, 0L, 0L),
  upmain = c(TRUE, FALSE, TRUE, TRUE, TRUE),
  downmain = c(TRUE, FALSE, TRUE, TRUE, TRUE)),
  "hy_flownetwork_upmain_conflict",
  "synthetic",
  "flownetwork with two upmain rows into toid 3: raises")

fixture(data.frame(
  id = 1:3, toid = c(2L, 3L, 0L), topo_sort = 3:1,
  levelpath = 1L, levelpath_outlet_id = 3L),
  "hy_leveled",
  "synthetic",
  "id, toid, topo_sort, levelpath, and levelpath_outlet_id present: leveled")

fixture(data.frame(id = 1:2, toid = c(2L, NA), fromnode = 1:2, tonode = 2:3),
  "hy_toid_and_nodes",
  "synthetic",
  "toid beside fromnode and tonode: toid outranks the nodes and add_topo leaves it")

fixture(data.frame(id = c(3L, 1L, 2L), fromnode = c(9L, 1L, 2L), tonode = c(NA, 2L, 3L)),
  "hy_add_topo_isolated_first",
  "synthetic",
  "node topology whose first row has a missing tonode: add_topo keeps it first (D3-56)",
  "D-14")

fixture(data.frame(comid = c(1, 2), tocomid = c(2, NA), fromnode = c(1, 2), tonode = c(2, 3)),
  "hy_toid_missing_with_nodes",
  "synthetic; tests/testthat/test_hydroloom.R",
  "REAL tocomid with a missing value beside fromnode and tonode: toid kept and the missing value filled with 0",
  c("I-2", "I-5"))

fixture(data.frame(comid = 1, fromnode = 2, tonode = 3),
  "hy_comid_nodes_single",
  "synthetic; tests/testthat/test_hy_classes.R \"existing hy() behavior preserved\"",
  "one REAL comid row with fromnode and tonode: renamed to id and hy after hy()")

# Node identifiers beyond 32 bits: the pair rule (D3-06) makes both
# character. hy_nhdplushr keeps neither node column (D3-185), so this is the
# one case that compares the character branch of the pair.
fixture(data.frame(
  id = 1:3,
  fromnode = c(8589934593, 8589934594, 8589934595),
  tonode = c(8589934594, 8589934595, 8589934596)),
  "hy_large_nodes",
  "synthetic",
  "fromnode and tonode whole doubles beyond 32 bits: both become character under the I-2 pair rule (D3-06)",
  "I-2")

# Function fixtures: hy_reverse (algorithms/hy_reverse.md) -------------------

fixture(data.frame(ID = 1:3, toID = c(2L, 3L, NA), extra = c("a", "b", "c")),
  "hy_reverse_renamed",
  "synthetic; the worked example in algorithms/hy_reverse.md",
  "user-style names (ID, toID) restored by hy_reverse; a column outside the vocabulary; a missing toid filled on ingest and not restored",
  "I-5")

# A fixed permutation, no seed (D-15).
fixture(data.frame(ID = 1:3, toID = c(2L, 3L, NA), extra = c("a", "b", "c"))[c(3, 1, 2), ],
  "hy_reverse_renamed_shuffled",
  "hy_reverse_renamed with rows reordered 3, 1, 2",
  "the same table in another row order: names restored, rows in the new input order",
  c("D-7", "D-14"))

fixture(data.frame(ID = integer(), toID = integer(), extra = character()),
  "hy_reverse_zero_rows",
  "synthetic",
  "zero rows under user-style names: names and column types restored",
  "I-11")

fixture(data.frame(ID = c(1L, 1L, 2L, 3L, 4L), toID = c(2L, 3L, 4L, 4L, NA)),
  "hy_reverse_divergence",
  "synthetic",
  "a divergence (1 -> 2 and 1 -> 3, rejoining at 4) as one row per downstream flowline in user-style names: hy() gives a flownetwork",
  "I-6")

# Function fixtures: is.hy (algorithms/is.hy.md) ----------------------------

fixture(data.frame(comid = 1:3, tocomid = c(2L, 3L, NA)),
  "is_hy_source_names",
  "synthetic; the worked example in algorithms/is.hy.md",
  "a table in NHDPlusV2 source names with a missing tocomid: not hy as read",
  "I-4")

fixture(data.frame(id = c("1", "2", "3"), toid = c("2", "3", NA)),
  "is_hy_hy_names_na_toid",
  "synthetic",
  "hydroloom names, TEXT identifiers, and a missing toid: not hy as read in R",
  c("I-1", "I-4"))

# Function fixtures: align_names (algorithms/align_names.md) -----------------

# A fixed row permutation, no seed (D-15): stepping through the rows by 389,
# which shares no factor with 707.
net <- rds("network")
perm_net <- ((seq_len(nrow(net)) - 1) * 389) %% nrow(net) + 1
stopifnot(!anyDuplicated(perm_net))

fixture(net[perm_net, ], "network_shuffled",
  "network fixture with rows permuted: row i is network row ((i - 1) * 389) %% 707 + 1",
  "the NHDPlusV2 attribute table in a different row order; names do not depend on row order",
  c("D-3", "D-7", "D-14"))

fixture(data.frame(featureid = 3:4, nhdplusid = 1:2, toid = c(2L, 0L)),
  "align_names_duplicate_alias_swapped",
  "synthetic (hy_duplicate_alias_tie with the id aliases swapped)",
  "two id aliases in the other column order: featureid still wins, with a warning")

fixture(data.frame(COMID = 1:2, TotDASqKM = c(1.5, 3), TotDA = c(1.5, 3)),
  "align_names_totda",
  "synthetic",
  "two total_da_sqkm aliases (TotDASqKM, TotDA): totda wins, with a warning")

fixture(local({
  x <- sf::read_sf(file.path("inst", "extdata", "new_hope.gpkg"))
  x$TotDA <- x$TotDASqKM
  sf::st_transform(x, 5070)
}),
  "align_names_new_hope_totda",
  "inst/extdata/new_hope.gpkg as read (REACHCODE kept, no mainstemid) with TotDA copied from TotDASqKM (test_align_names.R); EPSG:5070",
  "sf NHDPlusV2 input in source names with two total_da_sqkm aliases: totda wins with a warning; COMID, LENGTHKM, REACHCODE become id, length_km, aggregate_id")

fixture(data.frame(comid = 1:2, nhdplusid = 3:4, featureid = 5:6, tocomid = c(2L, 0L)),
  "align_names_three_aliases",
  "synthetic",
  "three id aliases: raises after two warnings")

fixture(data.frame(permanent_identifier = c("a", "b"), tocomid = 1:2,
  to_permanent_identifier = c("x", "y")),
  "align_names_permanent_identifier_elsewhere",
  "synthetic",
  "permanent_identifier drops because toid has two candidates; to_permanent_identifier wins toid; no id column")

fixture(data.frame(permanent_identifier = c("a", "b"), to_permanent_identifier = c("b", "")),
  "align_names_permanent_identifier_pair",
  "synthetic",
  "permanent_identifier and to_permanent_identifier alone: id and toid, no message or warning")

fixture(data.frame(permanent_identifier = c("a", "b"), tocomid = 1:2),
  "align_names_permanent_identifier_alone",
  "synthetic",
  "permanent_identifier the only id alias: becomes id")

fixture(data.frame(id = 1:2, tocomid = c(2L, 0L), toid = c(2L, 0L)),
  "align_names_conflict_toid",
  "synthetic",
  "an alias (tocomid) beside its hy name (toid): raises")

fixture(data.frame(id = 1:2, Permanent_Identifier = c("a", "b"), toid = c(2L, 0L)),
  "align_names_permanent_identifier_beside_id",
  "synthetic; a two-row table carrying NHDPlusHR-style names, in the form align_names gives an NHDPlusHR table (align_names_nhdplushr)",
  "permanent_identifier beside id on a second pass: the permanent_identifier rule drops it before the conflict check and the table returns unchanged")

fixture(sf::st_sf(
  COMID = 1:2,
  Shape = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 5070)),
  "align_names_geometry_shape",
  "synthetic; geometry column written as Shape (GEOMETRY_NAME=Shape)",
  "sf input whose geometry column name has an uppercase letter: R stops inside sf",
  layer_options = "GEOMETRY_NAME=Shape")

# Function fixtures: hy_network_type (algorithms/hy_network_type.md) ---------

fixture(data.frame(id = c(1L, 1L, 2L), fromnode = c(10L, 10L, 11L), tonode = c(11L, 11L, 12L)),
  "hy_network_type_node_repeated_id",
  "synthetic",
  "repeated id with fromnode and tonode and no toid: neither flownetwork nor node, plain hy")

fixture(data.frame(x = 1),
  "hy_network_type_not_hy",
  "synthetic; tests/testthat/test_hy_classes.R",
  "a one-column table with no hydroloom class: not a hydroloom object")

# Function fixtures: hy_capabilities (algorithms/hy_capabilities.md) ---------

fixture(data.frame(
  id = 1:3, toid = c(2L, 3L, 0L), topo_sort = 3:1,
  levelpath = 1L, levelpath_outlet_id = 3L, divergence = 0L),
  "capabilities_leveled",
  "synthetic; hy_capabilities worked example",
  "hy_leveled with a divergence column (all 0, no branching): to_flownetwork and add_streamlevel available; add_pfafstetter not, with no total_da_sqkm")

fixture(data.frame(id = c(1, 2), fromnode = c(10, 11), tonode = c(11, 12),
  aggregate_id = c("A", "A"), length_km = c(1, 1)),
  "capabilities_node_aggregate",
  "synthetic; tests/testthat/test_hy_classes.R",
  "hy_node with aggregate_id and length_km: aggregate flowpath functions available")

fixture(data.frame(id = c(1, 2), fromnode = c(10, 11), tonode = c(11, 12)),
  "capabilities_node_bare",
  "synthetic (capabilities_node_aggregate without aggregate_id and length_km)",
  "hy_node without aggregate_id: aggregate flowpath functions unavailable")

# Function fixtures: is_dendritic (algorithms/is_dendritic.md) ---------------

fixture(data.frame(id = 1:3, toid = c(2L, 3L, 0L)),
  "is_dendritic_chain",
  "synthetic; tests/testthat/test_hy_classes.R",
  "a three-flowline chain, unique id, no divergence column: dendritic")

fixture(data.frame(id = 1:3, toid = c(2L, 3L, 0L), divergence = c(0L, 2L, 0L)),
  "is_dendritic_chain_divergence",
  "synthetic (is_dendritic_chain with divergence 2 on id 2)",
  "a divergence value of 2 on an otherwise dendritic chain: not dendritic")

fixture(data.frame(id = c(1, 1, 2), toid = c(2, 3, 0)),
  "is_dendritic_repeated_id",
  "synthetic; tests/testthat/test_hy_classes.R",
  "REAL id repeated with toid and no divergence column: not dendritic",
  "I-6")

fixture(data.frame(COMID = c(1L, 1L, 2L), ToCOMID = c(2L, 3L, 0L)),
  "is_dendritic_repeated_id_source_names",
  "synthetic (is_dendritic_repeated_id in NHDPlus names)",
  "COMID repeated with ToCOMID and no divergence column: aligned to id and toid first, not dendritic",
  c("I-6", "S-2"))

fixture(data.frame(id = 1:4, fromnode = c(10L, 20L, 20L, 30L),
  tonode = c(20L, 30L, 40L, 50L)),
  "is_dendritic_node_split",
  "synthetic",
  "node table with no divergence column: flowlines 2 and 3 both leave node 20, a divergence shown only by the repeated fromnode; not dendritic")

fixture(data.frame(id = 1:4, fromnode = c(NA, NA, 20L, 30L),
  tonode = c(20L, 20L, 30L, 40L)),
  "is_dendritic_node_missing_fromnode",
  "synthetic",
  "node table with no divergence column: flowlines 1 and 2 have no fromnode and join at node 20; a missing fromnode is no node, so dendritic")

fixture(data.frame(id = 1:4, fromnode = c(10L, 20L, 20L, 30L),
  tonode = c(20L, 30L, 40L, 50L), divergence = NA_integer_),
  "is_dendritic_node_split_divergence_missing",
  "synthetic (is_dendritic_node_split with a divergence column holding no value)",
  "node table whose divergence column is present and all missing: flowlines 2 and 3 share node 20, and with no divergence 2 the shared-fromnode test reads the split; not dendritic")

fixture(data.frame(id = 1:4, fromnode = c(10L, 20L, 20L, 30L),
  tonode = c(20L, 30L, 40L, 50L), divergence = c(0L, 1L, 0L, 0L)),
  "is_dendritic_node_split_divergence_zero_one",
  "synthetic (is_dendritic_node_split with a divergence column coded 0 and 1 only)",
  "node table whose divergence column holds no 2: flowlines 2 and 3 share node 20, coded 1 and 0, and the shared-fromnode test reads the split; not dendritic")

fixture(data.frame(fromnode = c(10L, 20L, 20L), tonode = c(20L, 30L, 40L)),
  "is_dendritic_no_id_column",
  "synthetic",
  "node table with no id column: raises no_id_column after alignment",
  "A-10")

# Function fixtures: add_toids (algorithms/add_toids.md) ---------------------

# Flowline 1 splits at node 20 into main path 2 and minor path 3, which
# rejoin through 4 and 5 at node 50 above the outlet 6.
atw <- data.frame(
  id = 1:6,
  fromnode = c(10L, 20L, 20L, 30L, 40L, 50L),
  tonode = c(20L, 30L, 40L, 50L, 50L, 60L),
  divergence = c(0L, 1L, 2L, 0L, 0L, 0L))

fixture(atw, "add_toids_worked_example",
  "synthetic; the worked example in algorithms/add_toids.md",
  "a divergence at node 20 (main 2, minor 3) rejoining at node 50 above one outlet")

fixture(atw[c(1, 3, 2, 4, 5, 6), ], "add_toids_downstream_swapped",
  "add_toids_worked_example with input rows 2 and 3 swapped",
  "downstream connections at a divergence follow input row order, not identifier order (the step 7 tie rule)",
  "D-14")

# A fixed permutation that moves every row, no seed (D-15); ids 3 and 2 swap
# their relative order, so the divergence tie order changes too.
fixture(atw[c(5, 3, 6, 1, 4, 2), ], "add_toids_worked_example_shuffled",
  "add_toids_worked_example with rows reordered 5, 3, 6, 1, 4, 2",
  "the same network in another row order: the same (id, toid) rows, in the new input order",
  c("D-3", "D-7", "D-14"))

atw5 <- atw[1:5, ]

fixture(within(atw5, divergence[2] <- NA_integer_), "add_toids_missing_divergence",
  "first five rows of add_toids_worked_example with id 2 divergence missing",
  "a missing divergence below a divergence: raises divergence_missing with return_dendritic = TRUE (D3-56)",
  "I-9")

fixture(within(atw, divergence[4] <- NA_integer_), "add_toids_missing_divergence_off_split",
  "add_toids_worked_example with id 4 divergence missing",
  "a missing divergence on a flowline not below a split (id 4, the only flowline leaving node 30): stops divergence_missing naming id 4",
  "I-9")

fixture(within(atw5, divergence[3] <- 1L), "add_toids_divergence_without_minor",
  "first five rows of add_toids_worked_example with id 3 divergence 1",
  "both downstream flowlines coded main (1): a broken divergence coding, raises divergence_coding_invalid (D3-72)",
  "I-6")

fixture(within(atw5, divergence[2] <- 2L), "add_toids_divergence_without_main",
  "first five rows of add_toids_worked_example with id 2 divergence 2",
  "both downstream flowlines coded minor (2): a broken divergence coding, raises divergence_coding_invalid (D3-72)",
  "I-6")

fixture(within(atw5, divergence[2] <- 0L), "add_toids_divergence_zero_main",
  "first five rows of add_toids_worked_example with id 2 divergence 0",
  "a split at node 20 coded 0 (id 2) and 2 (id 3): warns divergence_zero_main_path naming id 2",
  "I-6")

fixture(atw[-2, ], "add_toids_divergence_minor_only",
  "add_toids_worked_example with the main path (id 2) removed",
  "a lone downstream flowline coded 2 (id 3, the only flowline leaving node 20): warns divergence_minor_only_path naming id 3",
  "I-6")

fixture(data.frame(
  id = c(9L, 1L, 2L, 3L),
  fromnode = c(90L, 1L, 2L, 5L),
  tonode = c(NA, 2L, 3L, 77L),
  divergence = 0L),
  "add_toids_missing_tonode_first",
  "synthetic",
  "a missing tonode on the first row (keeps its position, D-14) and an unmatched tonode (id 3)",
  c("D-14", "I-5"))

fixture(data.frame(
  id = 1:3,
  fromnode = 1:3,
  tonode = c(2L, NA, 2L),
  divergence = 0L),
  "add_toids_missing_tonode_target",
  "synthetic",
  "a flowline (id 2) with a missing tonode whose fromnode two flowlines reach: a terminal that stays their target (D3-56)",
  "I-5")

fixture(transform(atw, id = as.character(id)), "add_toids_character_id",
  "add_toids_worked_example with id TEXT",
  "TEXT identifiers: outlet toid \"\"",
  "I-5")

fixture(data.frame(id = 1L, fromnode = 1L, tonode = 2L, divergence = 0L),
  "add_toids_single_row",
  "synthetic",
  "S-6 single row on the node pattern",
  "S-6")

fixture(data.frame(
  id = c(30L, 4L, 100L, 2L, 7L),
  fromnode = 1:5, tonode = 6:10,
  divergence = 0L),
  "add_toids_no_connections",
  "synthetic (all_terminals identifiers and nodes, no toid)",
  "S-6 all terminals on the node pattern: every toid is the outlet value, input order",
  "S-6")

fixture(data.frame(id = integer(), fromnode = integer(), tonode = integer(),
  divergence = integer()),
  "add_toids_zero_rows",
  "synthetic",
  "I-11 zero rows on the node pattern: toid typed",
  "I-11")

# test_add_toids.R: New Hope with COMID as character; geometry dropped, as
# the migrated assertion reads only toid.
fixture(transform(sf::st_drop_geometry(nh), COMID = as.character(COMID)),
  "new_hope_character_id",
  "new_hope fixture with COMID as TEXT; geometry dropped",
  "the default NHDPlusV2 network with TEXT identifiers: outlet toid \"\" at the same rows as the integer outlet 0",
  "I-5")

# Function fixtures: make_index_ids (algorithms/make_index_ids.md) -----------

# Three headwaters join at 10, which drains to the outlet 7. Identifier byte
# order (100, 30, 4) differs from row order (30, 4, 100) at node 10.
miw <- data.frame(
  id = c(30L, 4L, 100L, 10L, 7L),
  toid = c(10L, 10L, 10L, 7L, 0L))

fixture(miw, "make_index_ids_worked_example",
  "synthetic; the worked example in algorithms/make_index_ids.md",
  "a three-way confluence whose upstream list is in identifier byte order (100, 30, 4)",
  c("D-5", "D-7", "D-1"))

fixture(miw[c(4, 3, 5, 1, 2), ], "make_index_ids_worked_example_permuted",
  "make_index_ids_worked_example with rows reordered 4, 3, 5, 1, 2",
  "the same network in another row order: the same graph layer (D-7)",
  c("D-1", "D-3", "D-5", "D-7"))

fixture(data.frame(
  id = c(1L, 1L, 1L, 30L, 4L, 100L),
  toid = c(30L, 4L, 100L, 0L, 0L, 0L)),
  "make_index_ids_divergence_order",
  "synthetic",
  "a flownetwork with three downstream connections from id 1 whose row order (30, 4, 100) differs from byte order",
  c("I-6", "D-5", "D-1"))

fixture(data.frame(
  id = c(1L, 1L, 2L, 3L),
  toid = c(2L, 3L, 1L, 0L)),
  "make_index_ids_flownetwork_cycle",
  "synthetic",
  "a flownetwork holding a two-flowline cycle (1 <-> 2): the flownetwork route stops with network_cycle",
  c("I-6", "D-8"))

fixture(data.frame(
  id = c(1L, 1L, 2L),
  toid = c(2L, 2L, 0L),
  downmain = c(TRUE, FALSE, TRUE)),
  "make_index_ids_conflicting_downmain",
  "synthetic (duplicated_edge with a downmain column; the repeated 1 -> 2 row is FALSE)",
  "one connection on two rows that differ in downmain: a repeated (id, toid) pair, which raises at ingest (S-6, D3-57)",
  c("S-6", "I-6"))

# return_divergence as an id, toid edge list with main flags set by hand:
# downmain FALSE on the minor connections out of 1 and 6, upmain FALSE on the
# minor connections into 4 (from 7) and 5 (from 9). to_flownetwork() would
# also set upmain FALSE on 1 -> 6 and 6 -> 8, since each starts a levelpath.
fixture(data.frame(
  id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 6L, 7L, 8L, 9L, 10L),
  toid = c(2L, 6L, 3L, 4L, 5L, 10L, 7L, 8L, 4L, 9L, 5L, 0L),
  downmain = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
  upmain = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE)),
  "make_index_ids_return_divergence_main",
  "synthetic (return_divergence as a flownetwork with downmain and upmain)",
  "two nested divergences with main flags: main FALSE on 1 -> 6 and 6 -> 8 downstream, on 4 <- 7 and 5 <- 9 upstream",
  c("I-6", "D-5"))

fixture(data.frame(id = 1:2, toid = c("2", "")),
  "make_index_ids_type_mismatch",
  "synthetic",
  "INTEGER id with TEXT toid and the character outlet value: hy() types the pair together, so the edge returns with no warning",
  "I-2")

# Function fixtures: check_hy_graph (algorithms/check_hy_graph.md) -----------

# Three cycles, {9, 12}, {10, 11}, {20, 21, 22}. Each cycle's least identifier
# as text is "12", "10", "20" ("12" < "9" in byte order), so byte order numbers
# them 10, 12, 20 where numeric least would give 9, 10, 20; input order meets 9 first.
tcb <- data.frame(
  id = c(9L, 1L, 22L, 12L, 11L, 20L, 2L, 10L, 21L),
  toid = c(12L, 9L, 20L, 9L, 10L, 21L, 0L, 11L, 22L))

fixture(tcb,
  "two_cycles_byte_order",
  "synthetic",
  "three cycles numbered by byte-least identifier (\"10\" < \"12\" < \"20\"), which differs from numbering by numeric least (9, 10, 20); input order matches neither",
  c("D-8", "D-1", "S-6"))

# A fixed permutation, no seed (D-15). The rows off any cycle (1 -> 9 and
# 2 -> 0) move and the cycle rows keep their relative order, so the returned
# rows, which follow input order (D-14), are the same rows in the same order.
fixture(tcb[c(7, 1, 3, 4, 5, 2, 6, 8, 9), ],
  "two_cycles_byte_order_shuffled",
  "two_cycles_byte_order with rows reordered 7, 1, 3, 4, 5, 2, 6, 8, 9",
  "the same network with the acyclic rows moved: component numbering and returned rows unchanged",
  c("D-1", "D-3", "D-7", "D-8", "D-14"))

fixture(data.frame(
  id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 6L, 7L, 8L),
  toid = c(2L, 3L, 4L, 7L, 5L, 6L, 2L, 7L, 8L, 0L)),
  "flownetwork_cycle",
  "synthetic (tests/testthat/test_check_hy_graph.R \"loop check\", second table)",
  "a four-flowline cycle in a flownetwork (repeated id 1 and 6) with an edge out of the cycle (6 -> 7) that is not returned",
  c("D-8", "I-6"))

# Node 2 splits to ids 2 and 3; three variants of its divergence coding.
dvc <- data.frame(
  id = 1:4,
  toid = c(2L, 4L, 0L, 0L),
  fromnode = c(1L, 2L, 2L, 3L),
  tonode = c(2L, 3L, 4L, 5L),
  divergence = c(0L, 2L, 2L, 0L))

fixture(dvc, "divergence_miscoded",
  "synthetic (test_check_hy_graph.R \"divergence coding problems are found\", no_main)",
  "a divergence at node 2 with no divergence == 1; both members reported")

fixture(within(dvc, {
  divergence <- c(0L, 1L, 2L, 0L)
  divergence_fraction <- c(1, 0.6, 0.2, 1)
}), "divergence_fraction_short",
  "synthetic (test_check_hy_graph.R \"divergence_fraction is checked when present\", short)",
  "divergence_fraction summing to 0.8 at node 2; fraction_tol")

fixture(within(dvc, divergence <- c(0L, 1L, 2L, 0L))[c(1, 2, 4), ],
  "divergence_minor_absent",
  "synthetic (divergence_miscoded with id 2 coded 1 and the minor branch, id 3, removed)",
  "an extract keeping only the main branch of a divergence at node 2; the remaining divergence == 1 is flagged as a split where flow does not split")

# test_check_hy_graph.R migration (M2): the remaining tables of that file.
fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 6L, 7L, 8L, 9L),
  toid = c(2L, 3L, 4L, 9L, 7L, 8L, 9L, 4L)),
  "check_reciprocal_chains",
  "synthetic (test_check_hy_graph.R \"base check_hy_graph\")",
  "two chains joined by a reciprocal pair (4 -> 9, 9 -> 4); ids 4 and 9 reported",
  "D-8")

dvv <- within(dvc, divergence <- c(0L, 1L, 2L, 0L))

fixture(dvv, "divergence_valid",
  "synthetic (test_check_hy_graph.R \"valid divergence coding passes\")",
  "a divergence at node 2 coded main (id 2) and minor (id 3); passes")

fixture(divergence_labels(dvv), "divergence_valid_labels",
  "divergence_valid with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: passes, as divergence_valid does",
  c("I-16", "B-2"))

fixture(data.frame(
  id = 1:4,
  toid = c(2L, 0L, 0L, 0L),
  fromnode = c(1L, 2L, 2L, 2L),
  tonode = 2:5,
  divergence = c(0L, 1L, 2L, 2L)),
  "divergence_fan",
  "synthetic (test_check_hy_graph.R \"valid divergence coding passes\", fan)",
  "a three-way divergence at node 2 with one main and two minor paths; passes")

fixture(within(dvv, divergence[3] <- 0L), "divergence_at_split",
  "synthetic (test_check_hy_graph.R \"divergence coding problems are found\", at_split)",
  "divergence == 0 on a member of a divergence (id 3 at node 2)")

fixture(within(dvv, divergence[4] <- 1L), "divergence_flagged_no_split",
  "synthetic (test_check_hy_graph.R \"divergence coding problems are found\", flagged)",
  "divergence == 1 on a flowline (id 4) whose fromnode does not split")

fixture(within(dvv, divergence[4] <- NA_integer_), "divergence_na",
  "synthetic (test_check_hy_graph.R \"divergence coding problems are found\", na_flag)",
  "a missing divergence value (id 4)")

dvf <- within(dvv, divergence_fraction <- c(1, 0.6, 0.4, 1))

fixture(dvf, "divergence_fraction_valid",
  "synthetic (test_check_hy_graph.R \"divergence_fraction is checked when present\")",
  "divergence_fraction 0.6 and 0.4 at node 2; passes")

fixture(within(dvf, divergence_fraction[3] <- 0.4 + 1e-9), "divergence_fraction_near",
  "synthetic (test_check_hy_graph.R \"divergence_fraction is checked when present\", near)",
  "divergence_fraction summing to 1 + 1e-9 at node 2: within the default fraction_tol, outside 1e-12")

fixture(within(dvf, divergence_fraction[3] <- 1.4), "divergence_fraction_over",
  "synthetic (test_check_hy_graph.R \"divergence_fraction is checked when present\", over)",
  "divergence_fraction 1.4 on id 3: out of range and a bad sum")

fixture(within(dvf, divergence_fraction[2:3] <- c(0, 1)), "divergence_fraction_all_flow",
  "synthetic (test_check_hy_graph.R \"divergence_fraction is checked when present\", all_flow)",
  "a minor path (id 3) with divergence_fraction 1 takes all flow")

fixture(data.frame(
  id = 1:3,
  toid = 0L,
  fromnode = NA_integer_,
  tonode = 1:3,
  divergence = 0L),
  "divergence_na_fromnode",
  "synthetic (test_check_hy_graph.R \"features with no fromnode are not pooled into one node\")",
  "missing fromnode on every row: not grouped as one node")

fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 5L, 5L, 6L),
  toid = c(3L, 5L, 5L, 3L, 4L, 6L, 0L)),
  "loop_check_three_cycle",
  "synthetic (test_check_hy_graph.R \"loop check\", first table)",
  "a three-flowline cycle 3 -> 5 -> 4 -> 3 in a flownetwork (repeated id 5)",
  "D-8")

fixture(data.frame(
  id = c(1L, 1L, 3L, 2L, 4L, 5L),
  toid = c(3L, 2L, 4L, 4L, 5L, 0L)),
  "loop_check_recombine",
  "synthetic (test_check_hy_graph.R \"loop check\", third table)",
  "a divergence (1 -> 3, 1 -> 2) that rejoins at 4; no cycle",
  "D-8")

lpe <- rds("loop")
lpe$toid[!lpe$toid %in% lpe$id] <- ""
lpe$toid[lpe$id == "31325125"] <- ""

fixture(lpe, "loop_outlets",
  "tests/testthat/data/loop.rds with toid outside the table and toid of 31325125 set to \"\" (test_check_hy_graph.R \"big_check\")",
  "character identifier flownetwork with no cycle after the edit; the edit repeats an (id, toid) pair at 31325125, so hy() stops on it (S-6), and no case reads it (D3-87)",
  "D-8")

lp2 <- rds("loop2")
lp2$toid[!lp2$toid %in% lp2$id] <- ""
lp2$toid[lp2$id == "{9C33A204-E0C5-4047-A81E-23647ED06E2A}"] <- ""
lp2$toid[lp2$id == "{99E532FB-6ADD-4DD2-B10F-E0A687590428}"] <- "{0874C471-4F58-471B-B2A0-6140D6332E7D}"
lp2$toid[lp2$id == "{782C5B65-07A0-48BF-9A84-969CEF510DFC}"] <- "{9662E643-E8B7-4B94-B23A-4141E486D5B3}"
lp2$toid[lp2$id == "{2BB601E0-6711-4B5E-92F3-852227D46BE0}"] <- "{B9A43856-3A49-4DF7-8B05-51A26781F539}"
lp2$toid[lp2$id == "{4E7E9D38-373D-4FDA-A920-00EA2AE826EA}"] <- "{B9A43856-3A49-4DF7-8B05-51A26781F539}"
lp2$toid[lp2$id == "{B3F20B3F-9141-4009-8935-4930DE818192}"] <- "{B9A43856-3A49-4DF7-8B05-51A26781F539}"

fixture(dplyr::distinct(lp2), "loop2_repaired",
  "tests/testthat/data/loop2.rds with the test_check_hy_graph.R \"big_check\" toid edits (outlets set to \"\", five toids redirected), then distinct rows",
  "braced GUID flownetwork with its cycles broken",
  "D-8")

# A divergence coding problem beside a cycle: node 10 sends 1 and 4 out, both
# coded 0, and 2 and 3 name each other. With divergence_check the divergence
# rows come back alone and the cycle is not listed (D3-75).
fixture(data.frame(
  id = 1:5,
  toid = c(2L, 3L, 2L, 5L, 0L),
  fromnode = c(10L, 11L, 12L, 10L, 13L),
  divergence = c(0L, 0L, 0L, 0L, 0L)),
  "check_divergence_and_cycle",
  "synthetic",
  "a divergence coding problem (node 10: ids 1 and 4 both coded 0) beside a cycle (2 <-> 3): with divergence_check the divergence rows alone are returned; without it the cycle rows",
  "D-8")

# Function fixtures: sort_network (algorithms/sort_network.md) ---------------

# Three siblings (30, 2, 10) join at 4, which drains to the outlet 5. Row
# order differs from identifier byte order ("10" < "2" < "30").
ssb <- data.frame(
  id = c(30L, 2L, 10L, 4L, 5L),
  toid = c(4L, 4L, 4L, 5L, 0L))

fixture(ssb, "sort_siblings",
  "synthetic; the worked example in algorithms/sort_network.md",
  "three siblings whose row order differs from identifier byte order: input order today, byte order after D-4",
  c("D-4", "D-1", "D-5"))

fixture(ssb[c(5, 2, 4, 3, 1), ], "sort_siblings_permuted",
  "sort_siblings with rows reordered 5, 2, 4, 3, 1",
  "the same network in another row order: sibling order follows the new row order today",
  c("D-1", "D-3", "D-4", "D-5", "D-7", "D-14"))

fixture(data.frame(
  id = c("b", "a", "B", "_c", "o"),
  toid = c("o", "o", "o", "o", "")),
  "sort_siblings_text",
  "synthetic",
  "TEXT siblings whose byte order (B, _c, a, b) differs from row and locale order",
  c("D-4", "D-1", "D-5"))

fixture(data.frame(
  id = c(1L, 1L, 2L, 3L, 4L),
  toid = c(3L, 2L, 4L, 4L, 0L)),
  "sort_flownetwork_divergence",
  "synthetic",
  "a flownetwork divergence (1 -> 3 and 1 -> 2) that rejoins at 4; rows sharing an id in toid order after D-4",
  c("D-4", "I-6"))

fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 6L, 7L, 8L, 9L),
  toid = c(2L, 3L, 4L, 0L, 7L, 8L, 9L, 0L)),
  "sort_two_networks",
  "synthetic (tests/testthat/test_sort_network.R \"get_sorted\")",
  "two independent chains ending at 4 and 9; split and outlets",
  "D-4")

fixture(data.frame(
  id = 1:3,
  toid = c(2L, 3L, 1L)),
  "sort_no_outlet",
  "synthetic",
  "a three-flowline cycle with no outlet: no_outlet warning today, network_cycle after D-8",
  "D-8")

fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 5L, 5L, 6L, 7L),
  toid = c(3L, 4L, 4L, 5L, 6L, 3L, 7L, 0L)),
  "sort_flownetwork_cycle",
  "synthetic (tests/testthat/test_sort_network.R \"loop warning\")",
  "a flownetwork (repeated id 5) holding a cycle 3 -> 4 -> 5 -> 3: no cycle check, flowlines dropped with a warning",
  c("D-8", "I-6"))

sth <- rds("sort_test")
names(sth) <- c("id", "toid")

fixture(sth, "sort_test_hy_names",
  "tests/testthat/data/sort_test.rds with ID renamed id and toNexID renamed toid",
  "hydroloom names on a network with the foreign outlet value -1 and an unmatched toid",
  "I-4")

fixture(data.frame(id = 1:2, toid = c("2", "0")),
  "sort_mixed_types",
  "synthetic",
  "INTEGER id with TEXT toid: type mismatch warning and join failure today; one type after I-2",
  "I-2")

fixture(data.frame(
  id = c(1L, 2L, 2L, 3L, 4L),
  toid = c(2L, 3L, 9L, 0L, 2L)),
  "sort_divergence_leaves",
  "synthetic (hydrology reader H-01)",
  "a divergence at 2 with one branch inside the table (3) and one leaving it (9): 2 is its own start",
  c("I-4", "I-6"))

# sort_divergence_leaves with the diverging flowline relabelled 2 -> 5, so its
# identifier sorts after the outlet's (3) in byte order.
fixture(data.frame(
  id = c(1L, 5L, 5L, 3L, 4L),
  toid = c(5L, 3L, 9L, 0L, 5L)),
  "sort_divergence_leaves_relabelled",
  "sort_divergence_leaves with id 2 relabelled 5",
  "a divergence at 5 with one branch inside the table (3) and one leaving it (9), 5 sorting after the outlet 3: the block of 5 lands below 3",
  c("I-4", "I-6", "D-1", "D-4"))

# 9 diverges to 2 and 3; 2 flows to the outlet 1, 3 to the outlet 4 (D3-216).
fixture(data.frame(
  id = c(9L, 9L, 2L, 3L, 1L, 4L),
  toid = c(2L, 3L, 1L, 4L, 0L, 0L)),
  "sort_outlets_divergence_branch",
  "synthetic (sort_network reader round H-01 probe, D3-216)",
  "outlets naming a diverging flowline (9) and the outlet below only one of its branches (1): the block of 9 lands below 2",
  c("I-4", "I-6", "D-4"))

# 9 drains to the outlet 1; above 9, three braids: 100 diverges to 101 and
# 102, which both flow to 9, and so on up to 300 (SP-04, M5 run 4 unit 4).
fixture(data.frame(
  id = c(1L, 9L, 101L, 102L, 100L, 100L, 201L, 202L, 200L, 200L,
    301L, 302L, 300L, 300L),
  toid = c(0L, 1L, 9L, 9L, 101L, 102L, 100L, 100L, 201L, 202L,
    200L, 200L, 301L, 302L)),
  "sort_braids_nested_outlet",
  "synthetic (M5 run 4 unit 4 SP-04 probe)",
  "outlets naming 1 and 9, which drains to 1, below three braids: 9's walk comes first, and 1's walk visits each braid flowline once",
  c("I-4", "I-6", "D-4"))

# 9 drains through 2 to the outlet 1; above 9, 5 diverges to 9 and to 3,
# which bypasses 9 and rejoins at 2; 6 drains to 5 (M5 run 4 unit 4 H-03).
fixture(data.frame(
  id = c(6L, 5L, 5L, 9L, 3L, 2L, 1L),
  toid = c(5L, 9L, 3L, 2L, 2L, 1L, 0L)),
  "sort_bypass_nested_outlet",
  "synthetic (M5 run 4 unit 4 H-03)",
  "outlets naming 1 and 9, with a divergence above 9 whose branch 3 bypasses 9 and rejoins at 2, between 9 and 1",
  c("I-4", "I-6", "D-4"))

# as sort_bypass_nested_outlet, but 3 drains to the outlet 7, leaving the
# basin of 1 (M5 run 4 unit 4 H-03).
fixture(data.frame(
  id = c(6L, 5L, 5L, 9L, 2L, 1L, 3L, 7L),
  toid = c(5L, 9L, 3L, 2L, 1L, 0L, 7L, 0L)),
  "sort_branch_leaves_outer_basin",
  "synthetic (M5 run 4 unit 4 H-03)",
  "outlets naming 1 and 9, with a divergence above 9 whose branch 3 leaves the basin of 1 for the outlet 7",
  c("I-4", "I-6", "D-4"))

fixture(data.frame(
  id = 1:4,
  toid = c(2L, 3L, 4L, 0L)),
  "sort_chain",
  "synthetic (tests/testthat/test_sort_network.R \"sort order is headwater first, outlet last\")",
  "a four-flowline chain: headwater first, outlet last")

fixture(data.frame(
  id = 1:5,
  toid = c(2L, 3L, 4L, 0L, 3L)),
  "sort_branching",
  "synthetic (tests/testthat/test_sort_network.R \"sort order is headwater first, outlet last\")",
  "two headwaters (1 and 5) joining above the outlet 4",
  "D-4")

fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 6L, 7L, 8L, 9L),
  toid = c(2L, 3L, 4L, 0L, 7L, 8L, 9L, 4L)),
  "sort_joined_chains",
  "synthetic (tests/testthat/test_sort_network.R \"get_sorted\"; sort_two_networks with 9 draining to 4)",
  "a tributary chain (6 to 9) joining a main chain at its outlet 4",
  "D-4")

cho <- rds("coastal")

fixture(cho[order(cho$hydroseq), ], "coastal_hydroseq_order",
  "tests/testthat/data/coastal.rds with rows ordered by hydroseq (tests/testthat/test_sort_network.R \"get_sorted\")",
  "many coastal terminals in hydrosequence row order; split and a single outlet",
  c("I-5", "D-4"))

fixture(data.frame(
  id = c("030300020608", "030300020702", "030300020610", "030300020701", "030300020509",
    "030300020607", "030300020507", "030300020604", "030300020603", "030300020606",
    "030202010801", "030300020605", "030300020602", "030300020503", "030300020601",
    "030202010502", "030202010504", "030202010403", "030202010302", "030202010304",
    "030202010303"),
  toid = c("030300020610", "030300020704", "030300020704", "030300020702", "030300020701",
    "030300020610", "030300020509", "030300020610", "030300020604", "030300020607",
    "030202010803", "030300020610", "030300020604", "030300020506", "030300020604",
    "030202010504", "030202010602", "030202010404", "030202010303", "030202010404",
    "030202010304")),
  "huc12_implicit_outlets",
  "synthetic (tests/testthat/test_sort_network.R \"no stated outlet\"; WBD HUC12 identifiers)",
  "TEXT HUC12 identifiers whose outlets name downstream units absent from the table (implicit-absence outlets)",
  "I-4")

fixture(data.frame(
  id = c("59149125", "59149129", "56784393", "59149189"),
  toid = c("59149189", "59149189", "", ""),
  gnis_id = rep(NA_character_, 4),
  feature_type = c(460L, 336L, 460L, 336L),
  direction = c(709L, 709L, 713L, 713L)),
  "sort_divergence_outlets",
  "synthetic (tests/testthat/test_sort_network.R \"divergences as outlets limit the result\")",
  "TEXT identifiers with two outlets (toid \"\"); split assigns each flowline its outlet",
  c("I-5", "D-4"))

fixture(unique(rds("sort_network_dups")[, c("id", "toid")]),
  "sort_network_dups_distinct",
  "tests/testthat/data/sort_network_dups.rds, distinct id and toid",
  "nextgen wb-/nex- string identifiers without the repeated (id, toid) rows",
  c("I-1", "D-4"))

# Function fixtures: add_topo_sort (algorithms/add_topo_sort.md) -------------

# Outlets 3 and 7; 10 and 9 flow to 2; 2 and 5 flow to 3. Row order differs
# from identifier byte order ("10" < "9", "2" < "5", "3" < "7").
atw <- data.frame(
  id = c(10L, 9L, 2L, 3L, 5L, 7L),
  toid = c(2L, 2L, 3L, 0L, 3L, 0L))

fixture(atw, "add_topo_sort_worked_example",
  "synthetic; the worked example in algorithms/add_topo_sort.md",
  "siblings and two outlets whose row order differs from identifier byte order: both in identifier byte order (D-4)",
  c("D-4", "D-1"))

fixture(atw[rev(seq_len(nrow(atw))), ], "add_topo_sort_worked_example_reversed",
  "add_topo_sort_worked_example with rows in reverse order",
  "the same network in another row order: the same output as the worked example (D-7)",
  c("D-1", "D-3", "D-4", "D-7", "D-14"))

fixture(data.frame(
  id = c("a", "B", "_c", "d"),
  toid = c("d", "d", "d", "")),
  "add_topo_sort_collation",
  "synthetic",
  "TEXT siblings whose byte order (B, _c, a) differs from row and locale order",
  c("D-4", "D-1"))

fixture(data.frame(
  id = c(
    8316857L, 8323683L, 8323693L, 8323713L, 8317381L, 8317555L, 8317415L,
    8317403L, 8317409L, 8323701L, 8317397L, 8323681L, 8317385L, 8317547L,
    8323689L, 8317411L, 8316869L, 8317405L, 8316827L, 8317549L, 8323687L,
    8323685L, 8323711L, 8317551L, 8316843L, 8317545L, 8317383L, 8316851L,
    8317391L, 8316865L, 8317407L, 8317401L, 8323705L, 8317399L, 8323707L,
    8323703L, 8317387L, 8317393L, 8323695L, 8317389L, 8323699L, 8316855L,
    8323691L, 8316825L, 8317379L),
  divergence = rep(
    c(0L, 2L, 0L, 2L, 0L, 1L, 0L, 1L, 0L, 2L, 0L, 2L, 0L, 1L, 0L, 2L, 0L, 1L, 0L),
    c(2L, 2L, 4L, 1L, 2L, 3L, 3L, 1L, 5L, 1L, 1L, 1L, 7L, 1L, 3L, 1L, 1L, 1L, 5L)),
  fromnode = c(
    10035895, 10036484, 10036483, 10035994, 10035985, 10036070, 10036002,
    10035996, 10035997, 10036493, 10035993, 10036483, 10035987, 10036066,
    10036487, 10036000, 10035899, 10035997, 10111342, 10036067, 10036486,
    10036485, 10036498, 10036066, 10035889, 10035987, 10035986, 10111345,
    10035990, 10111346, 10035998, 10035995, 10036495, 10035994, 10036496,
    10036494, 10035988, 10035989, 10036490, 10035989, 10036492, 10035894,
    10036488, 10111341, 10035984),
  tonode = c(
    10036484, 10036493, 10035895, 10036483, 10036070, 10036066, 10036001,
    10035997, 10036002, 10035996, 10036493, 10035993, 10036487, 10035987,
    10035988, 10036002, 10036000, 10035899, 10036067, 10035985, 10036485,
    10035988, 10036486, 10036498, 10035986, 10035889, 10036487, 10035990,
    10036490, 10035998, 10036496, 10035996, 10036496, 10036494, 10035995,
    10036495, 10035989, 10036490, 10035994, 10036492, 10035894, 10036488,
    10035993, 10035984, 10036070)),
  "add_topo_sort_diversions",
  "synthetic (tests/testthat/test_sort_network.R \"add_topo_sort deals with diversions\"; NHDPlusV2 identifiers)",
  "node topology with several minor paths: topo_sort decreases downstream along both the main and the minor path",
  "I-6")

# Function fixtures: navigate_network_dfs (algorithms/navigate_network_dfs.md)

# Flowline 1 divides into 10 and 9, which join at the outlet 4. Row order
# (10 before 9) differs from identifier byte order ("10" < "9") only in the
# permuted copy.
dft <- data.frame(
  id = c(1L, 1L, 10L, 9L, 4L),
  toid = c(10L, 9L, 4L, 4L, 0L))

fixture(dft, "dfs_tie",
  "synthetic; the worked example in algorithms/navigate_network_dfs.md",
  "a divergence at 1 (to 10 and 9) rejoining at the outlet 4: siblings in identifier byte order, 10 before 9 (D-6)",
  c("D-5", "D-6", "D-7", "D-1"))

fixture(dft[c(2, 1, 4, 3, 5), ], "dfs_tie_permuted",
  "dfs_tie with the rows of 1 swapped and the rows of 10 and 9 swapped",
  "the same network in another row order: the walk and path split are unchanged (D-7)",
  c("D-1", "D-3", "D-5", "D-6", "D-7"))

fixture(data.frame(
  id = c(2L, 3L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L),
  toid = c(3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 0L, 0L)),
  "dfs_two_outlets",
  "synthetic (tests/testthat/test_navigate_network_dfs.R \"total div\")",
  "a divergence at 3 (to 4 and 5) whose branches reach separate outlets 10 and 9: path split at an outlet, reset, repeated and visited starts",
  "D-6")

fixture(data.frame(
  id = c(2L, 3L, 3L, 4L, 5L, 6L, 7L, 8L, 9L),
  toid = c(3L, 4L, 5L, 6L, 7L, 8L, 8L, 9L, 0L)),
  "dfs_rejoin",
  "synthetic (tests/testthat/test_navigate_network_dfs.R \"super basic\")",
  "a divergence at 3 (to 4 and 5) whose branches rejoin at 8 above the outlet 9: the minor path ends where it rejoins",
  "D-6")

# Built with the package source in the checkout, loaded only when selected.
nnd <- if (build("new_hope_toids_not_dendritic")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  out <- suppressWarnings(add_toids(hy(nh), return_dendritic = FALSE))
  out <- sf::st_drop_geometry(out)
  data.frame(id = as.integer(out$id), toid = as.integer(out$toid))
}

fixture(nnd, "new_hope_toids_not_dendritic",
  "new_hope fixture through hy() and add_toids(return_dendritic = FALSE) (R 1.3.0); columns id, toid (tests/testthat/test_navigate_network_dfs.R \"real data\")",
  "an id, toid edge list with every downstream connection kept and no main flags; frame and index-id navigation routes",
  "I-6")

# Built with the package source in the checkout, loaded only when selected.
nfn <- if (build("new_hope_flownetwork")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  out <- as.data.frame(to_flownetwork(nh))[, c("id", "toid", "upmain", "downmain")]
  out$toid <- as.integer(out$toid)
  out
}

fixture(nfn, "new_hope_flownetwork",
  "new_hope fixture through to_flownetwork() (R 1.3.0); columns id, toid, upmain, downmain",
  "a flownetwork with upmain and downmain at every divergence and confluence; main-path navigation",
  "I-6")

# Built with the package source in the checkout, loaded only when selected.
nut <- if (build("new_hope_ut_8894172")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  nh[nh$COMID %in% navigate_hydro_network(nh, start = "8894172", mode = "UT"), ]
}

fixture(nut, "new_hope_ut_8894172",
  "new_hope fixture rows upstream of COMID 8894172 (navigate_hydro_network mode UT; tests/testthat/test_sort_network.R \"non-dendritic issues\")",
  "a New Hope subset with divergences that rejoin below a common upstream flowline",
  "I-6")

fixture(data.frame(
  id = c(1L, 2L, 2L, 3L, 4L),
  toid = c(2L, 9L, 3L, 0L, 2L)),
  "sort_divergence_leaves_permuted",
  "sort_divergence_leaves with the two rows of 2 swapped",
  "the connection leaving the table (2 -> 9) before the one inside it (2 -> 3): the walk and path split are unchanged (D-7)",
  c("I-4", "D-7"))

# Function fixtures: to_flownetwork (algorithms/to_flownetwork.md) -----------

# add_toids_worked_example with levelpath, named for the most downstream
# flowline on each path: the main path 1, 2, 4, 6 is levelpath 6 and the
# minor path 3, 5, which rejoins at 6, is levelpath 5.
tfw <- data.frame(
  id = 1:6,
  fromnode = c(10L, 20L, 20L, 30L, 40L, 50L),
  tonode = c(20L, 30L, 40L, 50L, 50L, 60L),
  divergence = c(0L, 1L, 2L, 0L, 0L, 0L),
  levelpath = c(6L, 6L, 5L, 6L, 5L, 6L))

fixture(tfw, "to_flownetwork_worked_example",
  "synthetic; the worked example in algorithms/to_flownetwork.md (add_toids_worked_example with levelpath)",
  "a node table with a divergence at node 20 (main 2, minor 3) rejoining at node 50: downmain FALSE on 1 -> 3, upmain FALSE on 5 -> 6")

fixture(divergence_labels(tfw), "to_flownetwork_divergence_labels",
  "to_flownetwork_worked_example with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: the rows of the worked example",
  c("I-16", "B-2"))

# The add_toids_worked_example_shuffled permutation, no seed (D-15).
fixture(tfw[c(5, 3, 6, 1, 4, 2), ], "to_flownetwork_worked_example_shuffled",
  "to_flownetwork_worked_example with rows reordered 5, 3, 6, 1, 4, 2",
  "the same network in another row order: the same rows and flags, in the new input order, 1 -> 3 before 1 -> 2",
  c("D-7", "D-14", "D-15"))

fixture(tfw[1, ], "to_flownetwork_single_flowline",
  "first row of to_flownetwork_worked_example",
  "S-6 single-row network on the node route: one terminal row, upmain FALSE, downmain TRUE",
  c("S-6", "I-4"))

fixture(tfw[0, ], "to_flownetwork_zero_rows",
  "to_flownetwork_worked_example with no rows",
  "I-11 zero rows on the node route: id, toid, upmain, downmain typed with no rows",
  "I-11")

fixture(tfw[-3, ], "to_flownetwork_node_minor_absent",
  "to_flownetwork_worked_example without the minor path 3",
  "a divergence whose minor branch is not in the node table: 1 has one connection, to 2, and it is the main path")

fixture(tfw[-2, ], "to_flownetwork_node_main_absent",
  "to_flownetwork_worked_example without the main path 2",
  "a divergence whose main branch is not in the node table: 1 has one connection, to the minor path 3, with downmain FALSE")

fixture(within(tfw, divergence[3] <- 1L), "to_flownetwork_two_main_paths",
  "to_flownetwork_worked_example with id 3 divergence 1",
  "a split with two downstream flowlines coded other than 2: raises downmain_divergence_conflict naming 2 and 3")

fixture(within(tfw, levelpath[5] <- 6L), "to_flownetwork_two_upmain",
  "to_flownetwork_worked_example with id 5 levelpath 6",
  "a confluence at node 50 where both upstream flowlines carry the downstream levelpath: raises upmain_levelpath_conflict naming 4 and 5")

fixture(within(tfw, levelpath[3] <- NA_integer_), "to_flownetwork_levelpath_missing",
  "to_flownetwork_worked_example with id 3 levelpath missing",
  "a missing levelpath at both ends of connections inside the table: raises levelpath_missing naming 3",
  "I-9")

fixture(within(tfw, divergence[3] <- NA_integer_), "to_flownetwork_divergence_missing",
  "to_flownetwork_worked_example with id 3 divergence missing",
  "a missing divergence on the downstream flowline of a connection inside the table: raises flownetwork_divergence_missing naming 3",
  "I-9")

# The worked example as an id, toid edge list with every downstream
# connection kept; divergence and levelpath on every row of a flowline.
tfe <- data.frame(
  id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L),
  toid = c(2L, 3L, 4L, 5L, 6L, 6L, 0L),
  divergence = c(0L, 0L, 1L, 2L, 0L, 0L, 0L),
  levelpath = c(6L, 6L, 6L, 5L, 6L, 5L, 6L))

fixture(tfe, "to_flownetwork_edge_list",
  "to_flownetwork_worked_example as an id, toid edge list with divergence and levelpath",
  "a flownetwork input: the same rows and flags as the node route",
  "I-6")

# The rows of 1 apart, 1 -> 3 before 1 -> 2, and no row in identifier order.
fixture(tfe[c(5, 2, 4, 7, 1, 3, 6), ], "to_flownetwork_edge_list_shuffled",
  "to_flownetwork_edge_list with rows reordered 5, 2, 4, 7, 1, 3, 6",
  "the flownetwork route in another row order: output rows are the input rows in input order, 1 -> 3 before 1 -> 2",
  c("D-7", "D-14"))

fixture(tfe[tfe$id == 1, ], "to_flownetwork_both_leave",
  "the two rows of 1 in to_flownetwork_edge_list, so 1 -> 2 and 1 -> 3 both leave the table",
  "a flowline with two connections leaving the table and none inside: both downmain FALSE, no stop",
  c("I-4", "I-6"))

fixture(tfe[tfe$id != 3, ], "to_flownetwork_minor_leaves",
  "to_flownetwork_edge_list without the row of the minor path 3, so 1 -> 3 leaves the table",
  "a divergence whose minor branch leaves the table: 1 -> 2 is the main path, 1 -> 3 is not",
  c("I-4", "I-6"))

fixture(tfe[tfe$id != 2, ], "to_flownetwork_main_leaves",
  "to_flownetwork_edge_list without the row of the main path 2, so 1 -> 2 leaves the table",
  "a divergence whose main branch leaves the table: 1 -> 3 is coded 2, so 1 -> 2 is the main path",
  c("I-4", "I-6"))

fixture(within(tfe, levelpath[2] <- 5L), "to_flownetwork_attribute_inconsistent",
  "to_flownetwork_edge_list with levelpath 5 on the second row of 1",
  "the two rows of 1 disagree in levelpath: raises flownetwork_attribute_inconsistent naming 1",
  "I-6")

fixture(tfe[, c("id", "toid", "divergence")], "to_flownetwork_edge_list_no_levelpath",
  "to_flownetwork_edge_list without levelpath",
  "a flownetwork with divergence and no levelpath: raises flownetwork_levelpath_required",
  "I-6")

# The worked example's main-path toid, one downstream flowline per flowline.
tfd <- data.frame(
  id = 1:6,
  toid = c(2L, 4L, 5L, 6L, 6L, 0L),
  divergence = c(0L, 1L, 2L, 0L, 0L, 0L),
  levelpath = c(6L, 6L, 5L, 6L, 5L, 6L))

fixture(tfd,
  "to_flownetwork_dendritic_toid",
  "to_flownetwork_worked_example with the dendritic toid add_toids() builds",
  "a dendritic toid with divergence and levelpath: warns toid_dendritic; 1 -> 3 is absent, so every downmain is TRUE")

fixture(tfd[c(5, 3, 6, 1, 4, 2), ], "to_flownetwork_dendritic_toid_shuffled",
  "to_flownetwork_dendritic_toid with rows reordered 5, 3, 6, 1, 4, 2",
  "the hy_topo route in another row order: output rows are the input rows in input order",
  c("D-7", "D-14"))

# Function fixtures: make_node_topology (algorithms/make_node_topology.md) ---

# The to_flownetwork worked example's dendritic toid without divergence and
# levelpath: 1 drains to the main path 2; the minor path 3 is a headwater.
mnt <- tfd[, c("id", "toid")]

fixture(mnt, "make_node_topology_worked_example",
  "synthetic; the worked example in algorithms/make_node_topology.md (to_flownetwork_dendritic_toid, id and toid only)",
  "a dendritic toid: fromnode numbered by sort_network() position, the outlet's tonode one past the last fromnode")

# The to_flownetwork_worked_example_shuffled permutation, no seed (D-15).
fixture(mnt[c(5, 3, 6, 1, 4, 2), ], "make_node_topology_worked_example_shuffled",
  "make_node_topology_worked_example with rows reordered 5, 3, 6, 1, 4, 2",
  "the same network in another row order: the same rows, nodes, and row order, since the dendritic route returns sort_network() order",
  c("D-7", "D-14", "D-15"))

fixture(data.frame(id = 1L, toid = 3L), "make_node_topology_add_div",
  "synthetic; second table for make_node_topology_worked_example (the diverted connection 1 -> 3)",
  "an add_div table: 3 starts at the node where 1 ends, divergence 2 on 3 and 1 on 2")

# add_div rows with one flowline outside the worked example (99, no id).
fixture(data.frame(id = 99L, toid = 3L), "make_node_topology_add_div_upstream_outside",
  "synthetic; second table for make_node_topology_worked_example (99 -> 3, 99 not in the table)",
  "an add_div row whose upstream flowline is not in the table: 3 keeps its fromnode and still gets divergence 2",
  "I-4")

fixture(data.frame(id = 1L, toid = 99L), "make_node_topology_add_div_downstream_outside",
  "synthetic; second table for make_node_topology_worked_example (1 -> 99, 99 not in the table)",
  "an add_div row whose downstream flowline is not in the table: no node changes, and 2, the toid of 1, still gets divergence 1",
  "I-4")

fixture(data.frame(id = 1:3, toid = 0L), "make_node_topology_no_connections",
  "synthetic",
  "no connections, every toid outside the table: each flowline starts and ends at a node of its own, and no two share a number",
  "I-4")

fixture(within(mnt, divergence <- 0L), "make_node_topology_worked_example_divergence",
  "make_node_topology_worked_example with divergence 0 on every flowline",
  "an input divergence that the add_div table replaces: 1 on 2 and 2 on 3 where the input has 0")

# The worked example as lines, and the edge list as lines whose second row of
# 1 carries another line, so the first row's geometry is the one kept.
mnt_lines <- list(c(0, 3000, 0, 2000), c(0, 2000, 0, 1000), c(1000, 3000, 1000, 2000),
  c(0, 1000, 500, 0), c(1000, 2000, 500, 0), c(500, 0, 500, -1000))

fixture(sf::st_sf(mnt, geom = lines_5070(mnt_lines)), "make_node_topology_worked_example_lines",
  "make_node_topology_worked_example with a line per flowline",
  "geometry passes through on the dendritic route, one line per flowline")

fixture(sf::st_sf(tfe[, c("id", "toid")],
  geom = lines_5070(c(mnt_lines[1], list(c(0, 3000, 1000, 3000)), mnt_lines[2:6]))),
  "make_node_topology_edge_list_lines",
  "to_flownetwork_edge_list (id and toid) with a line per row; the second row of 1 a different line",
  "geometry with add_div = TRUE: each flowline keeps the line of its first row",
  "I-6")

fixture(data.frame(id = 1L, toid = 0L), "make_node_topology_single_flowline",
  "synthetic",
  "S-6 single-row network: fromnode 1 and tonode 2 on the dendritic route; tonode 1 and fromnode 2 with add_div = TRUE",
  c("S-6", "I-4"))

fixture(mnt[0, ], "make_node_topology_zero_rows",
  "make_node_topology_worked_example with no rows",
  "I-11 zero rows on every route: fromnode and tonode typed with no rows; also an empty add_div table",
  "I-11")

# Identifiers whose byte order (10, 2, 9) and numeric order (2, 9, 10)
# disagree: 9 and 2 drain to 10, an outlet.
fixture(data.frame(id = c(9L, 10L, 2L), toid = c(10L, 0L, 10L)),
  "make_node_topology_byte_order",
  "synthetic",
  "node numbers with add_div = TRUE follow identifier byte order, not numeric order: 10 ends at node 1, 2 and 9 at node 2, headwaters 2 and 9 start at 3 and 4",
  c("D-1", "D-7"))

fixture(data.frame(id = c("1", "2", "3", "4"), toid = c("2", "3", "", "")),
  "make_node_topology_two_outlets",
  "synthetic (tests/testthat/test_make_node_topology.R \"terminal tonodes do not collide with fromnodes\")",
  "two outlets, 3 below 1 -> 2 and the lone 4: each outlet ends at a node no flowline starts at",
  "I-4")

# A node with two flowlines draining to it and two leaving it, from GUID
# identifiers holding the "-" the node key must not split on.
fixture(data.frame(
  id = c("{D08E57F9-54FB-4565-9F12-36B7BA864674}", "3fbc6c54-634d-425d-a109-81b27b1cdaf0",
    "{22DFB1D5-7181-49E2-B764-0B8536180297}", "{22DFB1D5-7181-49E2-B764-0B8536180297}",
    "ba3da26d-7e1a-472f-95dd-4b1d1e73f5f8", "ba3da26d-7e1a-472f-95dd-4b1d1e73f5f8"),
  toid = c("3fbc6c54-634d-425d-a109-81b27b1cdaf0", "5e09c754-23e6-4ac7-b8e8-3c21efb05f0d",
    "{D08E57F9-54FB-4565-9F12-36B7BA864674}", "d0b1d83c-b184-42a1-bd94-b3f92f9f6621",
    "d0b1d83c-b184-42a1-bd94-b3f92f9f6621", "{D08E57F9-54FB-4565-9F12-36B7BA864674}")),
  "make_node_topology_shared_node",
  "synthetic (tests/testthat/test_make_node_topology.R \"no duplicates in nodes\")",
  "a flownetwork where two flowlines (22DF, ba3d) both drain to D08E and to d0b1, outside the table: they end at one node, and each flowline has one row",
  c("I-4", "I-6"))

fixture(data.frame(id = c(1L, 2L, 2L, 3L, 4L), toid = c(3L, 3L, 4L, 0L, 0L)),
  "make_node_topology_unrepresentable",
  "synthetic",
  "1 drains to 3 and 2 drains to 3 and 4: no node table holds both without adding 1 -> 4; raises node_topology_unrepresentable naming 3",
  "I-6")

# The worked example with 7 draining to the minor path 3, so 3 would start
# both where 7 ends and where 1 ends.
fixture(rbind(mnt, data.frame(id = 7L, toid = 3L)),
  "make_node_topology_add_div_conflict",
  "make_node_topology_worked_example with a seventh flowline draining to 3",
  "with add_div 1 -> 3, 3 has upstream flowlines ending at two nodes: raises add_div_unrepresentable naming 3")

# The worked example with 7 joining 1 at the head of 2, so with add_div 1 -> 3
# alone the point 3 would start at is also where 7 ends.
fixture(rbind(mnt, data.frame(id = 7L, toid = 2L)),
  "make_node_topology_add_div_confluence",
  "make_node_topology_worked_example with a seventh flowline draining to 2",
  "with add_div 1 -> 3 and not 7 -> 3, starting 3 where 1 ends would connect 7 to 3: raises add_div_unrepresentable naming 3")

# Built with the package source in the checkout, loaded only when selected.
mnh <- if (build("make_node_topology_new_hope")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  out <- sf::st_drop_geometry(add_toids(hy(nh)))
  data.frame(id = as.integer(out$id), toid = as.integer(out$toid))
}

fixture(mnh, "make_node_topology_new_hope",
  "new_hope fixture through hy() and add_toids(); columns id, toid",
  "the dendritic toid of the real network: one node per flowline start and one past them for the outlet")

mnd <- if (build("make_node_topology_new_hope_add_div")) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  h <- hy(nh)
  out <- sf::st_drop_geometry(add_toids(h, return_dendritic = FALSE))
  out <- out[out$toid %in% h$id[h$divergence == 2], ]
  data.frame(id = as.integer(out$id), toid = as.integer(out$toid))
}

fixture(mnd, "make_node_topology_new_hope_add_div",
  "new_hope fixture through hy() and add_toids(return_dendritic = FALSE), the connections into flowlines with divergence 2; second table for make_node_topology_new_hope",
  "the diverted connections of the real network (roxygen example of make_node_topology)")

# Function fixtures: subset_network (algorithms/subset_network.md) ---------

# The worked example: 1 divides at node 20 into the main path 2 and the minor
# path 3; 2 and the tributary 4 join at node 30 above the outlet 5; 6 is
# below 5; the minor path runs 3 -> 7 -> 9, a closed basin whose sink 9 also
# receives the tributary 8; 10 is unconnected. divergence is NHDPlus coding,
# carried and not read.
snw <- data.frame(
  id = 1:10,
  fromnode = c(10L, 20L, 20L, 25L, 30L, 50L, 40L, 45L, 70L, 90L),
  tonode = c(20L, 30L, 40L, 30L, 50L, 60L, 70L, 70L, 80L, 95L),
  divergence = c(0L, 1L, 2L, 0L, 0L, 0L, 0L, 0L, 0L, 0L))

fixture(snw, "subset_network_worked_example",
  "synthetic; the worked example in algorithms/subset_network.md",
  "outlet 5: upstream 1, 2, 4, 5; the minor path 3 leaves at node 20, so the closed basin 3, 7, 8, 9 it drains to is added; 6, below 5, and the unconnected 10 are not",
  "I-4")

# A fixed permutation, no seed (D-15).
fixture(snw[c(7, 2, 10, 5, 1, 9, 3, 6, 8, 4), ], "subset_network_worked_example_shuffled",
  "subset_network_worked_example with rows reordered 7, 2, 10, 5, 1, 9, 3, 6, 8, 4",
  "the same network in another row order: the same flowlines, returned in input row order",
  c("D-7", "D-14", "D-15"))

fixture(snw[, c("id", "fromnode", "tonode")], "subset_network_no_divergence",
  "subset_network_worked_example without divergence",
  "a node table without divergence: the same subset, since divergence is not read")

# The dendritic toid add_toids() builds, and the edge list that keeps 1 -> 3.
snw_toid <- c(2L, 5L, 7L, 5L, 6L, 0L, 9L, 9L, 0L, 0L)

fixture(cbind(snw[, "id", drop = FALSE], toid = snw_toid, snw[, -1]), "subset_network_toid",
  "subset_network_worked_example with the dendritic toid add_toids() builds",
  "a toid table carrying fromnode and tonode (hy_topo): walked on its toid, the missed pass on its nodes; toid returned as it arrives",
  "I-4")

fixture(within(cbind(snw[, "id", drop = FALSE], toid = snw_toid, snw[, -1]), {
  toid[9] <- NA
  toid[6] <- -1L
  toid[10] <- 999L
}), "subset_network_toid_terminals",
  "subset_network_toid with the terminals 9, 6, and 10 marked by NA, -1, and 999",
  "terminals found by a toid outside id whatever its value: the subset of subset_network_toid",
  c("I-4", "I-5"))

fixture(cbind(snw[c(1, 1:10), "id", drop = FALSE], toid = c(2L, 3L, snw_toid[-1]),
  snw[c(1, 1:10), -1]), "subset_network_flownetwork",
  "subset_network_worked_example as an edge list keeping 1 -> 3, fromnode and tonode on every row",
  "a flownetwork carrying fromnode and tonode: walked on its toid; every row of a kept flowline returned",
  "I-6")

# Rows ordered so that, with outlets 5 and 10, R 1.3.0 compared 6's fromnode
# with the tonode of 10 and took 6 for a missed diversion.
fixture(snw[c(2, 6, 1, 3, 4, 5, 7, 8, 9, 10), ], "subset_network_two_outlets",
  "subset_network_worked_example with rows reordered 2, 6, 1, 3, 4, 5, 7, 8, 9, 10",
  "outlets 5 and 10: the union of the subsets each returns alone; 6, starting where 5 ends, stays out")

fixture(within(snw, tonode[7] <- 50L), "subset_network_intersecting",
  "subset_network_worked_example with 7 ending at node 50, the head of 6",
  "the minor path 3 -> 7 rejoins below the outlet 5, at 6, the terminal its downstream walk reaches: the basin above 6 is added, 6 included")

fixture(rbind(within(snw, tonode[8] <- 72L),
  data.frame(id = 11:12, fromnode = c(72L, 72L), tonode = c(70L, 99L), divergence = c(1L, 2L))),
  "subset_network_second_pass",
  "subset_network_worked_example with 8 dividing at node 72 into 11, to the sink, and 12, to its own terminal",
  "a second missed pass: 12 leaves 8, which only the first pass added; 12 is added on the second",
  "I-4")

fixture(snw[0, ], "subset_network_zero_rows",
  "subset_network_worked_example with no rows",
  "I-11 zero rows: with no outlet, zero rows typed; with an outlet, outlet_not_in_network",
  "I-11")

fixture(snw[c(1, 1:10), ], "subset_network_repeated_row",
  "subset_network_worked_example with the row of 1 repeated",
  "a node table that repeats an id has no representation but hy: needs_node_topology")

fixture(data.frame(id = 1:3, fromnode = c(10L, 20L, 20L), tonode = c(20L, 10L, 30L)),
  "subset_network_cycle",
  "synthetic",
  "1 and 2 drain into each other through nodes 10 and 20: network_cycle",
  "D-8")

snw_lines <- list(c(0, 4000, 0, 3000), c(0, 3000, 0, 2000), c(0, 3000, 1000, 3000),
  c(-1000, 2000, 0, 2000), c(0, 2000, 0, 1000), c(0, 1000, 0, 0), c(1000, 3000, 2000, 3000),
  c(2000, 4000, 2000, 3000), c(2000, 3000, 3000, 3000), c(5000, 0, 6000, 0))

fixture(sf::st_sf(snw, geom = lines_5070(snw_lines)), "subset_network_lines",
  "subset_network_worked_example with a line per flowline",
  "geometry passes through: each kept flowline keeps its line")

# The flownetwork as lines, the second row of 1 a different line.
fixture(sf::st_sf(cbind(snw[c(1, 1:10), "id", drop = FALSE], toid = c(2L, 3L, snw_toid[-1]),
  snw[c(1, 1:10), -1]), geom = lines_5070(c(snw_lines[1], list(c(0, 4000, 1000, 4000)),
  snw_lines[2:10]))),
  "subset_network_flownetwork_lines",
  "subset_network_flownetwork with a line per row; the second row of 1 a different line",
  "geometry on a flownetwork: every row of a kept flowline takes the line of its first row",
  "I-6")

# The sink 9 with no tonode and the unconnected 10 with no fromnode.
fixture(within(snw, {
  tonode[9] <- NA
  fromnode[10] <- NA
}), "subset_network_missing_node",
  "subset_network_worked_example with tonode of 9 and fromnode of 10 missing",
  "a missing tonode ends at no node and a missing fromnode starts at none: 10 is not taken for a missed diversion below 9",
  "I-4")

fixture(data.frame(id = as.integer(nh$COMID), fromnode = as.integer(nh$FromNode),
  tonode = as.integer(nh$ToNode), divergence = as.integer(nh$Divergence)),
  "subset_network_new_hope",
  "new_hope fixture COMID, FromNode, ToNode, Divergence as id, fromnode, tonode, divergence",
  "the real network: 8893420 (roxygen example) has no missed diversion; above 8894322 a minor path leaves and rejoins below it, so the whole network is returned")

# Function fixtures: get_bridge_flowlines (algorithms/get_bridge_flowlines.md)

# The worked example, a flownetwork: 1 divides into the main path 2 and the
# minor path 6; 2 and the tributary 3 join above 4; the minor path 6 -> 7
# rejoins at the head of the outlet 5. 2, 4, 6, 7 form the loop the
# divergence and its rejoining make; 1, 3, and 5 are bridges.
gbf <- data.frame(
  id = c(1L, 1L, 2L, 3L, 4L, 6L, 7L, 5L),
  toid = c(2L, 6L, 4L, 4L, 5L, 7L, 5L, 0L))

fixture(gbf, "get_bridge_flowlines_worked_example",
  "synthetic; the worked example in algorithms/get_bridge_flowlines.md (tests/testthat/test_get_bridges.R \"divergence near outlet\")",
  "a divergence at 1 rejoining at the head of 5: the loop 2, 4, 6, 7 holds no bridge; 1, 3, 5 are bridges",
  "I-6")

# A fixed permutation, no seed (D-15).
fixture(gbf[c(8, 7, 4, 1, 5, 3, 6, 2), ], "get_bridge_flowlines_worked_example_shuffled",
  "get_bridge_flowlines_worked_example with rows reordered 8, 7, 4, 1, 5, 3, 6, 2",
  "the same bridges, returned in order of each flowline's first row: 5, 3, 1",
  c("D-7", "D-14", "D-15"))

gbf_lines <- list(c(0, 4000, 0, 3000), c(0, 4000, 1000, 3000), c(0, 3000, 0, 2000),
  c(-1000, 3000, 0, 2000), c(0, 2000, 0, 1000), c(1000, 3000, 1000, 2000),
  c(1000, 2000, 0, 1000), c(0, 1000, 0, 0))

fixture(sf::st_sf(gbf, geom = lines_5070(gbf_lines)), "get_bridge_flowlines_lines",
  "get_bridge_flowlines_worked_example with a line per row; the two rows of 1 carry different lines",
  "geometry is not read: the bridges of the worked example, 1, 3, 5",
  "I-6")

fixture(data.frame(id = 1:9, toid = c(2L, 3L, 4L, 5L, 0L, 7L, 8L, 9L, 4L)),
  "get_bridge_flowlines_dendritic",
  "synthetic (roxygen example of get_bridge_flowlines; tests/testthat/test_get_bridges.R \"dendritic tree\")",
  "a dendritic toid, two branches joining at 4: every flowline is a bridge",
  "I-4")

fixture(data.frame(id = c("A", "B", "C", "D", "E"), toid = c("B", "C", "D", "E", "")),
  "get_bridge_flowlines_character",
  "synthetic (tests/testthat/test_get_bridges.R \"character ids\")",
  "TEXT identifiers, a chain to the outlet E marked \"\": every flowline is a bridge",
  c("I-1", "I-4"))

fixture(data.frame(id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L), toid = c(2L, 3L, 4L, 4L, 0L, 6L, 0L)),
  "get_bridge_flowlines_two_networks",
  "synthetic",
  "two unconnected networks, a braid 1 -> {2, 3} -> 4 and a chain 5 -> 6: the bridges of each, 1, 4, 5, 6",
  "I-6")

fixture(data.frame(id = c("hw", "hw", "hw", "A", "B", "C", "t1", "t2", "t3"),
  toid = c("A", "B", "C", "t1", "t2", "t3", "", "", "")),
  "get_bridge_flowlines_terminals",
  "synthetic (tests/testthat/test_get_bridges.R \"independent terminals do not collapse\"), as an id, toid edge list",
  "hw divides into A, B, C, each draining to its own terminal t1, t2, t3: terminals end at junctions of their own, so all seven are bridges",
  c("I-4", "I-6"))

fixture(data.frame(id = c(1L, 1L, 2L), toid = c(1L, 2L, 0L)),
  "get_bridge_flowlines_self_loop",
  "synthetic",
  "1 drains to itself and to 2: a flowline starting and ending at one junction is never a bridge; 2 is",
  "I-6")

fixture(data.frame(id = integer(), toid = integer()),
  "get_bridge_flowlines_zero_rows",
  "synthetic",
  "I-11 zero rows: zero identifiers, typed",
  "I-11")

fixture(data.frame(id = c(1L, 2L, 2L, 3L, 4L), toid = c(3L, 3L, 4L, 0L, 0L)),
  "get_bridge_flowlines_unrepresentable",
  "synthetic",
  "1 and 2 drain to 3, and 2 also to 4: no junction can start 3 (bridge_junctions_unrepresentable, naming 3)",
  "I-6")

fixture(data.frame(id = 1:5, fromnode = c(1L, 2L, 3L, 2L, 4L), tonode = c(2L, 3L, 5L, 4L, 3L)),
  "get_bridge_flowlines_nodes",
  "synthetic (tests/testthat/test_get_bridges.R \"hy_node auto-converts via flownetwork\")",
  "a node table without divergence: 2 and 4 leave node 2 and rejoin at node 3, so 2, 4, 5 are a loop; 1 and 3 are bridges, with the node_to_flownetwork_no_main warning")

fixture(data.frame(id = 1:4, fromnode = c(1L, 1L, 2L, 2L), tonode = c(2L, 2L, 3L, 3L)),
  "get_bridge_flowlines_nodes_shared_ends",
  "synthetic",
  "a node table whose headwaters 1, 2 share both nodes and whose outlets 3, 4 share both nodes: junctions are rebuilt from toid, where each headwater starts and each outlet ends at its own, so all four are bridges")

# Function fixtures: add_levelpaths (algorithms/add_levelpaths.md) -----------

alw <- data.frame(id = c(1L, 2L, 3L, 4L, 5L, 7L, 6L), toid = c(3L, 3L, 6L, 6L, 4L, 4L, 0L),
  name = c("A", " ", "A", "B", " ", "C", "A"), weight = c(1, 4, 6, 3, 2, 1, 10))

fixture(alw, "add_levelpaths_worked_example",
  "synthetic; the worked example in algorithms/add_levelpaths.md",
  "a name match beats a heavier unnamed flowline at 3, a name beats no name at 4 (C over a heavier unnamed 5), and the downstream name decides at 6",
  "D-11")

fixture(alw[7:1, ], "add_levelpaths_worked_example_shuffled",
  "add_levelpaths_worked_example with its rows reversed",
  "the same level paths whatever the row order",
  c("D-7", "D-11"))

fixture(data.frame(id = 1:7, toid = c(3L, 3L, 7L, 6L, 6L, 7L, 0L),
  name = c(" ", " ", "A", "B", "C", "A", "A"), weight = c(2, 5, 8, 1, 4, 6, 20)),
  "add_levelpaths_weight",
  "synthetic",
  "weight decides within a name tier: two matching names at 7 (3 over 6), two unnamed at 3 (2 over 1), two non-matching names at 6 (5 over 4)",
  "D-11")

alt <- data.frame(id = c(9L, 10L, 3L), toid = c(3L, 3L, 0L), name = "A",
  weight = c(1, 1, 2), topo_sort = c(2L, 3L, 1L))

fixture(alt, "add_levelpaths_tie",
  "synthetic",
  "9 and 10 tie on name and weight at 3, with topo_sort supplied: 10, first in identifier byte order, continues the river",
  c("D-1", "D-11"))

fixture(alt[c(2, 1, 3), ], "add_levelpaths_tie_shuffled",
  "add_levelpaths_tie with rows reordered 2, 1, 3",
  "the byte-order tie gives 10 whatever the row order (R 1.3.0 took the first row)",
  c("D-1", "D-7", "D-11"))

fixture(data.frame(id = 1:4, toid = c(4L, 4L, 4L, 0L), name = c("", NA, "-1", ""),
  weight = c(1, 2, 3, 9)),
  "add_levelpaths_empty_names",
  "synthetic",
  "\"\", a missing name, and -1 are no name: 1 and 4, both \"\", do not match, so the heaviest, 3, continues",
  "D-11")

alf <- data.frame(id = c(1L, 1L, 2L, 3L, 4L), toid = c(2L, 3L, 4L, 4L, 0L),
  divergence = c(0L, 0L, 1L, 2L, 0L), name = c("A", "A", "A", " ", "A"),
  weight = c(1, 1, 2, 1, 4))

fixture(alf, "add_levelpaths_flownetwork",
  "synthetic",
  "a flownetwork: 1 divides into the main path 2 and the minor path 3, which rejoin at 4; the connection 1 -> 3 is dropped, so 3 starts a level path of its own",
  c("I-6", "D-11"))

fixture(divergence_labels(alf), "add_levelpaths_flownetwork_labels",
  "add_levelpaths_flownetwork with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: the rows of add_levelpaths_flownetwork",
  c("I-16", "B-2"))

fixture(alf[, c("id", "toid", "name", "weight")], "add_levelpaths_flownetwork_no_divergence",
  "add_levelpaths_flownetwork without divergence",
  "a flownetwork without divergence: divergence_required",
  "I-6")

# 5 divides into a main channel outside the table, as a clip leaves it, and
# the minor channel 6, coded 2, which joins 4.
fixture(data.frame(id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L), toid = c(2L, 3L, 4L, 4L, 0L, 6L, 4L),
  divergence = c(0L, 0L, 1L, 2L, 0L, 0L, 2L), name = c("A", "A", "A", " ", "A", " ", " "),
  weight = c(1, 1, 2, 1, 4, 1, 1)),
  "add_levelpaths_flownetwork_lone_minor",
  "add_levelpaths_flownetwork with 5 and 6 added: 5 divides into a main channel clipped from the table and the minor path 6, coded 2, which joins 4",
  "a lone connection into a flowline coded 2 whose main channel is outside the table is kept, with divergence_minor_only_path naming 6, so 5 is not cut off; 1 -> 3 is dropped",
  c("I-6", "D-11"))

fixture(data.frame(id = c(1L, 1L, 2L, 3L, 4L), toid = c(2L, 3L, 4L, 4L, 0L),
  divergence = 0L, name = c("A", "A", "A", " ", "A"), weight = c(1, 1, 2, 1, 4)),
  "add_levelpaths_flownetwork_two_main",
  "add_levelpaths_flownetwork with every divergence 0",
  "1 splits into 2 and 3 and neither is coded 2: divergence_coding_invalid naming 2, 3",
  "I-6")

fixture(data.frame(id = integer(), toid = integer(), name = character(), weight = numeric()),
  "add_levelpaths_zero_rows",
  "synthetic",
  "I-11 zero rows with name and weight columns: the three computed columns typed",
  "I-11")

# Function fixtures: add_pathlength (algorithms/add_pathlength.md) -----------

apw <- data.frame(id = c(1L, 2L, 3L, 4L, 6L, 5L), toid = c(2L, 4L, 4L, 5L, 3L, 0L),
  length_km = c(1.5, 2, 0.5, 3, 1.25, 4))

fixture(apw, "add_pathlength_worked_example",
  "synthetic; the worked example in algorithms/add_pathlength.md",
  "path length adds the downstream flowline's length: 2 and 3 join at 4, a chain 6, 3, 4, 5 of different lengths; 9, 7, 7, 4, 7.5, 0",
  c("D-12", "D-13"))

fixture(apw[6:1, ], "add_pathlength_worked_example_shuffled",
  "add_pathlength_worked_example with its rows reversed",
  "the same path lengths whatever the row order, returned in input row order",
  c("D-7", "D-12", "D-14"))

fixture(data.frame(id = 1:5, toid = c(2L, 999L, 4L, 0L, 4L), length_km = c(1, 2, 3, 4, 5)),
  "add_pathlength_terminal_outside",
  "synthetic",
  "2 drains to 999, a flowline outside the table, and is an outlet with path length 0, as 4 (toid 0) is; R 1.3.0 returned NA on 1 and 2",
  "I-4")

fixture(data.frame(id = 1:4, toid = c(2L, 3L, 0L, 3L), length_km = c(1, NA, 1, NA)),
  "add_pathlength_missing_length",
  "synthetic",
  "length_km missing on 2, below 1, and on headwater 4, whose length no path length reads: add_pathlength stops with length_missing on 2 and 4, in row order",
  "S-6")

fixture(data.frame(id = 1:6, fromnode = c(10L, 20L, 20L, 30L, 40L, 50L),
  tonode = c(20L, 30L, 40L, 50L, 50L, 60L), divergence = c(0L, 1L, 2L, 0L, 0L, 0L),
  length_km = c(1, 2, 3, 4, 5, 6)),
  "add_pathlength_divergence",
  "synthetic",
  "a node table that splits at node 20 into main 2 and minor 3, rejoining at node 50: the minor path 3 follows its own toid 5, 11; 1 follows the main path, 12",
  c("D-12", "I-6"))

fixture(data.frame(id = 1:4, toid = c(2L, 3L, 2L, 0L), length_km = 1),
  "add_pathlength_cycle",
  "synthetic",
  "2 and 3 drain to each other, a cycle above 1; 4 is an outlet: network_cycle from the sort",
  "D-8")

fixture(data.frame(id = integer(), toid = integer(), length_km = numeric()),
  "add_pathlength_zero_rows",
  "synthetic",
  "I-11 zero rows with a length_km column: pathlength_km typed",
  "I-11")

# Function fixtures: add_streamorder (algorithms/add_streamorder.md) ---------

asw <- data.frame(id = 1:9, toid = c(3L, 3L, 5L, 5L, 9L, 8L, 8L, 9L, 0L))

fixture(asw, "add_streamorder_worked_example",
  "synthetic; the worked example in algorithms/add_streamorder.md",
  "Strahler order on a dendritic network: 1 and 2 meet at 3 (order 2), 3 and 4 at 5 (2, unequal orders), 6 and 7 at 8 (2), 5 and 8 at 9 (3); stream_calculator equals stream_order",
  "D-12")

fixture(asw[9:1, ], "add_streamorder_worked_example_shuffled",
  "add_streamorder_worked_example with its rows reversed",
  "the same orders whatever the row order, returned in input row order",
  c("D-7", "D-14"))

# 3 splits at node 40 into main 4 and minor 5, which rejoin at node 50 above
# 6; 6 splits at node 60 into main 7 and minor 8; headwater 9 joins 8 at
# node 70 above 10; 7 and 10 join at node 80 above 11.
asd <- data.frame(id = 1:11,
  fromnode = c(10L, 20L, 30L, 40L, 40L, 50L, 60L, 60L, 90L, 70L, 80L),
  tonode = c(30L, 30L, 40L, 50L, 50L, 60L, 80L, 70L, 70L, 80L, 100L),
  divergence = c(0L, 0L, 0L, 1L, 2L, 0L, 1L, 2L, 0L, 0L, 0L))

fixture(asd, "add_streamorder_divergence",
  "synthetic",
  "a node table with two splits: minor 5 keeps order 2 with stream_calculator 0 and rejoins main 4 at 6 without raising the order (2, not 3); minor 8 keeps order 2, and 10 below it and headwater 9 takes the order of 9 (1); 11 is 2",
  c("I-6", "D-12"))

fixture(divergence_labels(asd), "add_streamorder_divergence_labels",
  "add_streamorder_divergence with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: the orders and stream calculators of add_streamorder_divergence",
  c("I-16", "B-2"))

asf <- data.frame(id = c(1L, 2L, 3L, 3L, 4L, 5L, 6L, 6L, 7L, 8L, 9L, 10L, 11L),
  toid = c(3L, 3L, 4L, 5L, 6L, 6L, 7L, 8L, 11L, 10L, 10L, 11L, 0L),
  divergence = c(0L, 0L, 0L, 0L, 1L, 2L, 0L, 0L, 1L, 2L, 0L, 0L, 0L))

fixture(asf, "add_streamorder_flownetwork",
  "add_streamorder_divergence as an id/toid table that keeps every downstream connection",
  "a flownetwork: the orders of add_streamorder_divergence on each row, 3 and 6 on two rows each",
  c("I-6", "D-12"))

fixture(data.frame(id = 1:11, toid = c(3L, 3L, 4L, 6L, 6L, 7L, 11L, 10L, 10L, 11L, 0L),
  divergence = asd$divergence),
  "add_streamorder_dendritic_minor",
  "add_streamorder_divergence through add_toids(): each flowline keeps its main downstream flowline only",
  "an id/toid table without the connections into the minor paths 5 and 8, which are headwaters of order 1 with stream_calculator 0; 6 is 2 and 10 is 1",
  c("I-6", "D-12"))

fixture(data.frame(id = 1:9,
  fromnode = c(10L, 20L, 30L, 40L, 40L, 60L, 70L, 50L, 80L),
  tonode = c(30L, 30L, 40L, 50L, 50L, 80L, 80L, 90L, 50L),
  divergence = c(0L, 0L, 0L, 1L, 2L, 0L, 0L, 0L, 0L)),
  "add_streamorder_minor_tie",
  "synthetic",
  "main 4 (order 2), minor 5 (order 2, stream_calculator 0), and 9 (order 2) meet at node 50 above 8: two main paths of the top order meet beside a minor path, and 8 is 2, not 3",
  c("I-6", "D-12"))

fixture(cbind(asw, stream_order = 9L, stream_calculator = 9L),
  "add_streamorder_existing_order",
  "add_streamorder_worked_example with stream_order and stream_calculator columns of 9",
  "input stream_order and stream_calculator are replaced by the computed values (RULES B-4); R 1.3.0 stopped on stream_order",
  "D-12")

asm <- asd
asm$divergence[c(5L, 9L)] <- NA_integer_

fixture(asm, "add_streamorder_missing_divergence",
  "add_streamorder_divergence with divergence missing on 5 and 9",
  "divergence missing on minor 5, which leaves the split at node 40, and on headwater 9, which leaves no split: stream_order_divergence_missing listing 5 only (RULES B-1); R 1.3.0 read a missing divergence as not a minor path",
  "I-9")

fixture(cbind(asd, toid = c(3L, 3L, 4L, 6L, 6L, 7L, 11L, 10L, 10L, 11L, 0L)),
  "add_streamorder_topo_nodes",
  "add_streamorder_divergence with the toid add_toids() gives by default, so the table is an hy_topo that carries fromnode and tonode",
  "an hy_topo with node columns is read through its nodes (RULES B-1): the orders of add_streamorder_divergence, not those of add_streamorder_dendritic_minor",
  c("I-6", "D-12"))

asv <- asd
asv$divergence[8L] <- 3L

fixture(asv, "add_streamorder_divergence_value_invalid",
  "add_streamorder_divergence with divergence 3 on 8",
  "a divergence value other than 0, 1, or 2: divergence_value_invalid listing 8 (RULES B-2)",
  "I-9")

asc <- asd
asc$divergence[5L] <- 0L

fixture(asc, "add_streamorder_divergence_coding_invalid",
  "add_streamorder_divergence with divergence 0 on minor 5",
  "a split at node 40 where neither 4 (1) nor 5 (0) is coded 2: divergence_coding_invalid listing 4, 5 (RULES B-1, B-2, as add_levelpaths)",
  "I-6")

asi <- asf
asi$divergence[3L] <- 1L

fixture(asi, "add_streamorder_divergence_inconsistent",
  "add_streamorder_flownetwork with divergence 0 and 1 on the two rows of 3",
  "a flownetwork whose rows of 3 disagree in divergence: flownetwork_attribute_inconsistent listing 3",
  "I-6")

fixture(data.frame(id = c(1L, 1L, 2L), toid = c(2L, 999L, 0L),
  divergence = c(0L, 0L, 2L)),
  "add_streamorder_outside_main",
  "synthetic (tests/python/test_add_streamorder.py test_connection_leaving_the_table_is_the_main_path)",
  "1 splits into 2, coded 2, and 999, outside the table: the connection out is the main path, no stop (RULES B-1); 2 is order 1 with stream_calculator 0",
  c("I-4", "I-6"))

fixture(data.frame(id = c(1L, 1L), toid = c(998L, 999L), divergence = c(0L, 0L)),
  "add_streamorder_outside_two",
  "synthetic (tests/python/test_add_streamorder.py test_two_connections_leaving_the_table_and_none_inside_stop)",
  "1 splits into 998 and 999, both outside the table, with no main path inside: each is minor, no stop (RULES B-1); 1 is order 1",
  c("I-4", "I-6"))

fixture(data.frame(id = 1:3, fromnode = c(10L, 20L, NA), tonode = c(20L, NA, 20L)),
  "add_streamorder_node_missing",
  "synthetic (tests/python/test_add_streamorder.py test_node_table_missing_nodes_are_terminal)",
  "a node table with a missing tonode on 2 and a missing fromnode on 3: 1 and 3 reach 2, which is order 2 and reaches nothing; nothing reaches 3",
  c("I-5", "I-6"))

fixture(data.frame(id = c(1L, 2L, 3L, 3L, 4L, 5L, 6L),
  toid = c(3L, 3L, 4L, 5L, 6L, 6L, 0L),
  fromnode = c(10L, 20L, 30L, 30L, 40L, 41L, 50L),
  tonode = c(30L, 30L, 40L, 41L, 50L, 50L, 60L),
  divergence = c(0L, 0L, 0L, 0L, 1L, 2L, 0L)),
  "add_streamorder_node_pairs_differ",
  "synthetic",
  "a flownetwork carrying fromnode and tonode whose two rows of 3 give tonode 40 and 41: one flowline has one pair of ends, node_id_repeated (RULES B-2)",
  "I-6")

fixture(data.frame(id = integer(), toid = integer()),
  "add_streamorder_zero_rows",
  "synthetic",
  "I-11 zero rows: stream_order and stream_calculator typed integer",
  "I-11")

# Function fixtures: add_streamlevel (algorithms/add_streamlevel.md) ---------

# Level paths 10 (1, 2, 3; terminal), 20 (4, 5) into 10, 30 (6) into 20, 40
# (7) into 30, 50 (8) into 10.
asl <- data.frame(id = 1:8, toid = c(0L, 1L, 2L, 2L, 4L, 5L, 6L, 3L),
  levelpath = c(10L, 10L, 10L, 20L, 20L, 30L, 40L, 50L),
  dn_levelpath = c(0L, 10L, 10L, 10L, 20L, 20L, 30L, 10L))

fixture(asl, "add_streamlevel_worked_example",
  "synthetic; the worked example in algorithms/add_streamlevel.md",
  "nested tributaries four levels deep: terminal level path 10 is 1, 20 and 50 draining to it are 2, 30 is 3, 40 is 4",
  "I-9")

fixture(asl[8:1, ], "add_streamlevel_worked_example_shuffled",
  "add_streamlevel_worked_example with its rows reversed",
  "the same stream levels whatever the row order, returned in input row order",
  c("D-7", "D-14"))

fixture(data.frame(id = 1:3, toid = c(0L, 1L, 2L), levelpath = 1L,
  dn_levelpath = c(0L, 1L, 1L)),
  "add_streamlevel_one_path",
  "synthetic",
  "one terminal level path of three flowlines: stream level 1 on every row",
  "I-4")

# Basin A reaches the coast (level paths 100, 200); basin B ends inland (300,
# 400, 500). coastal is TRUE on A's terminal flowline only.
asc_net <- data.frame(id = 1:7, toid = c(0L, 1L, 1L, 0L, 4L, 4L, 6L),
  levelpath = c(100L, 100L, 200L, 300L, 300L, 400L, 500L),
  dn_levelpath = c(0L, 100L, 100L, 0L, 300L, 300L, 400L))

fixture(cbind(asc_net, coastal = c(TRUE, rep(FALSE, 6))),
  "add_streamlevel_coastal",
  "synthetic",
  "a coastal terminal beside an inland one: with coastal, basin A is 1, 1, 2 and basin B 4, 4, 5, 6; without it, every terminal starts at 1",
  "I-4")

fixture(cbind(asc_net, coastal = c(1L, 0L, 0L, 0L, NA, 0L, 0L)),
  "add_streamlevel_coastal_missing",
  "add_streamlevel_coastal with coastal as 1/0 and a missing value on 5, which is not a terminal flowline",
  "a missing value in the coastal flag: flag_value_not_binary naming 5 (RULES B-1)",
  "I-9")

fixture(data.frame(id = 1:6, toid = c(999L, 1L, 2L, 0L, 4L, 5L),
  levelpath = c(100L, 100L, 200L, 300L, 300L, 400L),
  dn_levelpath = c(999L, 100L, 100L, 300L, 300L, 300L)),
  "add_streamlevel_clipped",
  "synthetic",
  "two clipped basins: 1's dn_levelpath names level path 999, outside the table, and level path 300 names itself on every row, as where a table ends partway along a level path (New Hope); both are terminal, 1, 1, 2 and 1, 1, 2",
  "I-4")

# H-03: the clipped table with coastal TRUE on level path 300 only. Level
# path 100's terminal row (1) is FALSE, so it starts at 4; level path 300 has
# no terminal row, so all its rows are read, and TRUE on both (4, 5) makes it
# coastal. They agree, as RULES B-2 requires (REVIEW_11062026-M6b-run2 item 3).
fixture(data.frame(id = 1:6, toid = c(999L, 1L, 2L, 0L, 4L, 5L),
  levelpath = c(100L, 100L, 200L, 300L, 300L, 400L),
  dn_levelpath = c(999L, 100L, 100L, 300L, 300L, 300L),
  coastal = c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)),
  "add_streamlevel_clipped_coastal",
  "add_streamlevel_clipped with coastal TRUE on 4 and 5, the rows of level path 300",
  "clipped terminals read by the coastal flag: level path 100, not flagged on its terminal row, starts at 4 (4, 4, 5); level path 300, with no terminal row, is read on every row and flagged on both, so starts at 1 (1, 1, 2)",
  "I-4")

# M6b run 3 unit 4 hydro H-02: the clipped table with coastal TRUE on 5 alone,
# the fixture add_streamlevel_clipped_coastal held before REVIEW_11062026-
# M6b-run2 item 3. Level path 300 has no terminal row, so every row is read,
# and TRUE on 5 with FALSE on 4 stops (RULES B-2).
fixture(data.frame(id = 1:6, toid = c(999L, 1L, 2L, 0L, 4L, 5L),
  levelpath = c(100L, 100L, 200L, 300L, 300L, 400L),
  dn_levelpath = c(999L, 100L, 100L, 300L, 300L, 300L),
  coastal = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)),
  "add_streamlevel_clipped_coastal_disagree",
  "add_streamlevel_clipped with coastal TRUE on 5 alone, FALSE on 4",
  "the coastal flag read for a level path with no terminal row disagrees: level path 300 names itself on every row, so 4 and 5 are both read, FALSE on 4 and TRUE on 5, so coastal_flag_inconsistent naming level path 300 (RULES B-2)",
  "I-4")

# RULES B-2 (REVIEW_11062026-M6b-run2 item 3): dn_levelpath missing on 2, so
# 1 and 2 both reach the terminal of level path 100 (I-5), and coastal is
# TRUE on 1 and FALSE on 2.
ascd <- cbind(asc_net, coastal = c(TRUE, rep(FALSE, 6)))
ascd$dn_levelpath[2L] <- NA_integer_

fixture(ascd, "add_streamlevel_coastal_disagree",
  "add_streamlevel_coastal with dn_levelpath missing on 2",
  "the coastal flag read for one terminal level path disagrees: 1 and 2 reach the terminal of level path 100, TRUE on 1 and FALSE on 2, so coastal_flag_inconsistent naming level path 100 (RULES B-2)",
  "I-5")

asf_net <- rbind(asl[1:5, ], data.frame(id = 5L, toid = 9L, levelpath = 20L,
  dn_levelpath = 20L), asl[6:8, ], data.frame(id = 9L, toid = 2L,
  levelpath = 60L, dn_levelpath = 10L))

fixture(asf_net, "add_streamlevel_flownetwork",
  "add_streamlevel_worked_example with 5 split into 4 and 9, which drains to 2 on level path 60",
  "a flownetwork carrying dn_levelpath: every row of 5 takes level 2 of level path 20; 9 is 2",
  "I-6")

fixture(asf_net[, c("id", "toid", "levelpath")], "add_streamlevel_flownetwork_no_dn",
  "add_streamlevel_flownetwork without dn_levelpath",
  "a flownetwork with neither dn_levelpath nor downmain, so toid cannot give dn_levelpath where a flowline has two: dn_levelpath_required",
  "I-6")

# H-08: downmain FALSE on 5 to 9 only; dn_levelpath is the levelpath of the
# downmain toid (RULES B-1).
fixture(cbind(asf_net[, c("id", "toid", "levelpath")],
  downmain = c(rep(TRUE, 5), FALSE, rep(TRUE, 4))),
  "add_streamlevel_flownetwork_downmain",
  "add_streamlevel_flownetwork with downmain in place of dn_levelpath",
  "a flownetwork with downmain and no dn_levelpath: dn_levelpath is the levelpath of each flowline's downmain toid, so every row of 5 is 2 and 9 is 2, as in add_streamlevel_flownetwork (RULES B-1)",
  "I-6")

aslm <- asl
aslm$levelpath[6L] <- NA_integer_

fixture(aslm, "add_streamlevel_levelpath_missing",
  "add_streamlevel_worked_example with levelpath missing on 6",
  "a missing levelpath: stream_level_levelpath_missing naming 6 (RULES B-1)",
  "I-9")

asli <- asl
asli$dn_levelpath[5L] <- 50L

fixture(asli, "add_streamlevel_dn_inconsistent",
  "add_streamlevel_worked_example with dn_levelpath 50 on 5",
  "level path 20 drains to 10 on 4 and to 50 on 5: dn_levelpath_inconsistent naming 4, 5 (RULES B-2)",
  "I-4")

# H-15: flowline 9, level path 60, leaves node 40 beside 4 as the minor
# channel (divergence 2, 4 coded 1) and drains to 1.
fixture(data.frame(id = 1:9, fromnode = c(1:8 * 10L, 40L),
  tonode = c(999L, 10L, 20L, 20L, 40L, 50L, 60L, 30L, 10L),
  levelpath = c(asl$levelpath, 60L),
  divergence = c(0L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 2L)),
  "add_streamlevel_node",
  "add_streamlevel_worked_example as a node table with levelpath and no dn_levelpath, with minor channel 9 below a divergence at node 40",
  "a node table without dn_levelpath is converted with add_toids() and dn_levelpath taken from toid (RULES B-3): the levels of the worked example; 5 reaches 4, the main channel (divergence 1), and 9, a minor channel (divergence 2) on its own level path into 1, is 2",
  "I-4")

fixture(data.frame(id = integer(), toid = integer(), levelpath = integer(),
  dn_levelpath = integer()),
  "add_streamlevel_zero_rows",
  "synthetic",
  "I-11 zero rows: stream_level typed integer",
  "I-11")

# add_divergence (algorithms/add_divergence.md) -------------------------------

# A node table with text name and type columns; major type "river".
adv <- function(id, fromnode, tonode, name, type) {
  data.frame(id = as.integer(id), fromnode = as.integer(fromnode),
    tonode = as.integer(tonode), name = name, type = type)
}

# The worked example: 1 and 2 meet at node 2, which splits into 3 and 4; 1's
# name matches 3. 4 splits at node 5 into 6 (inland) and 7, which rejoins 3's
# path above coastal 5.
adv_worked <- adv(1:7, c(1, 3, 2, 2, 4, 5, 5), c(2, 2, 4, 5, 6, 7, 4),
  c("Main", "Trib", "Main", NA, "Main", NA, NA),
  c("river", "river", "river", "canal", "river", "canal", "canal"))

fixture(adv_worked, "add_divergence_worked_example",
  "synthetic; the worked example in algorithms/add_divergence.md",
  "two splits: at node 2, 1 (Main) is the upstream flowline whose name matches a downstream one, and 3, of the same name, a river reaching the coast, is the main path (rule 1); at node 5, 7 reaches the coast and 6 does not (rule 7)",
  c("D-9", "I-9"))

fixture(adv_worked[7:1, ], "add_divergence_worked_example_shuffled",
  "add_divergence_worked_example with its rows reversed",
  "the same divergence whatever the row order, returned in input row order",
  c("D-7", "D-14"))

# One split per rule of Algorithm step 5. Component k: upstream flowline
# 10k + 1 ends at node 10k + 1, which 10k + 2 and 10k + 3 leave; each is a
# terminal, coastal or inland as the manifest args list it.
adv_rule <- function(k, up_name, d_name, d_type, d_id = 10 * k + 2:3) {
  adv(c(10 * k + 1, d_id), c(10 * k, 10 * k + 1, 10 * k + 1),
    c(10 * k + 1, 10 * k + 2, 10 * k + 3),
    c(up_name, d_name), c("river", d_type))
}

adv_rules <- rbind(
  # 1: same name, major, coastal: 12
  adv_rule(1, "A1", c("A1", "A1"), c("river", "river")),
  # 2: same name, major: 22 (23 is coastal but a canal)
  adv_rule(2, "A2", c("A2", "A2"), c("river", "canal")),
  # 3, the diverted fraction, is not run: a same-name canal, inland (32),
  # loses to a named coastal river (33) by rule 4
  adv_rule(3, "A3", c("A3", "B3"), c("canal", "river")),
  # 4: named, major, coastal: 42
  adv_rule(4, NA, c("B4", "C4"), c("river", "river")),
  # 5: every downstream flowline unnamed; major, coastal: 52 (53 coastal canal)
  adv_rule(5, NA, c(NA, NA), c("river", "canal")),
  # 5: unnamed, major, coastal: 63 (62 is a named coastal canal, which rule 6
  # would pick)
  adv_rule(6, NA, c("B6", NA), c("canal", "river")),
  # 7: coastal: 72
  adv_rule(7, NA, c(NA, NA), c("canal", "canal")),
  # 8 settles nothing, since the named flowline (82) is a canal; the unnamed
  # river 83 is the main path by rule 9
  adv_rule(8, NA, c("B8", NA), c("canal", "river")),
  # 9: major: 92 (93 has no type)
  adv_rule(9, NA, c(NA, NA), c("river", NA)),
  # 10: named, none coastal, no major type: 102
  adv_rule(10, NA, c("B10", NA), c("canal", "canal")),
  # fallthrough: identifier byte order, "1100" before "199"
  adv_rule(11, NA, c(NA, NA), c("canal", "canal"), d_id = c(199, 1100)),
  # 8, settled: named and major, none coastal: 124, where rule 9 (123, 124)
  # and rule 10 (122, 124) would each give the first in byte order
  adv(c(121, 122, 123, 124), c(120, 121, 121, 121), c(121, 122, 123, 124),
    c(NA, "C12", NA, "B12"), c("river", "canal", "river", "river")),
  # 6: named, coastal: 133 (a canal; 132 is an unnamed coastal canal, first
  # in byte order)
  adv_rule(13, NA, c(NA, "B13"), c("canal", "canal")),
  # a tie on rule 4: 142 and 143 are named coastal rivers, and 142 is first
  # of the two in byte order; 1410, an unnamed inland canal that matches no
  # rule, is first of all three
  adv(c(141, 142, 143, 1410), c(140, 141, 141, 141), c(141, 142, 143, 1410),
    c(NA, "B14", "C14", NA), c("river", "river", "river", "canal")))

fixture(adv_rules, "add_divergence_main_rules",
  "synthetic; one split per rule of algorithms/add_divergence.md Algorithm step 5",
  "fourteen independent splits, each settled by one rule of the precedence (same name, named, major type, coastal) or showing a rule that settles nothing, a tie on a rule settled among the flowlines that match it, and the fallthrough by identifier byte order: 1100 is the main path over 199",
  c("D-9", "I-9"))

# Upstream winnowing, Algorithm step 4. Each component: two or three
# flowlines end at one node, which two flowlines leave, each a terminal.
adv_rules_up <- rbind(
  # 1: the one named upstream flowline (A1) is read: 13 (A1) by rule 2,
  # where unnamed it would be 14 (rule 4, coastal)
  adv(c(11, 12, 13, 14), c(10, 19, 1, 1), c(1, 1, 18, 17),
    c("A1", NA, "A1", "B1"), c("river", "river", "river", "river")),
  # 2: the one upstream name a downstream flowline carries (B2, on 22): 23
  # by rule 2; read by byte order instead, A2 (21) would give 24 by rule 4
  adv(c(21, 22, 23, 24), c(20, 29, 2, 2), c(2, 2, 27, 26),
    c("A2", "B2", "B2", "C2"), c("river", "river", "river", "river")),
  # 3: both upstream names match; the one major type (31, A3, a river) is
  # read: 33 by rule 2 if A3 is read, 34 if B3 is read
  adv(c(31, 32, 33, 34), c(30, 39, 3, 3), c(3, 3, 37, 36),
    c("A3", "B3", "A3", "B3"), c("river", "canal", "river", "river")),
  # 4: both match, both rivers; A4 is carried by more flowlines (42, 43,
  # 40) than B4 (41, 44): 43 by rule 2, where byte order would read B4 (41)
  adv(c(42, 41, 43, 44, 40), c(40, 49, 4, 4, 48), c(4, 4, 47, 46, 40),
    c("A4", "B4", "A4", "B4", "A4"), c("river", "river", "river", "river", "river")),
  # 5: both match, both rivers, each name on two flowlines; identifier byte
  # order picks 510 (B5) before 52 (A5): 54 by rule 2
  adv(c(52, 510, 53, 54), c(50, 59, 5, 5), c(5, 5, 57, 56),
    c("A5", "B5", "A5", "B5"), c("river", "river", "river", "river")),
  # 6: a missing name matches nothing: of A6, B6, and unnamed 63, only B6 is
  # on a downstream flowline (64), so B6 is read and 64 is the main path by
  # rule 2; 60 and 600 make A6 the more common name, which, read where the
  # missing name on 63 matched 65's, gives 65 by rule 7
  adv(c(61, 62, 63, 64, 65, 60, 600), c(69, 68, 67, 6, 6, 66, 601),
    c(6, 6, 6, 605, 606, 69, 66),
    c("A6", "B6", NA, "B6", NA, "A6", "A6"), "river"))

fixture(adv_rules_up, "add_divergence_upstream_rules",
  "synthetic; one split per rule of algorithms/add_divergence.md Algorithm step 4",
  "six splits with two or more upstream flowlines, each settling which upstream name the downstream rules read: the one named, the one whose name a downstream flowline carries (a missing name matching nothing), the one major type, the more common name, identifier byte order",
  c("D-9", "I-9"))

fixture(adv(c(1, 2, 3, 4), c(1, 2, 2, 3), c(2, 3, 3, 4), NA_character_, "river") |>
  transform(id = c("a", "B", "b", "z")),
  "add_divergence_tie_text",
  "synthetic",
  "TEXT identifiers B and b leave one split and tie on every rule: B is first in byte order (D-1), where a locale order puts b first",
  c("D-1", "D-9"))

fixture(adv(c(1, 2, 3), c(1, 1, 3), c(3, 3, 4), NA_character_, "river"),
  "add_divergence_headwater_split",
  "synthetic",
  "1 and 2 leave node 1, which no flowline reaches: a split with no upstream name, settled by identifier byte order, 1 main",
  "D-9")

fixture(adv(1:3, c(NA, NA, 3), c(3, 3, 4), NA_character_, "river"),
  "add_divergence_fromnode_missing",
  "synthetic",
  "1 and 2 have no fromnode: a missing node is no node, so no split",
  "I-5")

fixture(adv(1:3, c(1, 2, 3), c(3, NA, 4), NA_character_, "river"),
  "add_divergence_tonode_missing",
  "synthetic",
  "2 has no tonode: it is a terminal, listed among the outlets",
  "I-5")

fixture(adv(1:3, c(1, 2, 2), c(2, 3, 4), c(" ", " ", ""), c("river", "river", "river")),
  "add_divergence_name_blank",
  "synthetic",
  "names of white space only are no name: 2 (\" \") and 3 (\"\") leave node 2 below 1 (\" \"); 3, a coastal river, is the main path (rule 5), where reading \" \" as a name would pick 2 (rule 2); the name column comes back unchanged",
  "D-9")

fixture(adv(1, 1, 2, "A", "river"),
  "add_divergence_single_flowline",
  "synthetic (S-6 single-row network)",
  "one flowline, a terminal: divergence 0",
  "S-6")

fixture(adv(1:5, 1:5, 11:15, NA_character_, "river"),
  "add_divergence_all_terminals",
  "synthetic (S-6 all terminals)",
  "five flowlines and no connections, each a terminal: divergence 0",
  "S-6")

fixture(adv(integer(), integer(), integer(), character(), character()),
  "add_divergence_zero_rows",
  "synthetic",
  "I-11 zero rows: divergence typed integer",
  "I-11")

fixture(adv(1:4, c(1, 2, 2, 3), c(2, 3, 1, 4), NA_character_, "river"),
  "add_divergence_cycle",
  "synthetic",
  "3 leaves node 2 beside 2 and returns to node 1, above 1: a cycle",
  "D-8")

# The worked example as a flownetwork that keeps its nodes (every downstream
# connection as toid), and as a toid table that keeps them (the main path at
# each split).
adv_fn <- merge(data.frame(id = c(1L, 1L, 2L, 2L, 3L, 4L, 4L, 5L, 6L, 7L),
  toid = c(3L, 4L, 3L, 4L, 5L, 6L, 7L, 0L, 0L, 5L)), adv_worked, by = "id", sort = FALSE)
adv_fn <- adv_fn[order(adv_fn$id, adv_fn$toid), c("id", "toid", "fromnode", "tonode", "name", "type")]

fixture(adv_fn, "add_divergence_flownetwork",
  "add_divergence_worked_example with every downstream connection as toid, two rows each for 1, 2, and 4",
  "a flownetwork carrying fromnode and tonode: read through its nodes, every row taking its flowline's divergence",
  c("I-6", "D-9"))

adv_topo <- adv_fn[!duplicated(adv_fn$id), ]
adv_topo$toid[adv_topo$id == 4] <- 7L

fixture(adv_topo, "add_divergence_topo_nodes",
  "add_divergence_worked_example with one toid per flowline, the main path at each split",
  "a toid table carrying fromnode and tonode: read through its nodes, and toid dropped",
  "D-9")

fixture(adv_fn[c("id", "toid", "name", "type")], "add_divergence_flownetwork_no_nodes",
  "add_divergence_flownetwork without fromnode and tonode",
  "a flownetwork with no node columns: needs_node_topology",
  "I-6")

fixture(adv_topo[c("id", "toid", "name", "type")], "add_divergence_topo_no_nodes",
  "add_divergence_topo_nodes without fromnode and tonode",
  "a toid table with no node columns: needs_node_topology",
  character())

fixture(data.frame(id = 1:3, name = NA_character_, type = "river"),
  "add_divergence_no_topology",
  "synthetic",
  "an identifier and no topology (representation hy): needs_node_topology",
  character())

fixture(transform(adv_fn, type = replace(type, 1, "canal")),
  "add_divergence_flownetwork_type_differs",
  "add_divergence_flownetwork with 1 a canal on its first row and a river on its second",
  "the rows of 1 disagree in type: divergence_attribute_inconsistent",
  "I-6")

fixture(transform(adv_fn, tonode = replace(tonode, 1, 9L)),
  "add_divergence_flownetwork_nodes_differ",
  "add_divergence_flownetwork with 1 ending at node 9 on its first row and node 2 on its second",
  "the rows of 1 give it two pairs of nodes: node_id_repeated",
  "I-6")

# More than 64 terminals, inland 500 first among them: 200 splits into 20,
# which reaches inland 600 only, and 30, which splits into 40 (to coastal
# 400) and 50 (to inland 500), so 30 reaches the coast and is the main path
# (rule 7). R 1.3.0 walked the terminals in chunks and read 30 as inland.
fixture(adv(c(500, 400, 600, 200, 20, 30, 40, 50, 1000 + 1:66),
  c(15, 14, 16, 1, 2, 2, 3, 3, 1000 + 1:66),
  c(25, 24, 26, 2, 16, 3, 14, 15, 2000 + 1:66), NA_character_, "river"),
  "add_divergence_many_terminals",
  "synthetic",
  "74 flowlines and 69 terminals: 30, which reaches coastal 400 through 40, is the main path at node 2 over 20, which reaches only inland 600, whatever the order of the terminals",
  c("D-7", "D-9"))

# coastal_example.gpkg without its Coastline flowlines, attributes only: 29
# coastal terminals and NHDPlus Divergence.
ce <- sf::st_drop_geometry(sf::read_sf(file.path("inst", "extdata", "coastal_example.gpkg")))
ce <- ce[ce$FTYPE != "Coastline", c("COMID", "gnis_id", "FTYPE", "FromNode", "ToNode", "Divergence")]

fixture(ce, "add_divergence_coastal_example",
  "inst/extdata/coastal_example.gpkg without its Coastline flowlines (tests/testthat/test_add_divergence.R \"add down main\"), attributes only",
  "an NHDPlusV2 network draining to the coast through 29 terminals, with NHDPlus Divergence",
  "D-9")

# add_return_divergence (algorithms/add_return_divergence.md) -----------------

# A node table with a divergence column.
ard <- function(id, fromnode, tonode, divergence) {
  data.frame(id = as.integer(id), fromnode = as.integer(fromnode),
    tonode = as.integer(tonode), divergence = as.integer(divergence))
}

# The worked example is return_divergence.gpkg (above), here without
# length_km.
ard_worked <- ard(1:10, c(101, 102, 103, 104, 105, 102, 106, 106, 108, 109),
  c(102, 103, 104, 105, 109, 106, 104, 108, 105, 110),
  c(0, 1, 0, 0, 0, 2, 1, 2, 0, 0))

fixture(ard_worked[10:1, ], "add_return_divergence_worked_example_shuffled",
  "return_divergence.gpkg without length_km, its rows reversed",
  "the same return divergences whatever the row order, returned in input row order",
  c("D-7", "D-14"))

fixture(transform(ard_worked, return_divergence = 1L), "add_return_divergence_input_replaced",
  "return_divergence.gpkg without length_km, with a return_divergence column of 1 on every row",
  "an input return_divergence is replaced by the computed one, not read")

# 3 leaves the split at node 2 and returns at node 5, which 5 (main) and 6
# (minor) leave: both are marked. 6 returns at node 8, above 9.
fixture(ard(1:9, c(1, 2, 2, 3, 5, 5, 6, 7, 8), c(2, 3, 5, 5, 6, 7, 8, 8, 9),
  c(0, 1, 2, 0, 1, 2, 0, 0, 0)),
  "add_return_divergence_return_split",
  "synthetic",
  "a minor path that returns at a junction that is itself a split: every flowline leaving that junction is marked")

# 3 leaves the split at node 2 and ends at a terminal: no return.
fixture(ard(1:4, c(1, 2, 2, 3), c(2, 3, 4, 5), c(0, 1, 2, 0)),
  "add_return_divergence_minor_terminal",
  "synthetic",
  "a minor path that ends at a terminal and never rejoins: every flowline 0")

# Two splits, each left by two minor paths. At node 11, 13 rejoins the main
# path at node 13 (into 16) and 14 at node 14 (into 17): both are returns,
# and 16 and 17 are marked. At node 21, minors 23 and 24 meet at node 23
# (into 25) and 25 rejoins the main path at node 24 (into 27): 25 and 27 are
# marked, as NHDPlus RtnDiv marks new_hope 8893640.
fixture(rbind(
  ard(11:17, c(10, 11, 11, 11, 12, 13, 14), c(11, 12, 13, 14, 13, 14, 15),
    c(0, 1, 2, 2, 0, 0, 0)),
  ard(21:27, c(20, 21, 21, 21, 23, 22, 24), c(21, 22, 23, 23, 24, 24, 25),
    c(0, 1, 2, 2, 0, 0, 0))),
  "add_return_divergence_minor_paths",
  "synthetic",
  "splits with two minor paths: every return is marked, both junctions where the minor paths rejoin the main path and the junction where two minor paths meet each other")

# 3 leaves the split at node 2 and is joined at node 4 by tributary 4, which
# is in neither the split's main nor its diverted set, so 5 is not marked;
# 5 rejoins the main path at node 6 (into 7), and 7 is marked.
fixture(ard(1:7, c(1, 2, 2, 5, 4, 3, 6), c(2, 3, 4, 4, 6, 6, 7),
  c(0, 1, 2, 0, 0, 0, 0)),
  "add_return_divergence_minor_tributary",
  "synthetic",
  "a minor path joined by a tributary before it returns: the tributary junction is not a return, and the junction where the joined path meets the main path is")

# Below the split at node 2 the main path splits again at node 3 (4, 5) and
# the minor path at node 4 (6, 7); 6 rejoins at node 5 (into 8) and 7 at
# node 6 (into 9), on two branches neither of which is upstream of the
# other; both are returns.
fixture(ard(1:10, c(1, 2, 2, 3, 3, 4, 4, 5, 6, 7), c(2, 3, 4, 5, 6, 5, 6, 7, 7, 8),
  c(0, 1, 2, 1, 2, 1, 2, 0, 0, 0)),
  "add_return_divergence_return_branches",
  "synthetic",
  "a minor path that rejoins the main path's flowlines on two branches below a later split: both junctions are returns")

# add_return_divergence_return_branches with 8 relabeled 10 and 10 relabeled
# 11: ids that sort "10" before "9" by bytes and 9 before 10 by number; no
# order is read, so the same flowlines are marked.
fixture(ard(c(1:7, 10, 9, 11), c(1, 2, 2, 3, 3, 4, 4, 5, 6, 7),
  c(2, 3, 4, 5, 6, 5, 6, 7, 7, 8), c(0, 1, 2, 1, 2, 1, 2, 0, 0, 0)),
  "add_return_divergence_return_branches_byte_order",
  "add_return_divergence_return_branches with 8 relabeled 10 and 10 relabeled 11",
  "returns on two branches whose ids sort differently by bytes and by number: both are marked, whatever the identifier order")

# 1 and 2 leave node 1, which no flowline reaches; 2 returns at node 4.
fixture(ard(1:5, c(1, 1, 2, 3, 4), c(2, 3, 4, 4, 5), c(1, 2, 0, 0, 0)),
  "add_return_divergence_headwater_split",
  "synthetic",
  "a split no flowline reaches: its minor path returns at node 4, and 5 is marked")

# 1 (coded 1) and 2 (coded 2) have no fromnode, so they leave no split.
fixture(ard(1:5, c(NA, NA, 3, 4, 5), c(3, 4, 5, 5, 6), c(1, 2, 0, 0, 0)),
  "add_return_divergence_fromnode_missing",
  "synthetic",
  "a missing fromnode is no node: 1 and 2 share none, so no split and no return")

# The worked example with no tonode on 9: 9 is a terminal and no longer
# joins 5, so the split at node 106 has no return; node 102 still returns at
# node 104, into 4.
fixture(transform(ard_worked, tonode = replace(tonode, 9, NA_integer_)),
  "add_return_divergence_tonode_missing",
  "return_divergence.gpkg without length_km, tonode missing on 9",
  "a missing tonode is a terminal: 9 connects to nothing below, so only 4 is marked")

# A missing value and a 9 on flowlines that leave no split are not read; 3
# leaves the split at node 2 and returns at node 5, into 6.
fixture(ard(1:6, c(1, 2, 2, 3, 4, 5), c(2, 3, 4, 5, 5, 6), c(NA, 1, 2, 9, 0, NA)),
  "add_return_divergence_divergence_off_split",
  "synthetic",
  "divergence missing (1, 6) and 9 (4) on flowlines that leave no split: not read")

fixture(ard(integer(), integer(), integer(), integer()),
  "add_return_divergence_zero_rows",
  "synthetic",
  "I-11 zero rows: return_divergence typed logical",
  "I-11")

fixture(ard(1, 1, 2, 0),
  "add_return_divergence_single_flowline",
  "synthetic (S-6 single-row network)",
  "one flowline, a terminal: return_divergence 0",
  "S-6")

# The worked example as a flownetwork that keeps its nodes (every downstream
# connection as toid), and as a toid table that keeps them (the main path at
# each split).
ard_fn <- merge(data.frame(id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 6L, 7L, 8L, 9L, 10L),
  toid = c(2L, 6L, 3L, 4L, 5L, 10L, 7L, 8L, 4L, 9L, 5L, 0L)), ard_worked, by = "id", sort = FALSE)
ard_fn <- ard_fn[order(ard_fn$id, ard_fn$toid), c("id", "toid", "fromnode", "tonode", "divergence")]

fixture(ard_fn, "add_return_divergence_flownetwork",
  "return_divergence.gpkg with every downstream connection as toid, two rows each for 1 and 6",
  "a flownetwork carrying fromnode and tonode: read through its nodes, every row taking its flowline's return_divergence, toid kept",
  "I-6")

ard_topo <- ard_fn[!duplicated(ard_fn$id), ]
ard_topo$toid[ard_topo$id == 6] <- 7L

fixture(ard_topo, "add_return_divergence_topo_nodes",
  "return_divergence.gpkg with one toid per flowline, the main path at each split",
  "a toid table carrying fromnode and tonode: read through its nodes, toid kept")

fixture(ard_fn[c("id", "toid", "divergence")], "add_return_divergence_flownetwork_no_nodes",
  "add_return_divergence_flownetwork without fromnode and tonode",
  "a flownetwork with no node columns: needs_node_topology",
  "I-6")

fixture(ard_topo[c("id", "toid", "divergence")], "add_return_divergence_topo_no_nodes",
  "add_return_divergence_topo_nodes without fromnode and tonode",
  "a toid table with no node columns: needs_node_topology")

fixture(data.frame(id = 1:3, divergence = 0L),
  "add_return_divergence_no_topology",
  "synthetic",
  "an identifier and no topology (representation hy): needs_node_topology")

fixture(transform(ard_fn, divergence = replace(divergence, 8, 1L)),
  "add_return_divergence_flownetwork_divergence_differs",
  "add_return_divergence_flownetwork with 6 coded 1 on its second row",
  "the rows of 6 disagree in divergence: flownetwork_attribute_inconsistent",
  "I-6")

fixture(transform(ard_fn, tonode = replace(tonode, 1, 9L)),
  "add_return_divergence_flownetwork_nodes_differ",
  "add_return_divergence_flownetwork with 1 ending at node 9 on its first row and node 102 on its second",
  "the rows of 1 give it two pairs of nodes: node_id_repeated",
  "I-6")

fixture(transform(ard_worked, divergence = replace(divergence, 6, NA)),
  "add_return_divergence_divergence_missing",
  "return_divergence.gpkg without length_km, divergence missing on 6",
  "a missing divergence on a flowline that leaves a split: divergence_split_unreadable")

fixture(transform(ard_worked, divergence = replace(divergence, 8, 9L)),
  "add_return_divergence_divergence_value_invalid",
  "return_divergence.gpkg without length_km, divergence 9 on 8",
  "a divergence other than 0, 1, or 2 on a flowline that leaves a split: divergence_split_unreadable")

# The split at node 2 has two main paths (2, 3 coded 1) and the split at
# node 12 none (12, 13 coded 2).
fixture(rbind(ard(1:4, c(1, 2, 2, 3), c(2, 3, 4, 5), c(0, 1, 1, 0)),
  ard(11:14, c(11, 12, 12, 13), c(12, 13, 14, 15), c(0, 2, 2, 0))),
  "add_return_divergence_coding_invalid",
  "synthetic",
  "a split with two main paths and one with none: divergence_coding_invalid naming 2, 3, 12, 13")

# The split at node 2: 2 coded 0 and 3 coded 2; 3 returns at node 3.
fixture(ard(1:4, c(1, 2, 2, 3), c(2, 3, 3, 4), c(0, 0, 2, 0)),
  "add_return_divergence_zero_main",
  "synthetic",
  "a split whose main path is coded 0: read as the main path, warning divergence_zero_main_path naming 2")

fixture(ard(1:4, c(1, 2, 2, 3), c(2, 3, 1, 4), c(0, 1, 2, 0)),
  "add_return_divergence_cycle",
  "synthetic",
  "3 leaves node 2 beside 2 and returns to node 1, above 1: a cycle",
  "D-8")

# coastal_example.gpkg without its Coastline flowlines, attributes only, with
# NHDPlus Divergence and rtndiv.
ce_rd <- sf::st_drop_geometry(sf::read_sf(file.path("inst", "extdata", "coastal_example.gpkg")))
ce_rd <- ce_rd[ce_rd$FTYPE != "Coastline", c("COMID", "FromNode", "ToNode", "Divergence", "rtndiv")]

fixture(ce_rd, "add_return_divergence_coastal_example",
  "inst/extdata/coastal_example.gpkg without its Coastline flowlines, attributes only",
  "an NHDPlusV2 network with six splits and NHDPlus Divergence and rtndiv")

# coastal_example.gpkg with its Coastline flowlines kept, attributes only:
# NHDPlus codes the 37 Coastline flowlines 9 in Divergence and rtndiv.
ce_rd_all <- sf::st_drop_geometry(sf::read_sf(file.path("inst", "extdata", "coastal_example.gpkg")))
ce_rd_all <- ce_rd_all[c("COMID", "FTYPE", "FromNode", "ToNode", "Divergence", "rtndiv")]

fixture(ce_rd_all, "add_return_divergence_coastal_example_coastline",
  "inst/extdata/coastal_example.gpkg with its Coastline flowlines, attributes only",
  "an NHDPlusV2 coastal network as extracted: the 37 Coastline flowlines, 9 in NHDPlus Divergence and rtndiv, leave no split and are written 0")

# Outlet conventions (tests/testthat/test_outlet_conventions.R) --------------

# One network, 1 -> 2 -> 3 -> 5 and 4 -> 5, written once per outlet
# convention for flowline 5. toid is REAL, as the test builds it.
outlet_net <- function(toid) data.frame(id = 1:5, toid = toid, var = c(1, 2, 3, 4, 1))

fixture(outlet_net(c(2, 3, 5, 5, 0)), "outlet_numeric_zero",
  "synthetic (tests/testthat/test_outlet_conventions.R \"numeric 0 reserved value\")",
  "outlet marked with the numeric reserved value 0",
  "I-4")

fixture(data.frame(id = as.character(1:5), toid = c("2", "3", "5", "5", ""),
  var = c(1, 2, 3, 4, 1)), "outlet_character_empty",
  "synthetic (tests/testthat/test_outlet_conventions.R \"character '' reserved value\")",
  "TEXT identifiers with the outlet marked by the character reserved value \"\"",
  "I-4")

fixture(outlet_net(c(2, 3, 5, 5, NA)), "outlet_na",
  "synthetic (tests/testthat/test_outlet_conventions.R \"NA outlet\")",
  "outlet marked by a missing toid: hy() fills 0",
  c("I-4", "I-5"))

fixture(outlet_net(c(2, 3, 5, 5, 999)), "outlet_implicit",
  "synthetic (tests/testthat/test_outlet_conventions.R \"implicit absence\")",
  "outlet toid 999 names no flowline in the table (implicit absence)",
  "I-4")

fixture(outlet_net(c(2, 3, 5, 5, -1)), "outlet_foreign",
  "synthetic (tests/testthat/test_outlet_conventions.R \"foreign reserved value (-1)\")",
  "outlet marked with a foreign reserved value -1, kept rather than replaced by 0",
  "I-4")

fixture(data.frame(
  id = c("hw", "A", "B", "t1", "t2"),
  toid = c("A", "t1", "t2", "OUT_001", "OUT_002"),
  var = c(1, 2, 3, 4, 5)),
  "outlet_unique_ids",
  "synthetic (tests/testthat/test_outlet_conventions.R \"unique-per-outlet identifiers preserved\")",
  "two outlets (t1, t2) each with its own downstream identifier outside the table; neither collapses to \"\"",
  "I-4")

# Per-function fixture files -------------------------------------------------
#
# Fixtures for a function ported after add_return_divergence live in
# make/<function>.R, one file per function, sourced here with fixture(), rds()
# and build() in scope. A builder reads and edits only its function's file; the
# fixtures above stay where they are.

for (f in sort(list.files(file.path(out_dir, "make"), pattern = "[.]R$", full.names = TRUE),
  method = "radix")) {
  source(f, local = FALSE)
}

# Index ---------------------------------------------------------------------

index_file <- file.path(out_dir, "index.yaml")

# A fixture not rebuilt this run (not selected, or the 3DHP source missing)
# keeps its previous index entry while its file exists.
if (file.exists(index_file)) {
  for (x in yaml::read_yaml(index_file)$fixtures) {
    stem <- sub("\\.gpkg$", "", x$file)
    x$rules <- as.list(unlist(x$rules))
    if (!stem %in% names(index) && file.exists(file.path(out_dir, x$file))) index[[stem]] <- x
  }
}

entries <- unname(index[sort(names(index), method = "radix")])

writeLines(c(
  "# Conformance fixtures (SPEC S-5, S-6; VERIFICATION 2.1).",
  "# Generated by make_fixtures.R; do not edit by hand.",
  "# rules: the SPEC anchors a fixture exercises; bytes: file size when built.",
  yaml::as.yaml(list(fixtures = entries))),
  index_file)

message(length(entries), " fixtures, ", sum(vapply(entries, function(x) x$bytes, 0)), " bytes")
