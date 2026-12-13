# Function fixtures: get_subpath (algorithms/get_subpath.md). Sourced by
# make_fixtures.R with fixture() and build() in scope. Each case reads a table
# of from positions (the fixture: id, id_measure, line_id), a table of to
# positions row-aligned with it, and a network; most networks are
# get_confluences' fixtures (make/get_confluences.R) and new_hope
# (make_fixtures.R).
#
# The worked example (algorithms/get_subpath.md Worked example):
# get_confluences' worked example network, A a3 -> a2 -> a1 with length_km 1,
# 2, 3, B b2 -> b1 with length_km 2, 1.
#
#   line_id  from       to          pieces, in walk order
#   p1       a1 50      a3 50       a1 50-100, a2 0-100, a3 0-50
#   p2       a3 50      a1 50       a3 0-50, a2 0-100, a1 50-100 (reversed)
#   p3       a2 25      a2 75       a2 25-75
#   p4       a1 100     a2 0        one point: empty row, length_km 0
#   p5       a2 0       a3 100      a2 0-100, a3 0-100 (a2 0 is a1 100)
#   p6       b1 0       b2 100      b1 0-100, b2 0-100
#   p7       a3 100     a3 100      empty row (the top)
#   p8       a1 0       a1 0        empty row (the bottom)
#   p9       NA         a2 50       missing end: row of missing values
#   p10      a2 NA      a2 50       missing end: row of missing values
#   p11      a1 -0.05   a3 100.05   a1 0-100, a2 0-100, a3 0-100 (B-4 tolerance)
#   p12      a3 100.1   a2 50       a3 0-100, a2 50-100 (reversed; 100.1 reads)

pkgload::load_all(".", quiet = TRUE, export_all = FALSE)

gsp_from <- function() {
  data.frame(
    line_id = paste0("p", 1:12),
    id = c("a1", "a3", "a2", "a1", "a2", "b1", "a3", "a1", NA, "a2", "a1", "a3"),
    id_measure = c(50, 50, 25, 100, 0, 0, 100, 0, 50, NA, -0.05, 100.1))
}

gsp_to <- function() {
  data.frame(
    id = c("a3", "a1", "a2", "a2", "a3", "b2", "a3", "a1", "a2", "a2", "a3", "a2"),
    id_measure = c(50, 50, 75, 0, 100, 100, 100, 0, 50, 50, 100.05, 50))
}

# worked example ------------------------------------------------------------------

fixture(gsp_from(), "get_subpath_worked_example_from",
  "synthetic; twelve from positions with line_id on get_confluences_worked_example",
  "a subpath up and down the chain, inside one flowline, at one point, through a flowline boundary, at the bottom and top, a missing id and id_measure, and the 0.1 id_measure tolerance",
  c("G-9", "B-1", "B-4", "D-14"))

fixture(gsp_to(), "get_subpath_worked_example_to",
  "synthetic; the twelve to positions row-aligned with get_subpath_worked_example_from",
  "the other end of each worked example subpath",
  c("G-9"))

fixture(gsp_from()[, c("id", "id_measure")], "get_subpath_no_line_id_from",
  "get_subpath_worked_example_from without line_id",
  "line_id is the row number of from, counted from 1, where from has no line_id")

fx <- gsp_from()
names(fx)[names(fx) == "id"] <- "COMID"
fixture(fx, "get_subpath_source_names_from",
  "get_subpath_worked_example_from with id under the NHDPlus name COMID",
  "from and to are read through align_names", c("B-4"))

fixture(gsp_from()[0, ], "get_subpath_zero_rows_from",
  "get_subpath_worked_example_from with no rows", "zero subpaths: zero rows, typed", c("I-11"))

fixture(gsp_to()[0, ], "get_subpath_zero_rows_to",
  "get_subpath_worked_example_to with no rows", "zero subpaths: zero rows, typed", c("I-11"))

# snapping --------------------------------------------------------------------------
#
#   line_id  from     to       snap_m 20                    snap_m 19.999
#   s1       a1 2     a3 50    a1 0-100, a2, a3 0-50        a1 2-100, a2, a3 0-50
#   s2       a1 98    a3 50    a2, a3 0-50                  a1 98-100, a2, a3 0-50
#   s3       a2 1     a2 99    a2 0-100                     a2 1-99
#   s4       a1 3     a1 50    a1 3-50                      a1 3-50
#   s5       a1 50    a1 50    empty row                    empty row
#
# a1 is 1 km, so a1 2 is 1 * 2 / 100 = 0.02 km, exactly snap_m 20 / 1000;
# a2 is 2 km, so a2 1 is 2 * 1 / 100 = 0.02 km from its downstream end.
#
#   line_id  from     to       snap_m 500
#   t1       a1 50    a3 50    a1 0-100, a2, a3 0-50: 0.5 km from both ends, the downstream one
#   t2       a1 60    a3 90    a2, a3 0-100: a1 60 is 0.4 km below its upstream end
#   t3       a1 40    a1 45    empty row: both snap to the bottom of a1

fixture(data.frame(line_id = c(paste0("s", 1:5), paste0("t", 1:3)),
  id = c("a1", "a1", "a2", "a1", "a1", "a1", "a1", "a1"),
  id_measure = c(2, 98, 1, 3, 50, 50, 60, 40)),
  "get_subpath_snap_from",
  "synthetic; eight from positions near and at the ends of a1 and a2 on get_confluences_worked_example",
  "an end within snap_m of an end of its flowline moves there; at exactly snap_m it moves; at equal distance from both ends it moves to the downstream end",
  c("G-2", "G-9"))

fixture(data.frame(id = c("a3", "a3", "a2", "a1", "a1", "a3", "a3", "a1"),
  id_measure = c(50, 50, 99, 50, 50, 50, 90, 45)),
  "get_subpath_snap_to",
  "synthetic; the eight to positions row-aligned with get_subpath_snap_from",
  "the other end of each snapping subpath", c("G-2"))

# stops -----------------------------------------------------------------------------

fixture(data.frame(id = "zz", id_measure = 50), "get_subpath_id_unknown_from",
  "synthetic; one from position on zz, not a flowline of get_confluences_worked_example",
  "an id not in x stops", c("B-1"))

fixture(data.frame(id = "u1", id_measure = 50), "get_subpath_off_axis_from",
  "synthetic; one from position on u1, which has no aggregate_id",
  "an end on a flowline with no aggregate_id stops")

fixture(data.frame(id = "a1", id_measure = -0.1), "get_subpath_measure_outside_from",
  "synthetic; one from position at a1 id_measure -0.1",
  "an id_measure exactly 0.1 below 0 stops: the comparison is 0.1 or more", c("B-4", "G-9"))

fixture(data.frame(id = "a2", id_measure = 50), "get_subpath_one_to",
  "synthetic; one to position at the middle of a2",
  "the other end of a one-row stop case")

fixture(data.frame(id = "b1", id_measure = 50), "get_subpath_other_flowpath_to",
  "synthetic; one to position at the middle of b1, on B",
  "two ends on different aggregate flowpaths stop")

fixture(data.frame(id = "a1"), "get_subpath_no_measure_from",
  "synthetic; one from position without id_measure",
  "from without a column read stops")

# the worked example from with id_measure as text: p1 and p4 (a1) and p3 (a2)
# have no numeric reading, and p9, whose id is missing, holds text too and is
# not read; the others read as numbers
fixture(transform(gsp_from(),
  id_measure = ifelse(line_id %in% c("p1", "p3", "p4", "p9"),
    c("half", "quarter", "top", "none")[match(line_id, c("p1", "p3", "p4", "p9"))],
    as.character(id_measure))),
  "get_subpath_number_invalid_from",
  "get_subpath_worked_example_from with id_measure as text, p1, p3, p4, and p9 not numbers; p9 has no id",
  "an id_measure with no numeric reading stops, naming the rows by id, each once; a row with no id is not read",
  c("B-1", "B-2"))

fixture(transform(gsp_from(), id_measure = as.character(id_measure)),
  "get_subpath_text_number_from",
  "get_subpath_worked_example_from with id_measure as text that reads as numbers",
  "a text id_measure that reads as a decimal number is that number: the worked example's rows",
  c("B-2", "B-4"))

fixture(transform(sf::st_drop_geometry(sf::read_sf(file.path(out_dir,
  "get_confluences_worked_example.gpkg"))), length_km = ifelse(id == "a2", Inf, length_km)),
  "get_subpath_length_infinite",
  "get_confluences_worked_example with length_km Inf on a2",
  "an infinite length_km on a flowline with an aggregate_id stops", c("B-1"))

fixture(transform(sf::st_drop_geometry(sf::read_sf(file.path(out_dir,
  "get_confluences_worked_example.gpkg"))), length_km = ifelse(id == "a2", -2, length_km)),
  "get_subpath_length_negative",
  "get_confluences_worked_example with length_km -2 on a2",
  "a negative length_km on a flowline with an aggregate_id stops", c("B-1"))

# get_confluences' worked example with length_km as text: the numbers as text,
# and "unknown" on u1 and u2, which have no aggregate_id and are not read
fixture(transform(sf::st_drop_geometry(sf::read_sf(file.path(out_dir,
  "get_confluences_worked_example.gpkg"))),
  length_km = ifelse(id %in% c("u1", "u2"), "unknown", as.character(length_km))),
  "get_subpath_length_text",
  "get_confluences_worked_example with length_km as text, \"unknown\" on u1 and u2, which have no aggregate_id",
  "a text length_km is its number on the axis and is not read off it: the worked example's rows",
  c("B-2"))

# zero-length flowlines -------------------------------------------------------------
#
# chain Z of index_hydro_location_distance_zero_length: z1 1 km, z2 0, z3 2, z4 0.
#
#   line_id  from     to       pieces
#   z1       z2 50    z3 50    z3 0-50: z2 is one point, the top of z1
#   z2       z4 30    z1 50    z3 0-100, z1 50-100 (reversed; z4 is the top of z3)
#   z3       z3 0     z2 50    empty row: both the top of z1

fixture(data.frame(line_id = c("z1", "z2", "z3"), id = c("z2", "z4", "z3"),
  id_measure = c(50, 30, 0)),
  "get_subpath_zero_length_from",
  "synthetic; three from positions on chain Z of index_hydro_location_distance_zero_length",
  "a position on a zero-length flowline is the downstream end of that flowline, the upstream end of the one below; zero-length pieces are dropped",
  c("G-9"))

fixture(data.frame(id = c("z3", "z1", "z2"), id_measure = c(50, 50, 50)),
  "get_subpath_zero_length_to",
  "synthetic; the three to positions row-aligned with get_subpath_zero_length_from",
  "the other end of each zero-length subpath", c("G-9"))

# geometry --------------------------------------------------------------------------
#
# chain A in EPSG:5070, each line digitized upstream to downstream, lengths
# matching length_km: a1 (0 1000, 0 500, 0 0) 1 km, a2 (1000 2000, 0 2000,
# 0 1000) 2 km, a3 (1000 3000, 1000 2000) 1 km. Every cut is a dyadic fraction
# of a line with integer vertices, so both libraries give it exactly.
#
#   line_id  from      to        pieces and geometry
#   g1       a1 25     a3 50     a1 25-100 (0 1000, 0 500, 0 250); a2 whole; a3 0-50 (1000 2500, 1000 2000)
#   g2       a3 50     a1 25     the same pieces in walk order a3, a2, a1 (reversed)
#   g3       a2 12.5   a2 62.5   a2 12.5-62.5 (250 2000, 0 2000, 0 1250)
#   g4       a2 50     a2 50     empty row, empty geometry
#   g5       NA        a2 50     missing row, empty geometry

gsp_geom_net <- function(a2 = NULL) {
  g <- list(sf::st_linestring(rbind(c(0, 1000), c(0, 500), c(0, 0))),
    sf::st_linestring(rbind(c(1000, 2000), c(0, 2000), c(0, 1000))),
    sf::st_linestring(rbind(c(1000, 3000), c(1000, 2000))))
  if (!is.null(a2)) g[[2]] <- a2
  sf::st_sf(id = c("a1", "a2", "a3"), toid = c("", "a1", "a2"), aggregate_id = "A",
    length_km = c(1, 2, 1), geometry = sf::st_sfc(g, crs = 5070))
}

fixture(gsp_geom_net(), "get_subpath_geometry",
  "synthetic; chain A of three lines in EPSG:5070 with integer vertices, length_km equal to their length",
  "each piece's geometry cut from its flowline at 1 - id_to_measure / 100 to 1 - id_from_measure / 100 of its length from the first vertex, in the flowline's vertex order",
  c("G-9", "G-11"))

fixture(gsp_geom_net(sf::st_multilinestring(list(rbind(c(1000, 2000), c(0, 2000)),
  rbind(c(0, 2000), c(0, 1000))))),
  "get_subpath_geometry_multipart",
  "get_subpath_geometry with a2 as a MULTILINESTRING of two parts in flow order",
  "a multipart flowline is cut as its parts joined end to end in stored order, with a warning",
  c("G-10"))

fixture(gsp_geom_net(sf::st_linestring()), "get_subpath_geometry_empty",
  "get_subpath_geometry with empty geometry on a2",
  "a piece on a flowline with no line geometry stops", c("G-10"))

fixture(data.frame(line_id = paste0("g", 1:5), id = c("a1", "a3", "a2", "a2", NA),
  id_measure = c(25, 50, 12.5, 50, 50)),
  "get_subpath_geometry_from",
  "synthetic; five from positions on get_subpath_geometry",
  "cuts at dyadic fractions, a reversed subpath, an empty subpath, a missing end",
  c("G-11"))

fixture(data.frame(id = c("a3", "a1", "a2", "a2", "a2"),
  id_measure = c(50, 25, 62.5, 50, 50)),
  "get_subpath_geometry_to",
  "synthetic; the five to positions row-aligned with get_subpath_geometry_from",
  "the other end of each geometry subpath", c("G-11"))

# new_hope ------------------------------------------------------------------------
#
# Positions in NHDPlus names (COMID) on the new_hope fixture: every flowline of
# mainstem 2408056 (New Hope River) from its id_measure 0 to 100, which in
# 1.3.0 cut a sliver of about 1e-15 km from a neighbour on 86 of the 679
# flowlines with an aggregate_id; and twelve subpaths between flowlines of
# that mainstem and of Morgan Creek (2408909), half given from above. The to
# table carries COMID as text (I-1).

if (build("get_subpath_new_hope_from") || build("get_subpath_new_hope_to")) {

  nh_net <- hy(sf::read_sf(file.path(out_dir, "new_hope.gpkg")))
  nh_axis <- hydroloom:::aggregate_flowpath_axis(nh_net)

  gsp_nh <- "https://geoconnex.us/ref/mainstems/2408056"
  gsp_mc <- "https://geoconnex.us/ref/mainstems/2408909"

  on_nh <- nh_axis$id[nh_axis$aggregate_id == gsp_nh]
  on_mc <- nh_axis$id[nh_axis$aggregate_id == gsp_mc]

  pick <- function(v, k) v[round(seq(1, length(v), length.out = k))]

  a <- c(pick(on_nh, 6), pick(on_mc, 6))
  b <- c(rev(pick(on_nh, 6)), rev(pick(on_mc, 6)))
  am <- c(12.5, 30, 47.25, 61, 80.125, 95, 5, 22.5, 50, 77.75, 90, 99)
  bm <- c(88, 70.5, 52, 39, 20, 3.5, 91, 76, 50, 23, 10.25, 1)

  gsp_nh_from <- data.frame(line_id = c(paste0("w", seq_along(on_nh)), paste0("r", 1:12)),
    COMID = c(on_nh, a), id_measure = c(rep(0, length(on_nh)), am))
  gsp_nh_to <- data.frame(COMID = as.character(c(on_nh, b)),
    id_measure = c(rep(100, length(on_nh)), bm))
}

fixture(gsp_nh_from, "get_subpath_new_hope_from",
  "new_hope; every flowline of mainstem 2408056 from id_measure 0 to 100, and twelve subpaths on 2408056 and 2408909, in NHDPlus names",
  "a whole flowline gives itself alone, with no sliver of a neighbour; subpaths up and down two real mainstems",
  c("G-9", "B-4"))

fixture(gsp_nh_to, "get_subpath_new_hope_to",
  "new_hope; the to positions row-aligned with get_subpath_new_hope_from, COMID as text",
  "the other end of each new_hope subpath; an integer id named as text",
  c("I-1"))
