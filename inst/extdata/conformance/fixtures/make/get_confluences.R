# Function fixtures: get_confluences (algorithms/get_confluences.md). Sourced
# by make_fixtures.R with fixture() and build() in scope. Each case reads a
# network fixture, an attribute table; one R-only case reads lines with a
# geometry and no length_km.
#
# The worked example (algorithms/get_confluences.md Worked example): A is
# a3 -> a2 -> a1, a1 the outlet; B (b2 -> b1) and F (f1) join A at the top of
# a2, G (g1) at the top of a1; C (c1) joins B at the top of b2, B's top
# flowline; u1, with no aggregate_id, drains to a3; E (e1) drains to u2, with
# no aggregate_id, which drains to a1; H (h1) is an outlet of its own.
#
#   id  toid  aggregate_id  length_km
#   a1  ""    A             1
#   a2  a1    A             2
#   a3  a2    A             3
#   g1  a1    G             1
#   f1  a2    F             1
#   b1  a2    B             2
#   b2  b1    B             1
#   c1  b2    C             1
#   u1  a3    NA            1
#   e1  u2    E             1
#   u2  a1    NA            1
#   h1  ""    H             1
#
# Confluences, in the row order of each tributary's bottom flowline:
# (A, G, a1), (A, F, a2), (A, B, a2), (B, C, b2), each at id_measure 100.

gc_net <- function() {
  data.frame(
    id = c("a1", "a2", "a3", "g1", "f1", "b1", "b2", "c1", "u1", "e1", "u2", "h1"),
    toid = c("", "a1", "a2", "a1", "a2", "a2", "b1", "b2", "a3", "u2", "a1", ""),
    aggregate_id = c("A", "A", "A", "G", "F", "B", "B", "C", NA, "E", NA, "H"),
    length_km = c(1, 2, 3, 1, 1, 2, 1, 1, 1, 1, 1, 1))
}

# The node form of an id/toid table: each flowline starts at node "n_<id>"
# and ends at the start node of its toid, or at "t_<id>" where its toid is
# not in the table.
gc_nodes <- function(x) {
  x$fromnode <- paste0("n_", x$id)
  x$tonode <- ifelse(x$toid %in% x$id, paste0("n_", x$toid), paste0("t_", x$id))
  x$toid <- NULL
  x[, c("id", "fromnode", "tonode", setdiff(names(x), c("id", "fromnode", "tonode")))]
}

# worked example, node form, permutation, topo_sort ----------------------------

fixture(gc_net(), "get_confluences_worked_example",
  "synthetic; the worked example in algorithms/get_confluences.md",
  "four confluences, two at one position, one at the top flowline of the receiver; tributaries with no aggregate_id or draining to one without are not confluences; output in tributary row order")

fixture(gc_nodes(gc_net()), "get_confluences_node",
  "synthetic; get_confluences_worked_example as a node table (fromnode, tonode, no toid)",
  "the hy_node form of the worked example gives the same rows in the same order")

fixture(gc_net()[12:1, ], "get_confluences_permuted",
  "synthetic; get_confluences_worked_example with its rows reversed",
  "the same rows, in the reversed tributary row order (D-7, D-14)",
  c("D-7", "D-14"))

fixture(transform(gc_net(), topo_sort = c(1L, 2L, 6L, 3L, 8L, 7L, 9L, 10L, 11L, 5L, 4L, 12L)),
  "get_confluences_topo_sort",
  "synthetic; get_confluences_worked_example with a topo_sort that increases upstream along every toid",
  "a topo_sort that orders each aggregate flowpath bottom first is read in place of a sort")

fixture(transform(gc_net(), topo_sort = c(6L, 2L, 1L, 3L, 8L, 7L, 9L, 10L, 11L, 5L, 4L, 12L)),
  "get_confluences_topo_sort_reversed",
  "synthetic; get_confluences_worked_example with a1 and a3 swapped in topo_sort, so A's topo_sort decreases upstream",
  "a topo_sort that does not order an aggregate flowpath bottom first stops")

fixture(transform(gc_net(), topo_sort = c(1L, 2L, 2L, 3L, 8L, 7L, 9L, 10L, 11L, 5L, 4L, 12L)),
  "get_confluences_topo_sort_tied",
  "synthetic; get_confluences_worked_example with topo_sort 2 on both a2 and a3, a2 the earlier row",
  "a topo_sort tied within an aggregate flowpath stops whatever the row order (D-7)",
  c("D-7"))

fixture(gc_net()[0, ], "get_confluences_zero_rows",
  "synthetic; get_confluences_worked_example with no rows",
  "a network with no rows (I-11)",
  c("I-11"))

# representations and dispatch ---------------------------------------------------

# a1 splits into a2 (main path, divergence 1) and c1 (minor path, divergence
# 2, aggregate_id C); b1 (B) drains to c1, d1 (D) to a1.
fixture(data.frame(
  id = c("a2", "a1", "c1", "b1", "d1"),
  toid = c("", "a2", "", "c1", "a1"),
  aggregate_id = c("A", "A", "C", "B", "D"),
  divergence = c(1L, 0L, 2L, 0L, 0L),
  length_km = 1),
  "get_confluences_divergence",
  "synthetic; a1 splits into a2 (A, main path) and c1 (C, minor path, divergence 2); b1 (B) drains to c1, d1 (D) to a1",
  "a tributary whose toid is a minor path (divergence 2) gives no confluence, with a warning; the others are kept")

# get_confluences_divergence with divergence as the hy_vocab.json labels of its
# codes, c1 "minor": read as 2 on ingest (SPEC I-16), so the rows and warning
# of get_confluences_divergence.
fixture(divergence_labels(data.frame(
  id = c("a2", "a1", "c1", "b1", "d1"),
  toid = c("", "a2", "", "c1", "a1"),
  aggregate_id = c("A", "A", "C", "B", "D"),
  divergence = c(1L, 0L, 2L, 0L, 0L),
  length_km = 1)),
  "get_confluences_divergence_labels",
  "synthetic; get_confluences_divergence with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: the rows and warning of get_confluences_divergence",
  c("I-16", "B-2"))

# get_confluences_divergence with divergence as text: c1 and d1 "?" have no
# numeric reading and are refused alike (algorithms/get_confluences.md
# Preconditions); the others read as numbers.
fixture(data.frame(
  id = c("a2", "a1", "c1", "b1", "d1"),
  toid = c("", "a2", "", "c1", "a1"),
  aggregate_id = c("A", "A", "C", "B", "D"),
  divergence = c("1", "0", "?", "0", "?"),
  length_km = 1),
  "get_confluences_divergence_not_number",
  "synthetic; get_confluences_divergence with divergence as text, c1 and d1 \"?\"",
  "a divergence with no numeric reading stops, naming each such flowline whether or not a tributary drains to it",
  c("B-1", "B-2"))

# get_confluences_divergence with divergence as text that reads as numbers,
# c1 "2.0": a minor path, as the number 2 is.
fixture(data.frame(
  id = c("a2", "a1", "c1", "b1", "d1"),
  toid = c("", "a2", "", "c1", "a1"),
  aggregate_id = c("A", "A", "C", "B", "D"),
  divergence = c("1", "0", "2.0", "0", "0"),
  length_km = 1),
  "get_confluences_divergence_text_number",
  "synthetic; get_confluences_divergence with divergence as text, c1 \"2.0\"",
  "a text divergence that reads as a decimal number is that number: the rows and warning of get_confluences_divergence",
  c("B-2", "B-4"))

# get_confluences_node with divergence as text: a2, which F and B join, holds
# "minor" and the others "?". A node table's divergence is not read, so the
# rows are get_confluences_node's, with no stop and no warning.
fixture(transform(gc_nodes(gc_net()),
  divergence = ifelse(gc_net()$id == "a2", "minor", "?")),
  "get_confluences_node_divergence_text",
  "synthetic; get_confluences_node with divergence as text, a2 \"minor\" and the others \"?\"",
  "a node table's divergence is not read and stops nothing: the rows of get_confluences_node")

# node n1: a_up (A) ends there, a_dn (A) and c1 (C) start there, b1 (B) ends
# there; A passes through n1, so B joins A at a_dn.
fixture(data.frame(
  id = c("a_dn", "a_up", "c1", "b1"),
  fromnode = c("n1", "n0", "n1", "n2"),
  tonode = c("n9", "n1", "n8", "n1"),
  aggregate_id = c("A", "A", "C", "B"),
  length_km = 1),
  "get_confluences_node_through",
  "synthetic node table; at n1, A passes through (a_up ends, a_dn starts), C starts (c1), and b1 (B) ends",
  "of two aggregate flowpaths that start at the node, the one that passes through it receives the tributary")

# node n1: b1 (B) ends there, c1 (C) and d1 (D) start there, nothing else
# ends there; node n3: c1 and x1 (X) end there, c2 (C) starts there.
fixture(data.frame(
  id = c("c2", "c1", "d1", "b1", "x1"),
  fromnode = c("n3", "n1", "n1", "n2", "n4"),
  tonode = c("n9", "n3", "n8", "n1", "n3"),
  aggregate_id = c("C", "C", "D", "B", "X"),
  length_km = 1),
  "get_confluences_node_ambiguous",
  "synthetic node table; at n1, b1 (B) ends and c1 (C) and d1 (D) start with no flowline passing through; at n3, x1 (X) joins C at c2",
  "a tributary at a node where two aggregate flowpaths start and none passes through gives no confluence, with a warning; the others are kept")

# a2 -> a1 (A); d1 (D) ends at a2's start node; b1 (B) has no tonode and c1
# (C) no fromnode, so b1 is a terminal and c1 receives nothing.
fixture(data.frame(
  id = c("a1", "a2", "d1", "b1", "c1"),
  fromnode = c("n1", "n2", "n4", "n5", NA),
  tonode = c("n9", "n1", "n2", NA, "n8"),
  aggregate_id = c("A", "A", "D", "B", "C"),
  length_km = 1),
  "get_confluences_node_missing",
  "synthetic node table; d1 (D) joins A at the start of a2; b1 (B) has no tonode and c1 (C) no fromnode",
  "a missing node joins nothing: no confluence for b1, none on c1 (RULES B-1)")

fixture(data.frame(id = c(1L, 1L, 2L, 3L, 4L), toid = c(2L, 3L, 0L, 0L, 2L),
  aggregate_id = c("A", "A", "A", "C", "D"), length_km = 1),
  "get_confluences_flownetwork",
  "synthetic; 1 has a row for each of two downstream flowlines, 2 and 3",
  "an id on more than one row (a flownetwork) stops")

fixture(gc_net()[, c("id", "aggregate_id", "length_km")],
  "get_confluences_no_topology",
  "synthetic; get_confluences_worked_example without toid",
  "a network with no toid and no fromnode and tonode stops (needs_topo)")

# stops on the aggregate flowpath axis -----------------------------------------

fixture(gc_net()[, c("id", "toid", "length_km")],
  "get_confluences_no_aggregate_id",
  "synthetic; get_confluences_worked_example without aggregate_id",
  "a network with no aggregate_id stops")

fixture(gc_net()[, c("id", "toid", "aggregate_id")],
  "get_confluences_no_length",
  "synthetic; get_confluences_worked_example without length_km",
  "a network with no length_km, and in R no geometry, stops")

fixture(transform(gc_net(), aggregate_id = ifelse(gc_net()$id == "c1", "A", gc_net()$aggregate_id)),
  "get_confluences_two_runs",
  "synthetic; get_confluences_worked_example with c1 given aggregate_id A, so A has two bottom flowlines",
  "two runs of flowlines given one aggregate_id stop, naming it")

# a1 (A) splits at n1 into a2 and a3, both A: one aggregate_id on both paths
# below a divergence
fixture(data.frame(
  id = c("a1", "a2", "a3"),
  fromnode = c("n0", "n1", "n1"),
  tonode = c("n1", "n2", "n3"),
  aggregate_id = "A",
  length_km = 1),
  "get_confluences_node_split",
  "synthetic node table; a1 (A) ends at n1, where a2 and a3, both A, start",
  "one aggregate_id on both paths below a divergence stops")

# geometry in place of length_km (R only) -----------------------------------------

if (build("get_confluences_geometry")) {
  g <- gc_net()[, c("id", "toid", "aggregate_id")]
  # each flowline 1 km long, due north, in EPSG:5070 meters
  g <- sf::st_sf(g, geom = lines_5070(lapply(seq_len(nrow(g)), function(i)
    c(i * 2000, 0, i * 2000, 1000))))
  fixture(g, "get_confluences_geometry",
    "synthetic; get_confluences_worked_example without length_km, each flowline a 1 km line in EPSG:5070",
    "R measures length_km from the geometry where the column is absent; Python stops")
}

# fix round: sentinels and stops (diff D-02 to D-04, hydro H-02, H-04) ---------

# the divergence fixture without b1, and a1's divergence missing: a missing
# divergence is not 2, so d1 (D) joins A at a1 with no warning
fixture(data.frame(
  id = c("a2", "a1", "c1", "d1"),
  toid = c("", "a2", "", "a1"),
  aggregate_id = c("A", "A", "C", "D"),
  divergence = c(1L, NA, 2L, 0L),
  length_km = 1),
  "get_confluences_divergence_missing",
  "synthetic; a2 (A, main path) and c1 (C, minor path, divergence 2) as in get_confluences_divergence, without b1; d1 (D) drains to a1, whose divergence is missing",
  "a receiving flowline with a missing divergence is not a minor path: the confluence is kept, with no warning")

# the worked example with g1's toid naming x9, a flowline not in the table:
# g1 is a terminal and G gives no row
fixture(transform(gc_net(), toid = ifelse(gc_net()$id == "g1", "x9", gc_net()$toid)),
  "get_confluences_toid_outside",
  "synthetic; get_confluences_worked_example with g1's toid x9, a flowline not in the table",
  "a tributary whose bottom flowline drains to a flowline outside the table is a terminal and gives no confluence")

# node n1: b1 (B) ends there; C passes through (c_up ends, c_dn starts) and
# so does D (d_up ends, d_dn starts), so B's receiver cannot be told; x1 (X)
# ends at n2, where only c_up starts: (C, X, c_up)
fixture(data.frame(
  id = c("c_dn", "c_up", "d_dn", "d_up", "b1", "x1"),
  fromnode = c("n1", "n2", "n1", "n3", "n4", "n5"),
  tonode = c("n9", "n1", "n8", "n1", "n1", "n2"),
  aggregate_id = c("C", "C", "D", "D", "B", "X"),
  length_km = 1),
  "get_confluences_node_two_through",
  "synthetic node table; at n1, b1 (B) ends and both C (c_up to c_dn) and D (d_up to d_dn) pass through; at n2, x1 (X) joins C at c_up",
  "a tributary at a node where two aggregate flowpaths both pass through gives no confluence, with a warning; the others are kept")

# the worked example with no length_km on b2 (B): the axis stops, naming b2
fixture(transform(gc_net(), length_km = ifelse(gc_net()$id == "b2", NA, gc_net()$length_km)),
  "get_confluences_length_missing",
  "synthetic; get_confluences_worked_example with no length_km on b2",
  "a missing length_km on a flowline with an aggregate_id stops (RULES B-1)")

# the worked example with no length_km on u1, which has no aggregate_id: not
# on the axis, not read; the worked example's rows
fixture(transform(gc_net(), length_km = ifelse(gc_net()$id == "u1", NA, gc_net()$length_km)),
  "get_confluences_length_missing_off_axis",
  "synthetic; get_confluences_worked_example with no length_km on u1, which has no aggregate_id",
  "a missing length_km on a flowline with no aggregate_id is not read: the worked example's rows")

# real networks ------------------------------------------------------------------

# new_hope (VERIFICATION 2.1), a node table in NHDPlus names with mainstemid as
# aggregate_id, and new_hope_3dhp, an id/toid table, are the shared fixtures
# built in make_fixtures.R.
