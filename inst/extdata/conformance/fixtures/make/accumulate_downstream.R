# Function fixtures: accumulate_downstream (algorithms/accumulate_downstream.md).
# Sourced by make_fixtures.R with fixture() and build() in scope. Every
# fixture is aspatial; the value accumulated is da_sqkm (local drainage
# area) unless a fixture says otherwise.

# A dendritic network: 1 -> 2 -> 3 -> 4 and 6 -> 7 -> 8 -> 9 -> 4, with 4 an
# outlet (toid 0), and 10 draining to 999, a flowline outside the table, so
# 10 is an outlet too (I-4). Totals: 1, 3, 6, 20, 1, 3, 6, 10, 5.
acc_worked <- data.frame(
  id = c(1L, 2L, 3L, 4L, 6L, 7L, 8L, 9L, 10L),
  toid = c(2L, 3L, 4L, 0L, 7L, 8L, 9L, 4L, 999L),
  da_sqkm = c(1, 2, 3, 4, 1, 2, 3, 4, 5))

fixture(acc_worked, "accumulate_downstream_worked_example",
  "synthetic; the worked example in algorithms/accumulate_downstream.md",
  "a dendritic network: a confluence at 4 and two chains; 10 drains to a flowline outside the table and is an outlet",
  c("D-12", "I-4"))

# A fixed permutation, no seed: the rows reversed.
fixture(acc_worked[rev(seq_len(nrow(acc_worked))), ], "accumulate_downstream_worked_example_shuffled",
  "accumulate_downstream_worked_example with its rows reversed",
  "the same network in another row order: the same totals, in the new input order",
  c("D-7", "D-14"))

# The worked example with an integer value column and a divergence_fraction
# of 0.5 on every flowline: one flowline per id, so no fraction is read, and
# the totals are double.
fixture(data.frame(acc_worked[, c("id", "toid")], n_value = as.integer(acc_worked$da_sqkm),
  divergence_fraction = 0.5),
  "accumulate_downstream_integer",
  "accumulate_downstream_worked_example with da_sqkm as the integer column n_value and divergence_fraction 0.5",
  "an integer value column returns double totals; on a network with one row per flowline divergence_fraction is not read")

# A split and a rejoin as a node table: 1 drains to node 2, where flow splits
# into 2 (main, divergence 1) and 3 (minor, divergence 2); 2 continues as 4,
# and 3 and 4 rejoin at node 5 above the outlet 5.
acc_div <- data.frame(
  id = 1:5,
  fromnode = c(1L, 2L, 2L, 3L, 5L),
  tonode = c(2L, 3L, 5L, 5L, 6L),
  divergence = c(0L, 1L, 2L, 0L, 0L),
  da_sqkm = c(1, 2, 4, 1, 8))

fixture(acc_div, "accumulate_downstream_divergence",
  "synthetic",
  "a node table with a split (main 2, minor 3) that rejoins above the outlet 5: dendritic routing gives the minor path its own value, total routing counts 1 once at 5",
  "I-6")

# accumulate_downstream_divergence with divergence as the hy_vocab.json labels
# of its codes; shared by the label cases of accumulate_downstream, add_toids,
# is_dendritic, and hy (SPEC I-16).
fixture(divergence_labels(acc_div), "divergence_labels",
  "accumulate_downstream_divergence with divergence as the hy_vocab.json labels none, main, minor",
  "a label is read as its code on ingest: each function gives its result on accumulate_downstream_divergence; hy() returns the codes as integer",
  c("I-16", "B-2"))

# divergence_labels with flowline 4's label missing, as a blank divergence on a
# coastline or pipeline flowline reads (SPEC I-16: R integer with NA, Python
# float64 with NaN).
acc_div_labels_missing <- divergence_labels(acc_div)
acc_div_labels_missing$divergence[4] <- NA_character_

fixture(acc_div_labels_missing, "divergence_labels_missing",
  "divergence_labels with divergence missing on flowline 4",
  "a label column with a missing value: hy() returns the codes with the missing value kept, R integer with NA, Python float64 with NaN",
  c("I-16", "B-2"))

# accumulate_downstream_divergence with divergence as the title-case labels a
# spreadsheet or attribute table export gives: no numeric reading after SPEC
# I-16, so total = FALSE stops naming every flowline; total = TRUE does not
# read divergence (RULES B-1, B-2).
fixture(transform(acc_div, divergence = c("None", "Main", "Minor", "None", "None")),
  "accumulate_downstream_divergence_not_number",
  "accumulate_downstream_divergence with divergence as None, Main, Minor",
  "a divergence with no numeric reading where flow splits: raises accumulate_divergence_not_number with total = FALSE naming 1 to 5; not read with total = TRUE",
  c("I-16", "B-2"))

# The same labels with the divergence_fraction of
# accumulate_downstream_divergence_fraction: divergence is not read where the
# fraction is present, so the fraction routes, 1, 2.75, 4.25, 3.75, 16 (RULES
# B-2).
fixture(cbind(transform(acc_div, divergence = c("None", "Main", "Minor", "None", "None")),
  divergence_fraction = c(1, 0.75, 0.25, 1, 1)),
  "accumulate_downstream_divergence_not_number_fraction",
  "accumulate_downstream_divergence_not_number with divergence_fraction 0.75 on the main path 2 and 0.25 on the minor path 3",
  "a divergence with no numeric reading beside divergence_fraction: divergence is not read, so the fraction routes and nothing stops",
  "B-2")

# accumulate_downstream_divergence with divergence as decimal text, the minor
# path as "2.0": read as the numbers (RULES B-2, B-4), 1, 3, 4, 4, 16.
fixture(transform(acc_div, divergence = c("0", "1", "2.0", "0", "0")),
  "accumulate_downstream_divergence_text_number",
  "accumulate_downstream_divergence with divergence as the text 0, 1, 2.0",
  "a text divergence that reads as a decimal number is that number: 2.0 is a minor path",
  c("B-2", "B-4"))

fixture(cbind(acc_div, divergence_fraction = c(1, 0.75, 0.25, 1, 1)),
  "accumulate_downstream_divergence_fraction",
  "accumulate_downstream_divergence with divergence_fraction 0.75 on the main path 2 and 0.25 on the minor path 3",
  "divergence-apportioned routing: 2 carries 0.75 and 3 carries 0.25 of the flow from 1",
  c("I-6", "D-13"))

# The same split as an edge list with every downstream connection: 1 has two
# rows, so hy() reads a flownetwork.
acc_fn <- data.frame(
  id = c(1L, 1L, 2L, 3L, 4L, 5L),
  toid = c(2L, 3L, 4L, 5L, 5L, 0L),
  divergence = c(0L, 0L, 1L, 2L, 0L, 0L),
  da_sqkm = c(1, 1, 2, 4, 1, 8))

fixture(acc_fn, "accumulate_downstream_flownetwork",
  "accumulate_downstream_divergence as id and toid, two rows for 1",
  "a flownetwork: each row returns its flowline's total",
  "I-6")

fixture(acc_fn[rev(seq_len(nrow(acc_fn))), ], "accumulate_downstream_flownetwork_shuffled",
  "accumulate_downstream_flownetwork with its rows reversed",
  "the flownetwork in another row order: the same totals, in the new input order",
  c("D-7", "D-14"))

# Three paths leave 1: 2 (main), 3 and 4 (minor), which rejoin at 7; 5 joins
# 2 at 6; 6 and 7 meet at the outlet 8. Every value is 1, so the total of a
# flowline counts it and its upstream flowlines, each once.
fixture(data.frame(
  id = c(1L, 1L, 1L, 5L, 2L, 3L, 4L, 6L, 7L, 8L),
  toid = c(2L, 3L, 4L, 6L, 6L, 7L, 7L, 8L, 8L, 0L),
  divergence = c(0L, 0L, 0L, 0L, 1L, 2L, 2L, 0L, 0L, 0L),
  val = 1),
  "accumulate_downstream_three_way_split",
  "synthetic; tests/testthat/test_accumulate.R \"part closed test\"",
  "one flowline split three ways, two minor paths rejoining before the main path: total routing counts 1 once at 7 and at 8")

# A split whose minor path never rejoins, as a node table: 1 drains to node
# 2, where flow splits into 2 (main) and 3 (minor), which ends at node 4, an
# outlet, as a canal leaving the basin; 2 continues as 4 to the outlet at
# node 5. Dendritic: 1, 3, 4, 11 (outlets 3 and 4 sum to 15); total: 1, 3,
# 5, 11 (outlets sum to 16, 1 counted at both).
fixture(data.frame(
  id = 1:4,
  fromnode = c(1L, 2L, 2L, 3L),
  tonode = c(2L, 3L, 4L, 5L),
  divergence = c(0L, 1L, 2L, 0L),
  da_sqkm = c(1, 2, 4, 8)),
  "accumulate_downstream_split_outlet",
  "synthetic",
  "a node table with a split whose minor path 3 ends at an outlet of its own and never rejoins: total routing counts 1 at both outlets, dendritic routing keeps the sum of da_sqkm",
  "I-6")

# The same split with divergence_fraction 0.75 on the main path 2 and 0.25 on
# the minor path 3, which sum to one at the split: 1, 2.75, 4.25, 10.75, and
# the outlets 3 and 4 sum to 15, the sum of da_sqkm (SPEC S-2).
fixture(data.frame(
  id = 1:4,
  fromnode = c(1L, 2L, 2L, 3L),
  tonode = c(2L, 3L, 4L, 5L),
  divergence = c(0L, 1L, 2L, 0L),
  da_sqkm = c(1, 2, 4, 8),
  divergence_fraction = c(1, 0.75, 0.25, 1)),
  "accumulate_downstream_split_outlet_fraction",
  "accumulate_downstream_split_outlet with divergence_fraction 0.75 on the main path 2 and 0.25 on the minor path 3",
  "divergence-apportioned routing where the minor path ends at an outlet of its own: fractions that sum to one at the split keep the sum of da_sqkm across the outlets",
  c("I-6", "S-2"))

# The split of accumulate_downstream_divergence with no divergence column.
fixture(acc_div[, c("id", "fromnode", "tonode", "da_sqkm")],
  "accumulate_downstream_node_split_no_divergence",
  "accumulate_downstream_divergence without its divergence column",
  "a node table with a split and no divergence column: converted with add_toids(), then raises with total = FALSE; total routing gives 1, 3, 5, 4, 16")

# A node table with no divergence column and no split: converted with
# add_toids(), 1 and 2 join at 3.
fixture(data.frame(id = 1:3, fromnode = c(1L, 2L, 3L), tonode = c(3L, 3L, 4L),
  da_sqkm = c(1, 2, 3)),
  "accumulate_downstream_node_no_divergence",
  "synthetic",
  "a node table with no divergence column and no split: converted with add_toids(); totals 1, 2, 6")

fixture(data.frame(id = integer(), toid = integer(), da_sqkm = numeric()),
  "accumulate_downstream_zero_rows",
  "synthetic",
  "I-11 zero rows: zero values, double",
  "I-11")

fixture(cbind(acc_div, divergence_fraction = c(1, 0.75, NA, 1, 1)),
  "accumulate_downstream_missing_fraction",
  "accumulate_downstream_divergence_fraction with no divergence_fraction on 3",
  "S-6 missing divergence_fraction where it is read (total = FALSE): raises naming flowline 3",
  "S-6")

fixture(transform(acc_fn, divergence = c(0L, 0L, 1L, NA, 0L, 0L)),
  "accumulate_downstream_missing_divergence",
  "accumulate_downstream_flownetwork with no divergence on 3",
  "S-6 missing divergence on a flownetwork: raises naming flowline 3 with total = FALSE; not read with total = TRUE",
  "S-6")

fixture(transform(acc_fn, da_sqkm = c(1, 5, 2, 4, 1, 8)),
  "accumulate_downstream_inconsistent",
  "accumulate_downstream_flownetwork with da_sqkm 1 and 5 on the two rows of 1",
  "the rows of one flowline disagree in the value column: raises naming flowline 1")

# accumulate_downstream_divergence_fraction with no divergence on 3: beside
# the fraction divergence is not read, so the fraction routes, 1, 2.75, 4.25,
# 3.75, 16 (RULES B-2).
fixture(transform(cbind(acc_div, divergence_fraction = c(1, 0.75, 0.25, 1, 1)),
  divergence = c(0L, 1L, NA, 0L, 0L)),
  "accumulate_downstream_fraction_missing_divergence",
  "accumulate_downstream_divergence_fraction with no divergence on 3",
  "a missing divergence beside divergence_fraction: divergence is not read, so the fraction routes and nothing stops",
  "B-2")

# accumulate_downstream_flownetwork with divergence 0 and 1 on the two rows
# of 1 and the fractions of accumulate_downstream_divergence_fraction: beside
# the fraction divergence is not read, so the fraction routes, 1, 1, 2.75,
# 4.25, 3.75, 16 (RULES B-2). A flownetwork, since a node table has one row
# per flowline and its rows cannot disagree.
fixture(transform(acc_fn, divergence = c(0L, 1L, 1L, 2L, 0L, 0L),
  divergence_fraction = c(1, 1, 0.75, 0.25, 1, 1)),
  "accumulate_downstream_fraction_inconsistent_divergence",
  "accumulate_downstream_flownetwork with divergence 0 and 1 on the two rows of 1 and divergence_fraction 0.75 on 2 and 0.25 on 3",
  "rows of one flowline that disagree in divergence beside divergence_fraction: divergence is not read, so the fraction routes and nothing stops",
  c("B-2", "I-6"))

# accumulate_downstream_flownetwork with the fractions of
# accumulate_downstream_divergence_fraction and no divergence column: beside
# the fraction divergence is not read, so the column is not required and the
# fraction routes, 1, 1, 2.75, 4.25, 3.75, 16 (RULES B-2).
fixture(transform(acc_fn[, c("id", "toid", "da_sqkm")],
  divergence_fraction = c(1, 1, 0.75, 0.25, 1, 1)),
  "accumulate_downstream_fraction_no_divergence",
  "accumulate_downstream_flownetwork without its divergence column and with divergence_fraction 0.75 on 2 and 0.25 on 3",
  "divergence_fraction and no divergence column where flow splits: divergence is not read, so the column is not required and the fraction routes",
  c("B-2", "I-6"))

fixture(acc_fn[, c("id", "toid", "da_sqkm")],
  "accumulate_downstream_flownetwork_no_divergence",
  "accumulate_downstream_flownetwork without its divergence column",
  "a flownetwork with no divergence column: raises with total = FALSE; total routing gives 1, 1, 3, 5, 4, 16")

# 10 and 20 drain to 30, and 20 also to 40: no junction point can start 30
# (get_bridge_flowlines.md), so total routing stops naming 30.
fixture(data.frame(
  id = c(10L, 20L, 20L, 30L, 40L),
  toid = c(30L, 30L, 40L, 0L, 0L),
  divergence = c(0L, 1L, 2L, 0L, 0L),
  da_sqkm = 1),
  "accumulate_downstream_unrepresentable",
  "synthetic; the bridge_junctions_unrepresentable example in dev/plan/BACKLOG.md",
  "flowlines draining to 30 also drain to different others: total routing stops naming 30 by id")

fixture(data.frame(id = 1:3, da_sqkm = 1),
  "accumulate_downstream_no_toid",
  "synthetic",
  "a table with an identifier and no toid or fromnode/tonode: raises needs_topo")

# 2 and 3 drain to each other above 1.
fixture(data.frame(id = 1:3, toid = c(0L, 3L, 2L), da_sqkm = 1),
  "accumulate_downstream_cycle",
  "synthetic",
  "2 and 3 drain to each other: raises network_cycle from the sort",
  "D-8")
