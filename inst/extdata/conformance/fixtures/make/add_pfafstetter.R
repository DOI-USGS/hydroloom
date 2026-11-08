# Function fixtures: add_pfafstetter (algorithms/add_pfafstetter.md). Sourced
# by make_fixtures.R with fixture() and build() in scope. Every fixture is
# aspatial and supplies topo_sort, levelpath (the topo_sort of the level
# path's outlet), and total_da_sqkm, so hy() reads a hy_topo and the codes
# come from those columns alone.

# A main river 1 (outlet) to 7 and five tributaries: 11 (with 12 above it and
# a small tributary 13 joining 11), 21, 31, 41, 51. The four largest by
# drainage area, 11, 31, 41, 51, split the main river at level 1; 21, the
# smallest, is coded only at level 2, inside interbasin 3, and 13 only inside
# basin 2. With max_level = 1 each takes the code of the flowline it enters:
# 21 is 3 and 13 is 2.
pf_worked <- data.frame(
  id = c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 11L, 12L, 13L, 21L, 31L, 41L, 51L),
  toid = c(0L, 1L, 2L, 3L, 4L, 5L, 6L, 2L, 11L, 11L, 3L, 4L, 5L, 6L),
  topo_sort = c(1:7, 8L, 9L, 10L, 11L, 12L, 13L, 14L),
  levelpath = c(rep(1L, 7), 8L, 8L, 10L, 11L, 12L, 13L, 14L),
  total_da_sqkm = c(136, 135, 84, 78, 47, 26, 15, 50, 20, 10, 5, 30, 20, 10))

fixture(pf_worked, "add_pfafstetter_worked_example",
  "synthetic; the worked example in algorithms/add_pfafstetter.md",
  "a main river split at its four largest tributaries; a fifth, smaller tributary (21) and a tributary of a tributary (13) coded only at level 2; tributaries already coded as basins (11, 31) are not tributaries of the interbasin they enter")

# A fixed permutation, no seed: the rows reversed.
fixture(pf_worked[rev(seq_len(nrow(pf_worked))), ], "add_pfafstetter_worked_example_shuffled",
  "add_pfafstetter_worked_example with its rows reversed",
  "the same network in another row order: the same codes, rows in the new input order",
  c("D-7", "D-14"))

# Five tributaries of a main river 1 to 6; 9 and 10 tie for the fourth
# largest drainage area, and "10" comes first in identifier byte order, so 10
# is a basin at level 1 and 9 is coded only inside interbasin 5.
pf_tie <- data.frame(
  id = 1:11,
  toid = c(0L, 1L, 2L, 3L, 4L, 5L, 1L, 2L, 3L, 4L, 5L),
  topo_sort = 1:11,
  levelpath = c(rep(1L, 6), 7:11),
  total_da_sqkm = c(195, 144, 103, 97, 91, 60, 50, 40, 5, 5, 30))

fixture(pf_tie, "add_pfafstetter_area_tie",
  "synthetic",
  "a tie for the fourth largest tributary (9 and 10, drainage area 5): identifier byte order picks 10",
  c("D-1", "D-16"))

fixture(pf_tie[rev(seq_len(nrow(pf_tie))), ], "add_pfafstetter_area_tie_shuffled",
  "add_pfafstetter_area_tie with its rows reversed",
  "the drainage-area tie in another row order: the same codes",
  c("D-1", "D-7"))

# Two tributaries, 10 and 9, both enter flowline 2. Along the main river they
# are ordered by their own topo_sort, 9 (4) before 10 (5), though "10" comes
# first in identifier byte order: 9 is basin 2 and 10 basin 4, and
# interbasin 3 between them holds no flowline.
pf_confluence <- data.frame(
  id = c(1L, 2L, 3L, 10L, 9L),
  toid = c(0L, 1L, 2L, 2L, 2L),
  topo_sort = c(1L, 2L, 3L, 5L, 4L),
  levelpath = c(1L, 1L, 1L, 5L, 4L),
  total_da_sqkm = c(9, 8, 3, 2, 2))

fixture(pf_confluence, "add_pfafstetter_confluence_tie",
  "synthetic",
  "two tributaries entering one main-river flowline, ordered by their own topo_sort (9 before 10), not by identifier byte order",
  "D-7")

fixture(pf_confluence[rev(seq_len(nrow(pf_confluence))), ], "add_pfafstetter_confluence_tie_shuffled",
  "add_pfafstetter_confluence_tie with its rows reversed",
  "the confluence tie in another row order: the same codes",
  "D-7")

# A tributary already a basin at level 1 (31, entering flowline 6) is never a
# tributary again: inside interbasin 19, whose main river is flowlines 5 and
# 6, the four small tributaries 51 to 54 are the basins, not 31 and three of
# them.
pf_ancestor <- data.frame(
  id = c(1:10, 31:34, 41:44, 51:54),
  toid = c(0L, 1:9, 6L, 7L, 8L, 9L, 1L, 2L, 3L, 4L, 5L, 5L, 5L, 5L),
  topo_sort = 1:22,
  levelpath = c(rep(1L, 10), 11:22),
  total_da_sqkm = c(699, 648, 607, 576, 555, 544, 443, 352, 271, 200,
    100, 90, 80, 70, 50, 40, 30, 20, 4, 3, 2, 1))

fixture(pf_ancestor, "add_pfafstetter_ancestor_tributary",
  "synthetic",
  "a level-1 basin (31) entering the top flowline of a level-2 interbasin (19): at level 3 it is not a tributary of interbasin 19, so the four small tributaries 51 to 54 all become basins")

# A main river with no tributary, carrying a stale pf_level_1 and a
# pf_level_3: one unit at level 1, digit 1 at each finer level; pf_level_1 is
# replaced and pf_level_3, above max_level = 2, is carried unchanged.
fixture(data.frame(
  id = 1:3, toid = c(0L, 1L, 2L), topo_sort = 1:3, levelpath = 1L,
  total_da_sqkm = c(3, 2, 1), pf_level_1 = 9, pf_level_3 = 999),
  "add_pfafstetter_no_tributary",
  "synthetic",
  "a main river with no tributary: codes 1, 11; an input pf_level_1 of 9 replaced and an input pf_level_3 of 999 carried")

# Two networks, each with its own terminal outlet (1 and 11) and one
# tributary: each basin is coded on its own, so the codes repeat.
fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 11L, 12L, 13L, 14L),
  toid = c(0L, 1L, 2L, 2L, 0L, 11L, 12L, 12L),
  topo_sort = 1:8,
  levelpath = c(1L, 1L, 1L, 4L, 5L, 5L, 5L, 8L),
  total_da_sqkm = c(10, 9, 3, 5, 20, 18, 6, 10)),
  "add_pfafstetter_two_basins",
  "synthetic",
  "two terminal outlets: each basin coded on its own, outlets 1 and 11 both coded 1, 11")

# A node table with a divergence: at the top of 3, flow splits into 3 (main,
# divergence 1) and the minor path 5 (divergence 2), which rejoins at the top
# of 2. add_toids() drops 5's upstream connection, so 5 is a level path of
# its own entering 2, and its total_da_sqkm as given (16) ranks it among the
# four tributaries of the main river 1, 2, 3, 4, 8, 11, ahead of 10 (1).
# topo_sort and levelpath are the pair add_levelpaths() gives on that toid.
fixture(data.frame(
  id = c(1L, 2L, 3L, 4L, 8L, 11L, 6L, 5L, 7L, 9L, 10L),
  fromnode = c(2L, 3L, 4L, 5L, 6L, 7L, 20L, 4L, 21L, 22L, 23L),
  tonode = c(1L, 2L, 3L, 4L, 5L, 6L, 2L, 3L, 5L, 6L, 7L),
  divergence = c(0L, 0L, 1L, 0L, 0L, 0L, 0L, 2L, 0L, 0L, 0L),
  topo_sort = 1:11,
  levelpath = c(rep(1L, 6), 7:11),
  total_da_sqkm = c(62, 50, 30, 42, 33, 30, 10, 16, 5, 3, 1)),
  "add_pfafstetter_divergence",
  "synthetic",
  "a node table with a minor path (5) that rejoins the main river: through add_toids() it is a tributary ranked by its total_da_sqkm as given, basin 4; returned without toid")

fixture(data.frame(
  id = 1:3, toid = c(0L, 1L, 1L), topo_sort = 1:3, levelpath = c(1L, 1L, 3L),
  total_da_sqkm = c(3, 1, NA)),
  "add_pfafstetter_missing_area",
  "synthetic",
  "S-6 missing value in total_da_sqkm (flowline 3): raises naming flowline 3",
  "S-6")

fixture(data.frame(
  id = integer(), toid = integer(), topo_sort = integer(), levelpath = integer(),
  total_da_sqkm = numeric()),
  "add_pfafstetter_zero_rows",
  "synthetic",
  "I-11 zero rows: the code columns present and typed",
  "I-11")
