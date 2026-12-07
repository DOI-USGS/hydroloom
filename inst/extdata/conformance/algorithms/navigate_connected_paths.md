---
requires:
  pattern: [hy_topo]
  columns: [length_km]
  via:
    hy_node: add_toids
---

# navigate_connected_paths

## Signature

R: `navigate_connected_paths(x, outlets, status = FALSE)`. Python (ROADMAP §2, phase 3;
SPEC A-9): `navigate_connected_paths(network, outlets)`. `network` is R's `x` (A-9).
`outlets` is a data argument and positional in both languages. Python drops `status`
(RULES B-5): in R it prints two progress messages and shows `pbapply` progress bars, and
neither has a counterpart in Python, which writes no progress output.

| argument | type | default |
| --- | --- | --- |
| `x` / `network` | table of flowlines with `id`, `toid`, and `length_km` (R `data.frame` or sf; Python `pd.DataFrame` or GeoDataFrame) | required |
| `outlets` | identifiers, values of `id`, in one of three forms (Preconditions): a vector of ids; a list of two vectors of ids, the froms and the tos; or a table of two columns of ids | required |
| `status` | R only: `logical` length one | `FALSE` |

Return: a table with one row per pair of outlets that a path connects, in the order of
Algorithm step 1, and these columns, in this order:

| column | type |
| --- | --- |
| `id_1` | identifier, the first outlet of the pair, in the type of `id` (I-1): R `integer` or `character`, Python `str` |
| `id_2` | identifier, the second outlet of the pair, the same type |
| `network_distance_km` | `length` in km (S-2 unit of `length_km`), R `double`, Python float64 |
| `path` | the identifiers of the flowlines on the path, in walk order from `id_1` to `id_2` (Definition): R a list column of vectors in the type of `id`; Python an object column of `list` of `str` (I-2) |

R returns a `data.frame` and Python a `pd.DataFrame` with a `RangeIndex`. A pair whose two
outlets meet at one point, an outlet paired with itself or two flowlines that join at a
confluence, has distance 0 and an empty `path` (R `integer(0)` or `character(0)`, Python
`[]`).

The expectation layer stores one row per result row in result order (`returns: frame`,
`order: exact`): `id_1` and `id_2` as text (S-7), `network_distance_km` as a double, and
`path` as text, the identifiers of the path as decimal strings joined by `,` in path order,
`""` for an empty path. A GeoPackage layer holds atomic columns only, and the joined text
keeps one row per pair, empty paths included, where a long table of one row per flowline
would drop them (RULES P-3). Both harnesses build the joined text from the result; no
identifier in a case fixture contains a comma. The cases compare `network_distance_km` at
`atol` 1e-9 km, so the order of the floating-point sum does not bind.

Roxygen gives the argument and return prose (A-13): `outlets` "vector or list of length 2
of ids from data.frame", `status` "logical print status and progress bars?", returns
"data.frame containing the distance between pairs of network outlets and a list column
containing flowpath identifiers along path that connect outlets."

No named kernel (K-6). The walk below each outlet is language-local (K-1); R reads the
index `make_index_ids()` builds (`algorithms/make_index_ids.md`), and Python may walk the
`IndexIds` CSR of K-2 and K-3 or any equivalent map from a flowline to its one downstream
flowline.

## Preconditions

The network goes through `hy()` (R) or `as_hy` (Python), so NHDPlus `COMID`, `toCOMID`,
and `LENGTHKM` are read as `id`, `toid`, and `length_km`, and ingest raises what it raises
on its own (`id_missing`, `id_toid_pair_repeated`, and the identifier checks; RULES B-1).
Geometry, where present, is not read, and no CRS is checked (RULES B-3: a function that
reads a length column checks no CRS).

A `hy_node` table (`fromnode` and `tonode`, no `toid`) is converted with `add_toids()` and
its default `return_dendritic = TRUE`, R with the `hy_node_to_topo()` message, as the
`via` of `requires` gives (RULES B-3); the conversion raises its own keys, such as
`divergence_missing` on a node table with no `divergence`. The function then reads `id`,
`toid`, and `length_km` and no other column.

`outlets` is read in one of three forms (R 1.3.0's forms):

- A vector of ids, R an atomic vector with no `dim` and Python a list, tuple,
  one-dimensional array, Series, or Index of scalars, or a single scalar: every pair of
  its unique values.
- A list of two vectors of ids, the froms and the tos, R a `list` of two atomic vectors
  and Python a list or tuple of two list-likes (neither a `str`): the froms and tos paired
  element by element where the two have one length, and every from with every to where
  they differ.
- A table of exactly two columns of ids, R a `data.frame` and Python a `pd.DataFrame`,
  geometry dropped first where it is sf or a GeoDataFrame: one pair per row, first column
  then second.

Outlets are compared with `id` as text (I-1); in R an integer or a whole double compares
as its decimal string.

What is raised, in both languages; which comes first on an input with two of these
problems does not bind:

- The network has no `toid`, and no `fromnode` and `tonode` to build it from: stop with
  `needs_topo`, a representation error.
- The network has no `length_km` column: stop with `connected_paths_length_required`. R
  1.3.0 returned zero rows with a tibble warning.
- `outlets` is none of the three forms (a list of other than two elements, an element of
  the list that is not a vector, a table of other than two columns, a matrix, R `NULL`,
  Python `None` or a mapping): stop with `connected_paths_outlets_form`. R 1.3.0 stopped
  with `stopifnot()` text, or read the first two columns of a wider table.
- An outlet that is missing or is not an `id` in the network: stop with
  `outlet_not_in_network`, naming those outlets, each once, in the order given. 1.3.0
  typed "All outlets must be in x.".
- An `id` on more than one row of the network (the flownetwork pattern, I-6, where a
  flowline has a row for each downstream flowline): stop with
  `connected_paths_not_dendritic`, naming those ids, each once. This is
  `algorithms/is_dendritic.md` Definition rule 2: a flowline with two downstream
  connections has more than one path below it. 1.3.0 typed "x contains duplicate ids.
  Please remove duplicates before proceeding.", and its later "network must be dendritic"
  stop could not be reached, since a table with one row per `id` has one `toid` per
  flowline. A `divergence` column is not read: a table with one row per `id` whose minor
  paths carry `divergence` 2, as an NHDPlusV2 table after `hy()` does, has one downstream
  flowline per flowline and is walked as it stands, though `is_dendritic` answers `FALSE`
  for it (its rule 1).
- A missing `length_km` on any flowline, whether or not a path reaches it: stop with
  `connected_paths_length_missing`, naming the flowlines by `id` in row order (RULES B-1: a
  missing value in a column a function adds up along the network stops the call, as
  `add_pathlength` stops with `length_missing`). 1.3.0 returned a missing distance for
  every pair whose path held the flowline.
- A cycle in the network: stop with `network_cycle`, from the cycle check
  `make_index_ids` runs (D-8; `algorithms/make_index_ids.md` Preconditions). 1.3.0 did
  the same.

In both languages the text of every stop comes from `remedies.json` by key (A-10).

## Definition

Roxygen: given a dendritic network and set of ids, finds paths or lengths between all
identified flowpath outlets. This algorithm finds paths between outlets regardless of flow
direction.

The outlet of a flowline is its downstream end, the point where it meets the flowline its
`toid` names, or where it leaves the network when it is a terminal (B-4: a flowline whose
`toid` is not an `id` in the table). On a dendritic network each flowline has one flowline
below it or none, so from each outlet one chain of flowlines runs down to a terminal. Two
flowlines are connected when they reach the same terminal. Flowlines that reach different
terminals are not connected, and neither are two terminals whose `toid` values name the
same flowline outside the table: a `toid` outside the table contributes no connection
(I-4), so the table does not hold the point where they would meet.

For two connected flowlines A and B, the path is the line along the network from the
outlet of A to the outlet of B, down from A's outlet to the point where the chains below A
and B first meet, then up to B's outlet. It holds the flowlines below A that are not below
B, and the flowlines below B that are not below A. A and B themselves are not on it,
except that where B lies below A, B is on it, since the path runs from B's upstream end to
its outlet, and where A lies below B, A is on it. `network_distance_km` is the sum of the
`length_km` of the flowlines on the path, in km, so it is the length along the network
from one outlet to the other, regardless of the direction of flow. Where the chains meet
at the outlets themselves, as for two flowlines that join at a confluence or an outlet
paired with itself, the path is empty and the distance 0.

`path` lists the flowlines in walk order from the outlet of `id_1` to the outlet of
`id_2`: first the flowlines below `id_1` and not below `id_2`, in downstream order, then
the flowlines below `id_2` and not below `id_1`, in upstream order, the order the walk up
to `id_2`'s outlet meets them. So where `id_2` lies below `id_1`, `path` runs downstream
and ends with `id_2`; where `id_1` lies below `id_2`, it starts with `id_1` and runs
upstream.

The distance is between flowline outlets. A location along a flowline, as
`index_points_to_lines` returns, is `dn` km above its flowline's outlet
(`algorithms/get_partial_length.md`: `dn` in km, on the flowline the location's `id`
names). The indexing article combines the two: for a location a on flowline A and b on
flowline B below it, the length along the network from a to b is `dn` of a plus the
distance from A's outlet to B's outlet minus `dn` of b, and for two locations on flowlines
neither of which lies below the other it is the distance plus both `dn` values. This
function returns only the distance between the outlets.

## Algorithm

1. Pairs. The outlets form gives the pairs, in this order, which binds:
   - a vector: its unique values in first-appearance order, u_1 to u_k, and every pair
     (u_i, u_j) with i < j, in the order R's `combn(k, 2)` gives, (u_1, u_2), (u_1, u_3),
     …, (u_1, u_k), (u_2, u_3), …; fewer than two unique values give no pair;
   - a list of two vectors a and b of one length n, or a table of two columns a and b of n
     rows: (a_1, b_1), …, (a_n, b_n), in that order, repeated pairs and an outlet paired
     with itself kept;
   - a list of two vectors of lengths n ≠ m: every pair (a_i, b_j) with the first varying
     fastest, (a_1, b_1), (a_2, b_1), …, (a_n, b_1), (a_1, b_2), …, as R's `expand.grid`
     gives them; a vector of length 0 gives no pair.
2. Check the network and the outlets (Preconditions). Every value given is checked, a
   vector of one unique outlet included. With no pair, return the empty result: zero rows
   with the four columns, `id_1` and `id_2` in the type of `id` (I-11).
3. For each outlet in a pair, the chain below it: the flowline its `toid` names, the
   flowline that one's `toid` names, and so on, until a flowline with no flowline below it
   in the table, the terminal T. The outlet's own flowline is not in its chain; a terminal
   has an empty chain and is its own T.
4. For each pair (a, b) in step 1 order, with chains C_a and C_b and terminals T_a and
   T_b: where T_a ≠ T_b, the pair has no row. Otherwise `path` is the elements of C_a not
   in C_b, in chain order, followed by the elements of C_b not in C_a, in reverse chain
   order, and `network_distance_km` is the sum of `length_km` over `path`, 0 for an empty
   one. `id_1` is a and `id_2` is b, as the network's `id` values.
5. Return the rows of the connected pairs in step 1 order.

Binding: the pair order of step 1 and the leaving out of unconnected pairs; the path of
step 4, its walk order, and the distance as the sum of `length_km` over it; the empty
path and distance 0 of pairs that meet at their outlets; the stops; the column order and
types of the result. There is no tie rule: on a dendritic network the chain below an
outlet is unique. There is no sentinel in the result; a terminal is a flowline with no
flowline below it in the table, R's `toindid` 0 in the index (K-4).

## Postconditions

- Every row's `id_1` and `id_2` are outlets given, and the rows are the connected pairs
  of Algorithm step 1, in that order.
- A pair whose two flowlines reach different terminals has no row.
- `network_distance_km` equals the sum of `length_km` over the flowlines of `path`, within
  floating-point rounding, and is 0 exactly when `path` is empty.
- `path` holds no flowline twice and holds neither `id_1` nor `id_2` unless that flowline
  lies below the other one of the pair; where `id_2` lies below `id_1`, its last element is
  `id_2`, and where `id_1` lies below `id_2`, its first element is `id_1`.
- Consecutive flowlines of `path` meet end to end: the `toid` of one is the other, or the
  two have one `toid`. The first flowline of a non-empty `path` touches the outlet of
  `id_1`: it is `id_1`, the flowline `id_1`'s `toid` names, or a flowline whose `toid` is
  that one; the last touches the outlet of `id_2` the same way.
- Swapping `id_1` and `id_2` gives the same distance and the reversed `path`.
- The row for (a, a) has distance 0 and an empty `path`.
- Permuting the rows of the network leaves the result unchanged, row order and `path` order
  included (D-7).
- The inputs are not modified (A-8).
- No pair gives a result of zero rows with the four columns (I-11).

## Complexity

O(n) time and space per outlet for its chain, n flowlines, and O(k · n) over k unique
outlets; O(p · n) for p pairs to compare chains, with a set per chain. Building the index
is O(n) (`make_index_ids`).

## Edge cases

- The worked example (`navigate_connected_paths_worked_example`): a walk down to a
  terminal, a walk up from it, siblings at a confluence (distance 0, empty `path`), a pair
  one flowline apart, and unconnected pairs left out; the same network with its rows
  reversed gives the same result (`navigate_connected_paths_permuted`, D-7).
- The list form, one length (`navigate_connected_paths_list`): pairs element by element,
  an outlet paired with itself (distance 0), an unconnected pair left out. Lengths that
  differ (`navigate_connected_paths_list_grid`): every from with every to, the first
  varying fastest. The table form (`navigate_connected_paths_table`): one pair per row.
- One unique outlet, as `c(1, 1)`: no pair, zero rows (`navigate_connected_paths_one_outlet`).
  R 1.3.0 stopped with `combn`'s "n < m" (accident, B-3). A zero-row network with no pair
  gives zero rows (`navigate_connected_paths_zero_rows`, I-11).
- Two flowlines that join at a confluence: distance 0 and an empty `path`. R 1.3.0 left
  the pair out, as it left out an outlet paired with itself, so a connected pair looked
  unconnected (accident, B-1, B-3). A list of two single outlets, as `list(5, 5)`, stopped
  in 1.3.0 with "dim(X) must have a positive length" (accident).
- A flowline just above a terminal paired with one above it, or a pair on two separate
  trees where one is a terminal or just above one: R 1.3.0 read a chain of one flowline as
  a terminal and returned the other outlet's whole chain, so (1, 4) in the worked example
  network gave 8 km over 3 and 5 where the outlets are 3 km apart, and two terminals of
  separate trees were returned as connected. ROADMAP §4 row.
- `path` in R 1.3.0 held the dense positions of the flowlines in `make_index_ids`' index,
  not their identifiers, and listed the part below `id_2` in downstream order; `id_1` and
  `id_2` took the type of `outlets`, not of `id`. ROADMAP §4 row. The walker distances are
  unchanged (`navigate_connected_paths_walker`).
- A `toid` outside the table (`navigate_connected_paths_outside_toid`): the flowline is a
  terminal, and two terminals whose `toid` names the same flowline outside the table are
  not connected.
- A table of one row per `id` whose minor paths carry `divergence` 2
  (`navigate_connected_paths_divergence`): walked along `toid`.
- A node table (`navigate_connected_paths_node`): converted with `add_toids()`; R 1.3.0
  stopped with a dplyr error on the absent `toid` (accident, B-3).
- NHDPlus names (`navigate_connected_paths_nhdplus_names`): `COMID`, `toCOMID`, `LENGTHKM`
  read as `id`, `toid`, `length_km`.
- A real network: the roxygen example on `walker.gpkg` after `add_toids(hy(x))`, six
  outlets, fifteen pairs, all connected (`navigate_connected_paths_walker`): 5329303 to
  5329357 is 18.742 km, `path` from 5329303 up to 5329343, the flowline below 5329357.
- An outlet not in the network, or missing: stop, `outlet_not_in_network`
  (`navigate_connected_paths_outlet_unknown`). A form `outlets` cannot take: stop,
  `connected_paths_outlets_form` (`navigate_connected_paths_outlets_form`). A repeated
  `id`: stop, `connected_paths_not_dendritic`
  (`navigate_connected_paths_not_dendritic`). No `length_km`, or a missing value in it:
  stop, `connected_paths_length_required`, `connected_paths_length_missing`
  (`navigate_connected_paths_length_required`, `_length_missing`). A cycle: stop,
  `network_cycle` (`navigate_connected_paths_cycle`).
- A zero-length flowline on a path adds 0. A duplicated outlet in a vector is read once;
  a duplicated pair in the list or table form gives two equal rows. Empty name: not read.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| no `toid` and no `fromnode` and `tonode` | `needs_topo` |
| no `length_km` column | `connected_paths_length_required` |
| `outlets` in none of the three forms | `connected_paths_outlets_form` |
| an outlet missing or not an `id` | `outlet_not_in_network` |
| an `id` on more than one row | `connected_paths_not_dendritic` |
| a missing `length_km` | `connected_paths_length_missing` |
| a cycle | `network_cycle` |

`connected_paths_length_required`, `connected_paths_outlets_form`,
`connected_paths_not_dendritic`, and `connected_paths_length_missing` were drafted for
these conditions (agent-drafted, for the M6 read; RULES P-4). `needs_topo`,
`outlet_not_in_network`, and `network_cycle` are shared; their condition text describes
these inputs (RULES B-2). `add_toids` raises its own keys on a node table.

## References

- R source: `R/navigate_connected_paths.R` (`navigate_connected_paths`,
  `connected_paths_pairs`), `R/make_index_ids.R`, `R/hy_classes.R` (`hy_node_to_topo`).
- Article `vignettes/articles/indexing.Rmd`, "Network distance between indexes": `dn` from
  `get_partial_length` combined with this function's distance between flowline outlets.
- Descriptions: `algorithms/make_index_ids.md` (the index and its cycle check),
  `algorithms/get_partial_length.md` (`dn` in km on the flowline the index's `id` names),
  `algorithms/navigate_network_dfs.md` and `algorithms/navigate_hydro_network.md`
  (walks along `toid`, terminals, distances in km from `length_km`),
  `algorithms/is_dendritic.md` (rule 2, the repeated `id`), `algorithms/add_toids.md` (the
  node conversion), `algorithms/add_pathlength.md` (a missing length stops).
- SPEC G-2, G-3, S-2, S-4, S-7, D-1, D-7, D-8, I-1, I-2, I-4, I-6, I-11, K-1, K-2, K-3,
  K-4, K-6, A-8, A-9, A-10, A-13; RULES B-1, B-2, B-3, B-4, B-5, P-3.

## Worked example

Fixture `fixtures/navigate_connected_paths_worked_example.gpkg`, aspatial: 1 and 2 join at
the top of 3, 3 and 4 join at the top of 5, a terminal, and 6 is a terminal of its own.

| id | toid | length_km |
| --- | --- | --- |
| 1 | 3 | 1 |
| 2 | 3 | 2 |
| 3 | 5 | 3 |
| 4 | 5 | 4 |
| 5 | 0 | 5 |
| 6 | 0 | 6 |

`navigate_connected_paths(x, c(5, 1, 4, 2, 6))` returns six of the ten pairs; the four with
6 are left out, since 6 reaches another terminal:

| id_1 | id_2 | network_distance_km | path |
| --- | --- | --- | --- |
| 5 | 1 | 8 | 5, 3 |
| 5 | 4 | 5 | 5 |
| 5 | 2 | 8 | 5, 3 |
| 1 | 4 | 3 | 3 |
| 1 | 2 | 0 | (empty) |
| 4 | 2 | 3 | 3 |

Row 1: the chain below 5 is empty and the chain below 1 is 3, 5, so the path is 3, 5
reversed, from the outlet of 5 up through 5 and 3 to the outlet of 1, 5 + 3 = 8 km. Row 4:
below 1 is 3, 5 and below 4 is 5; 3 is below 1 and not below 4, so the path is 3, from the
top of 5 to the top of 3, 3 km. Row 5: 1 and 2 both drain to the top of 3, distance 0.
R 1.3.0 returned rows 1 to 4 with `path` as index positions, (1, 4) as 8 km, and (4, 2) as
8 km, and left out (1, 2).
