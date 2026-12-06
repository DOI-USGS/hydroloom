---
requires:
  pattern: [none]
  columns: []
  via: {}
---

# disambiguate_indexes

## Signature

R: `disambiguate_indexes(indexes, flowpath, hydro_location)`.

| argument | type | default |
| --- | --- | --- |
| `indexes` | table of candidate indexes, as `index_points_to_lines` returns with `max_matches` above 1, carrying `point_id`, `id`, and `offset` under hydroloom names or their aliases (NHDPlus `COMID` for `id`), and any other columns; R data.frame, Python DataFrame | required |
| `flowpath` | table of two columns besides any geometry, read by position: the flowline identifier, joined to `indexes` `id`, then the value compared, a number (such as NHDPlus `TotDASqKM`) or a name (such as `GNIS_NAME`); column names are not read; R data.frame or sf, Python DataFrame or GeoDataFrame | required |
| `hydro_location` | table of two columns besides any geometry, read by position: the point identifier, joined to `indexes` `point_id`, then the value compared, of the same kind as `flowpath`'s; column names are not read; R data.frame or sf, Python DataFrame or GeoDataFrame | required |

Python (ROADMAP §2, phase 3; SPEC A-9): `disambiguate_indexes(indexes, flowpath, hydro_location)`. `indexes` is already the operand noun (A-9), and all three are data, positional, as R has them. There are no other arguments, so nothing is dropped (RULES B-5).

The two modes are chosen by the type of the two value columns: both numbers, by magnitude; both text, by name (Algorithm). A number is R `numeric` (`integer` or `double`) and Python an integer or float dtype, `bool` excluded; text is R `character` and Python an object or string dtype whose present values are `str`. A missing value is R `NA` and Python `None` or NaN.

Return: the rows of `indexes` kept, at most one per `point_id`, with every column of `indexes`, its values, and its types unchanged, in the order the rows have in `indexes`. The row order binds and cases compare under `order: exact`. `indexes` from `index_points_to_lines` are in point order, so the result is too; an `indexes` table in another order keeps that order. A point absent from the result had no candidate kept (Algorithm, missing values). The columns keep the caller's names in Python, and in R where `flowpath` is not an `hy` object; an `hy` `flowpath` returns the hydroloom names of `indexes`, as R 1.3.0 did (R only; no case). The result is a plain table: R the class of `indexes`, a `data.frame` from `index_points_to_lines`, where 1.3.0 returned a tibble; Python a `pd.DataFrame` with a fresh `RangeIndex`.

The input columns are read as `algorithms/index_points_to_lines.md` (Signature) writes them, which this description cites rather than restates: `point_id` is the position of the point in the `points` given to `index_points_to_lines`, counted from 1, so `hydro_location`'s first column holds those positions; `offset` is the distance in meters from the point to the flowline; `id` is the flowline. Both joins compare identifiers as text, each as its decimal string (I-1, I-2): a `hydro_location` identifier of R `1` or `1L`, Python `1`, `1.0`, or `"1"`, joins a `point_id` of 1.

Named kernel (K-6, G-16): `string_score(a, b)`, in `R/kernel-string.R` and `hydroloom/_kernels/string.py`, the same signature in both:

| argument | type and shape | meaning |
| --- | --- | --- |
| `a` | text, (n): R `character`, Python a one-dimensional sequence or array of `str` | one name of each of n pairs, already normalized (Algorithm step 3) |
| `b` | text, (n), as `a` | the other name of each pair, already normalized, pair i with `a[i]` |

It returns a float64 array of length n, in pair order: for pair i, 1 − d / max(len(a[i]), len(b[i])), where d is the unit-cost Levenshtein distance between `a[i]` and `b[i]` (each insertion, deletion, and substitution of one character costs 1) and len counts characters, and 0 where either name is empty, the two both empty included. R computes d with `utils::adist()` at its default costs, and Python with a Wagner–Fischer loop (G-16); `difflib`'s ratio is a different score and is not used. A character is a Unicode code point; every name a case holds is ASCII, and R on Windows counts a character outside the Basic Multilingual Plane as two, which no name in hydrography is known to hold. The kernel takes no missing value (the caller makes a missing name empty), holds no tie rule, and knows nothing of identifiers or of the abbreviation table (K-6, K-9). It binds by signature and results; d and the lengths are integers, so the score is the same float64 in both languages, and a score of exactly 0.6, where d / max is 2/5, compares equal to 0.6.

### Docstring (A-13)

The composed docstring is unit 6's; this description settles what it says. The roxygen calls the value columns "numeric or ascii"; the normalization, the 0.6 rule, and the byte-order tie are the rules of this description, and the R change of this unit corrects the `@description` and `@returns` sentences it made false (the case-insensitive `adist` score, duplicates returned on a tie), and the `@param hydro_location` sentence that said its first column joins the `id` of the indexes, where it joins `point_id`, false in 1.3.0 too. The other sentences, "data.frame indexes deduplicated according to the minimum difference" among them, which the change did not make false, wait for the maintainer in BACKLOG (Any time).

## Preconditions

`indexes` is not a network and does not go through `hy()` (R) or `as_hy` (Python): its names are aligned to the vocabulary (R `align_names()`; Python the same alias table, RULES B-4), and the function reads `point_id`, `id`, and `offset` and passes every other column through. `flowpath` and `hydro_location` are read by position after their geometry column, if any, is dropped, and their column names are not read, as the roxygen says; R 1.3.0 called `hy()` on `flowpath`, which warned where its first column was not an `id` alias. No input is a network, so the pattern is `none` and the `hy_capabilities` code table has no row for it (`algorithms/hy_capabilities.md`), as for `index_points_to_waterbodies`. It reads none of the 3DHP fields `uplevelpath`, `arbolatesum`, `terminalpath`, or `terminalflag` (BACKLOG M6, 3DHP aliases row). What is raised, each in both languages; which comes first on an input with two of these problems does not bind:

- `indexes` lacking any of `point_id`, `id`, and `offset` after its names are aligned: stop with `disambiguate_indexes_columns_missing`, naming the missing columns. R 1.3.0 also required `aggregate_id` and `aggregate_id_measure`, which `index_points_to_lines` returns only for a network that carries them, so it stopped on the indexes of a network with no reachcode.
- `flowpath` or `hydro_location` not of two columns besides any geometry: stop with `disambiguate_two_columns`, naming the tables.
- The two value columns not both numbers or both text: stop with `disambiguate_metric_types`. An R factor is neither.
- A row of `indexes` with a missing `point_id`, `id`, or `offset`: stop with `disambiguate_indexes_value_missing`, naming the rows by position counted from 1, since the identifier can be the problem (RULES B-2).
- An identifier on more than one row of `flowpath`: stop with `disambiguate_flowpath_id_repeated`; of `hydro_location`: `disambiguate_hydro_location_id_repeated`; each naming the identifiers as text, each once, in input row order. A repeated identifier gives a flowline or a point two values, two readings, which RULES B-2 refuses; R 1.3.0 joined every row and could return a candidate twice. A missing identifier in either table matches nothing and is not a repeat.

In both languages the text of every stop comes from `remedies.json` by key (A-10). The function warns on nothing.

## Definition

Roxygen: given a set of flowline indexes and numeric or ascii criteria, return closest match.

For each point, write C for its candidate flowlines, the rows of `indexes` with its `point_id`, and for each candidate j its `offset` o(j) and its rank r(j) = round(o(j) / `tie_tol`), with `tie_tol` 1 m (D-10). By magnitude, with v(p) the point's value from `hydro_location` and v(j) the flowline's from `flowpath`, the point keeps the candidate with the smallest |v(j) − v(p)| among those where both values are present, and candidates of equal difference by identifier byte order (D-1); a point with no such candidate keeps none. By name, with s(j) = `string_score` of the normalized names of j and p, the point keeps the candidate of smallest rank among those with s(j) ≥ 0.6, or, where none scores 0.6, the candidate of smallest rank among all; candidates of equal rank by identifier byte order (G-16). Every point with a candidate keeps one by name.

The name rule is hydrolink's `name_match` method (USGS hydrolink, `nhd_mr.py`): the nearest flowline whose name meets the similarity cutoff, 0.6 by default, else the nearest flowline. A name match therefore beats a nearer flowline with another name, and among flowlines that all match, or all fail to, distance decides, not the score. hydrolink also prefers an exact name match over a nearer partial one; G-16 does not, so a flowline scoring 0.6 at 5 m beats one scoring 1 at 6 m.

A choice is only as good as the attribute. Drainage area separates a large river from a small tributary well and neighboring flowlines on one river poorly: a flowline's total drainage area is at its outlet, so a gage partway along drains less, and the flowline above or below can be closer in area (the indexing article's McFarland gages). Names separate a named river from an unnamed channel or another river, and cannot separate flowlines that share a name. A point name that carries more than the stream's name, such as a USGS station name "YAHARA RIVER AT WINDSOR, WI", scores below 0.6 against "Yahara River" (0.46) and falls back to the nearest candidate.

## Algorithm

1. Align the names of `indexes`; check, as Preconditions state. Drop the geometry of `flowpath` and `hydro_location`, and read the first column of each as the identifier and the second as the value; the mode is magnitude where both values are numbers and name where both are text.
2. Join. For each row of `indexes`, the flowline value is the `flowpath` value on the row whose identifier equals the row's `id`, and the point value the `hydro_location` value on the row whose identifier equals its `point_id`, identifiers compared as text (I-1). A row whose `id` is not in `flowpath` has a missing flowline value, and a row whose `point_id` is not in `hydro_location` a missing point value.
3. Name normalization (G-16, binding), applied to every flowline name and point name in the name mode:
   1. a missing name is the empty name;
   2. lowercase: each character to its lowercase form, R `tolower()`, Python `str.lower()`, which agree on the ASCII letters; outside ASCII each language's own lowercase mapping applies, and no case holds such a letter;
   3. punctuation stripped: each of the 32 ASCII punctuation characters ``!"#$%&'()*+,-./:;<=>?@[\]^_`{|}~`` is replaced by a space;
   4. whitespace collapsed: each ASCII space, tab, line feed, vertical tab, form feed, and carriage return is a space, every run of spaces becomes one, and a leading and a trailing space are removed;
   5. abbreviations expanded: the name is split at its spaces into words, and each word that is a key of `abbreviations.json` `abbreviations` is replaced by its value, in one pass, a value not itself expanded; the words are joined by single spaces. The table, from USGS hydrolink's `clean_water_name`, is `st` and `str` to `stream`, `rv` to `river`, `unt` to `unnamed tributary`, `trib` to `tributary`, `ck` to `creek`, and `br` to `branch`. Both languages read the file as it stands at run time, so a key added there applies to both.

   No stop word is removed (G-16; DESIGN §7). So "Big Rv." is "big river", "Clear Ck" is "clear creek", and "Mill's Creek (upper)" is "mill s creek upper".
4. Score, by name: s = `string_score(a, b)` with `a` the normalized flowline names and `b` the normalized point names, row by row; an empty name on either side scores 0 (S-6).
5. Select, per point, the first candidate in this order, binding:
   - magnitude: candidates with both values present, by |flowline value − point value| in float64, compared exactly, then by `id` in byte order (D-1); candidates with a missing value, or with a difference that is NaN, are not ordered and not kept;
   - name: every candidate, those with s ≥ 0.6 first, then by rank r = round(`offset` / `tie_tol`) with halves to even (R `round()`, numpy `np.round`) and `tie_tol` = 1 m, the D-10 constant, then by `id` in byte order: identifiers compared as text in code-point order, an integer `id` as its decimal string, so `30` comes before `4` (D-1, G-16).

   Candidates equal on every key, which only a repeated (`point_id`, `id`) pair gives, are taken in `indexes` row order: R `order(method = "radix")` and a stable sort in Python.
6. Return the rows kept, in `indexes` row order, every column as it arrived.

Binding: the two modes and their choice by type, the joins as text, the normalization of step 3 with its character sets and its one-pass expansion, the kernel's results, the 0.6 rule with `>=`, the rank with halves to even, the missing-value rules, the byte-order tie rule, at most one row per point, and the row order of step 6. Step order otherwise does not bind beyond Preconditions. Below the kernel boundary (K-1, K-5) is the score; normalization, the joins, and the selection are language-local. No CSR index is built (K-2, K-3).

The G-9 boundary rule of `index_points_to_lines` (Algorithm step 6) is not applied here: two candidates at one rank, such as the flowlines ending and starting at a confluence vertex, are ordered by byte order, since the function has no geometry to find the shared vertex. Where both carry the point's name, the kept flowline can be the upper one at `id_measure` 0 where `index_points_to_lines` with `max_matches = 1` would have given the lower one at 100.

## Postconditions

- Every row of the result is a row of `indexes`, with the same values in every column, and the rows are in `indexes` row order.
- No `point_id` appears on two rows of the result.
- By name, every `point_id` of `indexes` appears in the result.
- By magnitude, a `point_id` appears in the result exactly when some candidate of the point has both a flowline value and a point value present, the difference not NaN.
- By magnitude, for each point in the result, no candidate with both values present has a smaller difference, nor an equal difference and an `id` before the kept one in byte order.
- By name, for each point in the result: where some candidate scores at least 0.6, the kept one does, and no candidate scoring at least 0.6 has a smaller rank, nor an equal rank and an `id` before it in byte order; where none does, no candidate has a smaller rank, nor an equal rank and an `id` before it in byte order.
- The result does not depend on the row order of `flowpath` or `hydro_location`, and the kept rows do not depend on the row order of `indexes` for a table whose (`point_id`, `id`) pairs are unique.
- Zero rows of `indexes` return zero rows with every column of `indexes`, typed (I-11).

## Complexity

For n rows of `indexes` and names of at most L characters: the joins are O(n + F + H) for F rows of `flowpath` and H of `hydro_location` with hashing, the score O(n L²) time and O(L) space per pair (O(L²) in R's `adist`), and the selection O(n log n) for the sort.

## Edge cases

- The worked example: a name match farther than a flowline of another name; two flowlines of the point's name at one distance, a tie byte order decides, `30` before `4`, where the input lists `4` first; every name below 0.6, where the nearest wins over the higher score (`disambiguate_indexes_worked_example`; G-16). The same rows by drainage area, with a tie of equal difference (`_worked_example_magnitude`). R 1.3.0 returned the highest score, so 32 (Elk Fork, 0.56) for point 3, and both rows of each tie.
- An empty name, on the point or the flowline, scores 0, and a missing name is empty: a point with an empty or missing name keeps its nearest candidate (`disambiguate_indexes_empty_name`; S-6). R 1.3.0 scored two empty names NaN and dropped the point, and dropped a point with a missing name on any candidate.
- A name scoring exactly 0.6 is a match (`disambiguate_indexes_threshold`).
- A shared generic word carries two different streams near the cutoff: "Bear Creek" and "Mill Creek" score 0.6 and match, and "Elk Creek" and "Elk Fork" score 0.56 and do not. No stop word is removed (G-16), so "creek", "run", and "branch" count as letters like any other.
- hydrolink's `st` expands to "stream", so "St. Croix River" is "stream croix river"; against a flowline named "Saint Croix River" it scores 0.72, where the unexpanded "st croix river" would score 0.82. Both are above 0.6.
- hydrolink's `clean_water_name` also deletes text in parentheses or brackets; G-16 strips the punctuation and keeps the words.
- By magnitude, a point with no value in `hydro_location`, or absent from it, has no row: the indexing article sets a gage's missing drainage area to `NA` so that the point drops out, as R 1.3.0 did. A candidate with no value in `flowpath`, or absent from it, is left out and the others are compared (`disambiguate_indexes_missing_value`). R 1.3.0 dropped every candidate of a point where any one had no value.
- By name, a point absent from `hydro_location` and a flowline absent from `flowpath` have the empty name and score 0 (`disambiguate_indexes_missing_value_names`).
- One candidate: kept, whatever its score or difference (`disambiguate_indexes_one_candidate`, `_one_candidate_magnitude`). A point with one candidate needs no disambiguation; `max_matches = 1` gives the same row.
- A repeated (`point_id`, `id`) pair, as a merged NHDPlusHR and 3DHP extract with a repeated `id` gives: both rows are candidates, and the first in `indexes` row order of two equal rows is kept.
- R on geographic points returns `offset` in degrees for this release (`algorithms/index_points_to_lines.md`, Preconditions): every candidate within half a degree has rank 0, so by name byte order decides among the candidates on the same side of the 0.6 rule, not distance. Index in a projected CRS.
- Zero rows of `indexes`: zero rows (`disambiguate_indexes_zero_rows`, I-11).
- `indexes` lacking `offset`, a row with no `offset`, a `flowpath` of three columns, names compared with numbers, and an identifier repeated in `flowpath` or `hydro_location`: stop (`_no_offset`, `_offset_missing`, `_three_columns`, `_metric_types`, `_flowpath_id_repeated`, `_hydro_location_id_repeated`).

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| `indexes` lacks `point_id`, `id`, or `offset` | `disambiguate_indexes_columns_missing` |
| a row of `indexes` with a missing `point_id`, `id`, or `offset` | `disambiguate_indexes_value_missing` |
| `flowpath` or `hydro_location` not of two columns besides geometry | `disambiguate_two_columns` |
| value columns not both numbers or both text | `disambiguate_metric_types` |
| an identifier repeated in `flowpath` | `disambiguate_flowpath_id_repeated` |
| an identifier repeated in `hydro_location` | `disambiguate_hydro_location_id_repeated` |

Every key was drafted for these conditions (agent-drafted, for the M6 read; RULES P-4).

## References

- R source: `R/disambiguate.R` (`disambiguate_indexes`, `normalize_names`, `hy_abbreviations`), `R/kernel-string.R` (`string_score`).
- Tests: `tests/testthat/test_index.R` ("disambiguate", the NHDPlusV2 sample), `tests/testthat/test_disambiguate.R` (the kernel and the normalization).
- USGS hydrolink (Wieferich, D.J., hydrolink Python package, https://code.usgs.gov/sas/bioscience/hlt/hydrolink, commit a34a5174): `hydrolink/utils.py` `clean_water_name`, the abbreviation table in `inst/extdata/abbreviations.json`; `hydrolink/nhd_mr.py` `select_closest_flowline_w_name_match`, the nearest flowline meeting `similarity_cutoff`, 0.6, else the nearest. hydrolink scores with `difflib.SequenceMatcher`, which G-16 replaces with Levenshtein.
- Levenshtein, V.I., 1966, Binary codes capable of correcting deletions, insertions, and reversals: Soviet Physics Doklady, v. 10, no. 8, p. 707–710; Wagner, R.A., and Fischer, M.J., 1974, The string-to-string correction problem: Journal of the ACM, v. 21, no. 1, p. 168–173.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `GNIS_NAME`, the feature name of each flowline from the Geographic Names Information System, blank where the flowline has none; `TotDASqKM`, the total upstream drainage area at the flowline's downstream end.
- Article: `vignettes/articles/indexing.Rmd` ("Resolving ambiguity", the by-name paragraph and counts rewritten under G-16 in this change).
- Descriptions: `algorithms/index_points_to_lines.md` (the `indexes` columns, `point_id`, `offset` in meters, the D-10 rank), `algorithms/hy_capabilities.md` (no row).
- SPEC G-16, D-1, D-10, I-1, I-2, I-11, K-1, K-2, K-5, K-6, K-9, A-9, A-10, A-13, S-6; DESIGN §7; RULES B-1, B-2, B-3, B-4, B-5, P-3, P-4.

## Worked example

Fixture `fixtures/disambiguate_indexes_worked_example.gpkg`, the indexes `index_points_to_lines(lines, points, max_matches = 5)` returns for three points on the synthetic network of `fixtures/make/disambiguate_indexes.R` (EPSG:5070; each point's rows reversed), with `flowpath` `fixtures/disambiguate_indexes_flowline_names.gpkg` and `hydro_location` `fixtures/disambiguate_indexes_point_names.gpkg`:

| point_id | COMID | offset | GNIS_NAME | point name | normalized | score |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | 12 | 30 | Big River | Big Rv. | big river / big river | 1 |
| 1 | 11 | 10 | Mill Creek | Big Rv. | mill creek / big river | 0.3 |
| 2 | 4 | 20 | Deer Creek | Deer Creek | deer creek / deer creek | 1 |
| 2 | 30 | 20 | Deer Creek | Deer Creek | deer creek / deer creek | 1 |
| 2 | 23 | 5 | Fox Run | Deer Creek | fox run / deer creek | 0.2 |
| 3 | 32 | 15 | Elk Fork | Elk Creek | elk fork / elk creek | 0.56 |
| 3 | 31 | 8 | Fox Run | Elk Creek | fox run / elk creek | 0.22 |

`id_measure` is 50 on every row and passes through. The result:

| point_id | COMID | id_measure | offset |
| --- | --- | --- | --- |
| 1 | 12 | 50 | 30 |
| 2 | 30 | 50 | 20 |
| 3 | 31 | 50 | 8 |

Point 1: only 12 scores 0.6, so 12, though 11 is nearer; "Rv." loses its period and expands to "river". Point 2: 4 and 30 score 1 at rank 20, and "30" comes before "4" in byte order. Point 3: no candidate scores 0.6, so the nearest, 31, though 32 scores higher; Levenshtein from "elk fork" to "elk creek" is 4 of 9 characters. By drainage area (`_worked_example_magnitude`; point areas 190, 50, 20 km²; flowline areas 12: 200, 11: 5, 4: 40, 30: 60, 23: 5, 32: 30, 31: 21) the rows are the same: differences 10 and 185; 10, 10, and 45, a tie of 4 and 30 that byte order gives to 30; 10 and 1.
