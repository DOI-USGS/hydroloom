# disambiguate_indexes: Changes

The dated history of `disambiguate_indexes.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6e run 1 unit 5: first description, with `abbreviations.json` filled from USGS hydrolink's `clean_water_name` (commit a34a5174). R changes that land with it, with NEWS:
  - SPEC G-16, D-16, and a new ROADMAP §4 row (this unit's `plan:` commit): by name, names are normalized (lowercase, ASCII punctuation to spaces, whitespace collapsed, abbreviations expanded) and scored by `string_score` (named kernel, K-6, `R/kernel-string.R`), an empty name scoring 0, and the point keeps the nearest candidate scoring 0.6 or more, else the nearest, ties in identifier byte order. R 1.3.0 kept every candidate with the highest `adist()` score on case-folded names. The indexing article's by-name paragraph and count are rewritten: 22 of 30 by name, the nearest candidate's count, where 1.3.0 gave 19.
  - SPEC D-1, D-16, RULES B-3 (accident, an undecided tie): by magnitude, a tie in difference goes to the first `id` in byte order; R 1.3.0 returned every tied row.
  - RULES B-1, B-2, B-3, SPEC I-1, I-11 (accidents): a candidate with no value is left out rather than dropping its point; `aggregate_id` and `aggregate_id_measure` are no longer required; `flowpath` is read by position without `hy()`, so no warning on a first column that is not an `id` alias; joins compare identifiers as text; stops on a repeated identifier in `flowpath` or `hydro_location` and on a missing `point_id`, `id`, or `offset`; the result is the rows of `indexes` in its class. Every text comes from a drafted `remedies.json` key (A-10).
