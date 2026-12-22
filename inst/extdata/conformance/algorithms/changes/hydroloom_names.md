# hydroloom_names: Changes

The dated history of `hydroloom_names.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description; records R behavior with the registry
  seeded from `hy_vocab.json` (M1). No ROADMAP §4 change applies. A-9 gap: SPEC A-5 and
  A-16 give Python `register_names(mapping, *, replace=False)`, returning nothing and
  usable as a context manager, where R is `hydroloom_names(x = NULL, clear = FALSE)`
  returning the registry; this description records R's signature.
- 2026-10-25, suite 0.1.0: hydrology review round; Definition names the products the
  seeded aliases come from; Edge cases add seeded aliases meeting in one table, cite the
  `name_alias_duplicate` and `name_alias_ambiguous` keys, and state reload behavior once.
- 2026-10-27, suite 0.1.0: M3 close. D3-65: `hydroloom_names()` lowercases each alias on
  registration, with a NEWS line, so an alias given with uppercase letters matches instead
  of being a silent no-op; Definition, Algorithm step 5, Postconditions, and Edge cases
  state the behavior. ROADMAP §4 has no row for this change (a row is
  proposed). D3-146: the Remedies row's `which rows` matches `remedies.json`. D3-20: Python's
  `register_names(mapping, *, replace=False)` stays a gap against R's signature;
  `replace=True` replaces registered mappings only and never the vocabulary's aliases,
  because S-2 makes the vocabulary file the one copy and a runtime call that hid its
  aliases could not be seen by `capabilities()` or the harness. M3 H-05: References cite
  the NHDPlusV2 and NHDPlusHR user guides.
- 2026-10-28, suite 0.1.0: M3 close, unit 2. H-01: Edge cases state that an alias which
  lowercases to a seeded alias repeats it and warns `name_alias_duplicate`. H-02: Edge
  cases state that R `clear = TRUE` empties the vocabulary aliases and Python
  `replace=True` keeps them.
- 2026-10-28, suite 0.1.0: M3 close run 2. H-03 (with D3-20): R `clear = TRUE` resets
  the registry to the vocabulary aliases seeded at load, followed by `x`, in place of
  emptying it; an R change with a NEWS line and the ROADMAP §4 S-2 row, which also carries
  the D3-65 lowercasing. Signature drops the `NULL` return, since the registry always
  holds the vocabulary aliases; Definition, Algorithm step 3, the `clear = TRUE`
  Postconditions, and the worked example follow. H-02 restated: Edge cases say R
  `clear = TRUE` and Python `replace=True` agree, and that passing a saved registry back
  with `clear = TRUE` repeats the vocabulary aliases. H-04: the vocabulary gains 3DHP
  `hydrosequence` as a `topo_sort` alias, so the load-time registry and the
  `hydroloom_names_default` layer have 53 entries; Definition lists the alias.
- 2026-10-29, suite 0.1.0: M3 close run 3. D3-184: the vocabulary gains 3DHP
  `dnhydrosequence` and `uphydrosequence` as `dn_topo_sort` and `up_topo_sort` aliases,
  each after its NHDPlus alias, so the load-time registry and the
  `hydroloom_names_default` layer have 55 entries; Definition lists the aliases.
- 2026-10-29, suite 0.1.0, M3 close run 3, H03-2: Edge cases state
  `hydroloom_names(clear = TRUE)` with no `x` as the restore, and that passing a saved
  registry back with `clear = TRUE` repeats the vocabulary aliases, beside the H-01
  duplicated-alias sentence.
- 2026-10-29 (M3 close run 3, reader round D3-201): H-01, H-03, H-04, H-05.
- 2026-11-03, suite 0.1.0, M5 run 3 unit 2, REVIEW_11032026 item 4 (RULES B-4, B-5;
  G-7 to G-11): Signature gives the Python `register_names(mapping, *, replace=False)`
  contract: process-wide registry, aliases lowercased on registration (D3-65), a context
  manager as the return (R's registry return dropped under B-5), restore of the registry
  as it was before the call on exit from `with`, and a `KeyError` on a value that is not
  a hydroloom name. Preconditions, Algorithm step 3, Postconditions, Edge cases, and
  Remedies add the `register_name_unknown` stop in R and Python, with the key drafted
  for the M6 read; in R it is a named change (B-3) landing in M5 run 3 unit 3 with
  NEWS. Definition states that a registered alias wins over a vocabulary alias, the
  alias of another term included (REVIEW_11032026 item 4), and what `hy_reverse(source=None)` restores.
  Edge cases cite `align_names.md` step 3 for the `permanent_identifier` rule, which
  moved there from step 4 (item 1).
- 2026-11-03, suite 0.1.0, M5 run 3 unit 2 fix round. Hydro H-01 (RULES B-1, B-3,
  D3-65): an alias that, lowercased, is a hydroloom name other than its value stops with
  `register_alias_is_name` (key drafted, Python only until unit 3), since `toid`
  registered as `id` would make a `toid` column `id`; an identity entry is accepted
  because the vocabulary holds identity pairs. Signature, Preconditions, Algorithm step
  3, Postconditions, Edge cases, and Remedies follow; the registry is unchanged on the
  stop. Hydro H-02: the `register_name_unknown` message says "map to" in place of "are
  registered to", and its `condition` drops the anchors D3-65, B-4, and B-3, which a
  user cannot follow; that provenance (the D3-65 silent no-op, B-4, B-3) is recorded
  here, since the `remedies.json` schema has no field users do not read.
- 2026-11-03, suite 0.1.0, M5 run 4 unit 3 fix round, SP-04: Edge cases write the
  Python reset as `register_names({}, replace=True)`, since Signature makes `mapping`
  required.
