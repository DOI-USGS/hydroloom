# coverage_log: Changes

The dated history of `coverage_log.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-12-22, suite 0.1.0: first description, with `clean_coverage` and `coverage_gaps`. Python returns a copy of the stored log, and a table with no stored log stops with `coverage_result_required`, where hf_to_gf stopped with its own text.
- 2026-12-22, suite 0.1.0, second pass: the log has a `repaired` row for a feature repaired after rounding (see `clean_coverage.md`, Changes); the Python note on `pd.concat` is added.
