# rescale_measures: Changes

The dated history of `rescale_measures.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the reviewers of
the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6f run 1 unit 3: first description. Gap with SPEC A-9: Python
  spells `from` as `from_`, since `from` is a Python keyword (PEP 8 trailing underscore).
  R changes that land with it, with NEWS:
  - ROADMAP §4 row (this unit's `plan:` commit), RULES B-1: a measure within 0.1 outside
    the flowline's range is 0 or 100, and every result is clamped to `[0, 100]`, in place
    of rescaling values rounded to one decimal place, which returned values outside
    `[0, 100]` and `NaN`; `from >= to` stops (`measure_range_invalid`), where 1.3.0
    returned `NaN` or a value near one end; a measure 0.1 or more outside stops with
    `measure_outside_range` in place of typed text.
  - RULES B-1, B-3 (accidents): elementwise over vectors with length-1 recycling, where
    1.3.0 stopped on any vector longer than one; a missing value gives a missing result,
    where 1.3.0 raised an internal error; zero elements give an empty result; unequal
    lengths stop (`measure_lengths_differ`).
