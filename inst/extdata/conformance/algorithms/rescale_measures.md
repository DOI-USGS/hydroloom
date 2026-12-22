---
requires:
  pattern: [none]
  columns: []
  via: {}
---

# rescale_measures

## Signature

R: `rescale_measures(measure, from, to)`. Python: `rescale_measures(measure, from_, to)`.
`from` is a Python keyword, so Python spells the second argument `from_`, the PEP 8
convention for a name that clashes with a keyword; the other names are R's (A-9, with this
one gap recorded in Changes). All three are data arguments and positional in both
languages; Python adds no keyword-only argument.

| argument | type | default |
| --- | --- | --- |
| `measure` | `measure` (percent along the aggregate feature), numeric vector | none |
| `from` / `from_` | `measure`, numeric vector: the flowline's `aggregate_id_from_measure` | none |
| `to` | `measure`, numeric vector: the flowline's `aggregate_id_to_measure` | none |

Returns one value of vocabulary type `measure` (percent along the flowline, S-2 unit
`percent`) per element: R a `double` vector, Python a `numpy.ndarray` of `float64`, one
dimension, of the common length below, with no index. A missing value is `NA_real_` in R
and `NaN` in Python (I-7). The expectation is a one-column `value` frame in element order
(B-4, `returns: frame`).

Roxygen gives the argument and return prose (A-13): `measure` "numeric aggregate measure
between 0 and 100", `from` "numeric from-measure relative to the aggregate", `to` "numeric
to-measure relative to the aggregate", returns "numeric rescaled measure".

No kernel is involved: the work is elementwise arithmetic on three float64 arrays (K-1),
and nothing is named under K-6. No CSR index is built.

## Preconditions

The function takes no network (`requires` is `[none]`), so no representation check or
conversion applies and nothing is aligned. The three arguments are read as numbers. R
reads them as given and raises its own arithmetic error ("non-numeric argument to binary
operator") on a value that is not numeric. Python converts each with
`numpy.asarray(x, dtype=numpy.float64)`, so `None` becomes `NaN` (I-7), and a value that
conversion cannot read raises numpy's `ValueError` or `TypeError`. Neither has a catalog
key, since no hydroloom rule is involved in reading a number, and no case compares them.

The common length `n` is the longest argument's length, or 0 when any argument has
length 0. Each argument has length 1, which is used for every element, or length `n`.
Any other combination stops with `measure_lengths_differ` before anything else is read:
pairing values of unequal lengths element by element would return answers for flowlines
no one asked about (RULES B-1).

On the elements where none of `measure`, `from`, and `to` is missing:

1. Where `from` is not less than `to`, the call stops with `measure_range_invalid`,
   naming every such element by position, counting from 1. A flowline's from-measure is
   its downstream end and its to-measure its upstream end (G-9, B-4: NHDPlus measures
   increase upstream), so `from >= to` is either a reversed pair or a flowline with no
   extent on its aggregate feature; neither has a measure along it (B-1).
2. Otherwise, where `measure` lies outside `[from, to]` by 0.1 or more, the call stops
   with `measure_outside_range`, naming every such element by position, counting from 1.
   The measure is not on that flowline, so no measure along the flowline is correct
   (B-1).

Step 1 is checked on every element before step 2, so a call with both problems raises
`measure_range_invalid`. This order binds.

## Definition

The aggregate feature (an NHDPlus reachcode, a mainstem) carries a measure from 0 at its
downstream end to 100 at its upstream end. Each flowline that makes up the aggregate
covers the stretch from its `from` measure at its downstream end to its `to` measure at
its upstream end (G-9). The result is the same position expressed on the flowline's own
scale, 0 at its downstream end and 100 at its upstream end: the share of the flowline's
stretch of the aggregate that lies below the position, as a percent.

A measure that lies just outside the flowline's stretch, by less than 0.1 on the
aggregate's scale, is read as being at the nearer end: 0 below `from`, 100 above `to`.
A position and the flowline's range are often rounded separately, so a position indexed
to a flowline can fall a rounding step outside the flowline's stated range; the result
stays on the flowline. The tolerance is in the aggregate's percent, not in meters. Its
width, 0.1, is R 1.3.0's and is kept; no source document gives it, so its agreement with
the precision of NHDPlus measures is unconfirmed (RULES B-3).

The function does not choose a flowline. A measure equal to a shared boundary between two
flowlines is 0 on the upper flowline and 100 on the lower one; the caller picks the
flowline, as G-9 places such a position on the lower flowline at `id_measure` 100.

## Algorithm

1. Check lengths and recycle each length-1 argument to `n` (Preconditions).
2. Mark an element present where `measure`, `from`, and `to` are all non-missing; in
   Python a `NaN` is missing (I-7), as is `NA` or `NaN` in R.
3. Run the two stops of Preconditions over the present elements, step 1 then step 2.
4. On every element compute `100 * (measure - from) / (to - from)` in float64, evaluated
   in that order: the difference `measure - from` multiplied by 100, then divided by
   `to - from`. Both languages evaluate the same IEEE 754 operations in the same order,
   so the results are bit-identical and the cases compare exactly. A missing element
   gives a missing result.
5. Clamp every present result to `[0, 100]`: a value below 0 becomes 0 and a value above
   100 becomes 100 (R `pmin(pmax(r, 0), 100)`, Python `numpy.clip(r, 0, 100)`). After
   step 3, a value is below 0 only where `measure < from` by less than 0.1 and above 100
   only where `measure > to` by less than 0.1, or by one float64 rounding of step 4.
   The clamp is the only adjustment: no element is set to 100 for being equal to `to`,
   so `measure == to` gives the step 4 value, 100 up to one rounding
   (`rescale_measures(1/3, 0, 1/3)` is `99.999999999999986`).

The tolerance comparisons are strict and run on the float64 differences:
`from - measure < 0.1` and `measure - to < 0.1` keep an element; a difference of 0.1 or
more stops. A difference that is 0.1 in decimal may not be 0.1 in float64 (`50.1 - 50` is
`0.10000000000000142`, `100.1 - 100` is `0.09999999999999432`), and the float64 value
decides in both languages.

No tie rule or sentinel applies: each element is computed from its own three values.
D-7 holds by construction, since a permutation of the elements permutes the result.

## Postconditions

- The result has `n` elements, element `i` computed from element `i` of each argument
  after recycling; R `double`, Python one-dimensional `float64`.
- A result element is missing exactly where one of its three inputs is missing.
- Every present result is in `[0, 100]`.
- Where `from <= measure <= to`, the result is `100 * (measure - from) / (to - from)`,
  evaluated as Algorithm step 4 gives and clamped to `[0, 100]`; so `measure == from`
  gives exactly 0.
- Where `measure < from`, the result is 0; where `measure > to`, it is 100.
- Permuting the elements of all three arguments together permutes the result the same
  way (D-7).
- The inputs are not modified (A-8).
- The call raises `measure_lengths_differ`, `measure_range_invalid`, or
  `measure_outside_range` exactly as Preconditions gives, in that order of precedence.

## Complexity

O(n) time and space.

## Edge cases

- One element: a scalar call, `rescale_measures(40, 0, 50)`, returns R a length-1
  vector, 80, and Python a length-1 array, `array([80.])`.
- Zero elements: a zero-length argument gives an empty result (I-11) where every other
  argument has length 0 or 1; R `numeric(0)`, Python an empty `float64` array. R 1.3.0
  raised "argument is of length zero" (accident, B-3).
- More than one element: elementwise. On any vector of more than one element R 1.3.0
  stopped with R's error `the condition has length > 1`, so `get_hydro_location` and
  `get_partial_length` called it one position at a time (accident, B-3).
- Missing value in any argument: that element's result is missing, and the stops do not
  read it (B-1: the missing input is part of the output). R 1.3.0 stopped with "missing
  value where TRUE/FALSE needed" (accident, B-3).
- `measure` at `from` or `to`: 0, or 100 up to one float64 rounding
  (`rescale_measures_worked_example`, `rescale_measures_upper_end_rounding`).
- `measure` outside `[from, to]` by less than 0.1: 0 or 100. R 1.3.0 rounded all three
  values to one decimal place and rescaled the rounded values, which returned values
  outside `[0, 100]` (`rescale_measures(49.94, 50, 100)` was -0.2,
  `rescale_measures(100.06, 50, 100)` was 100.2) and `NaN` where the rounded `from` and
  `to` met (`rescale_measures(50.15, 50.06, 50.14)`). ROADMAP §4 row.
- `measure` outside by 0.1 or more: stops, `measure_outside_range`. R 1.3.0 stopped with
  "measure must be between from and to", typed at the raise site.
- `from == to`: stops, `measure_range_invalid`. R 1.3.0 returned `NaN` for a measure at
  or within 0.1 of that value and stopped otherwise. ROADMAP §4 row.
- `from > to`: stops, `measure_range_invalid`. R 1.3.0 stopped on most such calls and
  returned a value on a measure within 0.1 of either end (`rescale_measures(59.95, 60,
  50)` was 0). ROADMAP §4 row.
- An infinite value is a number, not a missing value: an infinite `measure` with finite
  bounds lies outside by more than 0.1 and stops; an infinite bound gives the IEEE result
  of the arithmetic.

## Remedies

| condition | `remedies.json` key |
| --- | --- |
| an argument's length is neither 1 nor the common length | `measure_lengths_differ` |
| `from` is not less than `to` on a present element | `measure_range_invalid` |
| `measure` lies 0.1 or more outside `[from, to]` on a present element | `measure_outside_range` |

## References

- `R/utils.R`: `rescale_measures()`.
- `R/get_hydro_location.R`: `get_hydro_location_single()`, which rescales an
  `aggregate_id_measure` to the flowline and then a flowline measure to one segment
  between two vertices.
- `R/navigate_connected_paths.R`: `get_partial_length()`, which divides the result by
  100 to split `length_km` above and below a position.
- NHDPlus Version 2 User Guide (McKay and others, 2012): `FromMeas` and `ToMeas` on
  NHDFlowline, measures in percent along the reach, 0 at the downstream end.
- PEP 8, "Descriptive: Naming Styles": a single trailing underscore to avoid a conflict
  with a Python keyword (`from_`).
- SPEC G-9, S-2, I-7, I-11, A-8, A-9, A-10, D-7; RULES B-1, B-3, B-4.

## Worked example

No fixture: the cases call the function with arguments only, as `hydroloom_names` does.
Case `rescale_measures_worked_example`:

| measure | from | to | result |
| --- | --- | --- | --- |
| 40 | 0 | 50 | 80 |
| 60 | 50 | 100 | 20 |
| 50 | 0 | 50 | 100 |
| 50 | 50 | 100 | 0 |

The first two rows are the roxygen examples. The last two are one position, 50 on the
aggregate, at the boundary between a lower flowline (0 to 50) and an upper one (50 to
100): 100 on the lower, 0 on the upper.
