`index_points_to_lines()` now stops with `search_radius_invalid`, `precision_invalid`, or `max_matches_invalid` when `search_radius`, `precision`, or `max_matches` is a numpy integer such as `numpy.int64` or a `numpy.float32`. It accepts an `int` or a `float`, `numpy.float64` included, so call it with `int(value)` or `float(value)` where the value is another numpy number.

