`add_pathlength()` raises `length_missing` when `length_km` has a missing value (`NaN` or `None`) on any flowline. The error lists the flowlines by `id` and gives the length column as the caller named it, such as `LENGTHKM`. It is raised whether or not any flowline lies upstream of the one with no length; the call no longer returns a missing path length for the flowlines above it.

