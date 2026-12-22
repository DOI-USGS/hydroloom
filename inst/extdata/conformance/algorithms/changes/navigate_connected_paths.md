# navigate_connected_paths: Changes

The dated history of `navigate_connected_paths.md` (SPEC S-8), one entry per change, tied to
the suite version. Description-side sessions write here; the implementer and the reviewers
of the Python port read the description, not this file.

- 2026-12-06, suite 0.1.0, M6f run 1 unit 11: first description. Python takes `network` for
  R's `x` (A-9) and drops `status`, R's progress output (RULES B-5); `path` is a list of `str`
  per row (I-2), stored in the expectation layer as its identifiers joined by `,` (P-3). The
  distance is from one flowline's outlet to the other's, the sum of `length_km` over the
  flowlines below one outlet and not below the other; `path` is in walk order from `id_1` to
  `id_2`. R changes that land with it, with NEWS:
  - ROADMAP §4 row (this unit's `plan:` commit): `path` holds identifiers, in walk order,
    where 1.3.0 held index positions with the part below `id_2` in downstream order; `id_1`
    and `id_2` in the type of `id`; a chain of one flowline is no longer read as a terminal,
    so (1, 4) on the worked example network is 3 km where 1.3.0 gave 8, and outlets on
    separate trees are not connected; a missing `length_km` stops
    (`connected_paths_length_missing`, RULES B-1) where 1.3.0 returned a missing distance.
  - Accidents (RULES B-1, B-3), NEWS only: pairs that meet at their outlets (a confluence, an
    outlet paired with itself) return distance 0 where 1.3.0 left them out; one unique
    outlet, no pair, and `list(5, 5)` return a result where 1.3.0 stopped; a node table is
    converted with `add_toids()`; the zero-row result carries `network_distance_km`; the
    typed stops take drafted keys (`connected_paths_outlets_form`,
    `connected_paths_not_dendritic`, `connected_paths_length_required`) and the shared
    `outlet_not_in_network` and `needs_topo`; the unreachable "network must be dendritic"
    stop is gone.
