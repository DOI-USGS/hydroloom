# get_subpath() cuts partial pieces from the wrong end of the flowline

## The bug

`attach_piece_geometry()` (R/get_subpath.R:309-328) realizes each piece with

    lwgeom::st_linesubstring(line, id_from_measure / 100, id_to_measure / 100)

`st_linesubstring()` measures its fractions from the line's first vertex.
Flowlines are digitized upstream to downstream, and hydroloom's measures run
the other way: id_measure 0 is the outlet (last vertex), 100 the inlet (first
vertex). `add_len()` in R/utils.R:290 states the convention,
`id_measure = 100 - 100 * len / max(len)`, and `index_points_to_lines()`
returns 0 at a flowline's last vertex. So measure m sits at fraction
`1 - m / 100` of the line, and the cut for measures a..b has to be
`st_linesubstring(line, 1 - b / 100, 1 - a / 100)`.

The result: a piece for measures 0..50 is the upstream half of its flowline.
Full pieces (0..100) are the same line either way, which is why nothing
earlier in the article looked wrong. The arithmetic on the aggregate flowpath
axis (from_km, to_km, distance_km) is not involved; only the attached
geometry is.

Evidence, 3DHP sample flowline 30HSV
(scratchpad cutcheck.R, run 2026-10-25):

    distance last vertex -> downstream flowline     0 m    (last vertex is the outlet)
    index_points_to_lines() at the last vertex      id_measure 0
    get_subpath(0 -> 50) piece ends                 212 m and 427 m from the downstream flowline

Visible in the article: the `subpath-map` figure draws the 30HSV piece
(measures 0..50.1) upstream of the snap point, with the stretch below the
snap left grey.

## Why the test passes

`tests/testthat/test_get_subpath.R:210-254` cuts the bottom New Hope
flowline at measure 50 and compares the piece's first vertex to
`get_hydro_location()` at measure 50. Measure 50 is the midpoint, which both
halves share, so the test cannot tell which half came back. Its comment,
"the piece's vertices run outlet-first (id_measure 0 at the first vertex)",
is the reversed assumption; `get_hydro_location()` itself uses the right
convention.

## Fix

What breaks if this is wrong: every partial piece `get_subpath()` returns
when `x` carries geometry. Full pieces, the km columns, and the three
hydro_location_distance functions are untouched.

1. R/get_subpath.R `attach_piece_geometry()`: pass `1 - to` and `1 - from`
   to `st_linesubstring()` (two lines in the `mapply()` call). Correct the
   helper's roxygen description, which repeats the wrong fractions. Pieces
   then keep the flowline's own vertex order, upstream to downstream.
2. tests/testthat/test_get_subpath.R:210-254: make the test able to
   distinguish the halves. Use `id_measure = 25` for `from` (an asymmetric
   cut), compare the piece's *last* vertex to `get_hydro_location()` at
   measure 25, and rewrite the comment to the real convention. Before the
   fix this assertion fails; after it, passes.
3. `devtools::test()`, then `devtools::document()` if the roxygen text
   changed nothing exported (expected: no Rd change).
4. Rebuild the article, `pkgdown::build_article("articles/mainstem_referencing")`,
   and confirm in the `subpath-map` figure that both red pieces meet their
   snap points. The setting PNG does not depend on `get_subpath()`.
5. NEWS.md: no entry. `get_subpath()` is new in 1.3.0 and unreleased.

Other callers: `attach_piece_geometry()` is called once (R/get_subpath.R:182)
and no other code uses `st_linesubstring()`.

Success check: the test at step 2 fails on the current code and passes after
step 1, and the rebuilt subpath figure has no grey gap between a red piece and
its snap point. Runs in a few minutes; no keyboard needed.

## Found during the fix

The flipped fractions alone did not pass the step 2 test. The same
`attach_piece_geometry()` assembled the cuts with `do.call(c, cut)`; `cut`
holds `sfg` linestrings, and `c()` on `sfg` merges them into one
MULTILINESTRING, so every row carried every piece and `[1]` of its
coordinates was the first piece's start. Replaced with
`sf::st_sfc(cut, crs = ...)`. The test now also asserts each row is a
LINESTRING. `pkgdown::build_article()` renders against the installed
package, so the article needs a reinstall before the rebuild shows the fix.
