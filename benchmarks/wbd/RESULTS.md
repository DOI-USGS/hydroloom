# WBD dissolve benchmark

Run once before the `dissolve_polygons` implementation is chosen (VERIFICATION §5, "WBD
dissolve benchmark"; ROADMAP §2 `dissolve_polygons` row). The scripts in this folder
produced every number below; the data stays in a user cache and is never committed.

## Running it

From the repository root, in this order:

1. `pixi run python benchmarks/wbd/wbd_data.py` fetches the four regions, caches the zips,
   and writes each region's HUC12 layer in EPSG:5070 with `huc8` and `huc4` columns
   (`hu12_<region>.gpkg`) beside a JSON record of its source. The cache is
   `HYDROLOOM_WBD_CACHE` when set, else the `wbd` folder of pooch's user cache for
   hydroloom. Both languages read these files, so both start from the same coordinates.
2. `pixi run python benchmarks/wbd/dissolve.py` runs the Python dissolve tables.
3. `Rscript benchmarks/wbd/dissolve.R` runs the R dissolve tables and R `check_valid`,
   loading hydroloom from the checkout with `pkgload::load_all()`, and writes R's
   `check_valid` result to the cache.
4. `pixi run python benchmarks/wbd/check_valid.py` runs Python `check_valid` and compares
   it with R's result row by row.

Each script prints its tables as markdown and writes them to the cache.

## Inputs

The USGS Watershed Boundary Dataset staged GeoPackages by HU2 from The National Map
(`https://prd-tnm.s3.amazonaws.com/StagedProducts/Hydrography/WBD/HU2/GPKG/`), each
published 2025-01-08 by its FGDC metadata `pubdate`, layer `WBDHU12`, EPSG:4269,
transformed to EPSG:5070 with pyproj 3.8.0 (PROJ 9.9.0), the `work_crs` R
`dissolve_polygons` uses by default (SPEC G-5). HUC8 and HUC4 groups are the first 8 and
4 digits of `huc12`.

| region | character | HUC12 | HUC8 | HUC4 | vertices | multipart HUC12 | HUC12 load dates |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 01 New England | Atlantic coast, islands, glacial lakes | 2050 | 59 | 10 | 4,448,650 | 46 | 2013-01-18 to 2024-10-24 |
| 09 Souris-Red-Rainy | flat prairie, noncontributing areas, into Canada | 2331 | 54 | 4 | 4,194,971 | 0 | 2013-01-18 to 2024-10-02 |
| 13 Rio Grande | arid, closed basins, the Mexico border | 4176 | 74 | 12 | 4,018,775 | 0 | 2013-01-18 to 2024-08-15 |
| 18 California | Pacific coast and islands, desert closed basins | 4453 | 126 | 10 | 5,854,937 | 18 | 2013-01-18 to 2024-09-30 |

In all, 13,010 HUC12 polygons, 313 HUC8 groups, and 36 HUC4 groups. The zip SHA-256 of
each region is in its JSON record.

## Machine and software

Intel Core i7-13700H (14 cores, 20 threads), 64 GB RAM, Windows 11 Enterprise. Every
call is single-threaded and timed once by wall clock. Other agent sessions shared the
machine; an earlier Python run of the same calls gave times up to twice these, so a
difference under about 2x between two rows is not a finding. The Python and R tables
come from runs at different times.

Python 3.14.10, shapely 2.2.0 (GEOS 3.14.1), geopandas 1.2.0, pyogrio 0.13.0. R 4.6.0,
sf 1.1.1 (GEOS 3.14.1, GDAL 3.12.1, PROJ 9.7.1), geos 0.2.5, which bundles GEOS 3.11.1.

## Which R path 1.3.0 takes

R `dissolve_polygons` unions each group in `union_geom()`. With the geos package
installed (`requireNamespace("geos")`, a Suggests), it takes the geos path:
`geos_make_collection()` then `geos_unary_union()`, run in the GEOS that geos bundles,
3.11.1 here. Without geos it calls `sf::st_union()`, run in sf's GEOS, 3.14.1 here. geos
was installed, so the `dissolve_polygons()` rows below took the geos path.

## The inputs as coverages

`shapely.coverage_is_valid` on each group's HUC12 polygons: at gap width 0 it fails
where polygons overlap or a shared edge does not have the same vertices on both sides;
at gap width 10 m it also fails where a gap narrower than 10 m separates two polygons.

| region | level | groups | not a coverage, gap width 0 | not a coverage, gap width 10 m | `coverage_union_all` raised | `coverage_union_all` result not valid |
| --- | --- | --- | --- | --- | --- | --- |
| 01 | HUC8 | 59 | 11 | 42 | 6 | 5 |
| 01 | HUC4 | 10 | 8 | 10 | 6 | 2 |
| 09 | HUC8 | 54 | 6 | 19 | 1 | 5 |
| 09 | HUC4 | 4 | 3 | 4 | 2 | 1 |
| 13 | HUC8 | 74 | 7 | 13 | 0 | 7 |
| 13 | HUC4 | 12 | 5 | 6 | 0 | 5 |
| 18 | HUC8 | 126 | 7 | 35 | 6 | 1 |
| 18 | HUC4 | 10 | 6 | 8 | 4 | 2 |

Over the four regions, 31 of 313 HUC8 groups and 22 of 36 HUC4 groups are not valid
coverages at gap width 0, and 109 and 28 at 10 m. `shapely.coverage_union_all` raised a
`GEOSException` on 13 HUC8 and
12 HUC4 groups; the script then used `union_all` for that group. On 18 HUC8 and 10 HUC4
groups more it returned a result that is not valid, without raising. It returned a valid
result directly for 282 of 313 HUC8 groups and 14 of 36 HUC4 groups. R
`geos::geos_coverage_union` (GEOS 3.11.1) raised on 23 HUC8 and 20 HUC4 groups and
returned no result that was not valid.

The area of the symmetric difference between the `union_all` and `coverage_union_all`
result of a group was under 1 m² in every group, computed on the results as returned,
including those not valid.

## Union results

Holes are interior rings; every hole in every union result is under 1 ha. Python
`coverage_union_all` rows include the time of the `union_all` fallback on the groups
where it raised; R `geos_coverage_union` rows include the geos-path fallback.

| region | level | method | seconds | not valid | holes | multipart | parts |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 01 | HUC8 | `shapely.union_all` | 33.62 | 0 | 1434 | 1 | 60 |
| 01 | HUC8 | `shapely.coverage_union_all` | 14.12 | 5 | 1433 | 4 | 63 |
| 01 | HUC8 | `GeoDataFrame.dissolve` | 33.16 | 0 | 1434 | 1 | 60 |
| 01 | HUC8 | `sf::st_union` | 21.19 | 0 | 1434 | 1 | 60 |
| 01 | HUC8 | geos path (`union_geom`) | 33.44 | 0 | 1434 | 1 | 60 |
| 01 | HUC8 | `geos::geos_coverage_union` | 19.18 | 0 | 1436 | 1 | 60 |
| 01 | HUC4 | `shapely.union_all` | 40.44 | 0 | 4125 | 2 | 12 |
| 01 | HUC4 | `shapely.coverage_union_all` | 29.15 | 2 | 4122 | 4 | 42 |
| 01 | HUC4 | `GeoDataFrame.dissolve` | 40.37 | 0 | 4125 | 2 | 12 |
| 01 | HUC4 | `sf::st_union` | 26.56 | 0 | 4125 | 2 | 12 |
| 01 | HUC4 | geos path (`union_geom`) | 29.22 | 0 | 4125 | 2 | 12 |
| 01 | HUC4 | `geos::geos_coverage_union` | 33.43 | 0 | 4125 | 2 | 12 |
| 09 | HUC8 | `shapely.union_all` | 27.93 | 0 | 7 | 0 | 54 |
| 09 | HUC8 | `shapely.coverage_union_all` | 4.28 | 5 | 6 | 2 | 60 |
| 09 | HUC8 | `GeoDataFrame.dissolve` | 27.92 | 0 | 7 | 0 | 54 |
| 09 | HUC8 | `sf::st_union` | 5.76 | 0 | 7 | 0 | 54 |
| 09 | HUC8 | geos path (`union_geom`) | 6.64 | 0 | 7 | 0 | 54 |
| 09 | HUC8 | `geos::geos_coverage_union` | 3.97 | 0 | 13 | 0 | 54 |
| 09 | HUC4 | `shapely.union_all` | 33.29 | 0 | 872 | 0 | 4 |
| 09 | HUC4 | `shapely.coverage_union_all` | 28.13 | 1 | 871 | 1 | 5 |
| 09 | HUC4 | `GeoDataFrame.dissolve` | 33.49 | 0 | 872 | 0 | 4 |
| 09 | HUC4 | `sf::st_union` | 20.33 | 0 | 872 | 0 | 4 |
| 09 | HUC4 | geos path (`union_geom`) | 23.83 | 0 | 872 | 0 | 4 |
| 09 | HUC4 | `geos::geos_coverage_union` | 23.79 | 0 | 872 | 0 | 4 |
| 13 | HUC8 | `shapely.union_all` | 23.88 | 0 | 11 | 0 | 74 |
| 13 | HUC8 | `shapely.coverage_union_all` | 1.70 | 7 | 9 | 4 | 80 |
| 13 | HUC8 | `GeoDataFrame.dissolve` | 24.51 | 0 | 11 | 0 | 74 |
| 13 | HUC8 | `sf::st_union` | 16.82 | 0 | 11 | 0 | 74 |
| 13 | HUC8 | geos path (`union_geom`) | 18.25 | 0 | 11 | 0 | 74 |
| 13 | HUC8 | `geos::geos_coverage_union` | 7.88 | 0 | 15 | 0 | 74 |
| 13 | HUC4 | `shapely.union_all` | 28.58 | 0 | 47 | 0 | 12 |
| 13 | HUC4 | `shapely.coverage_union_all` | 1.66 | 5 | 38 | 4 | 62 |
| 13 | HUC4 | `GeoDataFrame.dissolve` | 28.54 | 0 | 47 | 0 | 12 |
| 13 | HUC4 | `sf::st_union` | 19.02 | 0 | 47 | 0 | 12 |
| 13 | HUC4 | geos path (`union_geom`) | 21.26 | 0 | 47 | 0 | 12 |
| 13 | HUC4 | `geos::geos_coverage_union` | 19.37 | 0 | 48 | 0 | 12 |
| 18 | HUC8 | `shapely.union_all` | 36.19 | 0 | 4364 | 2 | 131 |
| 18 | HUC8 | `shapely.coverage_union_all` | 6.05 | 1 | 4364 | 3 | 133 |
| 18 | HUC8 | `GeoDataFrame.dissolve` | 36.33 | 0 | 4364 | 2 | 131 |
| 18 | HUC8 | `sf::st_union` | 24.29 | 0 | 4364 | 2 | 131 |
| 18 | HUC8 | geos path (`union_geom`) | 27.92 | 0 | 4364 | 2 | 131 |
| 18 | HUC8 | `geos::geos_coverage_union` | 12.77 | 0 | 4388 | 2 | 131 |
| 18 | HUC4 | `shapely.union_all` | 45.63 | 0 | 4869 | 3 | 17 |
| 18 | HUC4 | `shapely.coverage_union_all` | 25.01 | 2 | 4867 | 5 | 21 |
| 18 | HUC4 | `GeoDataFrame.dissolve` | 45.36 | 0 | 4869 | 3 | 17 |
| 18 | HUC4 | `sf::st_union` | 29.64 | 0 | 4869 | 3 | 17 |
| 18 | HUC4 | geos path (`union_geom`) | 35.33 | 0 | 4869 | 3 | 17 |
| 18 | HUC4 | `geos::geos_coverage_union` | 28.93 | 0 | 4871 | 3 | 17 |

Summed over the four regions, HUC8 then HUC4: `shapely.union_all` 121.6 s and 147.9 s;
`shapely.coverage_union_all` with its fallback 26.2 s and 84.0 s; `GeoDataFrame.dissolve`
121.9 s and 147.8 s; `sf::st_union` 68.1 s and 95.6 s; the geos path 86.3 s and 109.6 s;
`geos::geos_coverage_union` with its fallback 43.8 s and 105.5 s. In region 13, where
`coverage_union_all` never raised, it took 1.7 s against 23.9 s for HUC8 and 28.6 s for
HUC4. `GeoDataFrame.dissolve` and `union_all` give the same counts and times within noise,
as geopandas' default `method="unary"` calls `union_all` per group.

In the rows where `coverage_union_all` returned results that are not valid, it returned more parts
than `union_all` (region 13 HUC4: 62 against 12) over the same area.

## After the fill steps

The steps R `dissolve_impl` applies after the union, run in Python on each union result
with `hydroloom.check_valid`: `check_valid`, the expand-contract buffer of
`gap_tolerance` when it is above zero, then `check_valid`, hole removal (the default
`max_hole_area = Inf` removes every hole), and `check_valid` again. "Holes after buffer"
counts holes after the buffer step's `check_valid`, before hole removal. Every row below
ends with 0 results not valid, 0 empty, and 0 holes.

| region | level | method | `gap_tolerance` | buffer segments per quarter circle | seconds | holes after buffer | multipart | parts |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 01 | HUC8 | `union_all` | 0 | | 7.34 | 1434 | 1 | 60 |
| 01 | HUC8 | `union_all` | 1 m | 8 | 14.92 | 1 | 1 | 60 |
| 01 | HUC8 | `union_all` | 1 m | 30 | 20.74 | 1 | 2 | 61 |
| 01 | HUC8 | `coverage_union_all` | 0 | | 7.39 | 1433 | 1 | 60 |
| 01 | HUC8 | `coverage_union_all` | 1 m | 8 | 15.31 | 1 | 1 | 60 |
| 01 | HUC8 | `coverage_union_all` | 1 m | 30 | 20.89 | 1 | 2 | 61 |
| 01 | HUC4 | `union_all` | 0 | | 25.67 | 4125 | 2 | 12 |
| 01 | HUC4 | `union_all` | 1 m | 8 | 31.25 | 1 | 2 | 12 |
| 01 | HUC4 | `union_all` | 1 m | 30 | 34.23 | 1 | 3 | 16 |
| 01 | HUC4 | `coverage_union_all` | 0 | | 25.93 | 4125 | 2 | 12 |
| 01 | HUC4 | `coverage_union_all` | 1 m | 8 | 31.93 | 1 | 2 | 12 |
| 01 | HUC4 | `coverage_union_all` | 1 m | 30 | 35.31 | 1 | 3 | 16 |
| 09 | HUC8 | `union_all` | 0 | | 2.59 | 7 | 0 | 54 |
| 09 | HUC8 | `union_all` | 1 m | 8 | 8.96 | 0 | 0 | 54 |
| 09 | HUC8 | `union_all` | 1 m | 30 | 13.43 | 0 | 0 | 54 |
| 09 | HUC8 | `coverage_union_all` | 0 | | 2.82 | 6 | 0 | 54 |
| 09 | HUC8 | `coverage_union_all` | 1 m | 8 | 9.46 | 0 | 0 | 54 |
| 09 | HUC8 | `coverage_union_all` | 1 m | 30 | 13.88 | 0 | 0 | 54 |
| 09 | HUC4 | `union_all` | 0 | | 15.97 | 872 | 0 | 4 |
| 09 | HUC4 | `union_all` | 1 m | 8 | 18.15 | 0 | 0 | 4 |
| 09 | HUC4 | `union_all` | 1 m | 30 | 19.99 | 0 | 0 | 4 |
| 09 | HUC4 | `coverage_union_all` | 0 | | 16.09 | 871 | 0 | 4 |
| 09 | HUC4 | `coverage_union_all` | 1 m | 8 | 18.42 | 0 | 0 | 4 |
| 09 | HUC4 | `coverage_union_all` | 1 m | 30 | 20.03 | 0 | 0 | 4 |
| 13 | HUC8 | `union_all` | 0 | | 2.02 | 11 | 0 | 74 |
| 13 | HUC8 | `union_all` | 1 m | 8 | 7.43 | 0 | 0 | 74 |
| 13 | HUC8 | `union_all` | 1 m | 30 | 11.74 | 0 | 0 | 74 |
| 13 | HUC8 | `coverage_union_all` | 0 | | 2.27 | 12 | 0 | 74 |
| 13 | HUC8 | `coverage_union_all` | 1 m | 8 | 7.92 | 0 | 0 | 74 |
| 13 | HUC8 | `coverage_union_all` | 1 m | 30 | 11.87 | 0 | 0 | 74 |
| 13 | HUC4 | `union_all` | 0 | | 1.55 | 47 | 0 | 12 |
| 13 | HUC4 | `union_all` | 1 m | 8 | 4.79 | 0 | 0 | 12 |
| 13 | HUC4 | `union_all` | 1 m | 30 | 7.01 | 0 | 0 | 12 |
| 13 | HUC4 | `coverage_union_all` | 0 | | 2.34 | 44 | 0 | 12 |
| 13 | HUC4 | `coverage_union_all` | 1 m | 8 | 5.55 | 0 | 0 | 12 |
| 13 | HUC4 | `coverage_union_all` | 1 m | 30 | 7.65 | 0 | 0 | 12 |
| 18 | HUC8 | `union_all` | 0 | | 7.29 | 4364 | 2 | 131 |
| 18 | HUC8 | `union_all` | 1 m | 8 | 18.27 | 0 | 2 | 131 |
| 18 | HUC8 | `union_all` | 1 m | 30 | 25.85 | 0 | 3 | 133 |
| 18 | HUC8 | `coverage_union_all` | 0 | | 7.50 | 4364 | 2 | 131 |
| 18 | HUC8 | `coverage_union_all` | 1 m | 8 | 18.08 | 0 | 2 | 131 |
| 18 | HUC8 | `coverage_union_all` | 1 m | 30 | 26.13 | 0 | 3 | 133 |
| 18 | HUC4 | `union_all` | 0 | | 17.07 | 4869 | 3 | 17 |
| 18 | HUC4 | `union_all` | 1 m | 8 | 21.56 | 0 | 3 | 17 |
| 18 | HUC4 | `union_all` | 1 m | 30 | 24.76 | 0 | 3 | 32 |
| 18 | HUC4 | `coverage_union_all` | 0 | | 16.75 | 4868 | 3 | 17 |
| 18 | HUC4 | `coverage_union_all` | 1 m | 8 | 21.55 | 0 | 3 | 17 |
| 18 | HUC4 | `coverage_union_all` | 1 m | 30 | 25.35 | 0 | 3 | 32 |

R `dissolve_polygons()` end to end, geos path, `max_hole_area = Inf`; `sf::st_buffer`
uses 30 segments per quarter circle. Every row ends with 0 results not valid, 0 empty, 0
collections, and 0 holes.

| region | level | `gap_tolerance` | seconds | multipart | parts |
| --- | --- | --- | --- | --- | --- |
| 01 | HUC8 | 0 | 35.69 | 1 | 60 |
| 01 | HUC8 | 1 m | 47.18 | 2 | 61 |
| 01 | HUC4 | 0 | 17.64 | 2 | 12 |
| 01 | HUC4 | 1 m | 20.53 | 3 | 16 |
| 09 | HUC8 | 0 | 24.97 | 0 | 54 |
| 09 | HUC8 | 1 m | 38.52 | 0 | 54 |
| 09 | HUC4 | 0 | 35.33 | 0 | 4 |
| 09 | HUC4 | 1 m | 40.22 | 0 | 4 |
| 13 | HUC8 | 0 | 26.28 | 0 | 74 |
| 13 | HUC8 | 1 m | 40.52 | 0 | 74 |
| 13 | HUC4 | 0 | 24.31 | 0 | 12 |
| 13 | HUC4 | 1 m | 27.00 | 0 | 12 |
| 18 | HUC8 | 0 | 43.40 | 2 | 131 |
| 18 | HUC8 | 1 m | 68.98 | 3 | 133 |
| 18 | HUC4 | 0 | 51.70 | 3 | 17 |
| 18 | HUC4 | 1 m | 62.58 | 3 | 32 |

The holes read as gaps between HUC12 polygons: all are under 1 ha, and a 1 m
expand-contract closes all of them but one at each level in region 01. With `max_hole_area = Inf` they go whatever the gap
tolerance. After the steps, the `coverage_union_all` and `union_all` results have the
same parts in every row, the results `coverage_union_all` returned not valid among them,
which `check_valid` repaired. Before hole removal the two can hold different holes (region
13 HUC8: 12 against 11 after `check_valid`), so with a finite `max_hole_area` they could
differ. The 1 m buffer with 30 segments per quarter circle gives more parts than with 8
in regions 01 and 18 (region 18 HUC4: 32 against 17), and Python with 30 segments gives
R's part counts in every row.

## `check_valid` on the HUC12 input

R `check_valid()` from the checkout and Python `hydroloom.check_valid` on each region's
HUC12 table in EPSG:5070. A repair is `make_valid` with the structure method and
collapsed parts kept, on the rows not valid.

| region | rows | not valid in EPSG:4269 | not valid in EPSG:5070 | from a `GEOMETRYCOLLECTION` repair | empty out | types out | R seconds | Python seconds | R and Python equal in coordinates |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 01 | 2050 | 0 | 0 | 0 | 0 | 2004 `POLYGON`, 46 `MULTIPOLYGON` | 4.11 | 9.71 | 2050 |
| 09 | 2331 | 0 | 0 | 0 | 0 | 2331 `POLYGON` | 8.16 | 5.53 | 2331 |
| 13 | 4176 | 0 | 0 | 0 | 0 | 4176 `POLYGON` | 8.41 | 5.42 | 4176 |
| 18 | 4453 | 0 | 0 | 0 | 0 | 4435 `POLYGON`, 18 `MULTIPOLYGON` | 12.45 | 7.99 | 4453 |

No HUC12 polygon in the four regions is invalid, in its native CRS or in EPSG:5070, so
`check_valid` repairs none, no row comes from a `GEOMETRYCOLLECTION`, and no row comes
back empty. Each row keeps its type: the 64 `MULTIPOLYGON` rows have more than one part.
R and Python agree on every one of the 13,010 rows, with coordinates equal.

## What the numbers show for `dissolve_polygons`

The ROADMAP row names `coverage_union_all` with a `union_all` fallback. On these inputs,
a fallback on a raised exception alone leaves 18 HUC8 and 10 HUC4 results that are not
valid, out of 313 and 36; `check_valid`, the first fill step, repairs them, and after the
fill steps they match `union_all` in parts, validity, and holes. `coverage_union_all`
with its fallback took 26.2 s against 121.6 s for `union_all` at HUC8 and 84.0 s against
147.9 s at HUC4. WBD HUC12 polygons are not clean coverages: about 1 in 10 HUC8 groups
and 6 in 10 HUC4 groups fail coverage validation at gap width 0.

R 1.3.0 unions with the geos package's GEOS 3.11.1 when geos is installed, and with sf's
GEOS 3.14.1 otherwise; both give the same counts here. The gap step's buffer in R uses
`sf::st_buffer`'s 30 segments per quarter circle; shapely's default is 8, and the two
give different part counts at `gap_tolerance = 1` m in regions 01 and 18.

What `dissolve_polygons` receives from `check_valid` on these inputs, for the
`check_valid.md` Edge cases sentence: from a `check_valid` call on the HUC12 polygons,
every catchment unchanged in type, non-empty, and never a collection's polygon parts;
from its own `check_valid` call on each union, a valid non-empty `POLYGON` or
`MULTIPOLYGON` in every group. No empty catchment appears in the WBD HUC12 data of the
four regions; an empty catchment, or one kept as a collection's polygon parts, comes only
from an input that is not valid, such as the zero-area polygon of the `check_valid`
fixtures.
