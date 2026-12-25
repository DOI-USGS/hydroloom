
<!-- README.md is generated from README.Rmd. Please edit that file -->

# hydroloom <img src="man/figures/logo.png" align="right" alt="" width="120" />

[![R-CMD-check](https://github.com/DOI-USGS/hydroloom/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/DOI-USGS/hydroloom/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/doi-usgs/hydroloom/branch/main/graph/badge.svg)](https://app.codecov.io/gh/doi-usgs/hydroloom)
[![CRAN](https://www.r-pkg.org/badges/version/hydroloom)](https://cran.r-project.org/package=hydroloom)

**Install:** in R, `install.packages("hydroloom")`; in Python,
`pip install hydroloom`

Or for latest development:
`remotes::install_github("doi-usgs/hydroloom")` in R,
`pip install git+https://github.com/DOI-USGS/hydroloom` in Python

At its most basic, a river network can be described in a table with one
row per flowline (a line representing a segment of river), an `id` for
the row, and a `toid` holding the `id` of the flowline it flows to. In
the three rows below, flowlines 1 and 2 meet and flow to 3, the outlet.

| id  | toid |
|:----|:-----|
| 1   | 3    |
| 2   | 3    |
| 3   | 0    |

`hydroloom` operates on tables like this in R and in Python. Your file
probably has other names for the columns. NHDPlusV2 calls the identifier
`COMID` and uses `FromNode` and `ToNode` for connectivity. `hydroloom`
recognizes these as its `id`, `fromnode` and `tonode`, so its functions
run on the table with the file’s column names and return it with those
names in place.

Preparing a network for a model means adding to the table what the model
reads: the downstream flowline, an upstream-to-downstream order, the
main channel each flowline belongs to, its stream order, and its
distance to the outlet. [From a file to a model-ready
network](https://doi-usgs.github.io/hydroloom/articles/workflow.html)
does that one step at a time.

The sample network that ships with the package has NHDPlusV2 column
names. Two calls add the downstream flowline (`toid`) and the stream
order (1 for a headwater stream, higher for the larger streams they join
to form) to it, in R:

``` r
library(hydroloom)

new_hope <- system.file("extdata/new_hope.gpkg", package = "hydroloom")

net <- sf::read_sf(new_hope)[, c("COMID", "FromNode", "ToNode", "Divergence")] |>
  add_toids() |>
  add_streamorder()

names(net)
#> [1] "COMID"             "toid"              "ToNode"           
#> [4] "Divergence"        "FromNode"          "geom"             
#> [7] "stream_order"      "stream_calculator"
```

and in Python:

``` python
import geopandas as gpd
import hydroloom as hl

new_hope = "https://doi-usgs.github.io/hydroloom/data/new_hope.gpkg"

net = (
    gpd.read_file(new_hope, columns=["COMID", "FromNode", "ToNode", "Divergence"])
    .pipe(hl.add_toids)
    .pipe(hl.add_streamorder)
)

list(net.columns)
#> ['COMID', 'FromNode', 'ToNode', 'Divergence', 'toid', 'stream_order', 'stream_calculator', 'geometry']
```

The four columns read from the file still have the file’s names. The
columns `hydroloom` added (`toid`, `stream_order` and
`stream_calculator`) have `hydroloom` names.

`hydroloom` is for a network that came from somewhere else: a model’s
own hydrofabric, a local survey, or a dataset with no package that
fetches it. NHDPlusV2 and 3DHP can be fetched with these attributes
already in place, by
[hydrogeofetch](https://doi-usgs.github.io/hydrogeofetch/) in R, which
calls `hydroloom` underneath, and by pynhd in Python. The package is
intended for developers of workflows and other packages that require low
level network and network data manipulation utilities.

## Documentation:

- [From a file to a model-ready
  network](https://doi-usgs.github.io/hydroloom/articles/workflow.html):
  start here with a network file, in R or Python.
- [Overview](https://doi-usgs.github.io/hydroloom/articles/overview.html):
  how a table holds a network and which functions run on it.
- [R
  reference](https://doi-usgs.github.io/hydroloom/reference/index.html)
  and [Python
  reference](https://doi-usgs.github.io/hydroloom/python/reference/index.html):
  function docs.
- [hydroloom in R and in
  Python](https://doi-usgs.github.io/hydroloom/articles/api_shape.html):
  how the two packages differ.

## Names:

The column names `hydroloom` uses, with their definitions, are in
`hydroloom_name_definitions` in R and `name_definitions()` in Python.

<details>

<summary>

Click to See Definitions
</summary>

| Name | Definition |
|:---|:---|
| id | shared network identifier for catchment divide and flowpath or flowline |
| toid | indicates to the downstream id. May or may not be dendritic |
| fromnode | indicates the node representing the nexus upstream of a catchment |
| tonode | indicates the node representing the nexus downstream of a catchment |
| divergence | indicates whether a catchment is not downstream of a divergence (0), the primary path downstream of a divergence (1), or a diversion downstream of a divergence (2). |
| divergence_fraction | Indicates the fraction of flow to be apportioned to a given diverted path. Should sum to 1 when considering all diverted flowlines downstream of a diversion. |
| wbid | waterbody id |
| total_da_sqkm | total drainage area at the outlet of a catchment |
| da_sqkm | local drainage area of a catchment |
| length_km | length of a single catchment’s flowpath |
| pathlength_km | distance from the outlet of a catchment to the terminal outlet of a network |
| arbolate_sum | total accumulated length of all upstream flowlines |
| topo_sort | Similar to hydrosequence in NHDPlus. Large topo_sort values are upstream of small topo_sort values. Note that there are many valid topological sort orders of a directed graph. |
| up_topo_sort | topo sort value of the upstream mainstem |
| dn_topo_sort | topo sort value of the downstream mainstem |
| dn_minor_topo_sort | topo sort value of the downstream minor network element with the smallest id |
| terminal_topo_sort | topo sort value of the outlet network element |
| terminal_flag | 1 for network terminous 0 for within network |
| terminal_id | id of terminal catchment for entire drainage basin |
| start_flag | 1 for a headwater, 0 otherwise |
| levelpath | provides an identifier for the collection of flowlines that make up a single mainstem flowpath of a drainage basin |
| up_levelpath | levelpath value of the upstream mainstem |
| dn_levelpath | levelpath value of the downstream mainstem |
| levelpath_outlet_id | id of outlet catchment of a levelpath |
| stream_level | starting at 1 for coastal terminals and 4 for inland terminals increments by 1 for each smaller tributary level |
| dn_stream_level | stream level of downstream mainstem network element |
| stream_order | starting at 1 for headwaters increments by 1 for each larger tributary level, diversions adopt stream order from upstream but returning diverted network does not increment stream order |
| stream_calculator | starting at 1 for headwaters and 0 along diverted paths increments by 1 for each larger tributary level, does no increment along diverted paths. Is equal to stream_order along the dendritic network |
| feature_type | descriptive feature type moniker |
| feature_type_code | compact feature type identifier |
| vector_proc_unit | identifier for processing units based on vector encapsulation |
| raster_proc_unit | identifier for processing units based on raster encapsulation |
| id_measure | interpolative linear reference measure along a single identified feature |
| aggregate_id | aggregate identifier useful for ‘reach’ or ‘flowpath’ aggregation of flowlines |
| aggregate_id_measure | interpolative linear reference measure along an aggregate feature |
| aggregate_id_from_measure | interpolative linear reference for downstream end of a single feature that makes up an aggregate feature |
| aggregate_id_to_measure | interpolative linear reference for the upstream end of a single feature that makes up an aggregate feature |
| point_id | identifier of hydrologic location point |
| offset | offset distance from point to line in units of linear reference analysis units |
| upmain | indicates that a given network element is the primary upstream connection at a confluence |
| downmain | indicates that a given network element is the primary downstream connection at a confluence |
| hydro_location_id | identifier of the feature linked to the hydrolocation a distance is measured from (for a confluence, the tributary mainstem) |
| distance_km | signed distance along the line from the hydro location, negative toward the outlet, positive toward the head |
| past_end_km | distance by which a resolved position fell beyond the end of the flowlines present, before being placed at that end; 0 when it did not |
| id_from_measure | interpolative measure bounding the downstream end of a piece of a single feature |
| id_to_measure | interpolative measure bounding the upstream end of a piece of a single feature |

</details>

<br/>

A source with column names `hydroloom` does not recognize can be mapped
to these definitions with
[`hydroloom_names()`](https://doi-usgs.github.io/hydroloom/reference/hydroloom_names.html)
in R and
[`register_names()`](https://doi-usgs.github.io/hydroloom/python/reference/register_names.html)
in Python. [Column
Names](https://doi-usgs.github.io/hydroloom/articles/overview.html#column-names)
in the overview shows both on a table of three flowlines.

`hydroloom` supports dendritic and non-dendritic networks, where a river
splits into more than one downstream path. The [non-dendritic networks
article](https://doi-usgs.github.io/hydroloom/articles/non-dendritic.html)
covers the second kind.

## Citation:

    Blodgett, D., 2026, hydroloom: Utilities to Weave Hydrologic Fabrics v1.2,
    https://doi.org/10.5066/P16RS3UZ

`hydroloom` was largely created from components of
[nhdplusTools](https://doi.org/10.5066/P97AS8JD), which is now published
as [hydrogeofetch](https://doi-usgs.github.io/hydrogeofetch/):

    Blodgett, D., Johnson, J.M., 2022, nhdplusTools: Tools for
      Accessing and Working with the NHDPlus,
      https://doi.org/10.5066/P97AS8JD

`hydrogeofetch` supports web service access and the particulars of the
NHDPlus data model. In contrast, `hydroloom` is intended to be more
general and focused specifically on hydro fabric data functionality.

`hydroloom` implements algorithms documented in:

NHDPlus Attributes:

    Moore, R.B., McKay, L.D., Rea, A.H., Bondelid, T.R., Price, C.V., Dewald, T.G.,
      and Johnston, C.M., 2019, User's guide for the national hydrography dataset
      plus (NHDPlus) high resolution: U.S. Geological Survey Open-File Report 2019–1096,
      66 p., https://doi.org/10.3133/ofr20191096.

Graph Concepts:

    Cormen, T. H., & Leiserson, C. E. (2022). Introduction to
      Algorithms, fourth edition. MIT Press.

Pfafstetter Attributes:

    Verdin, K. L., & Verdin, J. P. (1999). A topological system for
      delineation and codification of the Earth's river basins.
      Journal of Hydrology, 218(1–2), 1–12.
      https://doi.org/10.1016/S0022-1694(99)00011-6

### Terminology:

The following definitions have been used as much as possible throughout
the package.

- **Flowline:** A flowline is a linear geometry that represents a
  segment of a flowing body of water. Some flowlines have no local
  drainage area and are never aggregate features.
- **Flowpath:** A flowpath is a linear geometry that represents the
  connection between a catchment’s inlet and its outlet. All flowpaths
  have a local drainage area and may be aggregates of flowlines.
- **Catchment:** A physiographic unit with zero or one inlets and one
  outlet. A catchment is represented by one or more partial
  realizations; flowpath, divide, and networks of flowpaths and divides.
- **Catchment Divide:** The polygon boundary that encompasses a
  catchment.
- **Divergence:** The hydrologic nexus (node) where flow diverges. A
  divergence is an abstract location in a hydrologic network.
- **Diversion:** A flowline that is below a divergence and is not the
  primary downstream path. A diversion is a specific feature downstream
  of a divergence.

### R and Python in one repository:

This repository holds the R package at its root and the Python package
under `src/hydroloom/`. Both read one set of attribute names, error
messages and test cases from `inst/extdata/`, so a function is described
once and tested the same way in both. A change to a shared function
should go in both packages. [CONTRIBUTING.md](CONTRIBUTING.md) shows
which files each kind of change touches and the checks to run.

### Design Notes:

In R:

- Hydroloom uses tibble because dplyr verbs for data.frame was dropping
  the custom hy attributes.
- The `data.table` package is used for some key joins to enhance
  scalability but dplyr is preferred for clarity.
- `hy` class tibble standardizes all attribute names in code.
- graph representation facilitated by `make_index_ids()`
- names are plural when referring to identifiers and singular when
  referring to a numerical attribute.

In Python:

- Functions take and return a pandas `DataFrame` or geopandas
  `GeoDataFrame`. There is no hydroloom class; the network type is
  worked out from the columns on each call.
- Identifiers are strings.
- Graph code is under `src/hydroloom/_kernels/` and works on arrays
  only, with no pandas, geopandas or shapely.
- Error and warning text comes from `inst/extdata/remedies.json` by key.

### Build and release:

Development happens on GitHub (DOI-USGS/hydroloom). Official builds and
release candidates are produced on code.usgs.gov
(code.usgs.gov/water/hydroloom) using GitLab CI.

Vignettes use the `BUILD_VIGNETTES` environment variable to control code
evaluation. Set `BUILD_VIGNETTES=TRUE` in a local `.Renviron` to build
them with live code; without it every chunk renders as prose and code
with no evaluated output. Only `vignettes/hydroloom.Rmd` ships to CRAN.
Everything under `vignettes/articles/` is website-only — excluded from
the source tarball by `.Rbuildignore` and built by pkgdown. A vignette
that needs a web service or a large download belongs in
`vignettes/articles/`.

Local development does not require building the source package. Use
`devtools::test()`, `devtools::check()`, and `devtools::document()`
directly.

For Python, the environment and tasks are managed with
[pixi](https://pixi.sh). Use `pixi run test` and `pixi run lint`
directly; the package version comes from the `py-v*` tag, so there is no
version to edit.

The two packages are released separately, each from code.usgs.gov.

Release candidates are built on code.usgs.gov. Push a branch named
`rc/<version>` (e.g. `rc/1.2.1`) to trigger the GitLab CI pipeline,
which runs three stages:

1.  **check** — lightweight structural check with no tests, examples, or
    vignettes. Gates the rest of the pipeline.
2.  **build** — `R CMD build .` to produce the source tarball, which is
    uploaded to the GitLab generic package registry.
3.  **verify** — `R CMD check --as-cran` on the built tarball.

Once the pipeline passes, download the tarball from the package registry
and submit it to CRAN. The tarball that CRAN receives is the exact
artifact that passed `--as-cran` in CI.

For Python, push a branch named `rc/py-<version>` to build the wheel,
test the built wheel and publish it to TestPyPI. A `py-v<version>` tag
on the same commit publishes to PyPI. `CHANGELOG.md` is built from the
fragments in `changelog.d/` with towncrier. The steps are in
`dev/plan/RELEASE.md`.

### Release checklist:

For the R package (the Python checklist is `dev/plan/RELEASE.md`):

- All checks pass and code coverage is adequate
- NEWS.md is up to date
- Disclaimer is in released form
- Version updated in `code.json`
- Push `rc/<version>` branch to code.usgs.gov and confirm the pipeline
  passes
- Download tarball from the GitLab package registry and submit to CRAN
- After CRAN acceptance:
  - Ensure pkgdown is up to date
  - Commit, push, and PR/MR changes
  - Create release page and tag
  - Attach CRAN tar.gz to release page
  - Update DOI to point to release page
  - Switch README disclaimer back to “dev” mode
  - Bump version in DESCRIPTION

# Disclaimer

This software is preliminary or provisional and is subject to revision.
It is being provided to meet the need for timely best science. The
software has not received final approval by the U.S. Geological Survey
(USGS). No warranty, expressed or implied, is made by the USGS or the
U.S. Government as to the functionality of the software and related
material nor shall the fact of release constitute any such warranty. The
software is provided on the condition that neither the USGS nor the U.S.
Government shall be held liable for any damages resulting from the
authorized or unauthorized use of the software.

[![CC0](https://i.creativecommons.org/p/zero/1.0/88x31.png)](https://creativecommons.org/publicdomain/zero/1.0/)
