### Contributing:

First, thanks for considering a contribution! I hope to make this
package a community created resource for us all to gain from and won’t
be able to do that without your help!

# For R:

1)  Contributions should be thoroughly tested with
    [testthat](https://testthat.r-lib.org/). Tests are in `tests/testthat/`.  
2)  Code style should attempt to follow the [tidyverse style
    guide.](https://style.tidyverse.org/) New code uses the native pipe
    `|>`; `.lintr` holds the lintr settings.  
3)  Please attempt to describe what you want to do prior to contributing
    by submitting an issue.  
4)  Please follow the typical github [fork - pull-request
    workflow.](https://gist.github.com/Chaser324/ce0505fbed06b947d962)  
5)  Make sure `devtools::document()` and `devtools::check()` pass before
    contributing. The roxygen is also the source of the Python docstrings
    (`inst/extdata/docstrings.json`), so a sentence true only in R starts
    "In R,".  
6)  `hydroloom` uses tidyselection and data masking. Please review the 
    list of `hydroloom` global attribute in `R/00_hydroloom.R` before 
    contributing. They are used as package variables in tidy selection broadly.
    Their aliases, types and definitions are in `inst/extdata/hy_vocab.json`.

# For Python:

1)  Contributions should be thoroughly tested with
    [pytest](https://docs.pytest.org/). Tests are in `tests/python/`.  
2)  Code style is checked and formatted by
    [ruff](https://docs.astral.sh/ruff/), as configured in
    `pyproject.toml`.  
3)  Please attempt to describe what you want to do prior to contributing
    by submitting an issue.  
4)  Please follow the typical github [fork - pull-request
    workflow.](https://gist.github.com/Chaser324/ce0505fbed06b947d962)  
5)  Make sure `pixi run lint` and `pixi run test` pass before
    contributing. Docstrings are composed from the R package's roxygen
    (`inst/extdata/docstrings.json`), so only the Examples section of a
    docstring is written in Python.  
6)  `hydroloom` reads its attribute names from `inst/extdata/hy_vocab.json`.
    Please review it before contributing. An attribute name is not typed
    into Python code where the vocabulary can supply it.

DRAFT: 2026-12-22 -- contributions to the two-package setup will be case by case.

This repository holds two packages that share one set of rules and tests.
The R package is at the root and the Python package is
under `src/hydroloom/` and its metadata in `pyproject.toml`. 

Tests for both packages are in `tests`. 

Both packages read shared content from `inst/extdata/`:

| File | What it is | Edited by hand |
| --- | --- | --- |
| `hy_vocab.json`, `abbreviations.json` | attribute names, aliases, types and definitions | yes |
| `remedies.json` | the text of every error and warning, by key | yes |
| `docstrings.json` | Python docstring text, generated from `man/` | no: `pixi run docstrings` |
| `conformance/algorithms/<function>.md` | what a function does, as both packages must do it | yes |
| `conformance/manifest.yaml`, `conformance/manifest/<function>.yaml` | the functions and their test cases | yes |
| `conformance/fixtures/` | inputs for the cases, listed in `fixtures/index.yaml` and written by `fixtures/make_fixtures.R`, which sources one `fixtures/make/<function>.R` per function | no |
| `conformance/expected/<function>.gpkg` | the result of each case, one layer per case, written by the R tests | no |
| `conformance/parity.md` | which package passes which function's cases | no |

Python reads copies of the JSON files that `pixi run install` makes, so a
change to one shows in Python only after that task runs (the `test` tasks
run it first). `dev/plan/VERIFICATION.md` section 1.1 lists every path and
which package owns it. `dev/plan/SPEC.md` holds the rules both packages
follow, cited by anchor (`pixi run spec A-10` prints one).

Both packages run the same cases under `conformance/` (the conformance
suite), and a function is shared once its cases pass in both. In practice,
the work goes in order: the description and cases, then R and the
expectations R writes, then Python against those expectations. Python is
written from the description — not from the R source — so a gap in the
description shows up as a failing case rather than being filled in from
the R code.

The table below shows where each kind of change lands:

| Change | R | Shared | Python | News |
| --- | --- | --- | --- | --- |
| Add a function | `R/<file>.R` with roxygen and `@export`; `man/`, `NAMESPACE`; `tests/testthat/` for what a case cannot carry; `_pkgdown.yml` reference entry | description and its `algorithms/changes/<function>.md`; the `functions` entry in `manifest.yaml` (added with the R function, since a listed function with no R fails the conformance run; `test_all_matches_manifest` fails from then until Python exports it, so the two go to the remote together) and cases; fixtures, their `fixtures/make/<function>.R` and `fixtures/index.yaml` rows; expectations; error keys, and the function's name in `raised_by` of each existing key it raises; `docstrings.json`, and the counts in `EXPECTED_FIRES` of `tests/python/test_docstrings.py` its new roxygen changes; `parity.md` | `src/hydroloom/<module>.py`; `__all__` in `__init__.py`; `tests/python/test_<function>.py` for the interface; `python/_quarto.yml` reference entry; the Python layers of `expected/hy_capabilities.gpkg`, regenerated with `pixi run write-expected -k hy_capabilities` since the function joins the `@requires` registry; where its fixture or result does not fit the harness defaults, its name in the lists of `tests/python/conformance.py` and `tests/python/test_permutation_invariance.py` | `NEWS.md` entry; `changelog.d/+<function>.added.md` |
| Change what a function returns or when it stops | the function body; roxygen where it says otherwise | the description's sentence first; a case that shows the change; regenerated expectations | the function body | `NEWS.md` entry; `changelog.d/+<function>.changed.md` or `.fixed.md` |
| Add or reword an error or warning | the same text at the `stop()` or `warning()`, with a comment that gives the key | the `remedies.json` entry; the description's Remedies table; a case with `raises_key` | raised by key, never typed at the raise site | only if a user's code could catch the difference |
| Add an attribute name or alias | none: both packages read the file | `hy_vocab.json`, with its `version` raised | none | both, as a minor version in each |
| Change roxygen | `devtools::document()` | `pixi run docstrings` | none; the docstring is composed at import | none |
| Add a dependency | `DESCRIPTION`, with the oldest version that works; the `r` feature in `pyproject.toml` | none | `[project] dependencies` and the pixi features in `pyproject.toml`; the `pip install` line of `py-verify` in `.gitlab-ci.yml` for a test dependency | none |

A sentence true only in R starts "In R," in the roxygen, and is left out of
the Python docstring. Argument and function names are the same in both
packages, except that the first argument of a Python function is `network`
or the noun for what it takes (`points`, `polygons`).

The `NEWS.md` entry and the changelog fragment for one change open with the
same sentence. `CHANGELOG.md` is never edited by hand: `towncrier` builds it
from the fragments at a Python release.

The checks below run from the root of the checkout:

| Command | What it checks |
| --- | --- |
| `pixi run validate` | the manifest and descriptions against their schemas (the `conformance-schema` tests) |
| `pixi run r-test [filter]` | `devtools::test()`, printing counts and failures |
| `HYDROLOOM_WRITE_EXPECTED=1 pixi run r-test conformance` | writes the expectation layers of R-generated cases, then compares |
| `pixi run document-check`, `pixi run docstrings-check` | `man/`, `NAMESPACE` and `docstrings.json` match the roxygen |
| `pixi run gate <function>` | a function's description, cases and expectations are ready for Python |
| `pixi run test-fn <function>` | one function's Python tests and cases |
| `pixi run lint`, `pixi run test` | all of Python: ruff, import-linter, mypy, pytest |
| `pixi run r-check` | `R CMD check` on the built tarball |

The two packages are released separately: R by an `rc/<version>` branch to CRAN
(README, "Build and release"), Python by an `rc/py-<version>` branch and a
`py-v<version>` tag (`dev/plan/RELEASE.md`). A change to the cases or
expectations raises `suite_version` in `manifest.yaml`.

The Python package was ported from R by agent workflows that are no longer
in the repository. `AGENTS.md` holds the rules an agent session follows now;
a change made by hand needs only the files and checks above.

### Vignettes and articles:

`vignettes/hydroloom.Rmd` is the only vignette that ships to CRAN. Everything
under `vignettes/articles/` is website-only and is excluded from the source
tarball. A new vignette that needs a web service, a large download, or a heavy
suggested package belongs in `vignettes/articles/`; a self-contained one that
uses only the data in `inst/extdata` can go either place.

Every vignette gates chunk evaluation on `BUILD_VIGNETTES`:

```r
local <- (Sys.getenv("BUILD_VIGNETTES") == "TRUE")
knitr::opts_chunk$set(eval = local)
```

Set `BUILD_VIGNETTES=TRUE` in a local `.Renviron` to render with live code.
New vignettes should follow the same pattern. Because articles are not
installed, do not refer to them with `vignette("name")` — use a link to the
pkgdown page instead.

The build and release process is described in the README under "Build and
release."

Other notes: - consider running `lintr` prior to contributing. -
consider running `goodpractice::gp()` on the package before
contributing. - consider running `devtools::spell_check()` if you wrote
documentation. - this package uses pkgdown. Running
`pkgdown::build_site()` will refresh it.

