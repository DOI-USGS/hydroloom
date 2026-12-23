## Commands

- `devtools::test()`
- `devtools::check()` — R CMD check
- `devtools::document()` — rebuild roxygen docs
- `pixi run lint`, `pixi run test` — all of Python: ruff, import-linter, mypy, pytest
- `pixi run test-fn <function>` — one function's Python tests and conformance cases
- `pixi run r-test [filter]` — `devtools::test()`, printing counts and failures
- `pixi run validate` — the manifest and descriptions against their schemas
- `pixi run docstrings` — regenerate `inst/extdata/docstrings.json` from `man/`

`CONTRIBUTING.md` lists the rest of the checks and, for each kind of change (add a
function, change behavior, add an error, add an attribute name, change roxygen, add a
dependency), the files it touches in R, in the shared artifacts, in Python, and in the
news files. Read its two-package section before changing a function either package has.

## CI and release

GitHub (DOI-USGS/hydroloom) is the development platform; code.usgs.gov
(`usgs` remote) is the release platform. GitHub Actions runs `R CMD check` on
push/PR to main and deploys pkgdown. For Python it runs pytest (`py-test`), the
linters (`lint`), the dependency floors (`py-min-versions`), and a check that
`docstrings.json` matches the roxygen (`docstrings-diff`). The GitLab pipeline
(`.gitlab-ci.yml`) runs only on `rc/*` branches and `py-v*` tags. An
`rc/<version>` branch produces a verified source tarball in the GitLab package
registry — that tarball is what goes to CRAN. An `rc/py-<version>` branch builds
the wheel, tests it, and publishes to TestPyPI; a `py-v<version>` tag publishes
to PyPI (`dev/plan/RELEASE.md`). Local builds are not part of the release
workflow.

Vignettes: only `vignettes/hydroloom.Rmd` ships to CRAN. `vignettes/articles/`
is website-only, excluded via `^vignettes/articles$` in `.Rbuildignore`. All
vignettes gate chunk evaluation on `Sys.getenv("BUILD_VIGNETTES") == "TRUE"`,
so nothing evaluates and no service is contacted during a CRAN build. Articles
are not installed vignettes — cross-reference them with a pkgdown URL, never
`vignette("name")`. Vignette-only dependencies live in
`Config/Needs/website`, not `Suggests`.

## Style

- 2-space indent, snake_case for functions and variables
- `<-` for assignment (not `=`)
- `|>` native pipe in new code (`%>%` still in legacy code — don't convert)
- `if (` with space before paren; K&R braces (`} else {` on same line)
- One-liner `if` without braces OK: `if (is.null(x)) stop("msg")`
- Validation: `if (...) stop()` — no assertion library. Concatenate with multiple args to `stop()`, not `paste0()`.
- `message()` for progress/status; `warning(..., call. = FALSE)` for empty results
- Spread out code: blank line after opening function brace, between logical sections, and before return values
- Roxygen: `@title` sentence-case, `@param type. Description`, `@inherit`/`@inheritParams` to share docs
- Visibility: `@export` for public API, `@noRd` for private helpers (most common), `@keywords internal` for internal-but-documented workers
- Imports: `@importFrom pkg fn` in roxygen
- `.data$col` pronoun inside dplyr verbs; `!!` for injection
- Function args: continuation lines use 2-space indent (Positron/tidyverse style, not aligned to `(`) in new code
- Minimal diffs: don't restyle existing code; only apply new style to new/changed lines
- No trailing commas in lists or function signatures
- Tests: `testthat` + `expect_*`

## S3 Class Hierarchy (Issue #73)

The R package's class hierarchy (`hy`, `hy_topo`, `hy_leveled`, `hy_node`,
`hy_flownetwork`), its dispatch helpers, and the conversion routes are in
`.kiro/steering/r-classes.md`. A session that changes `R/` or `tests/testthat/` reads
it first; Kiro loads it for those paths.

## Two packages

This repository holds the hydroloom R package at its root and the Python package under
`src/hydroloom/`. Shared artifacts live under `inst/extdata/`: the vocabulary
(`hy_vocab.json`, `abbreviations.json`), the remedies catalog (`remedies.json`), the
composed docstrings (`docstrings.json`), and the conformance suite (`conformance/`:
`manifest.yaml` with the per-function `manifest/<function>.yaml`, `algorithms/`,
`fixtures/`, `expected/`). `dev/plan/SPEC.md` holds the rules both packages follow, cited
by anchor; `pixi run spec <anchor>` prints one. `CONTRIBUTING.md` says which files each
kind of change touches. Before writing Python, read `dev/plan/PATTERNS.md` (what to copy
from) and `dev/plan/PYTHON_CHECKLIST.md` (what no linter checks).

The Python package was ported from the R package by agent runs under a workflow that is
no longer used. Its agent profiles, workflows, and run records were removed after
commit `504ecd1` and are in the git history up to it. `dev/plan/ROADMAP.md` is retired
and `dev/plan/BACKLOG.md` and `dev/plan/RULES.md` say at their heads how to read them now.

Rules that hold in every session:

1. The contract for a function both packages have is its algorithm description
   (`inst/extdata/conformance/algorithms/<function>.md`) and the SPEC anchors it cites.
   The expectation GeoPackage (`conformance/expected/<function>.gpkg`, one layer per
   case) is the oracle. A change to what such a function does starts with the
   description and its cases, then R and the expectations R writes, then Python. The
   Python for a function new to both packages is written from the description by a
   session that has not opened its R source.
2. Binding sections of a description: Signature, Preconditions, Postconditions, and every
   tie rule and sentinel in Algorithm. Algorithm step order does not bind. A kernel the
   description names binds by signature (SPEC K-6); a kernel it does not name is the
   author's to shape.
3. Error text comes from `inst/extdata/remedies.json` by key, never typed at a raise
   site (SPEC A-10).
4. Done means `pixi run lint` and `pixi run test` pass, and `pixi run r-test` where R or
   a shared artifact changed. Run them yourself; hook triggers do not fire in sub-agents.
   While iterating on one function, run `pixi run test-fn <function>`, not the whole
   suite.
5. Every commit an agent makes carries `Assisted-by: <agent> (<model-id>)` as a git
   trailer (`git commit --trailer "Assisted-by: Claude (claude-opus-5-5)"`) and never
   `Signed-off-by` or `Co-Authored-By`.
6. Prose follows `dev/plan/PROSE.md`. Existing roxygen, vignette, and
   name-definition text is reused, not rewritten. Agents author user-facing prose only
   in changelog fragments, doctests, and PR bodies. README, articles, `plain` and
   `definition` fields, and `remedies.json` are maintainer-authored: written in a session
   the maintainer reviews as prose rather than as code.
