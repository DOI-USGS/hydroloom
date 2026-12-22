## Commands

- `devtools::test()`
- `devtools::check()` — R CMD check
- `devtools::document()` — rebuild roxygen docs

## CI and release

GitHub (DOI-USGS/hydroloom) is the development platform; code.usgs.gov
(`usgs` remote) is the release platform. GitHub Actions runs `R CMD check` on
push/PR to main and deploys pkgdown. The GitLab pipeline (`.gitlab-ci.yml`)
runs only on `rc/*` branches and produces a verified source tarball in the
GitLab package registry — that tarball is what goes to CRAN. Local builds are
not part of the release workflow.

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

## Python port — rules for every agent

This repository holds the hydroloom R package at its root and the Python package under
`src/hydroloom/`. Shared artifacts live under `inst/extdata/`: the vocabulary
(`hy_vocab.json`, `abbreviations.json`), the remedies catalog (`remedies.json`), the
composed docstrings (`docstrings.json`), and the conformance suite (`conformance/`:
`manifest.yaml` with the per-function `manifest/<function>.yaml`, `algorithms/`, `fixtures/`, `expected/`). The planning documents are
`dev/plan/SPEC.md` (rules, cited by anchor), `ROADMAP.md`, `VERIFICATION.md`, `DESIGN.md`.
The review record is `dev/milestones/M<n>.md`, one file per milestone.

One maintainer directs every agent on both sides of the port. "Maintainer" in these documents
names that role when it decides: approving a description, filling the disposition column,
merging. "Author" names a session, not a person: a description-side session reads `R/` and
writes descriptions, cases, and R edits; a Python-side session never opens `R/`. Text called
maintainer-authored is written in a session the maintainer reviews as prose rather than as
code. The co-maintainer named in DESIGN §9 is a second person and the one place a second
human is meant.

Rules that hold in every session:

1. The contract for a Python function is its algorithm description
   (`inst/extdata/conformance/algorithms/<function>.md`) and the SPEC anchors it cites.
   The expectation GeoPackage (`conformance/expected/<function>.gpkg`, one layer per
   case) is the oracle. Python-side agents do not open `R/` or `tests/testthat/`.
2. Binding sections of a description: Signature, Preconditions, Postconditions, and every
   tie rule and sentinel in Algorithm. Algorithm step order does not bind. A kernel the
   description names binds by signature (SPEC K-6); a kernel it does not name is the
   author's to shape.
3. Error text comes from `inst/extdata/remedies.json` by key, never typed at a raise
   site (SPEC A-10).
4. A review finding cites an anchor: a SPEC rule, a description section, a checklist
   item, or a named source document. A finding with no anchor is severity `verify`; it
   goes to the maintainer and never blocks.
5. Done means `pixi run lint` and `pixi run test` pass. Run them yourself; hook triggers
   do not fire in sub-agents. While iterating on one function, run
   `pixi run test-fn <function>`, not the whole suite.
6. Write only where your agent's permissions allow. Findings, PR bodies, and reports go
   under `.kiro/workflow-output/<function or milestone>/`.
7. Hand off through files and your final message. Do not paste another agent's
   transcript or reasoning into your output; pass findings, not deliberation.
8. Every commit an agent makes carries `Assisted-by: <agent> (<model-id>)` as a git
   trailer (`git commit --trailer "Assisted-by: Kiro (claude-opus-5.5)"`) and never
   `Signed-off-by` or `Co-Authored-By`. The decisions in a milestone file's disposition
   column are the maintainer's. An agent writes a cell only when a disposition, a
   ROADMAP §4 row, or a `dev/plan/RULES.md` principle fills it, and writes that source
   in the cell (`see D3-57`, `B-2`); the maintainer's permission is the principle, given
   once. A cell nothing fills stays `—` and is an item in the run's `REVIEW_<date>.md`
   (`.kiro/context/orchestrator.md`).
9. Prose follows `.kiro/context/prose.md`. Existing roxygen, vignette, and
   name-definition text is reused, not rewritten. Agents author user-facing prose only
   in changelog fragments, doctests, and PR bodies; README, articles, `plain` and
   `definition` fields, and `remedies.json` are maintainer-authored and agent-reviewed.
10. When the maintainer says "continue" or "implement the next step" with nothing more,
    the session is the orchestrator of the next milestone run: read
    `.kiro/context/orchestrator.md` and start at its Running section, which says how the
    run's units are chosen.
