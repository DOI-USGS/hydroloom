# Python release checklist

What VERIFICATION §7 designs, as the steps that worked for `py-v0.1.0` (2026-11-05) and `py-v0.2.0` (2026-12-13), with what went wrong each time. The R release is the existing `rc/<version>` branch to CRAN and is not covered here.

## A release that follows a shared change

A shared change is one to anything both packages read: a description, a case, a fixture or an expectation under `inst/extdata/conformance/`, the vocabulary, or `remedies.json`. What each release after it owes:

1. `suite_version` in `manifest.yaml` is raised in the commit set that changes a case or an expectation (SPEC S-9). A vocabulary change raises `version` in `hy_vocab.json` and is a minor version in both packages.
2. Each user-visible change has a `NEWS.md` entry and a `changelog.d/` fragment that open with the same sentence. `pixi run changelog` prints the Python draft.
3. The order, for a function new to both: R first (the `rc/<version>` branch, CRAN, the `v<version>` tag; README, "Build and release"), then `rc/py-<version>` from a commit that holds the same expectations, so the Python release pins a suite written by released R. S-9 lets a Python release before 1.0 go out on expectations from unreleased R, so this order is the default and not a gate.
4. A package the change added to the Python tests is on the `pip install` line of `py-verify` (step 6 below).

## Before the branch

1. Records at the release commit (the gate from the first tag after M6): `pixi run scale` writes `benchmarks/results/scale/new_hope_<sha>.json`; `pixi run bench` writes the asv result under `benchmarks/results/<machine>/`. Compare with the previous record: `PYTHONIOENCODING=utf-8 pixi run python -m asv compare --config benchmarks/asv.conf.json <previous sha> <sha>` (the `μs` in asv's output crashes on cp1252 without the variable). A timing ratio past 1.5x is explained in the release notes, not gated. Run on a clean tree so the hash names the code measured.
2. Changelog: `pixi run towncrier build --version <x.y.z> --date <today>` turns the `changelog.d/` fragments into a `CHANGELOG.md` section and removes them. Towncrier removes the directory with its last fragment; keep `changelog.d/.gitkeep`. If an earlier rehearsal already built a section for the same version that was never tagged, merge the new draft into it (`--draft` prints without writing) rather than leaving two sections.
3. Commit the records and changelog. Push `python-port` to GitHub and wait for `py-test` on all six platform and Python combinations, `lint`, and `r-check`. The py310 jobs carry older numpy stubs and mypy differs there; `pixi run -e py310 mypy src/hydroloom` reproduces it locally.

## Stage 1: TestPyPI

4. On code.usgs.gov, Settings, Repository, Protected branches: `rc/*` must be a protected pattern with Maintainers allowed to push, and Settings, CI/CD, Variables must hold `DOI_ROOT_CA` (file, protected), `PYPI_TOKEN` (protected, masked), `TEST_PYPI_TOKEN` (masked). The `rc/*` pattern vanished between 0.1.0 and 0.2.0; with it gone, `DOI_ROOT_CA` arrives empty and `py-build` dies on its first line, `cat: '': No such file or directory`.
5. `git branch -f rc/py-<x.y.z> <sha>` and `git push usgs rc/py-<x.y.z>`. The push creates the pipeline (`.gitlab-ci.yml` workflow rules). A pipeline's protected status is fixed when it is created: a pipeline made before the pattern was restored stays unprotected on every retry, so make a new one (push again, or Run pipeline on the branch) rather than retrying.
6. Jobs: `py-build` (wheel, `twine check`, `check-wheel-contents`; the version is `<last tag>.devN` from hatch-vcs, which is right for a rehearsal), `py-verify` (installs the wheel and the test dependencies into a clean venv and runs `pytest tests/python` against the wheel, about 13 minutes), `py-publish` (TestPyPI). `py-verify` lists the test dependencies by hand on its `pip install` line; a new test import, as `pint` was in M6c, has to be added there or collection fails on every test file.
7. The job trace needs authentication: `GITLAB_HOST=code.usgs.gov glab api "projects/water%2Fhydroloom/jobs/<id>/trace"`; `glab api "projects/water%2Fhydroloom/pipelines/<id>/jobs"` lists the jobs; the pipelines list for a ref is public. The chs-shared docker-autoscaler runner can spend ten minutes per SSH dial attempt when its instance pool is unhealthy; the job script has not started, so wait or retry later and change nothing.
8. Confirm `https://test.pypi.org/project/hydroloom/<version>/`.

## Stage 2: PyPI

9. `git tag -a py-v<x.y.z> <sha> -m "..."`, `git push origin py-v<x.y.z>`, `git push usgs py-v<x.y.z>`. The same commit as the rehearsal. The tag push creates the tag pipeline; `py-v*` is a protected tag pattern, which is what lets `PYPI_TOKEN` reach `py-publish`. The DOI proxy inspects pypi.org and test.pypi.org but passes `upload.pypi.org` through, so the jobs build a bundle of certifi's roots plus `DOI_ROOT_CA`.
10. Confirm `https://pypi.org/project/hydroloom/<x.y.z>/`. About 20 minutes from tag push to PyPI, most of it `py-verify`.
11. Record the release in the milestone record and push `python-port`.

## If the tag is wrong

A protected tag cannot be deleted by `git push --delete` on code.usgs.gov; delete it in the Tags UI, then push the retagged commit. GitHub accepts the push delete. Fix commit, push branch, delete the tag on both mirrors, `git tag -a` on the new commit, push to both.

## Tokens

The first upload ran on a user-scoped PyPI token because a project-scoped token cannot exist before the project does; a project-scoped token replaces it as a masked, protected variable and the user-scoped one is revoked. TestPyPI is a separate account and token. Tokens do not expire; rotation is a line here at each minor release.
