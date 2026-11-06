"""Scale harness: every ported function in R and Python on one network.

``pixi run scale`` (VERIFICATION §5). The network is the one
``HYDROLOOM_SCALE_FIXTURE`` selects (``scale_fixture.py``): New Hope when unset.
The calls are the manifest's New Hope cases that both languages support, each
function's arguments taken from its cases. R runs in an ``Rscript`` child
(``scale.R``) that writes each result as the layer the conformance harness
would write to a scratch GeoPackage; Python runs the same call here and
compares with the conformance comparison (``tests/python/conformance.py``:
vocabulary-typed coercion, D-13 tolerances, D-14 order). No expectation is
written. One JSON evidence file goes to ``benchmarks/results/scale/``.
"""

from __future__ import annotations

import hashlib
import json
import platform
import shutil
import subprocess
import sys
import tempfile
import time
import warnings
from collections.abc import Mapping
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import pyogrio

sys.path.insert(0, str(Path(__file__).resolve().parent))
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "tests" / "python"))

import scale_fixture

import conformance

RESULTS_DIR = scale_fixture.REPO / "benchmarks" / "results" / "scale"

# The conformance fixtures a scale case may read: the base network, and the
# tables scale.R derives from it.
BASE = "new_hope.gpkg"
DERIVED = (
    "new_hope_toids_not_dendritic.gpkg",
    "new_hope_flownetwork.gpkg",
    "make_node_topology_new_hope.gpkg",
    "make_node_topology_new_hope_add_div.gpkg",
    "subset_network_new_hope.gpkg",
)

# Arguments that name flowlines of the network, remapped off New Hope.
ID_ARGS = ("starts", "outlet")


def _git(*args: str) -> str:
    out = subprocess.run(
        ["git", *args],
        cwd=scale_fixture.REPO,
        capture_output=True,
        text=True,
        check=True,
    )
    return out.stdout.strip()


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _reads(case: Mapping[str, Any]) -> list[str]:
    files = [case["fixture"]]
    files += [
        v
        for v in (case.get("args") or {}).values()
        if isinstance(v, str) and v.endswith(".gpkg")
    ]
    return files


def _remap(
    case: Mapping[str, Any], fixture: scale_fixture.Fixture
) -> dict[str, Any] | str:
    """Return the case's args on this network, or why it cannot run on it."""
    args = dict(case.get("args") or {})
    if fixture is scale_fixture.NEW_HOPE:
        return args
    for name in ID_ARGS:
        if name not in args:
            continue
        value = args[name]
        values = [value] if isinstance(value, str) else list(value)
        missing = [v for v in values if v not in fixture.ids]
        if missing:
            return f"no {fixture.name} flowline for New Hope {name} {missing}"
        mapped = [fixture.ids[v] for v in values]
        args[name] = mapped[0] if isinstance(value, str) else mapped

    return args


def _why_not(case: Mapping[str, Any], skipped: Mapping[str, str]) -> str:
    """Return why a New Hope case is not a scale case."""
    if "raises" in case:
        return "raise case"
    if "python" not in case["supported_by"]:
        return f"R only ({case['r_only']})" if case.get("r_only") else "R only"
    if "r" not in case["supported_by"]:
        return "Python only"

    return skipped.get(case["id"], "reads a fixture outside the scale set")


def plan_cases(
    manifest: Mapping[str, Any], exported: list[str], fixture: scale_fixture.Fixture
) -> tuple[list[dict[str, Any]], dict[str, str]]:
    """Return the cases to run and, per exported function not run, the reason."""
    known = {BASE, *DERIVED}
    new_hope = [c for c in manifest["cases"] if c.get("fixture") in known]

    cases, skipped = [], {}
    for case in new_hope:
        name = conformance.python_name(case["function"])
        if name not in exported or "raises" in case:
            continue
        if not {"r", "python"} <= set(case["supported_by"]):
            continue
        if not set(_reads(case)) <= known:
            continue
        args = _remap(case, fixture)
        if isinstance(args, str):
            skipped[case["id"]] = args
            continue
        spec = manifest["functions"][case["function"]]
        cases.append(
            {
                "id": case["id"],
                "function": case["function"],
                "python": name,
                "returns": spec["returns"],
                "key": spec.get("key"),
                "fixture": case["fixture"],
                "prepare": case.get("prepare"),
                "args": args,
                "columns": case.get("columns"),
                "geometry": case.get("geometry", False),
                "compare": case["compare"],
                "order": case["order"],
                "atol": case.get("atol"),
                "rtol": case.get("rtol"),
            }
        )

    run = {c["python"] for c in cases}
    not_compared = {}
    for name in sorted(set(exported) - run):
        theirs = [c for c in new_hope if conformance.python_name(c["function"]) == name]
        if not theirs:
            not_compared[name] = "no New Hope manifest case"
            continue
        reasons = sorted({_why_not(c, skipped) for c in theirs})
        not_compared[name] = "every New Hope case: " + "; ".join(reasons)
    for case_id, reason in skipped.items():
        not_compared[case_id] = reason

    return cases, not_compared


def run_r(plan: Mapping[str, Any], path: Path) -> dict[str, Any]:
    """Run scale.R on the plan and return what it wrote about each case."""
    rscript = shutil.which("Rscript")
    if rscript is None:
        raise RuntimeError(
            "Rscript is not on PATH; run the harness as `pixi run scale`"
        )
    path.write_text(json.dumps(plan), encoding="utf-8")
    script = scale_fixture.REPO / "benchmarks" / "scale.R"
    subprocess.run([rscript, str(script), str(path)], check=True)

    return json.loads(Path(plan["r_meta"]).read_text(encoding="utf-8"))


def _read(fixtures: Path, name: str) -> pd.DataFrame:
    return pyogrio.read_dataframe(fixtures / name)


def run_python(case: Mapping[str, Any], fixtures: Path) -> tuple[Any, float]:
    """Run one case as ``conformance.run_case`` calls it; time the call alone."""
    import hydroloom

    target = getattr(hydroloom, case["python"])
    args = {
        k: _read(fixtures, v) if isinstance(v, str) and v.endswith(".gpkg") else v
        for k, v in case["args"].items()
    }
    network = _read(fixtures, case["fixture"])
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        if case["prepare"]:
            prepare = case["prepare"]
            fn = getattr(hydroloom, conformance.python_name(prepare["function"]))
            network = fn(network, **(prepare.get("args") or {}))

        start = time.perf_counter()
        result = target(network, **args)
        elapsed = time.perf_counter() - start

    layer = conformance.result_to_layer(result, case, case["returns"])

    return layer, elapsed


def _aligned(
    actual: pd.DataFrame, expected: pd.DataFrame, case: Mapping[str, Any]
) -> tuple[pd.DataFrame, pd.DataFrame]:
    # The coercion and sort of conformance.assert_layer_equal, kept apart so
    # each column's difference can be measured as well as asserted.
    actual = actual[list(expected.columns)].reset_index(drop=True)
    expected = expected.reset_index(drop=True)
    types = conformance.column_types(list(expected.columns), case["returns"])
    actual, expected = conformance._coerce(
        actual, expected, types, stored_form=case["compare"] == "values"
    )
    if case["returns"] in {"graph", "traversal"}:
        by = (
            list(case["key"])
            if case["key"]
            else conformance._frame_sort(expected, None)
        )
    elif case["order"] == "ignore":
        by = conformance._frame_sort(expected, case["key"])
    else:
        by = []
    if by:
        actual = actual.sort_values(by, kind="stable").reset_index(drop=True)
        expected = expected.sort_values(by, kind="stable").reset_index(drop=True)

    return actual, expected


def _column_stats(a: pd.Series, e: pd.Series, col: str) -> dict[str, Any]:
    if col == "geometry":
        import shapely

        av, ev = np.asarray(a, dtype=object), np.asarray(e, dtype=object)
        dist = shapely.hausdorff_distance(av, ev)
        same = shapely.equals_exact(av, ev, tolerance=0.0)
        return {
            "rows": len(e),
            "max_abs_diff": float(np.nanmax(dist)) if len(e) else 0.0,
            "mismatched": int((~same).sum()),
        }

    na = a.isna().to_numpy() | e.isna().to_numpy()
    both_na = a.isna().to_numpy() & e.isna().to_numpy()
    numeric = all(
        pd.api.types.is_numeric_dtype(s) or pd.api.types.is_bool_dtype(s)
        for s in (a, e)
    )
    if numeric:
        av = a.to_numpy(dtype=np.float64, na_value=np.nan)
        ev = e.to_numpy(dtype=np.float64, na_value=np.nan)
        diff = np.where(na, np.where(both_na, 0.0, np.inf), np.abs(av - ev))
        return {
            "rows": len(e),
            "max_abs_diff": float(diff.max()) if len(e) else 0.0,
            "mismatched": int((diff != 0).sum()),
        }

    differ = ~both_na & (na | (a.astype(str).to_numpy() != e.astype(str).to_numpy()))
    return {"rows": len(e), "max_abs_diff": None, "mismatched": int(differ.sum())}


def compare(
    actual: pd.DataFrame, expected: pd.DataFrame, case: Mapping[str, Any]
) -> dict[str, Any]:
    """Compare a Python layer with the R layer: D-13 verdict and per-column sizes."""
    out: dict[str, Any] = {"rows": len(expected)}
    try:
        conformance.assert_layer_equal(
            actual,
            expected,
            returns=case["returns"],
            key=case["key"],
            compare=case["compare"],
            order=case["order"],
            atol=case["atol"],
            rtol=case["rtol"],
        )
        out["status"] = "equal"
    except AssertionError as e:
        out["status"] = "differs"
        out["message"] = str(e).splitlines()[0][:500]

    shape_ok = set(actual.columns) == set(expected.columns) and len(actual) == len(
        expected
    )
    if shape_ok:
        a, e = _aligned(actual, expected, case)
        out["columns"] = {c: _column_stats(a[c], e[c], c) for c in e.columns}

    return out


def versions_python() -> dict[str, str]:
    """Return the Python-side library versions the evidence records."""
    import geopandas
    import shapely

    import hydroloom

    return {
        "python": platform.python_version(),
        "hydroloom": hydroloom.__version__,
        "pandas": pd.__version__,
        "numpy": np.__version__,
        "geopandas": geopandas.__version__,
        "shapely": shapely.__version__,
        "pyogrio": pyogrio.__version__,
        "geos": shapely.geos_version_string,
        "gdal": pyogrio.__gdal_version_string__,
    }


def _resolve_or_exit() -> scale_fixture.Fixture:
    try:
        return scale_fixture.resolve()
    except RuntimeError as e:
        print(e, file=sys.stderr)
        raise SystemExit(2) from None


def main() -> int:
    """Run the harness and write the evidence file; nonzero if any case differs."""
    import hydroloom

    fixture = _resolve_or_exit()
    manifest = conformance.load_manifest()
    cases, not_compared = plan_cases(manifest, list(hydroloom.__all__), fixture)

    commit = _git("rev-parse", "HEAD")
    dirty = bool(_git("status", "--porcelain", "--untracked-files=no"))

    with tempfile.TemporaryDirectory(prefix="hydroloom-scale-") as tmp:
        root = Path(tmp)
        fixtures = root / "fixtures"
        fixtures.mkdir()
        shutil.copyfile(fixture.path, fixtures / BASE)
        derived = sorted({f for c in cases for f in _reads(c)} - {BASE})
        plan = {
            "repo": str(scale_fixture.REPO),
            "dir": str(root),
            "base": BASE,
            "derived": derived,
            "cases": cases,
            "r_out": str(root / "r_layers.gpkg"),
            "r_meta": str(root / "r_meta.json"),
        }
        r_meta = run_r(plan, root / "plan.json")

        functions: dict[str, Any] = {}
        for case in cases:
            entry: dict[str, Any] = {}
            r_case = r_meta["cases"].get(case["id"], {})
            try:
                layer, py_time = run_python(case, fixtures)
                entry["wall_time_s"] = {"python": py_time}
            except Exception as e:
                layer = None
                entry["wall_time_s"] = {"python": None}
                entry["python_error"] = f"{type(e).__name__}: {e}"[:500]
            entry["wall_time_s"]["r"] = r_case.get("wall_time_s")
            if "error" in r_case:
                entry["r_error"] = r_case["error"][:500]

            if layer is None or "error" in r_case:
                entry["status"] = "error"
            else:
                expected = conformance.read_layer(
                    Path(plan["r_out"]), case["id"], geometry=case["geometry"]
                )
                entry.update(compare(layer, expected, case))
            fn = functions.setdefault(case["python"], {"cases": {}})
            fn["cases"][case["id"]] = entry

    for fn in functions.values():
        times = [c["wall_time_s"] for c in fn["cases"].values()]
        fn["wall_time_s"] = {
            lang: sum(t[lang] for t in times if t[lang] is not None)
            for lang in ("r", "python")
        }

    statuses = [c["status"] for f in functions.values() for c in f["cases"].values()]
    evidence = {
        "fixture": {
            "name": fixture.name,
            "file": fixture.path.name,
            "sha256": _sha256(fixture.path),
        },
        "commit": commit,
        "dirty": dirty,
        "date": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "platform": platform.platform(),
        "versions": {"python": versions_python(), "r": r_meta["versions"]},
        "summary": {
            "functions": len(functions),
            "cases": len(statuses),
            "equal": statuses.count("equal"),
            "differs": statuses.count("differs"),
            "error": statuses.count("error"),
        },
        "functions": functions,
        "not_compared": not_compared,
    }

    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    out = RESULTS_DIR / f"{fixture.name}_{commit[:7]}.json"
    out.write_text(json.dumps(evidence, indent=2) + "\n", encoding="utf-8")

    s = evidence["summary"]
    print(
        f"scale {fixture.name} at {commit[:7]}: {s['functions']} functions, "
        f"{s['cases']} cases, {s['equal']} equal, {s['differs']} differ, "
        f"{s['error']} error; evidence {out.relative_to(scale_fixture.REPO)}"
    )

    return 0 if s["equal"] == s["cases"] else 1


if __name__ == "__main__":
    sys.exit(main())
