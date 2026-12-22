"""Timing study: every public function, R and Python, on one network.

    HYDROLOOM_SCALE_FIXTURE=rock_river python benchmarks/rock_river/timing.py

Run through the ``scale`` pixi environment, which has R and Python together.
The network is the one ``HYDROLOOM_SCALE_FIXTURE`` selects (New Hope when
unset). The cases are the ones the scale harness runs (``benchmarks/scale.py``)
and ``extra_cases.json`` for the functions it does not. Each case's inputs are
read and prepared once; the call is then timed ``REPEATS`` times in R (in one
``Rscript`` child, ``benchmarks/scale.R``) and in Python, and Python makes one
more call under ``tracemalloc`` for peak memory. The first result of each
language is compared with the conformance comparison unless the case says the
two are not meant to be equal. One JSON record goes to ``results/``.
"""

from __future__ import annotations

import json
import platform
import shutil
import statistics
import sys
import tempfile
import time
import tracemalloc
import warnings
from collections.abc import Mapping
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))

import scale  # noqa: E402
import scale_fixture  # noqa: E402

conformance = scale.conformance

REPEATS = 5


def extra_cases(
    manifest: Mapping[str, Any], fixture: scale_fixture.Fixture
) -> list[dict[str, Any]]:
    """Return ``extra_cases.json`` as plan cases on ``fixture``."""
    out = []
    for case in json.loads((HERE / "extra_cases.json").read_text(encoding="utf-8")):
        spec = manifest["functions"][case["function"]]
        args = scale_fixture.remap_args(case.get("args"), fixture)
        if isinstance(args, str):
            raise RuntimeError(f"{case['id']}: {args}")
        out.append(
            {
                "id": case["id"],
                "function": case["function"],
                "python": conformance.python_name(case["function"]),
                "returns": spec["returns"],
                "key": spec.get("key"),
                "fixture": case.get("fixture"),
                "prepare": case.get("prepare"),
                "args": args,
                "python_args": case.get("python_args"),
                "columns": case.get("columns"),
                "geometry": case.get("geometry", False),
                "compare": case.get("compare", "exact"),
                "order": case.get("order", "exact"),
                "atol": case.get("atol"),
                "rtol": None,
                "not_compared": case.get("not_compared"),
            }
        )

    return out


def time_python(case: Mapping[str, Any], fixtures: Path) -> dict[str, Any]:
    """Time one case in Python; return the times, peak memory and first layer."""
    import hydroloom

    target = getattr(hydroloom, case["python"])
    given = case.get("python_args") or case["args"]
    args = {
        k: scale._read(fixtures, v) if isinstance(v, str) and v.endswith(".gpkg") else v
        for k, v in given.items()
    }
    positional = []
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        if case["fixture"]:
            network = scale._read(fixtures, case["fixture"])
            if case["prepare"]:
                prepare = case["prepare"]
                fn = getattr(hydroloom, conformance.python_name(prepare["function"]))
                network = fn(network, **(prepare.get("args") or {}))
            positional = [network]

        times = []
        result = None
        for i in range(REPEATS):
            start = time.perf_counter()
            out = target(*positional, **args)
            times.append(time.perf_counter() - start)
            if i == 0:
                result = out

        tracemalloc.start()
        target(*positional, **args)
        _, peak = tracemalloc.get_traced_memory()
        tracemalloc.stop()

    layer = None
    if not case.get("not_compared"):
        layer = conformance.result_to_layer(result, case, case["returns"])

    return {"times": times, "peak_bytes": peak, "layer": layer}


def main() -> int:
    """Run the study on the selected network and write its record."""
    import hydroloom

    fixture = scale._resolve_or_exit()
    manifest = conformance.load_manifest()
    cases, _ = scale.plan_cases(manifest, list(hydroloom.__all__), fixture)
    cases = cases + extra_cases(manifest, fixture)

    commit = scale._git("rev-parse", "HEAD")
    dirty = bool(scale._git("status", "--porcelain", "--untracked-files=no"))

    records: dict[str, Any] = {}
    with tempfile.TemporaryDirectory(prefix="hydroloom-timing-") as tmp:
        root = Path(tmp)
        fixtures = root / "fixtures"
        fixtures.mkdir()
        shutil.copyfile(fixture.path, fixtures / scale.BASE)
        # the step 3b inputs build_extras.R wrote for this network, beside
        # the fixtures scale.R derives
        extras = {
            f.name for f in (HERE / "data" / "extras" / fixture.name).glob("x_*.gpkg")
        }
        for name in extras:
            shutil.copyfile(
                HERE / "data" / "extras" / fixture.name / name, fixtures / name
            )
        derived = sorted(
            {f for c in cases if c["fixture"] for f in scale._reads(c)}
            - {scale.BASE}
            - extras
        )
        plan = {
            "repo": str(scale_fixture.REPO),
            "dir": str(root),
            "base": scale.BASE,
            "derived": derived,
            "cases": cases,
            "repeats": REPEATS,
            "r_out": str(root / "r_layers.gpkg"),
            "r_meta": str(root / "r_meta.json"),
        }
        r_meta = scale.run_r(plan, root / "plan.json")

        for case in cases:
            entry: dict[str, Any] = {"function": case["python"]}
            r_case = r_meta["cases"].get(case["id"], {})
            entry["r_s"] = r_case.get("wall_times_s")
            if "error" in r_case:
                entry["r_error"] = r_case["error"][:500]
            layer = None
            try:
                py = time_python(case, fixtures)
                entry["python_s"] = py["times"]
                entry["python_peak_bytes"] = py["peak_bytes"]
                layer = py["layer"]
            except Exception as e:
                entry["python_s"] = None
                entry["python_error"] = f"{type(e).__name__}: {e}"[:500]

            if case.get("not_compared"):
                entry["status"] = "not compared"
                entry["why"] = case["not_compared"]
            elif layer is None or "error" in r_case:
                entry["status"] = "error"
            else:
                expected = conformance.read_layer(
                    Path(plan["r_out"]), case["id"], geometry=case["geometry"]
                )
                verdict = scale.compare(layer, expected, case)
                entry["status"] = verdict["status"]
                entry["rows"] = verdict["rows"]
                if "message" in verdict:
                    entry["message"] = verdict["message"]
            for lang in ("r_s", "python_s"):
                if entry.get(lang):
                    entry[lang.replace("_s", "_median_s")] = statistics.median(
                        entry[lang]
                    )
            records[case["id"]] = entry

    out = HERE / "results" / f"timing_{fixture.name}.json"
    out.parent.mkdir(exist_ok=True)
    record = {
        "fixture": {"name": fixture.name, "sha256": scale._sha256(fixture.path)},
        "commit": commit,
        "dirty": dirty,
        "date": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "platform": platform.platform(),
        "repeats": REPEATS,
        "versions": {"python": scale.versions_python(), "r": r_meta["versions"]},
        "cases": records,
    }
    out.write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")

    statuses = [c["status"] for c in records.values()]
    print(
        f"timing {fixture.name}: {len(records)} cases, "
        f"{len({c['function'] for c in records.values()})} functions; "
        + ", ".join(f"{statuses.count(s)} {s}" for s in sorted(set(statuses)))
        + f"; {out.relative_to(scale_fixture.REPO).as_posix()}"
    )

    return 0


if __name__ == "__main__":
    sys.exit(main())
