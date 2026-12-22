"""Targeted reads and the readiness gate, run as pixi tasks.

- ``gate <function>``: checks that a function's description, cases, fixtures and
  expectation layers are in place before its Python is written; the R
  conformance run stays with CI and ``pixi run validate``.
- ``spec <anchor>...``: prints the SPEC or RULES text of each anchor; ``spec rules``
  prints the heading and first paragraph of every RULES principle.
- ``remedy <key>...``: prints the ``remedies.json`` entry of each key.
- ``exemplar [kernel]``: prints the exemplar definitions listed in
  ``dev/plan/PATTERNS.md`` from the current tree.

Run from the checkout root, for example ``pixi run gate add_pathlength``.
"""

from __future__ import annotations

import argparse
import ast
import json
import re
import sys
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parent.parent
CONFORMANCE = ROOT / "inst" / "extdata" / "conformance"

# Every section of the algorithm description template (SPEC S-8); kept equal
# to `description_headings` in tests/testthat/helper-conformance.R.
HEADINGS = [
    "Signature",
    "Preconditions",
    "Definition",
    "Algorithm",
    "Postconditions",
    "Complexity",
    "Edge cases",
    "Remedies",
    "References",
    "Worked example",
]

# The exemplar (dev/plan/PATTERNS.md): file, then the top-level names to print.
EXEMPLAR = {
    "src/hydroloom/_hy.py": ["_Requirement", "requires", "_route"],
    "src/hydroloom/index_ids.py": ["IndexIds", "_from_edges"],
    "src/hydroloom/network.py": [
        "_make_index_ids_impl",
        "make_index_ids",
        "_put_column",
        "_add_pathlength_impl",
        "add_pathlength",
    ],
}
EXEMPLAR_KERNEL = {
    "src/hydroloom/_kernels/csr.py": ["from_edges"],
    "src/hydroloom/_kernels/accumulate.py": ["downstream_sum"],
}

# Reading -------------------------------------------------------------------


def _read_yaml(path: Path) -> dict:
    with path.open(encoding="utf-8") as f:
        return yaml.safe_load(f)


# gate ----------------------------------------------------------------------


def gate(function: str) -> int:
    """Check the per-function readiness gate; print each problem."""
    problems: list[str] = []

    description = CONFORMANCE / "algorithms" / f"{function}.md"
    if not description.exists():
        problems.append(f"no description {description.relative_to(ROOT)}")
    else:
        text = description.read_text(encoding="utf-8")
        parts = text.split("---\n", 2)
        if not text.startswith("---") or len(parts) < 3:
            problems.append("description has no YAML front matter")
        elif "requires" not in (yaml.safe_load(parts[1]) or {}):
            problems.append("description front matter lacks `requires`")
        found = {m.strip() for m in re.findall(r"(?m)^## (.+)$", text)}
        problems += [
            f"description missing heading: ## {h}" for h in HEADINGS if h not in found
        ]

    manifest = _read_yaml(CONFORMANCE / "manifest.yaml")
    if function not in manifest["functions"]:
        problems.append(f"{function} is not in manifest.yaml `functions`")
    cases_path = CONFORMANCE / "manifest" / f"{function}.yaml"
    cases = _read_yaml(cases_path)["cases"] if cases_path.exists() else []
    if not cases:
        problems.append(f"no cases in {cases_path.relative_to(ROOT)}")

    layers: dict[Path, set[str]] = {}
    for case in cases:
        need = ["id", "function", "compare", "order", "supported_by", "generator"]
        problems += [f"{case.get('id')}: no `{k}`" for k in need if k not in case]
        fixture = case.get("fixture")
        if fixture and not (CONFORMANCE / "fixtures" / fixture).exists():
            problems.append(f"{case['id']}: fixture {fixture} not found")
        if "raises" in case:
            continue
        gpkg = (
            CONFORMANCE / "expected" / case.get("expected", f"{case['function']}.gpkg")
        )
        if gpkg not in layers:
            if gpkg.exists():
                import pyogrio

                layers[gpkg] = {name for name, _ in pyogrio.list_layers(gpkg)}
            else:
                layers[gpkg] = set()
        if case["id"] not in layers[gpkg]:
            problems.append(f"{case['id']}: no layer in expected/{gpkg.name}")

    for p in problems:
        print(f"FAIL {p}")
    print(
        f"gate {function}: {'FAIL' if problems else 'pass'} "
        f"({len(cases)} cases; R conformance is checked by `pixi run validate` and CI)"
    )

    return 1 if problems else 0


# spec, remedy, exemplar -------------------------------------------------------


def spec(anchors: list[str]) -> int:
    """Print the SPEC paragraph or table row, or the RULES section, of each anchor."""
    spec_lines = (
        (ROOT / "dev" / "plan" / "SPEC.md").read_text(encoding="utf-8").splitlines()
    )
    rules_lines = (
        (ROOT / "dev" / "plan" / "RULES.md").read_text(encoding="utf-8").splitlines()
    )
    status = 0
    for anchor in anchors:
        if anchor == "rules":
            for i, line in enumerate(rules_lines):
                if line.startswith("### "):
                    spirit = next(text for text in rules_lines[i + 1 :] if text.strip())
                    print(f"{line}\n\n{spirit}\n")
            continue
        hit = [
            line
            for line in spec_lines
            if line.startswith(f"**{anchor} ") or line.startswith(f"| {anchor} |")
        ]
        if not hit:
            starts = [
                i
                for i, line in enumerate(rules_lines)
                if line.startswith(f"### {anchor}.")
            ]
            for i in starts:
                j = i + 1
                while j < len(rules_lines) and not rules_lines[j].startswith("#"):
                    j += 1
                hit = rules_lines[i:j]
        if hit:
            print("\n".join(hit).strip() + "\n")
        else:
            print(f"{anchor}: not found in SPEC.md or RULES.md\n")
            status = 1

    return status


def remedy(keys: list[str]) -> int:
    """Print the remedies.json entry of each key."""
    catalog = json.loads(
        (ROOT / "inst" / "extdata" / "remedies.json").read_text("utf-8")
    )
    status = 0
    for key in keys:
        entry = catalog["remedies"].get(key)
        if entry is None:
            print(f"{key}: not in remedies.json")
            status = 1
        else:
            print(json.dumps({key: entry}, indent=2, ensure_ascii=False))

    return status


def exemplar(which: str) -> int:
    """Print the exemplar definitions from the current tree."""
    table = EXEMPLAR_KERNEL if which == "kernel" else EXEMPLAR
    for rel, names in table.items():
        source = (ROOT / rel).read_text(encoding="utf-8")
        lines = source.splitlines()
        tree = ast.parse(source)
        for node in tree.body:
            if getattr(node, "name", None) in names:
                start = min(
                    [node.lineno]
                    + [d.lineno for d in getattr(node, "decorator_list", [])]
                )
                print(f"# {rel}:{start}")
                print("\n".join(lines[start - 1 : node.end_lineno]) + "\n")

    return 0


# entry ---------------------------------------------------------------------


def main(argv: list[str] | None = None) -> int:
    """Dispatch a subcommand."""
    parser = argparse.ArgumentParser(prog="dev/hl.py")
    sub = parser.add_subparsers(dest="command", required=True)

    p = sub.add_parser("gate")
    p.add_argument("function")

    p = sub.add_parser("spec")
    p.add_argument("anchors", nargs="+")

    p = sub.add_parser("remedy")
    p.add_argument("keys", nargs="+")

    p = sub.add_parser("exemplar")
    p.add_argument("which", nargs="?", default="public", choices=["public", "kernel"])

    a = parser.parse_args(argv)
    if a.command == "gate":
        return gate(a.function)
    if a.command == "spec":
        return spec(a.anchors)
    if a.command == "remedy":
        return remedy(a.keys)

    return exemplar(a.which)


if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8")  # type: ignore[attr-defined]
    sys.exit(main())
