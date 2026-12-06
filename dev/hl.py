"""Mechanical steps of the hydroloom agent workflow, run as pixi tasks.

Each subcommand replaces an agent dispatch or a whole-file read:

- ``gate <function>``: the per-function readiness gate (ROADMAP §1) for the
  parts a script can check; the R conformance run stays with CI and
  ``pixi run validate``.
- ``merge <out> <findings>...``: merges reviewer findings files into the three
  bins and prints the VERDICT line (``.kiro/context/findings-format.md``).
- ``record ...``: writes one Log entry file and commits nothing
  (``.kiro/context/orchestrator.md``, Recording).
- ``spec <anchor>...``: prints the SPEC or RULES text of each anchor; ``spec rules``
  prints the heading and first paragraph of every RULES principle.
- ``remedy <key>...``: prints the ``remedies.json`` entry of each key.
- ``exemplar [kernel]``: prints the exemplar definitions named in
  ``.kiro/context/pattern-files.md`` from the current tree.

Run from the checkout root, for example ``pixi run gate add_pathlength``.
"""

from __future__ import annotations

import argparse
import ast
import datetime
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parent.parent
CONFORMANCE = ROOT / "inst" / "extdata" / "conformance"
MILESTONES = ROOT / "dev" / "milestones"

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

# The exemplar (pattern-files.md): file, then the top-level names to print.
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

SEVERITIES = ("blocker", "should", "verify")


# Reading -------------------------------------------------------------------


def _read_yaml(path: Path) -> dict:
    with path.open(encoding="utf-8") as f:
        return yaml.safe_load(f)


def _cells(line: str) -> list[str]:
    """Split one markdown table row on unescaped pipes."""
    inner = line.strip()
    if inner.startswith("|"):
        inner = inner[1:]
    if inner.endswith("|") and not inner.endswith("\\|"):
        inner = inner[:-1]
    return [c.strip() for c in re.split(r"(?<!\\)\|", inner)]


def _finding_rows(text: str) -> list[dict[str, str]]:
    """Every row of every findings table (header starting ``| id | severity``)."""
    rows: list[dict[str, str]] = []
    header: list[str] | None = None
    for line in text.splitlines():
        if not line.lstrip().startswith("|"):
            header = None
            continue
        cells = _cells(line)
        if header is None:
            if len(cells) >= 2 and cells[0] == "id" and cells[1] == "severity":
                header = cells
            continue
        if set("".join(cells)) <= set("-: "):
            continue
        if len(cells) > len(header):
            # A stray pipe in the claim: keep the last columns, join the rest.
            extra = len(cells) - len(header)
            at = header.index("claim") if "claim" in header else len(header) - 2
            cells = (
                cells[:at]
                + [" | ".join(cells[at : at + extra + 1])]
                + cells[at + extra + 1 :]
            )
        padded = cells + [""] * (len(header) - len(cells))
        rows.append(dict(zip(header, padded, strict=True)))
    return rows


def _silent(text: str) -> list[str]:
    """Return the bullets under ``## Description silent on`` (or merged bin 2)."""
    out: list[str] = []
    inside = False
    for line in text.splitlines():
        if line.startswith("## "):
            heading = line.strip().lower()
            inside = heading.startswith(
                ("## description silent on", "## 2. description")
            )
            continue
        if not inside or line.startswith("VERDICT"):
            continue
        if line.startswith("- "):
            out.append(line[2:].strip())
        elif line.startswith("  ") and out:
            out[-1] += " " + line.strip()
    return [s for s in out if s.lower() not in ("none", "none.")]


def _git(*args: str) -> str:
    result = subprocess.run(
        ["git", *args], cwd=ROOT, capture_output=True, text=True, check=True
    )
    return result.stdout.strip()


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


# merge ---------------------------------------------------------------------

MERGED_COLUMNS = ["id", "severity", "anchor", "location", "claim", "fix", "response"]


def _table(rows: list[dict[str, str]], columns: list[str]) -> list[str]:
    out = [
        "| " + " | ".join(columns) + " |",
        "|" + "|".join("----" for _ in columns) + "|",
    ]
    for r in rows:
        out.append("| " + " | ".join(r.get(c, "") or "" for c in columns) + " |")
    return out


def merge(out: str, files: list[str], subject: str) -> int:
    """Merge findings files into three bins; print the VERDICT line."""
    rows: list[dict[str, str]] = []
    silent: list[str] = []
    for f in files:
        text = Path(f).read_text(encoding="utf-8")
        stem = Path(f).stem
        earlier = {i.strip() for x in rows for i in x["id"].split(",")}
        for r in _finding_rows(text):
            same = next(
                (
                    x
                    for x in rows
                    if x.get("location") == r.get("location")
                    and x.get("claim") == r.get("claim")
                ),
                None,
            )
            if same:
                same["anchor"] = f"{same.get('anchor', '')}; {r.get('anchor', '')}"
                same["id"] = f"{same['id']}, {r['id']}"
            else:
                if r["id"] in earlier:
                    # Two reviewers numbered alike: S-01 in spec.md becomes SP-01.
                    number = r["id"].rsplit("-", 1)[-1]
                    used = earlier | {x["id"] for x in rows}
                    r["id"] = f"{stem[:2].upper()}-{number}"
                    if r["id"] in used:
                        r["id"] = f"{stem.upper()}-{number}"
                rows.append(r)
        silent += _silent(text)

    bin1 = [r for r in rows if r.get("severity") in ("blocker", "should")]
    bin3 = [r for r in rows if r.get("severity") not in ("blocker", "should")]
    verdict = (
        "REVISE" if any(r.get("severity") == "blocker" for r in bin1) else "APPROVED"
    )
    today = datetime.date.today().isoformat()

    lines = [
        f"# Findings — {subject} — merged — {today}",
        "",
        "## 1. Implementation",
        "",
    ]
    lines += _table(bin1, MERGED_COLUMNS) if bin1 else ["none"]
    lines += ["", "## 2. Description", ""]
    lines += [f"- {s}" for s in silent] or ["none"]
    lines += ["", "## 3. Idiom without anchor", ""]
    lines += _table(bin3, MERGED_COLUMNS[:6]) if bin3 else ["none"]
    lines += ["", f"VERDICT: {verdict}", ""]
    Path(out).parent.mkdir(parents=True, exist_ok=True)
    Path(out).write_text("\n".join(lines), encoding="utf-8")

    counts = {s: sum(r.get("severity") == s for r in rows) for s in SEVERITIES}
    print(
        f"{out}: {counts['blocker']} blocker, {counts['should']} should, "
        f"{counts['verify']} verify, {len(silent)} silent"
    )
    print(f"VERDICT: {verdict}")

    return 0


# record --------------------------------------------------------------------


def _disposition(row: dict[str, str], ties: dict[str, str], approved: bool) -> str:
    """Fill one disposition cell by mapping (RULES P-2); never a decision."""
    for rid in (i.strip() for i in row["id"].split(",")):
        if rid in ties:
            return ties[rid]
    response = row.get("response", "").lower()
    if response.startswith(("applied", "reported")):
        return "accept"
    if row.get("severity") == "verify":
        return "record"
    if row.get("severity") == "should" and approved and not response:
        return "record"
    return "—"


def record(args: argparse.Namespace) -> int:
    """Write one Log entry file and a committed copy of its findings."""
    head = _git("rev-parse", "--short", args.head or "HEAD")
    base = _git("rev-parse", "--short", args.base)
    log = _git(
        "log",
        f"{base}..{head}",
        "--format=%h%x09%(trailers:key=Assisted-by,valueonly,separator=;)",
    )
    commits = [line.split("\t") for line in log.splitlines() if line]
    shas = " ".join(f"`{c[0]}`" for c in reversed(commits))
    trailers = sorted({c[1].strip() for c in commits if len(c) > 1 and c[1].strip()})
    suite = _read_yaml(CONFORMANCE / "manifest.yaml")["suite_version"]

    rows: list[dict[str, str]] = []
    silent: list[str] = []
    verdict = "APPROVED"
    if args.findings:
        text = Path(args.findings).read_text(encoding="utf-8")
        rows = _finding_rows(text)
        silent = _silent(text)
        if "VERDICT: REVISE" in text:
            verdict = "REVISE"
    ties = dict(t.split("=", 1) for t in args.tie)
    responses: dict[str, str] = {}
    if args.responses:
        ids = {i.strip() for r in rows for i in r["id"].split(",")}
        header: list[str] | None = None
        for line in Path(args.responses).read_text(encoding="utf-8-sig").splitlines():
            if not line.lstrip().startswith("|"):
                continue
            cells = _cells(line)
            if header is None:
                header = cells
                continue
            if set("".join(cells)) <= set("-: "):
                continue
            row = dict(zip(header, cells + [""] * len(header), strict=False))
            if row["id"] not in ids:
                print(f"{args.responses}: id {row['id']} is not in the findings")
                return 1
            if row.get("response"):
                responses[row["id"]] = row["response"]
            if row.get("disposition"):
                ties[row["id"]] = row["disposition"]
    ties = {k: "—" if v.strip() == "open" else v for k, v in ties.items()}

    folder = MILESTONES / args.milestone / "log"
    folder.mkdir(parents=True, exist_ok=True)
    stem = f"run{args.run}-unit{args.unit}"
    findings_copy = folder / f"{stem}.findings.md"
    if args.findings:
        shutil.copyfile(args.findings, findings_copy)

    counts = {s: sum(r.get("severity") == s for r in rows) for s in SEVERITIES}
    table = [r for r in rows if r.get("severity") in ("blocker", "should")]
    for r in table:
        for rid in (i.strip() for i in r["id"].split(",")):
            r["response"] = responses.get(rid, r.get("response", ""))
        r["disposition"] = _disposition(r, ties, verdict == "APPROVED")
        r["response"] = r.get("response") or "—"
    open_cells = [r["id"] for r in table if r["disposition"] == "—"]

    read = f" · read `{args.read}`" if args.read else ""
    today = datetime.date.today().isoformat()
    lines = [
        f"### {args.title} — {today} — suite-v{suite}",
        "",
        f"Diff `{base}`..`{head}` · commits {shas or 'none'} · Assisted-by "
        f"`{'; '.join(trailers) or 'none'}` · effort {args.effort}{read}",
        f"Rounds {args.rounds} · verdict {verdict} · reviewers "
        f"{', '.join(f'`{r}`' for r in args.reviewer) or 'none'}",
    ]
    if args.findings:
        lines.append(
            f"Findings `{findings_copy.relative_to(ROOT).as_posix()}`: "
            f"{counts['blocker']} blocker, {counts['should']} should, "
            f"{counts['verify']} verify (`record`), {len(silent)} description-silent notes"
        )
    if args.summary_file:
        summary = Path(args.summary_file).read_text(encoding="utf-8-sig").strip()
        lines += ["", " ".join(summary.split())]
    if table:
        lines += [""] + _table(
            table, ["id", "severity", "anchor", "response", "disposition"]
        )
    lines += ["", f"Second review: {args.second}", ""]

    entry = folder / f"{stem}.md"
    entry.write_text("\n".join(lines), encoding="utf-8")
    print(f"wrote {entry.relative_to(ROOT).as_posix()}")
    if open_cells:
        print("open cells (review file): " + ", ".join(open_cells))

    return 0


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

    p = sub.add_parser("merge")
    p.add_argument("out")
    p.add_argument("files", nargs="+")
    p.add_argument("--subject", default="")

    p = sub.add_parser("record")
    p.add_argument("--milestone", required=True)
    p.add_argument("--run", required=True)
    p.add_argument("--unit", required=True)
    p.add_argument("--title", required=True)
    p.add_argument("--base", required=True)
    p.add_argument("--head")
    p.add_argument("--effort", required=True)
    p.add_argument("--findings")
    p.add_argument("--reviewer", action="append", default=[])
    p.add_argument("--rounds", default="1 review")
    p.add_argument("--read")
    p.add_argument("--summary-file", help="file holding the one-paragraph summary")
    p.add_argument(
        "--responses",
        help="file holding a table | id | response | disposition |; "
        "a disposition is a tie, `open` writes —",
    )
    p.add_argument("--tie", action="append", default=[], help="ID=disposition")
    p.add_argument("--second", default="not required")

    p = sub.add_parser("spec")
    p.add_argument("anchors", nargs="+")

    p = sub.add_parser("remedy")
    p.add_argument("keys", nargs="+")

    p = sub.add_parser("exemplar")
    p.add_argument("which", nargs="?", default="public", choices=["public", "kernel"])

    a = parser.parse_args(argv)
    if a.command == "gate":
        return gate(a.function)
    if a.command == "merge":
        return merge(a.out, a.files, a.subject)
    if a.command == "record":
        return record(a)
    if a.command == "spec":
        return spec(a.anchors)
    if a.command == "remedy":
        return remedy(a.keys)

    return exemplar(a.which)


if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8")  # type: ignore[attr-defined]
    sys.exit(main())
