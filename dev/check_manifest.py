"""Validate the conformance manifest against manifest.schema.json (SPEC S-4).

``manifest.yaml`` holds ``suite_version`` and ``functions``; the cases live in
``manifest/<function>.yaml``. The schema describes the composed document, so
the cases are concatenated in ``functions`` order first, as ``read_manifest()``
in R and ``load_manifest()`` in ``tests/python/conformance.py`` do.

Run by the pre-commit hook of the same name: ``python dev/check_manifest.py``.
"""

import json
import sys
from pathlib import Path

import jsonschema
import yaml

ROOT = Path(__file__).resolve().parent.parent / "inst" / "extdata" / "conformance"


def main() -> int:
    """Compose the manifest, validate it, and print each schema error."""
    with (ROOT / "manifest.yaml").open(encoding="utf-8") as f:
        manifest = yaml.safe_load(f)
    cases = []
    for function in manifest["functions"]:
        path = ROOT / "manifest" / f"{function}.yaml"
        if path.exists():
            with path.open(encoding="utf-8") as f:
                cases.extend(yaml.safe_load(f)["cases"])
    manifest["cases"] = cases

    with (ROOT / "manifest.schema.json").open(encoding="utf-8") as f:
        schema = json.load(f)
    validator = jsonschema.Draft7Validator(schema)
    errors = sorted(validator.iter_errors(manifest), key=lambda e: list(e.path))
    for error in errors:
        location = "/".join(str(p) for p in error.path) or "$"
        print(f"manifest::{location}: {error.message}")

    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
