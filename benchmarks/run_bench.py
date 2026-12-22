"""Run the asv benchmarks against the current commit: ``pixi run bench``.

asv runs with ``--python=same``: the benchmarks import hydroloom from the
interpreter running this script, the pixi environment with the editable
install, and asv builds no environment of its own. asv's own builds (virtualenv
or conda, one per commit) would install from a git checkout outside pixi's
lockfile, and its conda backend needs a conda executable pixi does not provide.
With ``--python=same`` asv saves results only under a commit hash given with
``--set-commit-hash``, so this script passes ``HEAD``; run it on a clean tree so
the hash names the code measured. ``--quick`` is not used, since asv does not
save a quick run's results. ``asv machine --yes`` records this machine's
description on first use, without prompting.
"""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path

CONFIG = Path(__file__).resolve().parent / "asv.conf.json"


def main() -> int:
    """Run asv on HEAD; return its exit status."""
    repo = CONFIG.parents[1]
    sha = subprocess.run(
        ["git", "rev-parse", "HEAD"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()
    asv = [sys.executable, "-m", "asv"]
    subprocess.run([*asv, "machine", "--yes", "--config", str(CONFIG)], check=True)
    run = [
        *asv,
        "run",
        "--config",
        str(CONFIG),
        "--python=same",
        "--set-commit-hash",
        sha,
        "--show-stderr",
    ]

    return subprocess.run(run, cwd=CONFIG.parent).returncode


if __name__ == "__main__":
    sys.exit(main())
