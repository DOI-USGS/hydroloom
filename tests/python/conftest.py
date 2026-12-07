"""Shared pytest fixtures for tests/python."""

from __future__ import annotations

import os
import sys
from pathlib import Path
from typing import Any

import pytest
from hypothesis import settings

# `pixi run test-fn <function>` selects this with --hypothesis-profile=fn; the default
# profile (100 examples) stays for `pixi run test` and CI.
settings.register_profile("fn", max_examples=20)

SCALE_ENV = "HYDROLOOM_SCALE_FIXTURE"
BENCHMARKS = Path(__file__).resolve().parents[2] / "benchmarks"


@pytest.fixture(scope="session")
def scale_network() -> Any:
    """Return the network ``HYDROLOOM_SCALE_FIXTURE`` selects (VERIFICATION §5).

    Skips when the switch is unset, so the suite never imports ``benchmarks/``
    then. When set, returns ``benchmarks/scale_fixture.resolve()``'s fixture; a
    placeholder key or an unknown key raises there and fails the test.
    """
    if not os.environ.get(SCALE_ENV):
        pytest.skip(f"{SCALE_ENV} is unset")
    sys.path.insert(0, str(BENCHMARKS))
    import scale_fixture

    return scale_fixture.resolve()
