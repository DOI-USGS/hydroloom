"""Permutation invariance on the scale network (VERIFICATION §5, SPEC D-7).

``HYDROLOOM_SCALE_FIXTURE`` gates the same checks that
``test_permutation_invariance.py`` runs over the conformance fixtures, here as
plain assertions on the network ``benchmarks/scale_fixture.resolve()`` returns
(New Hope when the key is empty, so only a set switch reaches a basin-scale
network). Each manifest case that reads ``new_hope.gpkg`` and takes no second
table is run on that network: its input rows reversed and in two seeded
shuffles must give the same values as the network's own order. A case whose
``starts`` or ``outlet`` identifier has no entry in the fixture's ``ids`` map is
skipped, as the scale harness skips it.

Unset, the parametrization is empty and ``benchmarks/`` is not imported.
"""

from __future__ import annotations

import functools
import os
from typing import Any

import numpy as np
import pyogrio
import pytest

import test_permutation_invariance as perm

SEEDS = (0, 1)

BASE = "new_hope.gpkg"

IDS = (
    [
        c["id"]
        for c in perm.CASES
        if c["fixture"] == BASE
        and not any(
            isinstance(v, str) and v.endswith(".gpkg")
            for v in (c.get("args") or {}).values()
        )
    ]
    if os.environ.get("HYDROLOOM_SCALE_FIXTURE")
    else []
)


def _remap(case: dict[str, Any], ids: dict[str, str]) -> dict[str, Any] | None:
    """Return the case with ``starts`` and ``outlet`` mapped, or ``None``."""
    args = dict(case.get("args") or {})
    for name in ("starts", "outlet"):
        if name not in args:
            continue
        value = args[name]
        values = [value] if isinstance(value, str) else list(value)
        if any(v not in ids for v in values):
            return None
        mapped = [ids[v] for v in values]
        args[name] = mapped[0] if isinstance(value, str) else mapped

    return {**case, "args": args}


@pytest.fixture
def on_scale_network(scale_network: Any, monkeypatch: pytest.MonkeyPatch) -> Any:
    """Point ``test_permutation_invariance``'s readers at the scale network."""
    network = pyogrio.read_dataframe(scale_network.path)
    monkeypatch.setattr(perm, "_fixture", lambda case_id: network)
    for name in ("_network", "_base_layer"):
        wrapped = getattr(perm, name).__wrapped__
        monkeypatch.setattr(perm, name, functools.cache(wrapped))

    return scale_network


@pytest.mark.parametrize("case_id", IDS)
def test_permutation_invariance_on_scale_network(
    case_id, on_scale_network, monkeypatch
):
    """Reversed and seeded-shuffle input rows give the network's own values (D-7)."""
    case = perm.CASES_BY_ID[case_id]
    if on_scale_network.path.name != BASE:
        case = _remap(case, on_scale_network.ids)
    if case is None:
        pytest.skip(f"no {on_scale_network.name} flowline for the case's identifiers")
    monkeypatch.setitem(perm.CASES_BY_ID, case_id, case)

    n = perm._rows(case)
    perm._check(case, perm._reversed(n))
    for seed in SEEDS:
        perm._check(case, np.random.default_rng(seed).permutation(n).tolist())
