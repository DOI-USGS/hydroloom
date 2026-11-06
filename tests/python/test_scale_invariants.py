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

import os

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


@pytest.mark.parametrize("case_id", IDS)
def test_permutation_invariance_on_scale_network(case_id, scale_network):
    """Reversed and seeded-shuffle input rows give the network's own values (D-7)."""
    import scale_fixture  # on sys.path once the scale_network fixture has run

    base_case = perm.CASES_BY_ID[case_id]
    args = scale_fixture.remap_args(base_case.get("args"), scale_network)
    if isinstance(args, str):
        pytest.skip(args)
    fixture = pyogrio.read_dataframe(scale_network.path)
    inp = perm.CaseInput({**base_case, "args": args}, fixture)

    n = inp.rows
    perm.check_case(inp, list(range(n - 1, -1, -1)))
    for seed in SEEDS:
        perm.check_case(inp, np.random.default_rng(seed).permutation(n).tolist())
