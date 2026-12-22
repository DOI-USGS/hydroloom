"""Timing and peak memory of each ported function on the scale network.

The network is the one ``HYDROLOOM_SCALE_FIXTURE`` selects (New Hope when
unset; ``benchmarks/scale_fixture.py``). Each function runs its first scale
case: the call ``benchmarks/scale.py`` compares with R, taken from the
manifest's New Hope cases. A case that reads a table derived from the network
gets it from the same recipe ``scale.R`` uses, computed here in Python.
"""

from __future__ import annotations

import sys
import warnings
from pathlib import Path
from typing import Any

import pandas as pd
import pyogrio

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import scale
import scale_fixture

import hydroloom

_FIXTURE = scale_fixture.resolve()
_CASES = scale.plan_cases(
    scale.conformance.load_manifest(), list(hydroloom.__all__), _FIXTURE
)[0]
# The first scale case of each function, in manifest order.
CASES = {c["python"]: c for c in reversed(_CASES)}
FUNCTIONS = sorted(CASES)


def _id_toid(x: pd.DataFrame) -> pd.DataFrame:
    return pd.DataFrame(x[["id", "toid"]]).reset_index(drop=True)


def derive(name: str, network: pd.DataFrame) -> pd.DataFrame:
    """Return the scale fixture ``name`` built from the base network."""
    if name == scale.BASE:
        return network
    if name == "new_hope_flownetwork.gpkg":
        out = hydroloom.to_flownetwork(network)
        return pd.DataFrame(out[["id", "toid", "upmain", "downmain"]])

    h = hydroloom.as_hy(network)
    if name == "new_hope_toids_not_dendritic.gpkg":
        return _id_toid(hydroloom.add_toids(h, return_dendritic=False))
    if name == "make_node_topology_new_hope.gpkg":
        return _id_toid(hydroloom.add_toids(h))
    if name == "make_node_topology_new_hope_add_div.gpkg":
        out = _id_toid(hydroloom.add_toids(h, return_dendritic=False))
        minor = h["id"][h["divergence"] == 2]
        return out[out["toid"].isin(minor)].reset_index(drop=True)
    if name == "subset_network_new_hope.gpkg":
        return pd.DataFrame(h[["id", "fromnode", "tonode", "divergence"]])

    raise KeyError(name)


def _inputs(function: str) -> tuple[Any, Any, dict[str, Any]]:
    case = CASES[function]
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        base = pyogrio.read_dataframe(_FIXTURE.path)
        network = derive(case["fixture"], base)
        args = {
            k: derive(v, base) if isinstance(v, str) and v.endswith(".gpkg") else v
            for k, v in case["args"].items()
        }
        if case["prepare"]:
            prepare = case["prepare"]
            fn = getattr(hydroloom, scale.conformance.python_name(prepare["function"]))
            network = fn(network, **(prepare.get("args") or {}))

    return getattr(hydroloom, function), network, args


class Network:
    """One benchmark per ported function, parameterized by its Python name."""

    params = FUNCTIONS
    param_names = ["function"]
    timeout = 600

    def setup(self, function: str) -> None:
        """Read the network and build the function's input."""
        self.call, self.network, self.args = _inputs(function)

    def _run(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            self.call(self.network, **self.args)

    def time_call(self, function: str) -> None:
        """Wall time of one call."""
        self._run()

    def peakmem_call(self, function: str) -> None:
        """Peak resident memory of the process across one call."""
        self._run()
