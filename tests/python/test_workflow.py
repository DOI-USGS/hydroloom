"""The end-to-end test (VERIFICATION 5).

The chain of the article "From a file to a model-ready network"
(vignettes/articles/workflow.Rmd) on the New Hope NHDPlusV2 sample, read with
only the columns a raw network file has, and compared with the attributes
NHDPlusV2 publishes for the same flowlines. tests/testthat/test_workflow.R is
the same chain and the same comparisons.
"""

from __future__ import annotations

from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd

import hydroloom as hl

NEW_HOPE = Path(__file__).parents[2] / "inst" / "extdata" / "new_hope.gpkg"


def _available(network: pd.DataFrame) -> list[str]:
    cap = hl.capabilities(network)
    return cap.loc[cap["available"], "function"].tolist()


def test_raw_network_file_becomes_model_ready(tmp_path: Path) -> None:
    """Run the workflow chain on New Hope and compare with its NHDPlusV2 attributes."""
    src = gpd.read_file(NEW_HOPE)

    x = src[
        [
            "COMID",
            "GNIS_ID",
            "LENGTHKM",
            "AreaSqKM",
            "FromNode",
            "ToNode",
            "Divergence",
            "geometry",
        ]
    ]

    # the table stays in the file's names
    assert hl.representation(x) == "hy_node"
    assert "sort_network" not in _available(x)

    x = hl.add_toids(x)
    assert hl.representation(x) == "hy_topo"
    assert {"sort_network", "add_levelpaths", "add_pathlength"} <= set(_available(x))

    x = hl.sort_network(x).reset_index(drop=True)

    # every flowline comes before the flowline it flows to
    position = pd.Series(x.index, index=x["COMID"])
    has_downstream = x["toid"] != ""
    assert (
        position.loc[x.loc[has_downstream, "toid"]].to_numpy()
        > x.index[has_downstream].to_numpy()
    ).all()

    x["arbolate_sum"] = hl.accumulate_downstream(x, "LENGTHKM")

    x = hl.add_levelpaths(x, name_attribute="GNIS_ID", weight_attribute="arbolate_sum")
    assert hl.representation(x) == "hy_leveled"

    x = hl.add_streamorder(x)
    x = hl.add_pathlength(x)

    assert len(x) == len(src)

    nhdplus = (
        src.assign(COMID=src["COMID"].astype(str)).set_index("COMID").loc[x["COMID"]]
    )

    np.testing.assert_array_equal(
        x["stream_order"].to_numpy(), nhdplus["StreamOrde"].to_numpy()
    )

    # the same flowlines share a level path, under different identifiers
    pairs = pd.DataFrame(
        {
            "hydroloom": x["levelpath"].to_numpy(),
            "nhdplus": nhdplus["LevelPathI"].to_numpy(),
        }
    ).drop_duplicates()
    assert len(pairs) == x["levelpath"].nunique()
    assert len(pairs) == nhdplus["LevelPathI"].nunique()

    # NHDPlus measures to the coast, hydroloom to the outlet of this network
    outlet = nhdplus["Pathlength"].to_numpy()[(x["toid"] == "").to_numpy()]
    assert len(outlet) == 1
    np.testing.assert_allclose(
        x["pathlength_km"].to_numpy() + outlet[0],
        nhdplus["Pathlength"].to_numpy(),
        rtol=0,
        atol=1e-9,
    )

    # the file's columns keep their names and the added ones are beside them
    assert {
        "COMID",
        "LENGTHKM",
        "FromNode",
        "ToNode",
        "toid",
        "levelpath",
        "stream_order",
        "pathlength_km",
    } <= set(x.columns)

    path = tmp_path / "model_ready.gpkg"
    x.to_file(path)
    assert len(gpd.read_file(path)) == len(src)
