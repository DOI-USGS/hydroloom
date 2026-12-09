"""WBD HUC12 polygons for the dissolve benchmark (VERIFICATION section 5).

Fetches the USGS staged Watershed Boundary Dataset GeoPackage of each HU2
region in ``REGIONS`` from The National Map, caches the zip outside the
repository, and writes its HUC12 layer, transformed to EPSG:5070 (the
``dissolve_polygons`` work CRS, SPEC G-5) and given ``huc8`` and ``huc4``
columns, to ``hu12_<region>.gpkg`` in the same cache, with a
``hu12_<region>.json`` of where it came from. Every benchmark script reads
these files, so R and Python start from the same coordinates.

The cache is ``HYDROLOOM_WBD_CACHE`` when set, else the ``wbd`` folder of the
user cache pooch gives for hydroloom. Run from the repository root::

    pixi run python benchmarks/wbd/wbd_data.py

The last line printed is the cache directory, which ``dissolve.R`` reads.
"""

from __future__ import annotations

import json
import os
import sys
import urllib.request
import zipfile
from pathlib import Path

import pooch
import pyogrio
import shapely

BASE = "https://prd-tnm.s3.amazonaws.com/StagedProducts/Hydrography/WBD/HU2/GPKG"

# 01 New England: Atlantic coastline, islands, glacial lakes.
# 09 Souris-Red-Rainy: flat prairie with noncontributing areas, into Canada.
# 13 Rio Grande: arid, closed basins, the Mexico border.
# 18 California: Pacific coast and islands, desert closed basins.
REGIONS = ("01", "09", "13", "18")

WORK_CRS = 5070

COLUMNS = ["huc12", "name", "hutype", "areasqkm", "loaddate"]


def cache_dir() -> Path:
    """Return the benchmark cache directory, creating it."""
    env = os.environ.get("HYDROLOOM_WBD_CACHE", "")
    path = Path(env) if env else Path(pooch.os_cache("hydroloom")) / "wbd"
    path.mkdir(parents=True, exist_ok=True)

    return path


def hu12_path(region: str) -> Path:
    """Return the cached EPSG:5070 HUC12 GeoPackage of ``region``."""
    return cache_dir() / f"hu12_{region}.gpkg"


def fetch(region: str) -> Path:
    """Fetch and cache the HUC12 layer of one HU2 region; return its path."""
    out = hu12_path(region)
    meta_path = out.with_suffix(".json")
    if out.exists() and meta_path.exists():
        return out

    name = f"WBD_{region}_HU2_GPKG.zip"
    url = f"{BASE}/{name}"
    print(f"fetching {url}", file=sys.stderr)
    zip_path = pooch.retrieve(url, known_hash=None, fname=name, path=cache_dir())

    with urllib.request.urlopen(urllib.request.Request(url, method="HEAD")) as r:
        last_modified = r.headers.get("Last-Modified")

    with zipfile.ZipFile(zip_path) as z:
        members = z.namelist()
    gpkg = next(m for m in members if m.lower().endswith(".gpkg"))

    src = f"/vsizip/{zip_path}/{gpkg}"
    gdf = pyogrio.read_dataframe(src, layer="WBDHU12", columns=COLUMNS)
    native_crs = gdf.crs.to_string()
    native_invalid = int((~shapely.is_valid(gdf.geometry.values)).sum())
    types = gdf.geom_type.value_counts().to_dict()

    gdf = gdf.to_crs(WORK_CRS)
    gdf["huc8"] = gdf["huc12"].str.slice(0, 8)
    gdf["huc4"] = gdf["huc12"].str.slice(0, 4)
    gdf["loaddate"] = gdf["loaddate"].astype(str)
    gdf = gdf.sort_values("huc12").reset_index(drop=True)
    pyogrio.write_dataframe(gdf, out, layer="hu12")

    loaddate = gdf["loaddate"]
    meta = {
        "region": region,
        "url": url,
        "last_modified": last_modified,
        "sha256": pooch.file_hash(zip_path),
        "zip_members": members,
        "native_crs": native_crs,
        "native_types": types,
        "native_invalid": native_invalid,
        "rows": len(gdf),
        "huc8": int(gdf["huc8"].nunique()),
        "huc4": int(gdf["huc4"].nunique()),
        "vertices": int(shapely.get_num_coordinates(gdf.geometry.values).sum()),
        "loaddate_min": str(loaddate.min()),
        "loaddate_max": str(loaddate.max()),
    }
    meta_path.write_text(json.dumps(meta, indent=2))

    return out


def main() -> None:
    """Fetch every region in ``REGIONS``; print each summary and the cache."""
    for region in REGIONS:
        path = fetch(region)
        meta = json.loads(path.with_suffix(".json").read_text())
        print(
            f"{region}: {meta['rows']} HUC12, {meta['huc8']} HUC8, "
            f"{meta['huc4']} HUC4, {meta['vertices']} vertices, "
            f"{meta['native_invalid']} invalid in {meta['native_crs']}",
            file=sys.stderr,
        )
    print(cache_dir())


if __name__ == "__main__":
    main()
