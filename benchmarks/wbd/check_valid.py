"""WBD HUC12 polygons through ``check_valid`` (VERIFICATION section 5).

The EPSG:5070 HUC12 polygons of each region ``wbd_data.py`` caches go through
``hydroloom.check_valid`` as it stands. Counted: rows not valid, what their
repair (``make_valid``, structure method, collapsed parts kept) gives, rows
whose repair is a ``GEOMETRYCOLLECTION`` and what they come back as, and rows
that come back empty. Where ``dissolve.R`` has written R's result
(``check_valid_r_<region>.gpkg`` in the cache), the two are compared row by
row: same type and emptiness, coordinates equal exactly, and equal as point
sets. Run from the repository root, after ``dissolve.R``::

    pixi run python benchmarks/wbd/check_valid.py [region ...]

The table is printed as markdown and written to ``check_valid_py.md`` in the
cache.
"""

from __future__ import annotations

import sys
import time
from collections import Counter
from pathlib import Path

import numpy as np
import pyogrio
import shapely

sys.path.insert(0, str(Path(__file__).resolve().parent))

import wbd_data
from dissolve import table

import hydroloom


def tally(geoms: np.ndarray) -> str:
    """Return the geometry types of ``geoms`` and their counts."""
    found = Counter(shapely.get_type_id(geoms).tolist())
    names = {3: "POLYGON", 6: "MULTIPOLYGON", 7: "GEOMETRYCOLLECTION"}

    return ", ".join(f"{names.get(k, k)} {v}" for k, v in sorted(found.items()))


def run(region: str) -> dict[str, object]:
    """Run ``check_valid`` on one region and compare with R where R ran."""
    gdf = pyogrio.read_dataframe(wbd_data.fetch(region), layer="hu12")
    gdf = gdf[["huc12", "geometry"]]
    geoms = gdf.geometry.values

    invalid = ~shapely.is_valid(geoms)
    repair = shapely.make_valid(geoms[invalid], method="structure", keep_collapsed=True)
    from_collection = np.zeros(len(gdf), dtype=bool)
    from_collection[np.flatnonzero(invalid)] = shapely.get_type_id(repair) == 7

    t0 = time.perf_counter()
    out = hydroloom.check_valid(gdf)
    seconds = time.perf_counter() - t0
    got = out.geometry.values

    row: dict[str, object] = {
        "region": region,
        "rows": len(gdf),
        "seconds": round(seconds, 2),
        "invalid": int(invalid.sum()),
        "repair types": tally(repair),
        "from a collection": int(from_collection.sum()),
        "collection rows out": tally(got[from_collection]),
        "empty": int(shapely.is_empty(got).sum()),
        "invalid out": int((~shapely.is_valid(got)).sum()),
        "types out": tally(got),
    }

    r_path = wbd_data.cache_dir() / f"check_valid_r_{region}.gpkg"
    if r_path.exists():
        r = pyogrio.read_dataframe(r_path, layer="hu12").set_index("huc12")
        r_geoms = r.loc[out["huc12"]].geometry.values
        r_geoms = np.where(shapely.is_missing(r_geoms), shapely.Polygon(), r_geoms)
        same_type = shapely.get_type_id(got) == shapely.get_type_id(r_geoms)
        same_empty = shapely.is_empty(got) == shapely.is_empty(r_geoms)
        exact = shapely.equals_exact(got, r_geoms, tolerance=0)
        exact = exact | (shapely.is_empty(got) & shapely.is_empty(r_geoms))
        equal = exact | shapely.equals(got, r_geoms)
        row["R: same type"] = int((same_type & same_empty).sum())
        row["R: coordinates equal"] = int(exact.sum())
        row["R: equal as point sets"] = int(equal.sum())
    else:
        row["R: same type"] = "R not run"
        row["R: coordinates equal"] = "R not run"
        row["R: equal as point sets"] = "R not run"

    print(f"{region} check_valid done", file=sys.stderr)

    return row


def main() -> None:
    """Run every region given, or every region of ``wbd_data.REGIONS``."""
    regions = sys.argv[1:] or list(wbd_data.REGIONS)
    rows = [run(region) for region in regions]
    text = (
        f"hydroloom.check_valid, shapely {shapely.__version__}, "
        f"GEOS {shapely.geos_version_string}\n\n{table(rows)}"
    )
    print(text)
    (wbd_data.cache_dir() / "check_valid_py.md").write_text(text + "\n")


if __name__ == "__main__":
    main()
