"""WBD dissolve benchmark, Python side (VERIFICATION section 5).

Dissolves the HUC12 polygons of each region ``wbd_data.py`` caches to HUC8
and to HUC4, in EPSG:5070, with ``shapely.union_all``,
``shapely.coverage_union_all``, and ``GeoDataFrame.dissolve``, and counts, for
each result: wall time, results not valid, holes (interior rings) and holes
under 1 ha, and multipart results and their parts. The input of each group is
checked as a coverage first (``shapely.coverage_is_valid``): with gap width 0
for overlaps and edges that do not match, and with gap width 10 m for narrow
gaps as well.

Each union result is then taken through the steps R ``dissolve_polygons``
applies after its union (``dissolve_impl`` in ``R/dissolve_polygons.R``):
``check_valid``, the expand-contract buffer when ``gap_tolerance`` is above
zero, hole removal below ``max_hole_area``, and ``check_valid`` again. The
defaults (``gap_tolerance = 0``, ``max_hole_area = Inf``) and
``gap_tolerance = 1`` m are run, the 1 m buffer with shapely's 8 segments per
quarter circle and with the 30 ``sf::st_buffer`` uses; holes are counted after
the buffer and after the last step. Run from the repository root::

    pixi run python benchmarks/wbd/dissolve.py [region ...]

Tables are printed as markdown and written to ``dissolve_py.md`` in the cache.
"""

from __future__ import annotations

import sys
import time
from collections.abc import Callable
from pathlib import Path

import geopandas as gpd
import numpy as np
import pyogrio
import shapely

sys.path.insert(0, str(Path(__file__).resolve().parent))

import wbd_data

import hydroloom

SMALL_HOLE = 1e4  # square meters, 1 ha
LEVELS = ("huc8", "huc4")
# (gap_tolerance, quad_segs): R's defaults; 1 m with shapely's default
# segments per quarter circle (8) and with sf::st_buffer's (30).
FILLS = ((0.0, 8), (1.0, 8), (1.0, 30))


def table(rows: list[dict[str, object]]) -> str:
    """Return ``rows`` as a markdown table, keys of the first row as header."""
    keys = list(rows[0])
    lines = ["| " + " | ".join(keys) + " |", "|" + " --- |" * len(keys)]
    for row in rows:
        lines.append("| " + " | ".join(str(row[k]) for k in keys) + " |")

    return "\n".join(lines)


def hole_areas(geoms: np.ndarray) -> np.ndarray:
    """Return the area of every interior ring of every polygon in ``geoms``."""
    parts = shapely.get_parts(geoms)
    parts = parts[shapely.get_type_id(parts) == 3]
    n = shapely.get_num_interior_rings(parts)
    rings = [
        shapely.get_interior_ring(p, i)
        for p, k in zip(parts, n, strict=True)
        for i in range(k)
    ]
    if not rings:
        return np.zeros(0)

    return shapely.area(shapely.polygons(np.asarray(rings)))


def counts(geoms: np.ndarray) -> dict[str, object]:
    """Return validity, hole, and part counts of a result array."""
    holes = hole_areas(geoms)
    nparts = shapely.get_num_geometries(geoms)
    types = shapely.get_type_id(geoms)

    return {
        "invalid": int((~shapely.is_valid(geoms)).sum()),
        "empty": int(shapely.is_empty(geoms).sum()),
        "collections": int((types == 7).sum()),
        "holes": len(holes),
        "holes < 1 ha": int((holes < SMALL_HOLE).sum()),
        "multipart": int((nparts > 1).sum()),
        "parts": int(nparts.sum()),
    }


def remove_holes(geoms: np.ndarray) -> np.ndarray:
    """Return ``geoms`` with every hole removed (``max_hole_area = Inf``)."""
    parts, index = shapely.get_parts(geoms, return_index=True)
    shells = shapely.polygons(shapely.get_exterior_ring(parts))
    out = np.empty(len(geoms), dtype=object)
    for i in range(len(geoms)):
        mine = shells[index == i]
        out[i] = mine[0] if len(mine) == 1 else shapely.multipolygons(mine)

    return out


def fill(
    geoms: np.ndarray, gap_tolerance: float, quad_segs: int
) -> tuple[np.ndarray, int, float]:
    """Apply R ``dissolve_impl``'s steps with ``max_hole_area = Inf``.

    ``quad_segs`` is the buffer's segments per quarter circle. Returns the
    result, the hole count after the buffer step, and seconds.
    """
    t0 = time.perf_counter()
    gs = gpd.GeoSeries(geoms, crs=wbd_data.WORK_CRS)
    gs = hydroloom.check_valid(gs)
    if gap_tolerance > 0:
        gs = gs.buffer(gap_tolerance, quad_segs=quad_segs)
        gs = gs.buffer(-gap_tolerance, quad_segs=quad_segs)
        gs = hydroloom.check_valid(gs)
    holes_after_buffer = len(hole_areas(gs.values))
    gs = gpd.GeoSeries(remove_holes(gs.values), crs=wbd_data.WORK_CRS)
    gs = hydroloom.check_valid(gs)

    return gs.values, holes_after_buffer, time.perf_counter() - t0


def per_group(
    fn: Callable[[np.ndarray], shapely.Geometry], groups: list[np.ndarray]
) -> tuple[np.ndarray, int, float]:
    """Apply ``fn`` to each group; return results, failures, and seconds."""
    out = np.empty(len(groups), dtype=object)
    failed = 0
    t0 = time.perf_counter()
    for i, g in enumerate(groups):
        try:
            out[i] = fn(g)
        except shapely.errors.GEOSException:
            failed += 1
            out[i] = shapely.union_all(g)

    return out, failed, time.perf_counter() - t0


Rows = list[dict[str, object]]


def run(region: str) -> tuple[Rows, Rows, Rows]:
    """Benchmark one region; return the coverage, union, and fill rows."""
    gdf = pyogrio.read_dataframe(wbd_data.fetch(region), layer="hu12")
    union_rows: Rows = []
    coverage_rows: Rows = []
    fill_rows: Rows = []

    for level in LEVELS:
        codes = sorted(gdf[level].unique())
        index = {c: i for i, c in enumerate(codes)}
        which = gdf[level].map(index).to_numpy()
        geoms = gdf.geometry.values
        groups = [geoms[which == i] for i in range(len(codes))]

        t0 = time.perf_counter()
        bad0 = sum(not shapely.coverage_is_valid(g) for g in groups)
        bad10 = sum(not shapely.coverage_is_valid(g, gap_width=10) for g in groups)
        coverage_rows.append(
            {
                "region": region,
                "level": level,
                "groups": len(codes),
                "not a coverage, gap width 0": bad0,
                "not a coverage, gap width 10 m": bad10,
                "seconds": round(time.perf_counter() - t0, 2),
            }
        )

        results = {}
        results["union_all"], _, t_union = per_group(shapely.union_all, groups)
        results["coverage_union_all"], cov_failed, t_cov = per_group(
            shapely.coverage_union_all, groups
        )
        t0 = time.perf_counter()
        dissolved = gdf[[level, "geometry"]].dissolve(by=level)
        t_dissolve = time.perf_counter() - t0
        results["GeoDataFrame.dissolve"] = dissolved.geometry.values
        seconds = {
            "union_all": t_union,
            "coverage_union_all": t_cov,
            "GeoDataFrame.dissolve": t_dissolve,
        }

        sym = shapely.area(
            shapely.symmetric_difference(
                results["union_all"], results["coverage_union_all"]
            )
        )
        coverage_rows[-1]["coverage_union_all raised, union_all used"] = cov_failed
        coverage_rows[-1]["groups differing > 1 m2"] = int((sym > 1).sum())
        coverage_rows[-1]["largest difference m2"] = round(float(sym.max()), 1)

        for method, geom in results.items():
            row: dict[str, object] = {
                "region": region,
                "level": level,
                "method": method,
                "groups": len(codes),
                "seconds": round(seconds[method], 2),
            }
            row.update(counts(geom))
            union_rows.append(row)
            if method != "GeoDataFrame.dissolve":
                for gap, quad_segs in FILLS:
                    filled, holes_buffer, t_fill = fill(geom, gap, quad_segs)
                    after = counts(filled)
                    fill_row: dict[str, object] = {
                        "region": region,
                        "level": level,
                        "method": method,
                        "gap_tolerance m": f"{gap:g}",
                        "quad_segs": quad_segs if gap > 0 else "",
                        "seconds": round(t_fill, 2),
                        "holes after buffer": holes_buffer,
                    }
                    for key in ("invalid", "empty", "holes", "multipart", "parts"):
                        fill_row[key] = after[key]
                    fill_rows.append(fill_row)
            print(f"{region} {level} {method} done", file=sys.stderr)

    return coverage_rows, union_rows, fill_rows


def main() -> None:
    """Run every region given, or every region of ``wbd_data.REGIONS``."""
    regions = sys.argv[1:] or list(wbd_data.REGIONS)
    coverage_rows: Rows = []
    union_rows: Rows = []
    fill_rows: Rows = []
    for region in regions:
        c, u, f = run(region)
        coverage_rows += c
        union_rows += u
        fill_rows += f

    text = "\n\n".join(
        [
            f"shapely {shapely.__version__}, GEOS {shapely.geos_version_string}, "
            f"geopandas {gpd.__version__}",
            "Input groups as coverages",
            table(coverage_rows),
            "Union results",
            table(union_rows),
            "After the dissolve_polygons fill steps (max_hole_area = Inf)",
            table(fill_rows),
        ]
    )
    print(text)
    (wbd_data.cache_dir() / "dissolve_py.md").write_text(text + "\n")


if __name__ == "__main__":
    main()
