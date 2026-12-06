"""Functions that read flowline geometry (SPEC G, phase 3).

The geometry is read here, above the kernel boundary; the arrays below it are
coordinates and dense positions (K-1).
"""

from __future__ import annotations

import math
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import numpy as np
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from numpy.typing import NDArray

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _join,
    _repeated_ids,
    _route,
    requires,
)
from hydroloom._kernels import match
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg
from hydroloom.index_ids import _byte_rank

__all__ = ["make_attribute_topology"]

# D-10: distances are compared after rounding to this many meters.
_TIE_TOL = 1.0

_LINES = ("LineString", "MultiLineString")


def _is_number(value: Any) -> bool:
    # An int or float, numpy's included; a bool is neither (B-2).
    if isinstance(value, bool | np.bool_):
        return False

    return isinstance(value, int | float | np.integer | np.floating)


def _has_length_axes(crs: Any) -> bool:
    # PROJJSON gives a metre axis as the string "metre" and any other unit as a
    # dict; an angle or scale unit is not a unit of length.
    cs = crs.to_json_dict().get("coordinate_system")
    if not cs:
        return False
    units = [axis["unit"] for axis in cs["axis"]]

    return all(
        u == "metre" or (isinstance(u, dict) and u.get("type") == "LinearUnit")
        for u in units
    )


def _meters_per_unit(crs: Any) -> float:
    """Return the meters in one axis unit of ``crs`` (G-4).

    A geographic CRS raises ``crs_geographic``; none, or one with no axis unit
    of length and a known factor, raises ``crs_missing``. A projected CRS, or
    an engineering CRS whose axes carry a unit of length, converts by the
    factor of that unit (G-2).
    """
    if crs is None:
        raise CRSError(msg("crs_missing"))
    if crs.is_geographic:
        raise CRSError(msg("crs_geographic", crs=crs.name))
    if not crs.is_projected and not _has_length_axes(crs):
        raise CRSError(msg("crs_missing"))

    factor = float(crs.axis_info[0].unit_conversion_factor)
    if not factor > 0:
        raise CRSError(msg("crs_missing"))

    return factor


def _endpoints(
    geometry: gpd.GeoSeries,
) -> tuple[
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.float64],
    NDArray[np.float64],
]:
    """Return the start and end coordinates of each line (G-10).

    The start is the first point of the first part and the end the last point
    of the last part; a Z or M value is not read.
    """
    n = len(geometry)
    coords, index = shapely.get_coordinates(geometry.array, return_index=True)
    positions = np.arange(n)
    first = np.searchsorted(index, positions, side="left")
    last = np.searchsorted(index, positions, side="right") - 1

    return (
        coords[first, 0],
        coords[first, 1],
        coords[last, 0],
        coords[last, 1],
    )


def _make_attribute_topology_impl(
    net: pd.DataFrame, *, min_distance: float
) -> pd.DataFrame:
    """Connect each flowline to the starts at its end (make_attribute_topology.md).

    Checks, then the endpoint match, then one row per connection or outlet.
    """
    if not isinstance(net, gpd.GeoDataFrame):
        raise RepresentationError(msg("geometry_required"))

    ids = net["id"]
    geometry = net.geometry

    # G-13, then G-10: the flowlines by id, in input row order.
    blank = (geometry.isna() | geometry.is_empty).to_numpy()
    if blank.any():
        raise HydroloomError(msg("geometry_empty", rows=_join(ids[blank].tolist())))
    wrong = ~geometry.geom_type.isin(_LINES).to_numpy()
    if wrong.any():
        raise HydroloomError(
            msg("geometry_type_invalid", rows=_join(ids[wrong].tolist()))
        )
    if not ids.is_unique:
        raise HydroloomError(msg("lines_id_repeated", rows=_join(_repeated_ids(net))))

    scale = _meters_per_unit(net.crs)

    # Step 3: zero rows give zero rows, typed as id (I-11).
    n = len(net)
    uniques = pd.Index(ids.to_numpy(dtype=object))
    if n == 0:
        empty = pd.Series([], dtype=object)

        return pd.DataFrame({"id": empty, "toid": empty.copy()})

    start_x, start_y, end_x, end_y = _endpoints(geometry)
    indptr, indices = match.match_endpoints(
        end_x,
        end_y,
        start_x,
        start_y,
        min_distance / scale,
        scale,
        _TIE_TOL,
        _byte_rank(uniques),
    )

    # One row per connection; a flowline with none has one row, the outlet (I-5).
    counts = np.diff(indptr)
    rows = np.maximum(counts, 1)
    owner = np.repeat(np.arange(n), rows)
    toid = np.full(len(owner), "", dtype=object)
    toid[counts[owner] > 0] = uniques.to_numpy(dtype=object)[indices]

    return pd.DataFrame(
        {
            "id": pd.Series(uniques.to_numpy(dtype=object)[owner], dtype=object),
            "toid": pd.Series(toid, dtype=object),
        }
    )


@requires(columns=["geom"])
@doc("make_attribute_topology", lines="x")
def make_attribute_topology(
    lines: gpd.GeoDataFrame, *, min_distance: float
) -> pd.DataFrame:
    """Make an attribute topology from line geometry.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import make_attribute_topology
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [1, 2, 3]},
    ...     geometry=[
    ...         LineString([(0, 0), (0, 100)]),
    ...         LineString([(0, 100), (100, 200)]),
    ...         LineString([(0, 100), (-100, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> make_attribute_topology(lines, min_distance=10).to_numpy().tolist()
    [['1', '2'], ['1', '3'], ['2', ''], ['3', '']]
    """
    if not _is_number(min_distance) or math.isnan(min_distance) or min_distance < 0:
        raise HydroloomError(msg("min_distance_invalid"))

    try:
        active = isinstance(lines, gpd.GeoDataFrame) and lines.geometry is not None
    except AttributeError:
        active = False
    if not active:
        raise RepresentationError(msg("geometry_required"))

    df, names = _as_hy(lines)
    native = {Representation.HY: _make_attribute_topology_impl}
    out: pd.DataFrame = _route(
        df, make_attribute_topology, native, min_distance=float(min_distance)
    )

    # The caller's name for id; toid keeps its hydroloom name (Signature).
    column = next((c for c, hy in names.items() if hy == "id"), "id")

    return out.rename(columns={"id": column})
