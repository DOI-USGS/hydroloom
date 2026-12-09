"""Table utilities that take any table with a geometry column."""

from __future__ import annotations

from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import Representation, _route, requires
from hydroloom.errors import HydroloomError, RepresentationError, msg

__all__ = ["rename_geometry"]


def _active_geometry_name(g: Any) -> str | None:
    # The name of the active geometry column, or None for anything that is not
    # a GeoDataFrame with one (rename_geometry.md Preconditions).
    if not isinstance(g, gpd.GeoDataFrame):
        return None
    try:
        name: str = g.geometry.name
    except AttributeError:
        return None

    return name


def _rename_geometry_impl(g: gpd.GeoDataFrame, *, name: Any) -> gpd.GeoDataFrame:
    """Rename the active geometry column (rename_geometry.md steps 2 and 3).

    `rename_geometry` has checked ``g`` and ``name``. GeoDataFrame's own
    rename stops where ``name`` is already a column, the geometry column
    included, so the same-name call returns a copy.
    """
    if name == g.geometry.name:
        return g.copy()

    out: gpd.GeoDataFrame = g.rename_geometry(name)

    return out


@requires(columns=["geom"])
@doc("rename_geometry")
def rename_geometry(g: gpd.GeoDataFrame, *, name: str) -> gpd.GeoDataFrame:
    """Rename geometry.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Point
    >>> from hydroloom import rename_geometry
    >>> g = gpd.GeoDataFrame({"a": [1, 2]}, geometry=[Point(0, 0), Point(1, 1)])
    >>> rename_geometry(g, name="shape").geometry.name
    'shape'
    """
    current = _active_geometry_name(g)
    if current is None:
        raise RepresentationError(msg("rename_geometry_required"))
    if not isinstance(name, str) or name == "":
        raise HydroloomError(msg("geometry_name_invalid"))
    # Names compare as text, case included (rename_geometry.md Definition).
    if name != current and name in g.columns:
        raise HydroloomError(msg("geometry_name_taken", name=name))

    native = {Representation.HY: _rename_geometry_impl}
    out: gpd.GeoDataFrame = _route(g, rename_geometry, native, name=name)

    return out
