"""Table utilities that take any table with a geometry column."""

from __future__ import annotations

from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import Representation, _geometry_name, _route, requires
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg
from hydroloom.geometry import _has_length_axes

__all__ = ["rename_geometry", "st_compatibalize"]


def _active_geometry_name(g: Any) -> Any:
    # The name of the active geometry column, or None for anything that is not
    # a GeoDataFrame with one (rename_geometry.md Preconditions). A
    # GeoDataFrame with no active geometry raises AttributeError in `_hy`'s
    # helper.
    try:
        return _geometry_name(g)
    except AttributeError:
        return None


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


def _has_crs(crs: Any) -> bool:
    # st_compatibalize.md Definition, "no CRS", as G-4 reads it: None, or a CRS
    # that is not geographic and whose axes carry no unit of length with a
    # known factor to meters. The undefined Cartesian system a GeoPackage
    # written without a CRS reads back with has factor 0.
    if crs is None:
        return False
    if crs.is_geographic:
        return True
    if not crs.is_projected and not _has_length_axes(crs):
        return False
    axes = crs.axis_info

    return bool(axes) and float(axes[0].unit_conversion_factor) > 0


def _st_compatibalize_impl(sf1: gpd.GeoDataFrame, *, sf2: gpd.GeoDataFrame) -> Any:
    """Transform ``sf1`` to the CRS of ``sf2``, then rename (steps 2 to 4).

    ``st_compatibalize`` has checked both tables. Neither table with a CRS, or
    the same CRS on both, keeps the coordinates of ``sf1`` (G-12).
    """
    out = sf1
    if _has_crs(sf1.crs) and sf1.crs != sf2.crs:
        out = sf1.to_crs(sf2.crs)

    return rename_geometry(out, name=sf2.geometry.name)


@requires(columns=["geom"])
@doc("st_compatibalize")
def st_compatibalize(sf1: gpd.GeoDataFrame, sf2: gpd.GeoDataFrame) -> gpd.GeoDataFrame:
    """St compatibalize.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import Point
    >>> from hydroloom import st_compatibalize
    >>> sf1 = gpd.GeoDataFrame(
    ...     {"a": [1]}, geometry=[Point(-96, 23)], crs="EPSG:4326"
    ... ).rename_geometry("shape")
    >>> sf2 = gpd.GeoDataFrame({"b": [1]}, geometry=[Point(0, 0)], crs="EPSG:5070")
    >>> out = st_compatibalize(sf1, sf2)
    >>> out.geometry.name, out.crs.to_epsg()
    ('geometry', 5070)
    """
    for label, table in (("sf1", sf1), ("sf2", sf2)):
        if _active_geometry_name(table) is None:
            raise RepresentationError(
                msg("compatibalize_geometry_required", argument=label)
            )

    # One side with a CRS and the other without stops; neither passes (B-1).
    has1, has2 = _has_crs(sf1.crs), _has_crs(sf2.crs)
    if has1 != has2:
        argument, other = ("sf2", "sf1") if has1 else ("sf1", "sf2")
        raise CRSError(msg("compatibalize_crs_missing", argument=argument, other=other))

    # The check `rename_geometry` makes, with text that names sf1 and sf2.
    name = sf2.geometry.name
    if name != sf1.geometry.name and name in sf1.columns:
        raise HydroloomError(msg("compatibalize_geometry_name_taken", name=name))

    native = {Representation.HY: _st_compatibalize_impl}
    out: gpd.GeoDataFrame = _route(sf1, st_compatibalize, native, sf2=sf2)

    return out
