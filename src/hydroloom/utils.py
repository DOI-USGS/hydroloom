"""Table utilities that take any table with a geometry column."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

import geopandas as gpd  # type: ignore[import-untyped]
import pandas as pd  # type: ignore[import-untyped]
import shapely  # type: ignore[import-untyped]
from shapely.geometry import MultiLineString  # type: ignore[import-untyped]

from hydroloom._docstrings import doc
from hydroloom._hy import (
    Representation,
    _as_hy,
    _classify,
    _geometry_name,
    _route,
    requires,
)
from hydroloom.errors import CRSError, HydroloomError, RepresentationError, msg
from hydroloom.geometry import _LINES, _endpoints, _has_length_unit

__all__ = ["fix_flowdir", "get_node", "rename_geometry", "st_compatibalize"]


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
    # known factor to meters, is no CRS. The test of a length unit is the one
    # `_meters_per_unit` makes.
    return crs is not None and (crs.is_geographic or _has_length_unit(crs))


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


def _get_node_impl(lines: gpd.GeoDataFrame, *, position: str) -> gpd.GeoDataFrame:
    """Return the first or last point of each line (get_node.md steps 2 to 4).

    `get_node` has checked the geometry. The coordinates come from the
    endpoint read `make_attribute_topology` makes: the first point of the
    first part and the last point of the last part, x and y only.
    """
    start_x, start_y, end_x, end_y = _endpoints(lines.geometry)
    x, y = (start_x, start_y) if position == "start" else (end_x, end_y)
    points = gpd.GeoSeries(shapely.points(x, y), index=lines.index, crs=lines.crs)

    return gpd.GeoDataFrame(geometry=points)


@requires(columns=["geom"])
@doc("get_node", lines="x")
def get_node(lines: gpd.GeoDataFrame, *, position: str = "end") -> gpd.GeoDataFrame:
    """Get line node.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import get_node
    >>> lines = gpd.GeoDataFrame(
    ...     {"id": [1, 2]},
    ...     geometry=[
    ...         LineString([(0, 0), (0, 100)]),
    ...         LineString([(0, 100), (100, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> get_node(lines, position="start").geometry.to_wkt().tolist()
    ['POINT (0 0)', 'POINT (0 100)']
    """
    if isinstance(lines, gpd.GeoSeries):
        # A geometry list alone gives the same points (get_node.md Signature).
        lines = gpd.GeoDataFrame(geometry=lines)
    if _active_geometry_name(lines) is None:
        raise RepresentationError(msg("get_node_geometry_required"))
    if not isinstance(position, str) or position not in ("start", "end"):
        raise HydroloomError(msg("get_node_position_invalid"))

    geometry = lines.geometry

    # G-13, then G-10: a count of the empty, then each other type once.
    blank = (geometry.isna() | geometry.is_empty).to_numpy()
    if blank.any():
        raise HydroloomError(msg("get_node_geometry_empty", count=int(blank.sum())))
    wrong = ~geometry.geom_type.isin(_LINES).to_numpy()
    if wrong.any():
        types = pd.unique(geometry.geom_type[wrong].str.upper())
        raise HydroloomError(
            msg("get_node_geometry_type_invalid", types=", ".join(types))
        )

    native = {Representation.HY: _get_node_impl}
    out: gpd.GeoDataFrame = _route(lines, get_node, native, position=position)

    return out


def _reverse_line(geometry: Any) -> Any:
    # fix_flowdir.md step 4: shapely.reverse reverses the coordinates of each
    # part and keeps the parts in order, so a MULTILINESTRING also takes its
    # parts in reverse order.
    if geometry.geom_type == "MultiLineString":
        return MultiLineString([shapely.reverse(p) for p in reversed(geometry.geoms)])

    return shapely.reverse(geometry)


def _check_direction(
    flowline: gpd.GeoDataFrame, features: Any, end: str, label: Any
) -> gpd.GeoSeries:
    """Keep or reverse a flowline by its ``end`` against ``features`` (steps 2 to 5).

    ``flowline`` is one row. `get_node` makes the geometry checks of the
    flowline and reads the end (step 3); ``features`` is the GeoSeries of the
    features checked against.
    """
    point = get_node(flowline, position=end).geometry.iloc[0]

    # Step 2: empty and missing features are dropped; none left stops.
    features = features[~(features.isna() | features.is_empty)]
    if len(features) == 0:
        raise HydroloomError(msg("fix_flowdir_no_neighbor"))

    geometry = flowline.geometry.iloc[0]
    if not shapely.intersects(point, features.to_numpy()).any():
        geometry = _reverse_line(geometry)

    return gpd.GeoSeries(
        [geometry], index=[label], crs=flowline.crs, name=flowline.geometry.name
    )


def _fix_flowdir_impl(df: pd.DataFrame, *, id: Any, index: pd.Index) -> gpd.GeoSeries:
    """Check the flowline ``id`` of a topo or flownetwork frame (steps 1 to 5).

    `fix_flowdir` has checked the pattern. ``index`` is the index of the
    network as given, since `_as_hy` resets it (B-4).
    """
    if not isinstance(id, str):
        raise HydroloomError(msg("fix_flowdir_id_invalid"))
    match = (df["id"] == id).to_numpy()
    if not match.any():
        raise HydroloomError(msg("fix_flowdir_id_invalid"))
    if match.sum() > 1:
        raise RepresentationError(
            msg("needs_one_toid", function="fix_flowdir", rows=id)
        )

    position = int(match.argmax())
    flowline = df.iloc[[position]]
    if _active_geometry_name(df) is None:
        raise RepresentationError(msg("get_node_geometry_required"))

    # Step 1: the end against the flowline downstream; an outlet's (I-4) start
    # against every flowline upstream.
    downstream = (df["id"] == df["toid"].iloc[position]).to_numpy()
    if downstream.any():
        end, rows = "end", downstream
    else:
        end, rows = "start", (df["toid"] == id).to_numpy()

    return _check_direction(flowline, df.geometry[rows], end, index[position])


def _is_geometry_table(table: Any) -> bool:
    return isinstance(table, gpd.GeoDataFrame) and (
        _active_geometry_name(table) is not None
    )


def _fn_list_valid(fn_list: Any) -> bool:
    # fix_flowdir.md Preconditions: a mapping of one flowline, a network in its
    # CRS, and check_end.
    if not isinstance(fn_list, Mapping):
        return False
    flowline: Any = fn_list.get("flowline")
    network: Any = fn_list.get("network")
    end: Any = fn_list.get("check_end")

    return bool(
        _is_geometry_table(flowline)
        and len(flowline) == 1
        and _is_geometry_table(network)
        and flowline.crs == network.crs
        and isinstance(end, str)
        and end in ("start", "end")
    )


@requires(Representation.TOPO, columns=["geom"])
@doc("fix_flowdir")
def fix_flowdir(
    network: gpd.GeoDataFrame | None = None,
    id: str | None = None,
    *,
    fn_list: Mapping[str, Any] | None = None,
) -> gpd.GeoSeries:
    """Fix flowline direction.

    Examples
    --------
    >>> import geopandas as gpd
    >>> from shapely.geometry import LineString
    >>> from hydroloom import fix_flowdir
    >>> network = gpd.GeoDataFrame(
    ...     {"id": [1, 2], "toid": [2, 0]},
    ...     geometry=[
    ...         LineString([(0, 300), (0, 200)]),
    ...         LineString([(0, 100), (0, 200)]),
    ...     ],
    ...     crs=5070,
    ... )
    >>> fix_flowdir(network, "2").to_wkt().tolist()
    ['LINESTRING (0 200, 0 100)']
    """
    if fn_list is not None:
        if not _fn_list_valid(fn_list):
            raise HydroloomError(msg("fix_flowdir_fn_list_invalid"))
        flowline = fn_list["flowline"]

        return _check_direction(
            flowline,
            fn_list["network"].geometry,
            fn_list["check_end"],
            flowline.index[0],
        )
    if network is None:
        raise HydroloomError(msg("fix_flowdir_input_required"))

    df, _ = _as_hy(network)
    if _classify(df) is Representation.FLOWNETWORK:
        # One row per flowline is the flowline checked; its neighbors may have
        # a row per path, which the test reads as one feature each. `_route`
        # would stop on any repeated id, so the pattern check stops here.
        return _fix_flowdir_impl(df, id=id, index=network.index)

    native = {Representation.TOPO: _fix_flowdir_impl}
    out: gpd.GeoSeries = _route(df, fix_flowdir, native, id=id, index=network.index)

    return out
