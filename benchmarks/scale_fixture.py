"""The network the scale harness and the benchmarks run on (VERIFICATION §5).

One switch, ``HYDROLOOM_SCALE_FIXTURE``. Unset, the network is New Hope, the
conformance fixture ``new_hope.gpkg``. Set to a key of ``LOCAL``, it is a network built on
this machine. Set to a key of ``REGISTRY``, it is that
basin-scale fixture, fetched by pooch from the ``fixtures-v1`` release asset on
the GitHub mirror and checked against the hash pinned here; the file is never
in the repository.
"""

from __future__ import annotations

import os
from collections.abc import Mapping
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

ENV = "HYDROLOOM_SCALE_FIXTURE"

REPO = Path(__file__).resolve().parents[1]
FIXTURES_DIR = REPO / "inst" / "extdata" / "conformance" / "fixtures"

# The value a registry entry holds until the release asset is uploaded. The
# asset URL will be under
# https://github.com/DOI-USGS/hydroloom/releases/download/fixtures-v1/
PLACEHOLDER = "PLACEHOLDER: fill when the fixtures-v1 release asset is uploaded"


@dataclass(frozen=True)
class Fixture:
    """A network the harness runs on.

    ``ids`` maps each New Hope identifier a manifest case passes in one of
    ``ID_ARGS`` to the flowline of this network that plays its part; a case
    whose identifier has no entry is skipped on this network.
    """

    name: str
    path: Path
    ids: dict[str, str] = field(default_factory=dict)


@dataclass(frozen=True)
class Entry:
    """A pooch registry entry: the release asset and its pinned hash."""

    file: str
    url: str
    sha256: str
    ids: dict[str, str] = field(default_factory=dict)


# HU04 0204, the Delaware (VERIFICATION §5, ROADMAP §3). The URL, the hash, and
# the identifier map are filled when the fixtures-v1 asset is uploaded (BACKLOG
# M6, Owner David).
REGISTRY = {
    "hu04_0204": Entry(
        file="hu04_0204.gpkg",
        url=PLACEHOLDER,
        sha256=PLACEHOLDER,
        ids={},
    ),
}

NEW_HOPE = Fixture("new_hope", FIXTURES_DIR / "new_hope.gpkg")

# Networks built on this machine and not downloaded. The Rock River is the
# 11,012 NHDPlusV2 flowlines above COMID 10609468, written with New Hope's
# columns and projection by benchmarks/rock_river/build_dataset.R. Each New
# Hope identifier maps to the Rock River flowline that plays its part.
LOCAL = {
    "rock_river": Fixture(
        "rock_river",
        REPO / "benchmarks" / "rock_river" / "data" / "rock_river.gpkg",
        {
            # the outlet
            "8897784": "10609468",
            # the headwater of the outlet's level path
            "8891152": "13290282",
            # the headwater farthest from the outlet
            "8893402": "13411504",
            # the headwater of a named tributary, the Pecatonica River
            "8891126": "13411570",
            # the mouth of a tributary, the Pecatonica River
            "8893420": "13414552",
            # a main-path flowline with a minor path leaving above it and
            # rejoining below
            "8894322": "10609484",
            # a flowline of the outlet's level path a short way above the outlet
            "8894356": "10609464",
            # a flowline part way up a tributary, the Sugar River
            "8893810": "13426353",
            # a headwater
            "8893296": "13411496",
        },
    ),
}

# Arguments that name flowlines of the network, remapped off New Hope.
ID_ARGS = (
    "starts",
    "start",
    "outlet",
    "outlets",
    "id",
    "coastal_outlet_ids",
    "inland_outlet_ids",
)


def resolve() -> Fixture:
    """Return the network ``HYDROLOOM_SCALE_FIXTURE`` selects.

    Raises
    ------
    RuntimeError
        The switch names no registry entry, or an entry whose URL or hash is
        still the placeholder.
    """
    key = os.environ.get(ENV, "")
    if not key:
        return NEW_HOPE

    if key in LOCAL:
        local = LOCAL[key]
        if not local.path.exists():
            raise RuntimeError(
                f"{ENV}={key!r}: {local.path.relative_to(REPO).as_posix()} is not "
                f"built. Run benchmarks/{key}/build_dataset.R, or unset {ENV} to "
                "run on New Hope."
            )
        return local
    if key not in REGISTRY:
        raise RuntimeError(
            f"{ENV}={key!r} names no scale fixture; the registry in "
            f"benchmarks/scale_fixture.py holds {sorted([*REGISTRY, *LOCAL])}. Unset {ENV} "
            "to run on New Hope."
        )
    entry = REGISTRY[key]
    if PLACEHOLDER in (entry.url, entry.sha256):
        raise RuntimeError(
            f"{ENV}={key!r}: the registry entry's URL and hash are placeholders "
            "until the fixtures-v1 release asset is uploaded to the GitHub mirror "
            "(VERIFICATION section 5; BACKLOG M6). Fill them in "
            f"benchmarks/scale_fixture.py, or unset {ENV} to run on New Hope."
        )

    import pooch

    path = pooch.retrieve(
        url=entry.url,
        known_hash=f"sha256:{entry.sha256}",
        fname=entry.file,
        path=pooch.os_cache("hydroloom"),
    )

    return Fixture(key, Path(path), dict(entry.ids))


def remap_args(
    args: Mapping[str, Any] | None, fixture: Fixture
) -> dict[str, Any] | str:
    """Return a New Hope case's arguments on ``fixture``, or why they cannot be.

    Each identifier in an ``ID_ARGS`` argument is mapped through ``fixture.ids``.
    On New Hope the arguments are returned unchanged. When an identifier has
    no entry, the return is a message naming it, and the case is skipped.
    """
    out = dict(args or {})
    if fixture is NEW_HOPE:
        return out

    for name in ID_ARGS:
        if name not in out:
            continue
        value = out[name]
        values = [value] if isinstance(value, str) else list(value)
        missing = [v for v in values if v not in fixture.ids]
        if missing:
            return f"no {fixture.name} flowline for New Hope {name} {missing}"
        mapped = [fixture.ids[v] for v in values]
        out[name] = mapped[0] if isinstance(value, str) else mapped

    return out
