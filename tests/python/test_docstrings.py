"""The A-13 docstring composer and its R-phrasing substitution table."""

from __future__ import annotations

import re

import pytest
from numpydoc.docscrape import get_doc_object
from numpydoc.validate import validate

import hydroloom
from hydroloom._docstrings import (
    SUBSTITUTIONS,
    doc,
    r_docs,
    substitute,
)

# Fires of each substitution pair over every field of every alias in
# docstrings.json, keyed by pattern. Regenerating docstrings.json can change
# these; the table and these counts are reviewed together (VERIFICATION 6).
EXPECTED_FIRES = {
    r"(?s)(?:\A|\n\n)In R,.*?(?=\n\n(?!- |\d+\. )|\Z)": 25,
    r" In R,[^\n]*?[.?!](?=\s|\Z)": 194,
    r"(?:\A|\n\n)For `\w+`: `[^\n]*?\.(?=\n\n|\Z)": 1,
    r"logical if TRUE": 43,
    r"logical if `TRUE`": 6,
    r"\Alogical\. ": 7,
    r"\Alogical ": 14,
    r"\Aboolean ": 23,
    r"\Acharacter or numeric ": 7,
    r"\Acharacter or factor vector, or NULL\. ": 3,
    r"\Acharacter or NULL\. ": 4,
    r"\Acharacter\. ": 4,
    r"\Acharacter ": 42,
    r"\Anumeric\. ": 17,
    r"\Anumeric ": 27,
    r"\Ainteger ": 9,
    r"\Acrs\. ": 3,
    r"\Adata\.frame or list\. ": 1,
    r"\Adata\.frame\. ": 148,
    r"\Avector ": 36,
    r"sf data\.frame, sfc( geometry)?, or NULL": 6,
    r", passed to `st_transform`(?=\.)": 3,
    r"sfc_POINT simple feature geometry list of length `nrow\(indexes\)`": 1,
    r"sf sf data\.frame": 1,
    r"\Asf data\.frame or sfc geometry\. ": 3,
    r"sf data\.frame or sfc": 3,
    r"sf data\.frame": 14,
    r"sf or sfc": 3,
    r"an sf point geometry column": 4,
    r"a sf object": 1,
    r"\bsf geometry": 3,
    r"When sfc is provided": 3,
    r"the return value is sfc": 3,
    r"\bsfc\b": 2,
    r"data,frame": 5,
    r"\bdataframe\b": 1,
    r"data\.frame": 132,
    r"an `hy` object": 7,
    r"`hy` object": 2,
    r"\bhy object": 12,
    r"an `hy`": 1,
    r"required attributes": 5,
    r"requires attributes": 1,
    r"\(character\)": 1,
    r"\(character:": 1,
    r"\(logical\)": 1,
    r"a logical flag": 5,
    r"a logical value": 1,
    r"logical columns": 1,
    r"`(\w+) = TRUE`": 7,
    r"`(\w+) = FALSE`": 5,
    r"`TRUE`": 11,
    r"`FALSE`": 34,
    r"(?<!= )\bTRUE\b": 47,
    r"(?<!= )\bFALSE\b": 17,
    r"an `NA`": 12,
    r"`NA`": 36,
    r"If missing or NULL": 4,
    r"\Anamed list of summary functions": 3,
    r"each element name must match": 3,
    r"`polys`": 6,
    r"`list\(AreaSqKM = sum\)`": 3,
    r"anything accepted by `st_crs`": 3,
    r"When non-NULL, input is transformed": 3,
    r"When NULL, the input CRS is used as-is": 3,
    r"When non-NULL": 6,
    r"When NULL": 3,
    r"is NULL": 4,
    r"Default NULL": 9,
    r"or NULL": 10,
    r"`Inf`": 6,
    r"(?<=flowline ids from )`x`(?= of the same length)": 3,
    r"(?<=aggregate_id field of )`x`": 3,
    r"(?<=not included in )x\b": 3,
    r"(?<=for each id in )x\b": 3,
    r"NOTE: x will be projected to the projection of the points layer\.": 3,
    r"point_id is the row or list element in the point input\.": 3,
    r"(?<!CRS of )`x`": 110,
    r"c\(UM, DM, UT, DD\) or equivalently c\(upmain, downmain, up, down\)": 7,
    r"`hy\(\)`": 33,
    r"`hy_network_type\(\)`": 1,
    r"`hy_capabilities\(\)`": 5,
    r"`is\.hy\(\)`": 1,
    r"\bhydroloom_name_definitions\b": 1,
    r"; the adist function is then used with the following algorithm: "
    r"`1 - adist_score / max_string_length`": 1,
    r"(?i)\b(s)ee details\b(?! for required)": 30,
}


def _fields(entry):
    for key in ("title", "description", "details", "value"):
        if entry.get(key):
            yield entry[key]
    yield from (entry.get("arguments") or {}).values()
    for title, text in (entry.get("sections") or {}).items():
        yield title
        yield text


def test_table_fires_as_counted():
    """Every pair fires, as many times as counted, over the whole JSON."""
    totals = dict.fromkeys((pattern for pattern, _ in SUBSTITUTIONS), 0)
    for alias, entry in r_docs().items():
        for text in _fields(entry):
            counts = substitute(text, alias)[1]
            for pattern, n in zip(totals, counts, strict=True):
                totals[pattern] += n

    assert totals == EXPECTED_FIRES
    assert min(totals.values()) > 0


def test_get_subpath_keeps_its_x():
    """The network argument of get_subpath is `x`, so its text is not rewritten."""
    text = hydroloom.get_subpath.__doc__

    assert "`x`" in text
    assert "`network`" not in text


# Throwaway functions whose signatures follow the Python Signature of each
# description in inst/extdata/conformance/algorithms/.


@doc("make_index_ids")
def make_index_ids(
    network: pd.DataFrame, *, mode: str = "to"
) -> IndexIds | tuple[IndexIds, IndexIds]:
    """Make index ids.

    Examples
    --------
    >>> make_index_ids.__name__
    'make_index_ids'
    """


@doc("navigate_network_dfs")
def navigate_network_dfs(
    network: pd.DataFrame | IndexIds,
    starts: Sequence[str],
    *,
    direction: str = "down",
    reset: bool = False,
) -> list[list[pd.Index]]:
    """Navigate all paths depth first.

    Examples
    --------
    >>> navigate_network_dfs.__name__
    'navigate_network_dfs'
    """


@doc("add_toids")
def add_toids(network: pd.DataFrame, *, return_dendritic: bool = True) -> pd.DataFrame:
    """Add downstream ids.

    Examples
    --------
    >>> add_toids.__name__
    'add_toids'
    """


@doc("index_points_to_lines", lines="x")
def index_points_to_lines(
    lines: gpd.GeoDataFrame,
    points: gpd.GeoDataFrame | gpd.GeoSeries,
    *,
    search_radius: float | None = None,
    precision: float | None = None,
    max_matches: int = 1,
    ids: Sequence[str] | None = None,
    aggregate_ids: Sequence[str] | None = None,
) -> pd.DataFrame:
    """Index points to lines.

    Examples
    --------
    >>> index_points_to_lines.__name__
    'index_points_to_lines'
    """


COMPOSED = [make_index_ids, navigate_network_dfs, add_toids, index_points_to_lines]

# numpydoc codes the composed docstrings may carry. SA01, no See Also: the
# only See Also entry the composer could write is the R function, which is not
# a Python object, so the R provenance goes in Notes (M5 M-08, ST-13 to ST-16).
ALLOWED_CODES: set[str] = {"SA01"}


@pytest.mark.parametrize("func", COMPOSED, ids=lambda f: f.__name__)
def test_composed_docstring_validates(func):
    """numpydoc.validate accepts the composed docstring (A-13, VERIFICATION 4)."""
    result = validate(get_doc_object(func))
    codes = {code for code, _ in result["errors"]}

    assert codes <= ALLOWED_CODES, result["errors"]


@pytest.mark.parametrize("func", COMPOSED, ids=lambda f: f.__name__)
def test_composed_sections(func):
    """The R text arrives substituted, with the R provenance and own Examples."""
    text = func.__doc__

    assert "See Also" not in text
    assert (
        f"Documentation adapted from `{func.__name__}()` in the hydroloom R package."
        in text
    )
    assert text.count("Examples\n--------") == 1
    assert f">>> {func.__name__}.__name__" in text
    assert "data.frame" not in text
    assert not re.search(r"\blogical\b", text)
    # `sf` as a class word; no field of any composed docstring keeps it.
    assert not re.search(r"\bsf\b", text)
    # The hand-written summary is replaced by the R title.
    assert text.splitlines()[1] == r_docs()[func.__name__]["title"] + "."


SHARED_NETWORK = (
    "A table of flowlines or catchments; columns hydroloom knows by another "
    "name, from NHDPlusV2, "
    "NHDPlusHR, 3DHP, or elsewhere (such as NHDPlus `COMID`, `ToCOMID`), are "
    "renamed to hydroloom names first."
)

# hy_network_type has its own @param x (M5 run 3 unit 4 fix round).
REPRESENTATION_NETWORK = (
    "A table of flowlines or catchments; columns hydroloom knows by another "
    "name come from NHDPlusV2, NHDPlusHR, 3DHP, or elsewhere (such as NHDPlus "
    "`COMID`, `ToCOMID`). In Python, columns hydroloom knows by another name "
    "are renamed to hydroloom names first."
)


def test_parameters_follow_python_signature():
    """R-only arguments are dropped and the Python order is kept."""
    params = get_doc_object(make_index_ids)["Parameters"]

    assert [p.name for p in params] == ["network", "mode"]
    assert " ".join(params[0].desc) == SHARED_NETWORK
    assert params[1].type == "str, default 'to'"


# The R function is the provenance and goes in Notes; a See Also entry would
# name an object Python does not have (M5 M-08, ST-13 to ST-16).
PROVENANCE = {
    "align_names": "align_names",
    "as_hy": "hy",
    "hy_reverse": "hy_reverse",
    "is_dendritic": "is_dendritic",
    "is_hy": "is.hy",
    "make_index_ids": "make_index_ids",
    "name_definitions": "hydroloom_name_definitions",
    "representation": "hy_network_type",
}


@pytest.mark.parametrize("name", sorted(PROVENANCE))
def test_r_provenance_in_notes(name):
    """Each public docstring gives its R source in Notes and has no See Also."""
    doc_object = get_doc_object(getattr(hydroloom, name))
    notes = "\n".join(doc_object["Notes"])

    assert not doc_object["See Also"]
    assert notes.endswith(
        f"Documentation adapted from `{PROVENANCE[name]}()` in the hydroloom R package."
    )


def test_provenance_follows_sections():
    """The provenance line comes after the transferred Rd sections."""
    notes = "\n".join(get_doc_object(index_points_to_lines)["Notes"])

    assert notes.startswith("Measures:")
    assert notes.endswith("`index_points_to_lines()` in the hydroloom R package.")


@pytest.mark.parametrize(
    ("name", "expected"),
    [
        (
            "align_names",
            "A table of flowlines or catchments; columns hydroloom knows by "
            "another name (such as NHDPlus `COMID`, `ToCOMID`) are renamed to "
            "hydroloom names.",
        ),
        (
            "hy_reverse",
            "A table of flowlines or catchments whose columns use hydroloom "
            "names, as `as_hy()` returns.",
        ),
    ],
)
def test_network_text_per_function(name, expected):
    """align_names and hy_reverse take their `network` text from roxygen (P-4)."""
    params = get_doc_object(getattr(hydroloom, name))["Parameters"]

    assert params[0].name == "network"
    assert " ".join(params[0].desc) == expected


def test_sections_go_to_notes():
    """The transferred Measures section is a Notes paragraph led by its title."""
    notes = "\n".join(get_doc_object(index_points_to_lines)["Notes"])

    assert notes.startswith("Measures:\n\n`id_measure` is an interpolative measure")


def test_index_points_to_lines_reads_language_neutral():
    """The composed docstring follows the description's Docstring section (A-13)."""
    text = hydroloom.index_points_to_lines.__doc__
    params = get_doc_object(hydroloom.index_points_to_lines)["Parameters"]
    desc = {p.name: " ".join(p.desc) for p in params}

    assert [p.name for p in params][:2] == ["lines", "points"]
    assert not re.search(r"(?<![\w`])x(?![\w`])", text)
    assert "`network`" not in text
    for phrase in ("st_segmentize", "RANN", "nn2", "row or list element", "converted"):
        assert phrase not in text
    assert "from `lines`" in desc["ids"]
    assert "field of `lines`" in desc["aggregate_ids"]
    assert "`lines` is transformed to the coordinate reference system" in desc["points"]
    assert "the position of the point in `points`, counted from 1" in text


def test_index_points_to_waterbodies_reads_language_neutral():
    """The composed docstring follows the description's Docstring section (A-13)."""
    func = hydroloom.index_points_to_waterbodies
    text = func.__doc__
    params = get_doc_object(func)["Parameters"]
    desc = {p.name: " ".join(p.desc) for p in params}
    value = " ".join(" ".join(r.desc) for r in get_doc_object(func)["Returns"])

    assert [p.name for p in params] == [
        "waterbodies",
        "points",
        "flines",
        "search_radius",
    ]
    # A distance in meters with the 200 m default; the units value is R-only.
    assert desc["search_radius"].startswith("Distance in meters")
    assert "If not given, 200 m is used." in desc["search_radius"]
    for phrase in ("units", "degree", "In R,", "NULL", "data.frame", "sfc"):
        assert phrase not in text
    assert not re.search(r"\bsf\b", text)
    # The result columns carry the hydroloom names, and the waterbodies'
    # identifier may be named as a source names it (B-4, B-5).
    assert "`near_wbid`" in value
    assert "`wb_outlet_id`" in value
    assert "COMID`" not in value
    assert "`near_wb_COMID`" not in text
    assert "NHDPlus COMID" in desc["waterbodies"]
    assert "which is read as wbid" in desc["waterbodies"]
    assert "Distance is in meters." in value


def test_disambiguate_indexes_reads_language_neutral():
    """The composed docstring follows the description's Docstring section (A-13)."""
    func = hydroloom.disambiguate_indexes
    text = func.__doc__
    params = get_doc_object(func)["Parameters"]
    value = " ".join(" ".join(r.desc) for r in get_doc_object(func)["Returns"])

    assert [p.name for p in params] == ["indexes", "flowpath", "hydro_location"]
    for phrase in ("adist", "data.frame", "sfc", "In R,", "NULL", "tibble"):
        assert phrase not in text
    assert not re.search(r"\bsf\b", text)
    assert "unit-cost Levenshtein distance between the two names" in " ".join(
        text.split()
    )
    assert "`1 - distance / max_string_length`" in text
    # The names are as the R text has them, and the tie is as the rule has it.
    assert "an empty name scores 0" in text
    assert (
        "The nearest index whose name matches exactly (a score of 1) is "
        "returned, else the nearest scoring 0.6 or more, or the nearest index "
        "if none does." in " ".join(text.split())
    )
    assert "the one at the start is returned" in " ".join(value.split())


def test_check_valid_drops_the_r_null_and_transform_text():
    """Python raises on None and passes out_prj to to_crs, not st_transform."""
    text = hydroloom.check_valid.__doc__

    assert "NULL" not in text
    assert "or `None`" not in text
    assert "st_transform" not in text


def test_python_argument_without_r_text_raises():
    """An argument with no R text cannot ship undocumented."""
    with pytest.raises(KeyError, match=r"make_index_ids\.flavor"):

        @doc("make_index_ids")
        def make_index_ids(network, *, mode="to", flavor=None):
            pass


def test_renamed_argument_maps_to_r_name():
    """A keyword maps a Python argument to the R argument A-9 renames."""

    @doc("make_index_ids", graph_mode="mode")
    def f(network, *, graph_mode="to"):
        pass

    params = get_doc_object(f)["Parameters"]

    assert params[1].name == "graph_mode"
    assert params[1].desc[0].startswith("Indicating the mode of the graph.")


def test_explicit_r_name_wins_over_same_name():
    """A keyword wins over the R argument the Python name also matches (A-9)."""

    @doc("navigate_network_dfs", direction="reset")
    def f(network, *, direction=False):
        pass

    params = get_doc_object(f)["Parameters"]

    assert params[1].name == "direction"
    assert params[1].desc[0].startswith("If `True`, reset graph for each start")


PUBLIC = [getattr(hydroloom, name) for name in sorted(hydroloom.__all__)]

# The hy_network_type, is_dendritic, and hy_capabilities titles are questions;
# rewording them is roxygen work, the maintainer's (A-13), outside this
# docstring pass. numpydoc also reads "Is" in the is_dendritic title as a
# third-person verb (SS05).
PUBLIC_ALLOWED = {
    "representation": {"SS03"},
    "is_dendritic": {"SS03", "SS05"},
    "capabilities": {"SS03"},
}


@pytest.mark.parametrize("func", PUBLIC, ids=lambda f: f.__name__)
def test_public_docstring_validates(func):
    """numpydoc.validate accepts each public function's docstring (A-13)."""
    result = validate(get_doc_object(func))
    codes = {code for code, _ in result["errors"]}
    allowed = ALLOWED_CODES | PUBLIC_ALLOWED.get(func.__name__, set())

    assert codes <= allowed, result["errors"]


def test_make_index_ids_returns_describe_index_ids():
    """The Returns text is the shared text, with the "to" then "from" order."""
    doc_object = get_doc_object(hydroloom.make_index_ids)
    returns = " ".join(" ".join(r.desc) for r in doc_object["Returns"])
    text = hydroloom.make_index_ids.__doc__

    assert "IndexIds" in doc_object["Returns"][0].type
    assert 'For mode "both", the "to" and then the "from" index ids.' in returns
    assert "long_form" not in text
    assert "to_list" not in text and "adjacency matrix" not in text
    assert (
        'If "both", the result holds the "to" and then the "from" version of '
        "the graph." in " ".join(text.split())
    )


def test_python_only_arguments_are_documented():
    """as_hy's id_col and toid_col take their text from PYTHON_ARGUMENTS."""
    params = get_doc_object(hydroloom.as_hy)["Parameters"]

    assert [p.name for p in params] == ["network", "id_col", "toid_col"]
    assert params[1].desc[0].startswith("The input column to take as `id`")


R_ONLY = [
    "S3",
    "subclass",
    "add_topo",
    "not a hydroloom object",
    "row number",
    "In R,",
    "unqiue",
    "froms",
    "long_form",
    "s3 class",
    "hy object",
    "hydroloom class",
    "`x`",
]


@pytest.mark.parametrize("name", ["as_hy", "representation", "make_index_ids"])
def test_public_docstrings_drop_r_classes(name):
    """The "In R," drop pairs remove R class and argument text (A-13, P-4)."""
    func = getattr(hydroloom, name)
    text = func.__doc__

    for phrase in R_ONLY:
        assert phrase not in text
    params = get_doc_object(func)["Parameters"]
    assert params[0].name == "network"
    assert " ".join(params[0].desc) == (
        REPRESENTATION_NETWORK if name == "representation" else SHARED_NETWORK
    )


DROP_CASES = {
    "sentence-mid-paragraph": (
        "Shared one. In R, only R. Shared two.",
        "Shared one. Shared two.",
    ),
    "sentence-ends-field": ("Shared one. In R, only R.", "Shared one."),
    "sentence-ends-in-question": (
        "Shared one. In R, is it R? Shared two.",
        "Shared one. Shared two.",
    ),
    "paragraph-at-field-start": ("In R, only R.\n\nShared.", "Shared."),
    "paragraph-then-bullets": (
        "Shared.\n\nIn R, these:\n\n- one\n- two\n\nShared two.",
        "Shared.\n\nShared two.",
    ),
    "paragraph-then-numbered": (
        "Shared.\n\nIn R, these:\n\n1. one\n2. two\n\nShared two.",
        "Shared.\n\nShared two.",
    ),
    "paragraph-then-shared-paragraph": (
        "Shared.\n\nIn R, only R.\n\nShared two.",
        "Shared.\n\nShared two.",
    ),
}


@pytest.mark.parametrize(
    ("text", "expected"), DROP_CASES.values(), ids=DROP_CASES.keys()
)
def test_in_r_drops(text, expected):
    """The two "In R," pairs drop each R-only case the code comment states."""
    assert substitute(text)[0].strip() == expected


def test_no_in_r_left_after_substitution():
    """No field of any alias keeps "In R," once substituted (A-13, P-4)."""
    for alias, entry in r_docs().items():
        for text in _fields(entry):
            assert "In R," not in substitute(text)[0], alias


def test_in_r_sentences_hold_no_abbreviation():
    """An "In R," sentence ends at its first `.`, `?` or `!`, so no "e.g."."""
    for alias, entry in r_docs().items():
        for text in _fields(entry):
            for match in re.finditer(r"In R,[^\n]*?[.?!](?=\s|\Z)", text):
                assert not re.search(r"\b(?:e\.g|i\.e)\.", match.group()), alias


def test_wholly_r_only_fields_add_nothing(monkeypatch):
    """A field that substitutes to nothing adds no part, Returns, or blank run."""
    entry = {
        "title": "Synthetic title",
        "description": "In R, only R.",
        "details": "Shared details.",
        "arguments": {"x": "In R, only R.", "mode": "Shared mode."},
        "value": "In R, a list.",
        "sections": {"Only R": "In R, only R."},
    }
    monkeypatch.setattr("hydroloom._docstrings.r_docs", lambda: {"synthetic": entry})

    @doc("synthetic")
    def f(network, *, mode="to"):
        pass

    text = f.__doc__

    assert "In R," not in text
    assert "\n\n\n" not in text
    assert "Returns" not in text
    assert "Only R" not in text
    assert (
        "Notes\n-----\nDocumentation adapted from `synthetic()` in the hydroloom R package."
        in text
    )
    assert "Shared details." in text
    assert "network\nmode : default 'to'\n    Shared mode." in text


def test_dissolve_polygons_docstring_reads_in_python():
    """No R argument name, call, or class text is left in the composed text (S-01)."""
    text = hydroloom.dissolve_polygons.__doc__
    flat = " ".join(text.split())

    for phrase in ("`polys`", "list(AreaSqKM", "st_crs", "NULL", "named list"):
        assert phrase not in text
    assert "each key must match a column in `polygons`" in flat
    assert '`{"AreaSqKM": sum}`' in flat
    assert "Anything accepted by `GeoSeries.to_crs()`, or `None`." in flat
    assert "When `None`, the input CRS is used as-is." in flat
    params = get_doc_object(hydroloom.dissolve_polygons)["Parameters"]

    assert params[0].desc[0].startswith("Input polygons with POLYGON")


def test_required_attribute_continuation_dropped():
    """A "For `<arg>`:" attribute paragraph is dropped (A-13, P-4)."""
    text = "For `divergence_check`: `id`, `fromnode`.\n\nShared."

    assert substitute(text)[0].strip() == "Shared."
    assert "For `divergence_check`:" not in hydroloom.check_hy_graph.__doc__
    assert "The divergence check enforces" in hydroloom.check_hy_graph.__doc__
