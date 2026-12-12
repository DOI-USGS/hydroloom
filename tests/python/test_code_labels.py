"""Interface tests for the code-label ingest (SPEC I-16); semantics are in the manifest."""

from __future__ import annotations

import numpy as np
import pandas as pd

from hydroloom._hy import _as_hy


def _ingest(divergence: list[object]) -> pd.Series:
    ids = list(range(1, len(divergence) + 1))
    frame = pd.DataFrame({"id": ids, "toid": [0] * len(ids), "divergence": divergence})
    out, _ = _as_hy(frame)

    return out["divergence"]


def test_labels_become_integer_codes() -> None:
    """A column of labels alone is an integer column of their codes."""
    out = _ingest(["none", "main", "minor"])

    assert out.dtype == np.int32
    assert out.tolist() == [0, 1, 2]


def test_labels_with_missing_become_float() -> None:
    """A missing value makes the code column float64 with NaN."""
    out = _ingest(["none", None, "minor"])

    assert out.dtype == np.float64
    assert out.iloc[0] == 0
    assert np.isnan(out.iloc[1])
    assert out.iloc[2] == 2


def test_labels_with_other_text_stay_text() -> None:
    """Other text keeps the column text, each label replaced by its code's digits."""
    out = _ingest(["none", "?", "minor"])

    assert out.tolist() == ["0", "?", "2"]


def test_other_spelling_is_other_text() -> None:
    """A label spelled another way is other text."""
    assert _ingest(["Minor", "main"]).tolist() == ["Minor", "1"]


def test_numbers_and_unlabeled_text_pass_through() -> None:
    """A column with no label is left as it arrives."""
    assert _ingest([0, 1, 2]).tolist() == [0, 1, 2]
    assert _ingest(["0", "1"]).tolist() == ["0", "1"]
