"""Shared filesystem locations for the Premier League engine."""

from __future__ import annotations

import os
from pathlib import Path


def _looks_like_repo(path: Path) -> bool:
    return (path / "pyproject.toml").is_file() and (path / "engine" / "src").is_dir()


def find_repo_root() -> Path:
    """Return the repository root for source checkouts and installed copies.

    An editable install leaves this file in ``engine/src``. A normal
    ``pip install .`` copies it into site-packages, so the repository is then
    located from ``FOOTBALL_FORECAST_ROOT`` or from the current working
    directory.
    """
    override = os.environ.get("FOOTBALL_FORECAST_ROOT")
    if override:
        root = Path(override).expanduser().resolve()
        if not _looks_like_repo(root):
            raise FileNotFoundError(
                f"FOOTBALL_FORECAST_ROOT does not look like this repository: {root}"
            )
        return root

    here = Path(__file__).resolve()
    if here.parent.name == "src" and here.parents[1].name == "engine":
        candidate = here.parents[2]
        if _looks_like_repo(candidate):
            return candidate

    cwd = Path.cwd().resolve()
    for start in (cwd, *cwd.parents):
        if _looks_like_repo(start):
            return start

    raise FileNotFoundError(
        "Could not find the repository root. Run football-forecast from the "
        "clone, or set FOOTBALL_FORECAST_ROOT to that directory."
    )


REPO_ROOT = find_repo_root()
ENGINE_ROOT = REPO_ROOT / "engine"
RAW_ROOT = ENGINE_ROOT / "data" / "raw" / "openfootball" / "england"
MANIFEST_PATH = ENGINE_ROOT / "data" / "raw" / "openfootball" / "download_manifest.json"
PROCESSED_DIR = ENGINE_ROOT / "data" / "processed"
FIXTURES_PATH = PROCESSED_DIR / "premier_league_fixtures.parquet"
OUTPUT_DIR = ENGINE_ROOT / "outputs"
FIGURES_DIR = REPO_ROOT / "docs" / "figures"
RESULTS_DIR = REPO_ROOT / "results"
