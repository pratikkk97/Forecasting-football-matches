"""Shared filesystem locations for the Premier League engine."""

from __future__ import annotations

import os
from pathlib import Path

_PATH_NAMES = (
    "REPO_ROOT",
    "ENGINE_ROOT",
    "RAW_ROOT",
    "MANIFEST_PATH",
    "PROCESSED_DIR",
    "FIXTURES_PATH",
    "OUTPUT_DIR",
    "FIGURES_DIR",
    "RESULTS_DIR",
)
_RESOLVED: dict[str, Path] | None = None


def _looks_like_repo(path: Path) -> bool:
    return (path / "pyproject.toml").is_file() and (path / "engine" / "src").is_dir()


def find_repo_root() -> Path:
    """Return the repository root for source checkouts and installed copies.

    An editable install leaves this file in ``engine/src``. A normal
    ``pip install .`` copies it into site-packages, so the repository is then
    located from ``FOOTBALL_FORECAST_ROOT`` or from the current working
    directory. Importing this module does not require the repository to be
    present, so ``football-forecast --help`` can run from another directory.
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


def _resolved_paths() -> dict[str, Path]:
    global _RESOLVED
    if _RESOLVED is None:
        repo_root = find_repo_root()
        engine_root = repo_root / "engine"
        processed_dir = engine_root / "data" / "processed"
        _RESOLVED = {
            "REPO_ROOT": repo_root,
            "ENGINE_ROOT": engine_root,
            "RAW_ROOT": engine_root / "data" / "raw" / "openfootball" / "england",
            "MANIFEST_PATH": engine_root / "data" / "raw" / "openfootball" / "download_manifest.json",
            "PROCESSED_DIR": processed_dir,
            "FIXTURES_PATH": processed_dir / "premier_league_fixtures.parquet",
            "OUTPUT_DIR": engine_root / "outputs",
            "FIGURES_DIR": repo_root / "docs" / "figures",
            "RESULTS_DIR": repo_root / "results",
        }
    return _RESOLVED


def __getattr__(name: str) -> Path:
    if name not in _PATH_NAMES:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    return _resolved_paths()[name]


def __dir__() -> list[str]:
    return sorted(set(globals()) | set(_PATH_NAMES))
