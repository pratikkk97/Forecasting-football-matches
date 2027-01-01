"""Shared filesystem locations for the Premier League engine."""

from __future__ import annotations

from pathlib import Path

ENGINE_ROOT = Path(__file__).resolve().parents[1]
REPO_ROOT = ENGINE_ROOT.parent
RAW_ROOT = ENGINE_ROOT / "data" / "raw" / "openfootball" / "england"
MANIFEST_PATH = ENGINE_ROOT / "data" / "raw" / "openfootball" / "download_manifest.json"
PROCESSED_DIR = ENGINE_ROOT / "data" / "processed"
FIXTURES_PATH = PROCESSED_DIR / "premier_league_fixtures.parquet"
OUTPUT_DIR = ENGINE_ROOT / "outputs"
FIGURES_DIR = REPO_ROOT / "docs" / "figures"
RESULTS_DIR = REPO_ROOT / "results"
