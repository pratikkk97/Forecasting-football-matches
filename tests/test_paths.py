from pathlib import Path

import paths


def test_source_checkout_resolves_engine_and_results_directories() -> None:
    repo = Path(__file__).resolve().parents[1]
    assert paths.REPO_ROOT == repo
    assert paths.ENGINE_ROOT == repo / "engine"
    assert paths.FIXTURES_PATH == repo / "engine" / "data" / "processed" / "premier_league_fixtures.parquet"
    assert paths.RESULTS_DIR == repo / "results"
    assert paths.FIGURES_DIR == repo / "docs" / "figures"
