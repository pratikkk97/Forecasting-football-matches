import json
from pathlib import Path

import pandas as pd

from bootstrap_held_out import BOOTSTRAP_PATH, FORECAST_PATH, paired_bootstrap


def test_committed_bootstrap_matches_committed_held_out_forecasts() -> None:
    forecasts = pd.read_csv(FORECAST_PATH)
    expected = json.loads(Path(BOOTSTRAP_PATH).read_text(encoding="utf-8"))
    actual = paired_bootstrap(forecasts)
    assert actual["seed"] == 0
    assert actual["n_resamples"] == 5000
    assert actual["comparisons"] == expected["comparisons"]
    assert set(forecasts["model"]) == {"dixon_coles", "venue_strength", "elo", "frequency"}
    assert forecasts.groupby("model").size().eq(3100).all()
