import json
from pathlib import Path

import pandas as pd

from bootstrap_held_out import BOOTSTRAP_PATH, FORECAST_PATH, paired_bootstrap
from metrics import OUTCOME_AWAY, OUTCOME_DRAW, OUTCOME_HOME, score_forecasts
from paths import RESULTS_DIR

OUTCOME_CODE = {"H": OUTCOME_HOME, "D": OUTCOME_DRAW, "A": OUTCOME_AWAY}
METRICS_PATH = RESULTS_DIR / "held_out_metrics.csv"


def test_committed_bootstrap_matches_committed_held_out_forecasts() -> None:
    forecasts = pd.read_csv(FORECAST_PATH)
    expected = json.loads(Path(BOOTSTRAP_PATH).read_text(encoding="utf-8"))
    actual = paired_bootstrap(forecasts)
    assert actual["seed"] == 0
    assert actual["n_resamples"] == 5000
    assert actual["comparisons"] == expected["comparisons"]
    assert set(forecasts["model"]) == {"dixon_coles", "venue_strength", "elo", "frequency"}
    assert forecasts.groupby("model").size().eq(3100).all()


def test_committed_held_out_forecasts_match_committed_metrics() -> None:
    forecasts = pd.read_csv(FORECAST_PATH)
    expected = pd.read_csv(METRICS_PATH)
    rows = []
    for model, frame in forecasts.groupby("model", sort=False):
        scores = score_forecasts(
            frame[["p_home", "p_draw", "p_away"]].to_numpy(dtype=float),
            frame["outcome"].map(OUTCOME_CODE).to_numpy(dtype=int),
        )
        rows.append(
            {
                "model": model,
                "split": "test",
                "season": "ALL",
                "n": scores["n"],
                "log_loss": scores["log_loss"],
                "rps": scores["rps"],
                "brier": scores["brier"],
                "accuracy": scores["accuracy"],
            }
        )
    actual = pd.DataFrame(rows).sort_values("model").reset_index(drop=True)
    expected = expected.sort_values("model").reset_index(drop=True)
    pd.testing.assert_frame_equal(actual, expected, rtol=0, atol=1e-12)
