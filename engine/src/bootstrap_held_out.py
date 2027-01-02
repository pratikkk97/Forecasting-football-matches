#!/usr/bin/env python3
"""Paired bootstrap intervals for held-out three-outcome RPS differences."""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pandas as pd

from metrics import rps_1x2
from paths import OUTPUT_DIR, RESULTS_DIR

FORECAST_PATH = RESULTS_DIR / "held_out_forecasts.csv"
BOOTSTRAP_PATH = RESULTS_DIR / "paired_rps_bootstrap.json"
SEED = 0
N_RESAMPLES = 5000
OUTCOME_CODE = {"H": 0, "D": 1, "A": 2}
COMPARISONS = (
    ("dixon_coles", "venue_strength"),
    ("dixon_coles", "elo"),
    ("venue_strength", "elo"),
    ("dixon_coles", "frequency"),
)
KEY = ["season", "match_date", "home_team", "away_team"]


def match_rps(frame: pd.DataFrame) -> np.ndarray:
    probs = frame[["p_home", "p_draw", "p_away"]].to_numpy(dtype=float)
    outcomes = frame["outcome"].map(OUTCOME_CODE).to_numpy(dtype=int)
    scores = np.empty(len(frame), dtype=float)
    for index, (prob, outcome) in enumerate(zip(probs, outcomes, strict=True)):
        scores[index] = rps_1x2(prob.reshape(1, 3), np.array([outcome]))
    return scores


def write_held_out_forecasts() -> Path:
    results = pd.read_parquet(OUTPUT_DIR / "results_only" / "predictions.parquet")
    venue = pd.read_parquet(OUTPUT_DIR / "venue_strength" / "predictions.parquet")
    held = pd.concat(
        [
            results[results["split"] == "test"],
            venue[venue["split"] == "test"],
        ],
        ignore_index=True,
    )
    columns = [
        "model",
        "season",
        "match_date",
        "home_team",
        "away_team",
        "outcome",
        "p_home",
        "p_draw",
        "p_away",
    ]
    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    held.loc[:, columns].to_csv(FORECAST_PATH, index=False)
    return FORECAST_PATH


def paired_bootstrap(forecasts: pd.DataFrame) -> dict:
    scored = forecasts.copy()
    scored["rps"] = match_rps(scored)
    wide = scored.pivot(index=KEY, columns="model", values="rps")
    if wide.isna().any().any():
        raise RuntimeError("held-out forecasts do not cover the same matches for every model")

    rng = np.random.default_rng(SEED)
    comparisons = []
    for first, second in COMPARISONS:
        difference = wide[first].to_numpy() - wide[second].to_numpy()
        draws = np.empty(N_RESAMPLES, dtype=float)
        for index in range(N_RESAMPLES):
            sample = rng.choice(len(difference), size=len(difference), replace=True)
            draws[index] = float(difference[sample].mean())
        low, high = np.quantile(draws, [0.025, 0.975])
        comparisons.append(
            {
                "first": first,
                "second": second,
                "mean_rps_difference": float(difference.mean()),
                "ci95_low": float(low),
                "ci95_high": float(high),
                "n": int(len(difference)),
            }
        )
    return {
        "metric": "three-outcome ranked probability score",
        "difference": "first model minus second model; negative means the first model is better",
        "seed": SEED,
        "n_resamples": N_RESAMPLES,
        "interval": "percentile interval from paired resamples of held-out matches",
        "forecasts": "results/held_out_forecasts.csv",
        "comparisons": comparisons,
    }


def write_bootstrap() -> Path:
    if not FORECAST_PATH.exists():
        write_held_out_forecasts()
    forecasts = pd.read_csv(FORECAST_PATH)
    payload = paired_bootstrap(forecasts)
    BOOTSTRAP_PATH.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return BOOTSTRAP_PATH


def main() -> int:
    path = write_bootstrap()
    print(f"wrote {path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
