#!/usr/bin/env python3
"""Dixon-Coles forecasts for unscored Premier League fixtures.

Uses only CC0 scores already stored in engine/data. A fixture is predicted from
scored matches on earlier dates only. Scores are never invented. 2026/27
fixtures after 12 October 2026 stay unscored unless the fixture table itself
already contains a score from the openfootball source.
"""

from __future__ import annotations

import json
import sys
from datetime import datetime, timezone
from pathlib import Path

import pandas as pd

from results_models import DixonColesModel, prepare_matches

ENGINE_ROOT = Path(__file__).resolve().parents[1]
FIXTURES_PATH = ENGINE_ROOT / "data" / "processed" / "premier_league_fixtures.parquet"
OUTPUT_DIR = ENGINE_ROOT / "outputs" / "app"
PREDICTIONS_PATH = OUTPUT_DIR / "upcoming_predictions.csv"
META_PATH = OUTPUT_DIR / "forecast_meta.json"

DC_XI = 0.003
SEASON = "2026/27"
CUTOFF = pd.Timestamp("2026-10-12")


def forecast_unscored(matches: pd.DataFrame) -> tuple[pd.DataFrame, list[dict]]:
    model = DixonColesModel(DC_XI)
    scored = matches[matches["scored"]].copy()
    unscored = matches[(matches["season"] == SEASON) & (~matches["scored"])].copy()
    if unscored.empty:
        raise RuntimeError("no unscored 2026/27 fixtures in the fixture table")

    rows: list[dict] = []
    fit_log: list[dict] = []
    for match_date, day in unscored.groupby("match_date", sort=True):
        history = scored[scored["match_date"] < match_date]
        extra_teams = set(day["home_team"]).union(set(day["away_team"]))
        fit = model.fit(history, pd.Timestamp(match_date), extra_teams)
        last_scored = None if history.empty else pd.Timestamp(history["match_date"].max()).date().isoformat()
        fit_log.append(
            {
                "match_date": pd.Timestamp(match_date).date().isoformat(),
                "n_history": int(len(history)),
                "last_scored_date": last_scored,
                "rho": fit.rho,
                "home_advantage": fit.home_advantage,
                "success": fit.success,
            }
        )
        for _, row in day.iterrows():
            if bool(row.scored):
                raise RuntimeError("refusing to forecast a fixture that already has a score")
            probs = model.predict_match(fit, row.home_team, row.away_team)
            rows.append(
                {
                    "season": row.season,
                    "match_date": pd.Timestamp(row.match_date).date().isoformat(),
                    "kickoff": None if pd.isna(row.kickoff) else row.kickoff,
                    "home_team": row.home_team,
                    "away_team": row.away_team,
                    "p_home": float(probs[0]),
                    "p_draw": float(probs[1]),
                    "p_away": float(probs[2]),
                    "history_matches": int(len(history)),
                    "history_last_date": last_scored,
                    "model": "dixon_coles",
                    "label": "model_output",
                }
            )
    predictions = pd.DataFrame(rows)
    total = predictions[["p_home", "p_draw", "p_away"]].sum(axis=1)
    if not ((total - 1.0).abs() < 1e-9).all():
        raise RuntimeError("Dixon-Coles probabilities do not sum to 1")
    return predictions, fit_log


def main() -> None:
    fixtures = pd.read_parquet(FIXTURES_PATH)
    matches = prepare_matches(fixtures)
    season = matches[matches["season"] == SEASON]
    scored_after = season[season["scored"] & (season["match_date"] > CUTOFF)]
    if not scored_after.empty:
        print(
            f"note: fixture table already has {len(scored_after)} scored 2026/27 matches after 12 October 2026",
            file=sys.stderr,
        )

    predictions, fit_log = forecast_unscored(matches)
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    predictions.to_csv(PREDICTIONS_PATH, index=False)
    last_scored = season.loc[season["scored"], "match_date"].max()
    meta = {
        "generated_at_utc": datetime.now(timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z"),
        "model": "Dixon-Coles",
        "xi_per_day": DC_XI,
        "window_days": 2920,
        "refit_cadence": "once per match date, using scored matches on earlier dates only",
        "data": "engine/data/processed/premier_league_fixtures.parquet",
        "source": "openfootball/england CC0 scores already stored in engine/data",
        "season": SEASON,
        "n_unscored_forecasts": int(len(predictions)),
        "n_scored_2026_27": int(season["scored"].sum()),
        "last_scored_date": None if pd.isna(last_scored) else pd.Timestamp(last_scored).date().isoformat(),
        "label": "model output, not a certainty",
        "fits": fit_log,
    }
    META_PATH.write_text(json.dumps(meta, indent=2) + "\n", encoding="utf-8")
    print(f"wrote {PREDICTIONS_PATH} ({len(predictions)} fixtures)")
    print(f"wrote {META_PATH}")


if __name__ == "__main__":
    main()
