#!/usr/bin/env python3
"""Walk-forward Venue Strength Ratings and comparison with results-only models.

Uses only the CC0 openfootball fixture scores downloaded into engine/data.
Does not download football-data.co.uk, StatsBomb, FBref, Understat, odds, or xG.
This model is not GAP.
"""

from __future__ import annotations

import json
import sys
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np
import pandas as pd

from metrics import score_forecasts
from paths import FIXTURES_PATH
from paths import OUTPUT_DIR as ENGINE_OUTPUT_DIR
from results_models import prepare_matches
from train_results_only import (
    CUTOFF_2026_27,
    HISTORY_SEASONS_END,
    TEST_SEASONS,
    VALIDATION_SEASONS,
    assert_prediction_integrity,
    iter_prediction_blocks,
    season_team_sets,
)
from venue_strength import VenueStrengthConfig, VenueStrengthForecaster, config_grid, ratings_frame

RESULTS_ONLY_DIR = ENGINE_OUTPUT_DIR / "results_only"
OUTPUT_DIR = ENGINE_OUTPUT_DIR / "venue_strength"
MODEL_NAME = "venue_strength"


def run_venue_strength(
    matches: pd.DataFrame,
    config: VenueStrengthConfig,
    score_seasons: set[str],
    split_name: str,
    store: dict[str, list] | None = None,
    collect_predictions: bool = True,
) -> tuple[pd.DataFrame, dict[str, list] | None, VenueStrengthForecaster]:
    model = VenueStrengthForecaster(config)
    teams_by_season = season_team_sets(matches)
    rows: list[dict] = []
    records = list(matches.itertuples(index=False))

    i = 0
    n = len(records)
    while i < n:
        day_date = records[i].match_date
        j = i + 1
        while j < n and records[j].match_date == day_date:
            j += 1
        day_records = records[i:j]
        season = str(day_records[0].season)
        model.start_season(season, teams_by_season[season])
        day_frame = matches.iloc[i:j]
        offset = 0
        for block in iter_prediction_blocks(day_frame):
            block_records = day_records[offset : offset + len(block)]
            offset += len(block)
            pending: list[tuple] = []
            for row in block_records:
                probs, home_pred, away_pred, _goal_diff = model.predict_match(
                    row.home_team, row.away_team
                )
                if bool(row.scored):
                    if pd.Timestamp(row.match_date) > CUTOFF_2026_27 and row.season == "2026/27":
                        raise RuntimeError("refusing to score a 2026/27 match after 12 October 2026")
                    outcome = int(
                        0 if row.home_score > row.away_score else 2 if row.home_score < row.away_score else 1
                    )
                    match_date = pd.Timestamp(row.match_date).date().isoformat()
                    if collect_predictions and row.season in score_seasons:
                        rows.append(
                            {
                                "season": row.season,
                                "match_date": match_date,
                                "home_team": row.home_team,
                                "away_team": row.away_team,
                                "home_score": int(row.home_score),
                                "away_score": int(row.away_score),
                                "outcome": outcome,
                                "p_home": float(probs[0]),
                                "p_draw": float(probs[1]),
                                "p_away": float(probs[2]),
                                "pred_home_goals": home_pred,
                                "pred_away_goals": away_pred,
                            }
                        )
                        if store is not None:
                            store["season"].append(row.season)
                            store["match_date"].append(match_date)
                            store["kickoff"].append(None if pd.isna(row.kickoff) else row.kickoff)
                            store["home_team"].append(row.home_team)
                            store["away_team"].append(row.away_team)
                            store["home_score"].append(int(row.home_score))
                            store["away_score"].append(int(row.away_score))
                            store["outcome"].append(["H", "D", "A"][outcome])
                            store["model"].append(MODEL_NAME)
                            store["p_home"].append(float(probs[0]))
                            store["p_draw"].append(float(probs[1]))
                            store["p_away"].append(float(probs[2]))
                            store["split"].append(split_name)
                            store["pred_home_goals"].append(home_pred)
                            store["pred_away_goals"].append(away_pred)
                    pending.append((row, home_pred, away_pred, outcome))
            for row, home_pred, away_pred, outcome in pending:
                model.observe_result(
                    row.home_team,
                    row.away_team,
                    int(row.home_score),
                    int(row.away_score),
                    home_pred,
                    away_pred,
                    outcome,
                )
        i = j
    return pd.DataFrame(rows), store, model


def outcome_codes(outcomes: pd.Series) -> np.ndarray:
    if pd.api.types.is_numeric_dtype(outcomes):
        return outcomes.to_numpy()
    mapped = outcomes.map({"H": 0, "D": 1, "A": 2})
    if mapped.isna().any():
        raise RuntimeError("outcomes must be 0/1/2 or H/D/A")
    return mapped.to_numpy()


def metrics_table(pred: pd.DataFrame, model: str, split: str) -> list[dict]:
    records = []
    overall = score_forecasts(
        pred[["p_home", "p_draw", "p_away"]].to_numpy(),
        outcome_codes(pred["outcome"]),
    )
    records.append({"model": model, "split": split, "season": "ALL", **overall})
    for season, group in pred.groupby("season"):
        scored = score_forecasts(
            group[["p_home", "p_draw", "p_away"]].to_numpy(),
            outcome_codes(group["outcome"]),
        )
        records.append({"model": model, "split": split, "season": season, **scored})
    return records


_WORKER_MATCHES: pd.DataFrame | None = None


def _init_worker(matches: pd.DataFrame) -> None:
    global _WORKER_MATCHES
    _WORKER_MATCHES = matches


def _evaluate_config(config: VenueStrengthConfig) -> dict:
    if _WORKER_MATCHES is None:
        raise RuntimeError("worker matches were not initialised")
    pred, _, _ = run_venue_strength(_WORKER_MATCHES, config, set(VALIDATION_SEASONS), "validation")
    metrics = score_forecasts(
        pred[["p_home", "p_draw", "p_away"]].to_numpy(),
        pred["outcome"].to_numpy(),
    )
    return {
        "learning_rate": config.learning_rate,
        "home_weight": config.home_weight,
        "away_weight": config.away_weight,
        "season_carry": config.season_carry,
        "mapping": config.mapping,
        **metrics,
    }


def select_config(matches: pd.DataFrame) -> tuple[VenueStrengthConfig, list[dict]]:
    grid = config_grid()
    print(f"tuning Venue Strength Ratings on {VALIDATION_SEASONS} ({len(grid)} configs)", flush=True)
    records: list[dict] = []
    best = grid[0]
    best_rps = float("inf")
    workers = min(4, max(1, (os_cpu_count())))
    with ProcessPoolExecutor(max_workers=workers, initializer=_init_worker, initargs=(matches,)) as pool:
        for i, record in enumerate(pool.map(_evaluate_config, grid, chunksize=4), start=1):
            records.append(record)
            if record["rps"] < best_rps:
                best_rps = record["rps"]
                best = VenueStrengthConfig(
                    learning_rate=record["learning_rate"],
                    home_weight=record["home_weight"],
                    away_weight=record["away_weight"],
                    season_carry=record["season_carry"],
                    mapping=record["mapping"],
                )
            if i % 48 == 0 or i == len(grid):
                print(
                    f"  {i}/{len(grid)} best RPS {best_rps:.5f} "
                    f"lr={best.learning_rate} home_w={best.home_weight} "
                    f"away_w={best.away_weight} carry={best.season_carry} map={best.mapping}",
                    flush=True,
                )
    return best, records


def os_cpu_count() -> int:
    import os

    return os.cpu_count() or 1


def load_results_only_test() -> pd.DataFrame:
    path = RESULTS_ONLY_DIR / "predictions.parquet"
    if not path.exists():
        raise FileNotFoundError(f"missing existing results-only predictions: {path}")
    pred = pd.read_parquet(path)
    test = pred[pred["split"] == "test"].copy()
    if test.empty:
        raise RuntimeError("results-only predictions contain no held-out rows")
    return test


def match_keys(frame: pd.DataFrame) -> set[tuple]:
    return set(
        zip(
            frame["season"],
            frame["match_date"].astype(str),
            frame["home_team"],
            frame["away_team"],
        )
    )


def write_markdown_report(
    metrics: pd.DataFrame,
    config: VenueStrengthConfig,
    path: Path,
) -> None:
    test = metrics[(metrics["split"] == "test") & (metrics["season"] == "ALL")].copy()
    test = test.sort_values("rps")
    vs = test[test["model"] == MODEL_NAME].iloc[0]
    dc = test[test["model"] == "dixon_coles"].iloc[0]
    beat_dc = bool(vs.rps < dc.rps)
    lines = [
        "# Venue Strength Ratings trial",
        "",
        "Walk-forward 1X2 forecasts from CC0 openfootball scores only.",
        "Venue Strength Ratings keep four ratings per team: home attack, home defence,",
        "away attack, and away defence. Attack is goals scored in that venue.",
        "Defence is goals conceded in that venue. This model is not GAP.",
        "",
        "## Protocol",
        "",
        f"- History used to start ratings: 1992/93 through {HISTORY_SEASONS_END}.",
        f"- Hyperparameters chosen on validation seasons: {', '.join(VALIDATION_SEASONS)}.",
        f"- Held-out test seasons: {', '.join(TEST_SEASONS)}.",
        "- 2026/27 is scored only through 12 October 2026 (60 matches). Later fixtures stay unscored.",
        "- No random split. Every model predicts all matches on a date before any result from that date is used.",
        "- Same-day rule: kick-off times are stored, and ratings are not updated from an earlier kick-off on the same date.",
        "- Dixon-Coles, Elo, and the frequency baseline are the existing results-only forecasts on the same held-out matches.",
        "",
        "## Rating rule",
        "",
        "- Predicted home goals = mean(home team's home attack, away team's away defence).",
        "- Predicted away goals = mean(away team's away attack, home team's home defence).",
        "- After the result, ratings move toward the observed goals and are floored at zero.",
        "- Returning teams carry ratings across seasons, shrunk toward the previous league mean.",
        "- Promoted teams start from the previous season's relegated-team average ratings.",
        "",
        "## Chosen hyperparameters",
        "",
        f"- Learning rate={config.learning_rate}, home weight={config.home_weight}, "
        f"away weight={config.away_weight}, season carry={config.season_carry}.",
        f"- Mapping from predicted goals to 1X2: {config.mapping}.",
        "",
        "## Held-out metrics",
        "",
        "Primary ranking metric: three-outcome RPS. Log loss is the second strictly proper score.",
        "Multiclass Brier is the mean of sum_k (p_k - o_k)^2 (range 0 to 2). Accuracy is reported but is a weak primary metric.",
        "",
        "| Model | n | Log loss | RPS | Brier | Accuracy |",
        "| --- | ---: | ---: | ---: | ---: | ---: |",
    ]
    display = {
        "venue_strength": "Venue Strength Ratings",
        "dixon_coles": "Dixon-Coles",
        "elo": "Elo",
        "frequency": "Frequency baseline",
    }
    for _, row in test.iterrows():
        lines.append(
            f"| {display.get(row.model, row.model)} | {int(row.n)} | {row.log_loss:.4f} | "
            f"{row.rps:.4f} | {row.brier:.4f} | {row.accuracy:.4f} |"
        )
    if beat_dc:
        comparison = (
            f"Venue Strength Ratings beat Dixon-Coles on held-out RPS "
            f"({vs.rps:.4f} vs {dc.rps:.4f} on {int(vs.n)} matches)."
        )
    else:
        comparison = (
            f"Venue Strength Ratings lose to Dixon-Coles on held-out RPS "
            f"({vs.rps:.4f} vs {dc.rps:.4f} on {int(vs.n)} matches)."
        )
    winner = test.iloc[0]
    lines.extend(
        [
            "",
            comparison,
            f"On the held-out seasons, **{display.get(winner.model, winner.model)}** has the lowest RPS "
            f"({winner.rps:.4f} on {int(winner.n)} matches).",
            "",
        ]
    )
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def main() -> int:
    if not FIXTURES_PATH.exists():
        print(f"missing fixture table: {FIXTURES_PATH}", file=sys.stderr)
        return 1

    fixtures = pd.read_parquet(FIXTURES_PATH)
    matches = prepare_matches(fixtures)
    late_scored = matches[
        (matches["season"] == "2026/27")
        & matches["scored"]
        & (matches["match_date"] > CUTOFF_2026_27)
    ]
    if not late_scored.empty:
        print("2026/27 scores after 12 October 2026 are present; refusing to train", file=sys.stderr)
        return 1

    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

    config, search = select_config(matches)
    print(
        f"selected learning_rate={config.learning_rate} home_weight={config.home_weight} "
        f"away_weight={config.away_weight} carry={config.season_carry} mapping={config.mapping}",
        flush=True,
    )

    store = {
        "season": [],
        "match_date": [],
        "kickoff": [],
        "home_team": [],
        "away_team": [],
        "home_score": [],
        "away_score": [],
        "outcome": [],
        "model": [],
        "p_home": [],
        "p_draw": [],
        "p_away": [],
        "split": [],
        "pred_home_goals": [],
        "pred_away_goals": [],
    }
    test_set = set(TEST_SEASONS)
    val_set = set(VALIDATION_SEASONS)

    print("scoring validation and held-out seasons", flush=True)
    val_pred, _, _ = run_venue_strength(matches, config, val_set, "validation")
    test_pred, store, fitted = run_venue_strength(matches, config, test_set, "test", store)

    existing = load_results_only_test()
    vs_keys = match_keys(test_pred)
    for model_name, group in existing.groupby("model"):
        other_keys = match_keys(group)
        if vs_keys != other_keys:
            raise RuntimeError(
                f"held-out match keys for Venue Strength Ratings do not match {model_name}"
            )
        if len(group) != len(test_pred):
            raise RuntimeError(f"sample size mismatch against {model_name}")

    metric_rows: list[dict] = []
    metric_rows.extend(metrics_table(val_pred, MODEL_NAME, "validation"))
    metric_rows.extend(metrics_table(test_pred, MODEL_NAME, "test"))
    for model_name, group in existing.groupby("model"):
        metric_rows.extend(metrics_table(group, str(model_name), "test"))
    metrics = pd.DataFrame(metric_rows)

    predictions = pd.DataFrame(store)
    assert_prediction_integrity(predictions, matches)
    if len(predictions) != 3100:
        raise RuntimeError(f"expected 3100 held-out predictions, got {len(predictions)}")

    last_season = str(matches.loc[matches["scored"], "season"].iloc[-1])
    ratings = ratings_frame(fitted.ratings, last_season)

    predictions.to_parquet(OUTPUT_DIR / "predictions.parquet", index=False)
    predictions.to_csv(OUTPUT_DIR / "predictions.csv", index=False)
    metrics.to_csv(OUTPUT_DIR / "metrics.csv", index=False)
    (OUTPUT_DIR / "metrics.json").write_text(metrics.to_json(orient="records", indent=2), encoding="utf-8")
    (OUTPUT_DIR / "hyperparameter_search.json").write_text(json.dumps(search, indent=2), encoding="utf-8")
    ratings.to_csv(OUTPUT_DIR / "final_ratings.csv", index=False)

    protocol = {
        "data": "engine/data/processed/premier_league_fixtures.parquet",
        "source": "openfootball/england CC0 scores downloaded at commit 00cad7f57d557747f29980b0879f358a9386b89b",
        "same_day_rule": "every match on a date is predicted before any result from that date is used",
        "history_seasons": f"1992/93 through {HISTORY_SEASONS_END}",
        "validation_seasons": VALIDATION_SEASONS,
        "test_seasons": TEST_SEASONS,
        "cutoff_2026_27": "2026-10-12",
        "model": "Venue Strength Ratings",
        "not_gap": True,
        "ratings": [
            "home_attack from goals scored at home",
            "home_defence from goals conceded at home",
            "away_attack from goals scored away",
            "away_defence from goals conceded away",
        ],
        "prediction": "home goals = mean(home home_attack, away away_defence); away goals = mean(away away_attack, home home_defence); written before the update",
        "learning_rate": config.learning_rate,
        "home_weight": config.home_weight,
        "away_weight": config.away_weight,
        "season_carry": config.season_carry,
        "mapping": config.mapping,
        "promoted_prior": "average ratings of teams present last season and absent this season",
        "comparison_models": ["dixon_coles", "elo", "frequency"],
        "comparison_source": "engine/outputs/results_only/predictions.parquet",
        "excluded_sources": [
            "football-data.co.uk",
            "StatsBomb",
            "FBref",
            "Understat",
            "odds",
            "xG",
        ],
    }
    (OUTPUT_DIR / "protocol.json").write_text(json.dumps(protocol, indent=2), encoding="utf-8")
    write_markdown_report(metrics, config, OUTPUT_DIR / "RESULTS.md")

    print("\nHeld-out metrics", flush=True)
    held_out = metrics[(metrics["split"] == "test") & (metrics["season"] == "ALL")]
    print(held_out.sort_values("rps").to_string(index=False), flush=True)
    print(f"\nwrote {OUTPUT_DIR}", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
