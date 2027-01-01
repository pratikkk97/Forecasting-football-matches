#!/usr/bin/env python3
"""Walk-forward training and scoring of results-only Premier League models.

Uses only the CC0 openfootball fixture scores already stored under engine/data.
Does not download football-data.co.uk, StatsBomb, FBref, Understat, odds, or xG.
GAP ratings are not fit: they need performance statistics, not goals alone.
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd

from metrics import outcomes_from_scores, score_forecasts
from results_models import (
    DixonColesModel,
    EloConfig,
    EloRatings,
    FrequencyBaseline,
    OrdinalLogit,
    prepare_matches,
)

ENGINE_ROOT = Path(__file__).resolve().parents[1]
FIXTURES_PATH = ENGINE_ROOT / "data" / "processed" / "premier_league_fixtures.parquet"
OUTPUT_DIR = ENGINE_ROOT / "outputs" / "results_only"

HISTORY_SEASONS_END = "2014/15"
VALIDATION_SEASONS = ["2015/16", "2016/17", "2017/18"]
TEST_SEASONS = [
    "2018/19",
    "2019/20",
    "2020/21",
    "2021/22",
    "2022/23",
    "2023/24",
    "2024/25",
    "2025/26",
    "2026/27",
]
CUTOFF_2026_27 = pd.Timestamp("2026-10-12")

ELO_GRID = [
    EloConfig(k=k, home_advantage=ha, season_carry=carry, promoted_rating=promoted)
    for k in (12.0, 20.0, 28.0, 36.0)
    for ha in (40.0, 60.0, 80.0, 100.0)
    for carry in (0.70, 0.85, 1.00)
    for promoted in (1450.0, 1500.0)
]
DC_XI_GRID = [0.0, 0.0005, 0.0010, 0.0015, 0.0020, 0.0030, 0.0040, 0.0060]


def season_team_sets(matches: pd.DataFrame) -> dict[str, set[str]]:
    sets: dict[str, set[str]] = {}
    for season, group in matches.groupby("season"):
        sets[str(season)] = set(group["home_team"]).union(set(group["away_team"]))
    return sets


def iter_prediction_blocks(day_matches: pd.DataFrame) -> list[pd.DataFrame]:
    """Split a calendar day into leakage-safe prediction blocks.

    If every match that day has a kick-off time, later kick-offs may use earlier
    results from the same day. If any kick-off is missing, the whole day is one
    block: every match is predicted before any result from that day is used.
    """
    if bool(day_matches["has_kickoff"].all()):
        blocks = []
        for _, group in day_matches.groupby("kickoff_minutes", sort=True):
            blocks.append(group)
        return blocks
    return [day_matches]


def outcome_of_row(row: pd.Series) -> int:
    return int(outcomes_from_scores(np.array([row.home_score]), np.array([row.away_score]))[0])


def empty_prediction_store() -> dict[str, list]:
    return {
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
    }


def append_prediction(
    store: dict[str, list],
    row: pd.Series,
    model: str,
    probs: np.ndarray,
    split: str,
) -> None:
    store["season"].append(row.season)
    store["match_date"].append(pd.Timestamp(row.match_date).date().isoformat())
    store["kickoff"].append(None if pd.isna(row.kickoff) else row.kickoff)
    store["home_team"].append(row.home_team)
    store["away_team"].append(row.away_team)
    store["home_score"].append(int(row.home_score))
    store["away_score"].append(int(row.away_score))
    store["outcome"].append(["H", "D", "A"][outcome_of_row(row)])
    store["model"].append(model)
    store["p_home"].append(float(probs[0]))
    store["p_draw"].append(float(probs[1]))
    store["p_away"].append(float(probs[2]))
    store["split"].append(split)


def run_frequency(
    matches: pd.DataFrame,
    score_seasons: set[str],
    split_name: str,
    store: dict[str, list] | None = None,
) -> tuple[pd.DataFrame, dict[str, list] | None]:
    model = FrequencyBaseline()
    rows = []
    for _, day in matches.groupby("match_date", sort=True):
        for block in iter_prediction_blocks(day):
            pending_updates: list[int] = []
            for _, row in block.iterrows():
                if bool(row.scored) and row.season in score_seasons:
                    probs = model.predict()
                    outcome = outcome_of_row(row)
                    rows.append(
                        {
                            "season": row.season,
                            "outcome": outcome,
                            "p_home": probs[0],
                            "p_draw": probs[1],
                            "p_away": probs[2],
                        }
                    )
                    if store is not None:
                        append_prediction(store, row, "frequency", probs, split_name)
                if bool(row.scored):
                    pending_updates.append(outcome_of_row(row))
            for outcome in pending_updates:
                model.update(outcome)
    return pd.DataFrame(rows), store


def run_elo(
    matches: pd.DataFrame,
    config: EloConfig,
    score_seasons: set[str],
    split_name: str,
    store: dict[str, list] | None = None,
) -> tuple[pd.DataFrame, dict[str, list] | None, OrdinalLogit]:
    ratings = EloRatings(config)
    mapper = OrdinalLogit()
    history_x: list[float] = []
    history_y: list[int] = []
    teams_by_season = season_team_sets(matches)
    rows = []
    last_fit_season: str | None = None

    for _, day in matches.groupby("match_date", sort=True):
        season = str(day["season"].iloc[0])
        ratings.start_season_if_needed(season, teams_by_season[season])
        if season != last_fit_season:
            mapper.fit(np.array(history_x, dtype=float), np.array(history_y, dtype=int))
            last_fit_season = season
        for block in iter_prediction_blocks(day):
            pending: list[tuple[pd.Series, float, int]] = []
            for _, row in block.iterrows():
                elo_diff = ratings.elo_diff(row.home_team, row.away_team)
                if bool(row.scored):
                    outcome = outcome_of_row(row)
                    if row.season in score_seasons:
                        probs = mapper.predict_one(elo_diff)
                        rows.append(
                            {
                                "season": row.season,
                                "outcome": outcome,
                                "p_home": probs[0],
                                "p_draw": probs[1],
                                "p_away": probs[2],
                            }
                        )
                        if store is not None:
                            append_prediction(store, row, "elo", probs, split_name)
                    pending.append((row, elo_diff, outcome))
            for row, elo_diff, outcome in pending:
                ratings.update(
                    row.home_team,
                    row.away_team,
                    int(row.home_score),
                    int(row.away_score),
                )
                history_x.append(elo_diff)
                history_y.append(outcome)
    mapper.fit(np.array(history_x, dtype=float), np.array(history_y, dtype=int))
    return pd.DataFrame(rows), store, mapper


def run_dixon_coles(
    matches: pd.DataFrame,
    xi: float,
    score_seasons: set[str],
    split_name: str,
    store: dict[str, list] | None = None,
    fit_log: list[dict] | None = None,
) -> pd.DataFrame:
    model = DixonColesModel(xi)
    rows = []
    scored = matches[matches["scored"]].copy()
    for match_date, day in matches.groupby("match_date", sort=True):
        day_score_rows = day[day["scored"] & day["season"].isin(score_seasons)]
        if day_score_rows.empty:
            continue
        history = scored[scored["match_date"] < match_date]
        extra_teams = set(day["home_team"]).union(set(day["away_team"]))
        fit = model.fit(history, pd.Timestamp(match_date), extra_teams)
        if fit_log is not None:
            fit_log.append(
                {
                    "match_date": pd.Timestamp(match_date).date().isoformat(),
                    "xi": xi,
                    "rho": fit.rho,
                    "home_advantage": fit.home_advantage,
                    "n_matches": fit.n_matches,
                    "success": fit.success,
                }
            )
        for _, row in day_score_rows.iterrows():
            if pd.Timestamp(row.match_date) > CUTOFF_2026_27 and row.season == "2026/27":
                raise RuntimeError("refusing to score a 2026/27 match after 12 October 2026")
            probs = model.predict_match(fit, row.home_team, row.away_team)
            outcome = outcome_of_row(row)
            rows.append(
                {
                    "season": row.season,
                    "outcome": outcome,
                    "p_home": probs[0],
                    "p_draw": probs[1],
                    "p_away": probs[2],
                }
            )
            if store is not None:
                append_prediction(store, row, "dixon_coles", probs, split_name)
    return pd.DataFrame(rows)


def metrics_table(pred: pd.DataFrame, model: str, split: str) -> list[dict]:
    records = []
    overall = score_forecasts(
        pred[["p_home", "p_draw", "p_away"]].to_numpy(),
        pred["outcome"].to_numpy(),
    )
    records.append({"model": model, "split": split, "season": "ALL", **overall})
    for season, group in pred.groupby("season"):
        scored = score_forecasts(
            group[["p_home", "p_draw", "p_away"]].to_numpy(),
            group["outcome"].to_numpy(),
        )
        records.append({"model": model, "split": split, "season": season, **scored})
    return records


def assert_prediction_integrity(predictions: pd.DataFrame, fixtures: pd.DataFrame) -> None:
    if predictions.empty:
        raise RuntimeError("no predictions were written")
    unscored_keys = set(
        zip(
            fixtures.loc[~fixtures["scored"], "season"],
            fixtures.loc[~fixtures["scored"], "match_date"].astype(str),
            fixtures.loc[~fixtures["scored"], "home_team"],
            fixtures.loc[~fixtures["scored"], "away_team"],
        )
    )
    pred_keys = set(
        zip(
            predictions["season"],
            predictions["match_date"],
            predictions["home_team"],
            predictions["away_team"],
        )
    )
    leaked = pred_keys.intersection(unscored_keys)
    if leaked:
        raise RuntimeError(f"predictions include unscored fixtures: {list(leaked)[:3]}")
    late = predictions[
        (predictions["season"] == "2026/27")
        & (pd.to_datetime(predictions["match_date"]) > CUTOFF_2026_27)
    ]
    if not late.empty:
        raise RuntimeError("predictions include 2026/27 matches after 12 October 2026")
    probs = predictions[["p_home", "p_draw", "p_away"]].to_numpy()
    if not np.allclose(probs.sum(axis=1), 1.0, atol=1e-6):
        raise RuntimeError("stored probabilities do not sum to 1")


def select_elo(matches: pd.DataFrame) -> tuple[EloConfig, list[dict]]:
    print(f"tuning Elo on {VALIDATION_SEASONS} ({len(ELO_GRID)} configs)", flush=True)
    records = []
    best_config = ELO_GRID[0]
    best_rps = float("inf")
    val_set = set(VALIDATION_SEASONS)
    for i, config in enumerate(ELO_GRID, start=1):
        pred, _, _ = run_elo(matches, config, val_set, "validation")
        metrics = score_forecasts(
            pred[["p_home", "p_draw", "p_away"]].to_numpy(),
            pred["outcome"].to_numpy(),
        )
        record = {
            "k": config.k,
            "home_advantage": config.home_advantage,
            "season_carry": config.season_carry,
            "promoted_rating": config.promoted_rating,
            **metrics,
        }
        records.append(record)
        if metrics["rps"] < best_rps:
            best_rps = metrics["rps"]
            best_config = config
        if i % 16 == 0 or i == len(ELO_GRID):
            print(
                f"  Elo {i}/{len(ELO_GRID)} best RPS {best_rps:.5f} "
                f"K={best_config.k} HA={best_config.home_advantage} "
                f"carry={best_config.season_carry} promoted={best_config.promoted_rating}",
                flush=True,
            )
    return best_config, records


def select_dixon_coles(matches: pd.DataFrame) -> tuple[float, list[dict]]:
    print(f"tuning Dixon-Coles xi on {VALIDATION_SEASONS}", flush=True)
    records = []
    best_xi = DC_XI_GRID[0]
    best_rps = float("inf")
    val_set = set(VALIDATION_SEASONS)
    for xi in DC_XI_GRID:
        pred = run_dixon_coles(matches, xi, val_set, "validation")
        metrics = score_forecasts(
            pred[["p_home", "p_draw", "p_away"]].to_numpy(),
            pred["outcome"].to_numpy(),
        )
        records.append({"xi": xi, **metrics})
        print(
            f"  xi={xi:.4f} n={metrics['n']} RPS={metrics['rps']:.5f} "
            f"log_loss={metrics['log_loss']:.5f}",
            flush=True,
        )
        if metrics["rps"] < best_rps:
            best_rps = metrics["rps"]
            best_xi = xi
    return best_xi, records


def write_markdown_report(
    metrics: pd.DataFrame,
    elo_config: EloConfig,
    dc_xi: float,
    path: Path,
) -> None:
    test = metrics[(metrics["split"] == "test") & (metrics["season"] == "ALL")].copy()
    test = test.sort_values("rps")
    lines = [
        "# Results-only Premier League model trial",
        "",
        "Walk-forward 1X2 forecasts from CC0 openfootball scores only.",
        "GAP was not fit: goals alone cannot identify GAP attacking-performance ratings.",
        "",
        "## Protocol",
        "",
        f"- History used to start ratings and frequencies: 1992/93 through {HISTORY_SEASONS_END}.",
        f"- Hyperparameters chosen on validation seasons: {', '.join(VALIDATION_SEASONS)}.",
        f"- Held-out test seasons: {', '.join(TEST_SEASONS)}.",
        "- 2026/27 is scored only through 12 October 2026 (60 matches). Later fixtures stay unscored.",
        "- No random split. A match is predicted from earlier results only.",
        "- Same-day leakage rule: if any kick-off that day is missing, the whole day is predicted before any of that day's results are used. If every kick-off is present, Elo and the frequency baseline update after each kick-off. Dixon-Coles is refit once per match date from earlier dates only.",
        "",
        "## Chosen hyperparameters",
        "",
        f"- Elo: K={elo_config.k}, home advantage={elo_config.home_advantage}, "
        f"season carry={elo_config.season_carry}, promoted rating={elo_config.promoted_rating}.",
        "- Elo mapped to 1X2 with an ordinal logit refit at each season start on earlier matches.",
        f"- Dixon-Coles: 8-year fitting window, time-decay xi={dc_xi} per day; rho and team strengths re-estimated at each match date from earlier scores. Clubs with no match in the window use a promoted-team prior.",
        "",
        "## Held-out metrics",
        "",
        "Primary ranking metric: three-outcome RPS. Log loss is the second strictly proper score.",
        "Multiclass Brier is the mean of sum_k (p_k - o_k)^2 (range 0 to 2). Accuracy is reported but is a weak primary metric.",
        "",
        "| Model | n | Log loss | RPS | Brier | Accuracy |",
        "| --- | ---: | ---: | ---: | ---: | ---: |",
    ]
    for _, row in test.iterrows():
        lines.append(
            f"| {row.model} | {int(row.n)} | {row.log_loss:.4f} | {row.rps:.4f} | "
            f"{row.brier:.4f} | {row.accuracy:.4f} |"
        )
    winner = test.iloc[0]
    lines.extend(
        [
            "",
            f"On the held-out seasons, **{winner.model}** has the lowest RPS "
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

    elo_config, elo_search = select_elo(matches)
    dc_xi, dc_search = select_dixon_coles(matches)
    print(
        f"selected Elo K={elo_config.k} HA={elo_config.home_advantage} "
        f"carry={elo_config.season_carry} promoted={elo_config.promoted_rating}",
        flush=True,
    )
    print(f"selected Dixon-Coles xi={dc_xi}", flush=True)

    store = empty_prediction_store()
    test_set = set(TEST_SEASONS)
    val_set = set(VALIDATION_SEASONS)

    print("scoring validation and held-out seasons", flush=True)
    freq_val, _ = run_frequency(matches, val_set, "validation")
    freq_test, store = run_frequency(matches, test_set, "test", store)
    elo_val, _, _ = run_elo(matches, elo_config, val_set, "validation")
    elo_test, store, _ = run_elo(matches, elo_config, test_set, "test", store)
    dc_fit_log: list[dict] = []
    dc_val = run_dixon_coles(matches, dc_xi, val_set, "validation")
    dc_test = run_dixon_coles(matches, dc_xi, test_set, "test", store, dc_fit_log)

    metric_rows: list[dict] = []
    metric_rows.extend(metrics_table(freq_val, "frequency", "validation"))
    metric_rows.extend(metrics_table(elo_val, "elo", "validation"))
    metric_rows.extend(metrics_table(dc_val, "dixon_coles", "validation"))
    metric_rows.extend(metrics_table(freq_test, "frequency", "test"))
    metric_rows.extend(metrics_table(elo_test, "elo", "test"))
    metric_rows.extend(metrics_table(dc_test, "dixon_coles", "test"))
    metrics = pd.DataFrame(metric_rows)

    predictions = pd.DataFrame(store)
    assert_prediction_integrity(predictions, matches)

    predictions_path = OUTPUT_DIR / "predictions.parquet"
    predictions_csv_path = OUTPUT_DIR / "predictions.csv"
    metrics_path = OUTPUT_DIR / "metrics.csv"
    metrics_json_path = OUTPUT_DIR / "metrics.json"
    search_path = OUTPUT_DIR / "hyperparameter_search.json"
    protocol_path = OUTPUT_DIR / "protocol.json"
    report_path = OUTPUT_DIR / "RESULTS.md"
    dc_log_path = OUTPUT_DIR / "dixon_coles_fits.csv"

    predictions.to_parquet(predictions_path, index=False)
    predictions.to_csv(predictions_csv_path, index=False)
    metrics.to_csv(metrics_path, index=False)
    metrics_json_path.write_text(metrics.to_json(orient="records", indent=2), encoding="utf-8")
    search_path.write_text(
        json.dumps({"elo": elo_search, "dixon_coles": dc_search}, indent=2),
        encoding="utf-8",
    )
    protocol = {
        "data": "engine/data/processed/premier_league_fixtures.parquet",
        "source": "openfootball/england CC0 scores already stored in engine/data",
        "history_seasons": f"1992/93 through {HISTORY_SEASONS_END}",
        "validation_seasons": VALIDATION_SEASONS,
        "test_seasons": TEST_SEASONS,
        "cutoff_2026_27": "2026-10-12",
        "elo": {
            "k": elo_config.k,
            "home_advantage": elo_config.home_advantage,
            "season_carry": elo_config.season_carry,
            "promoted_rating": elo_config.promoted_rating,
            "mapping": "ordinal logit on pre-match Elo difference, refit at each season start",
        },
        "dixon_coles": {
            "xi_per_day": dc_xi,
            "window_days": 365 * 8,
            "refit_cadence": "once per match date, using matches on earlier dates only",
            "promoted_prior": "mean attack and defence of teams present in the previous fit and absent from the current fitting window; fallback attack -0.20, defence 0.20",
            "small_sample_ridge": "teams with fewer than 20 window matches are shrunk toward the promoted prior; other teams are shrunk lightly toward the previous fit",
        },
        "frequency": "expanding historical home/draw/away rates from earlier scored matches",
        "gap": "not fit; GAP needs performance statistics, not goals alone",
        "excluded_sources": [
            "football-data.co.uk",
            "StatsBomb",
            "FBref",
            "Understat",
            "odds",
            "xG",
        ],
    }
    protocol_path.write_text(json.dumps(protocol, indent=2), encoding="utf-8")
    pd.DataFrame(dc_fit_log).to_csv(dc_log_path, index=False)
    write_markdown_report(metrics, elo_config, dc_xi, report_path)

    print("\nHeld-out metrics", flush=True)
    held_out = metrics[(metrics["split"] == "test") & (metrics["season"] == "ALL")]
    print(held_out.to_string(index=False), flush=True)
    print(f"\nwrote {predictions_path}", flush=True)
    print(f"wrote {metrics_path}", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
