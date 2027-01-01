#!/usr/bin/env python3
"""Write the portfolio figures from held-out walk-forward predictions."""

from __future__ import annotations

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from metrics import rps_1x2
from paths import FIGURES_DIR, OUTPUT_DIR

MODEL_LABELS = {
    "dixon_coles": "Dixon-Coles",
    "venue_strength": "Venue Strength",
    "elo": "Elo",
    "frequency": "Frequency baseline",
}
MODEL_ORDER = ["dixon_coles", "venue_strength", "elo", "frequency"]
OUTCOME_CODE = {"H": 0, "D": 1, "A": 2}


def _held_out_predictions() -> pd.DataFrame:
    results_path = OUTPUT_DIR / "results_only" / "predictions.parquet"
    venue_path = OUTPUT_DIR / "venue_strength" / "predictions.parquet"
    if not results_path.exists() or not venue_path.exists():
        raise FileNotFoundError("held-out prediction files are missing; run the training scripts first")
    results = pd.read_parquet(results_path)
    venue = pd.read_parquet(venue_path)
    held = pd.concat(
        [
            results[results["split"] == "test"],
            venue[venue["split"] == "test"],
        ],
        ignore_index=True,
    )
    if held.empty:
        raise RuntimeError("no held-out predictions were found")
    return held


def _rps_by_season(held: pd.DataFrame) -> pd.DataFrame:
    rows = []
    for (model, season), group in held.groupby(["model", "season"]):
        outcomes = group["outcome"].map(OUTCOME_CODE).to_numpy()
        probs = group[["p_home", "p_draw", "p_away"]].to_numpy()
        rows.append({"model": model, "season": season, "rps": rps_1x2(probs, outcomes), "n": len(group)})
    return pd.DataFrame(rows)


def plot_rps_by_season(held: pd.DataFrame, path: Path) -> None:
    table = _rps_by_season(held)
    seasons = sorted(table["season"].unique())
    fig, ax = plt.subplots(figsize=(10.5, 5.2))
    x = np.arange(len(seasons))
    width = 0.18
    for i, model in enumerate(MODEL_ORDER):
        values = [
            float(table.loc[(table["model"] == model) & (table["season"] == season), "rps"].iloc[0])
            for season in seasons
        ]
        ax.bar(x + (i - 1.5) * width, values, width=width, label=MODEL_LABELS[model])
    ax.set_xticks(x)
    ax.set_xticklabels(seasons, rotation=40, ha="right")
    ax.set_ylabel("Ranked probability score (lower is better)")
    ax.set_xlabel("Held-out season")
    ax.set_title("Held-out RPS by model and season")
    ax.legend(frameon=False, ncol=2)
    ax.set_ylim(0.0, max(0.28, float(table["rps"].max()) + 0.02))
    fig.tight_layout()
    fig.savefig(path, dpi=140)
    plt.close(fig)


def plot_calibration(held: pd.DataFrame, path: Path) -> None:
    dixon = held[held["model"] == "dixon_coles"].copy()
    bins = np.linspace(0.0, 1.0, 11)
    dixon["bin"] = pd.cut(dixon["p_home"], bins=bins, include_lowest=True)
    grouped = dixon.groupby("bin", observed=False)
    centres = []
    observed = []
    counts = []
    for interval, group in grouped:
        if group.empty:
            continue
        centres.append(float(group["p_home"].mean()))
        observed.append(float((group["outcome"] == "H").mean()))
        counts.append(int(len(group)))

    fig, ax = plt.subplots(figsize=(6.4, 6.0))
    ax.plot([0, 1], [0, 1], linestyle="--", color="0.4", label="Perfect calibration")
    ax.plot(centres, observed, marker="o", label="Dixon-Coles home-win probability")
    for x, y, n in zip(centres, observed, counts, strict=True):
        ax.annotate(str(n), (x, y), textcoords="offset points", xytext=(4, 4), fontsize=8)
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.set_xlabel("Mean predicted home-win probability")
    ax.set_ylabel("Observed home-win frequency")
    ax.set_title("Dixon-Coles calibration on held-out matches")
    ax.legend(frameon=False, loc="upper left")
    fig.tight_layout()
    fig.savefig(path, dpi=140)
    plt.close(fig)


def plot_overall_rps(held: pd.DataFrame, path: Path) -> None:
    rows = []
    for model in MODEL_ORDER:
        group = held[held["model"] == model]
        outcomes = group["outcome"].map(OUTCOME_CODE).to_numpy()
        probs = group[["p_home", "p_draw", "p_away"]].to_numpy()
        rows.append((MODEL_LABELS[model], rps_1x2(probs, outcomes)))
    labels, values = zip(*rows, strict=True)
    fig, ax = plt.subplots(figsize=(7.2, 4.4))
    ax.barh(list(labels)[::-1], list(values)[::-1], color="#2f5d8c")
    ax.set_xlabel("Held-out ranked probability score (lower is better)")
    ax.set_title("Held-out RPS by model")
    for y, value in enumerate(list(values)[::-1]):
        ax.text(value + 0.001, y, f"{value:.4f}", va="center")
    ax.set_xlim(0, max(values) + 0.03)
    fig.tight_layout()
    fig.savefig(path, dpi=140)
    plt.close(fig)


def main() -> None:
    FIGURES_DIR.mkdir(parents=True, exist_ok=True)
    held = _held_out_predictions()
    plot_rps_by_season(held, FIGURES_DIR / "rps_by_model_season.png")
    plot_calibration(held, FIGURES_DIR / "calibration_dixon_coles.png")
    plot_overall_rps(held, FIGURES_DIR / "rps_by_model.png")
    print(f"wrote figures to {FIGURES_DIR}")


if __name__ == "__main__":
    main()
