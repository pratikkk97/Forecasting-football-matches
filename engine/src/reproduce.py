#!/usr/bin/env python3
"""Reproduce the Premier League walk-forward results from a fresh clone."""

from __future__ import annotations

import argparse
import json
import shutil
import sys
from pathlib import Path


def _write_summary() -> Path:
    import pandas as pd

    from paths import OUTPUT_DIR, RESULTS_DIR

    venue_metrics = pd.read_csv(OUTPUT_DIR / "venue_strength" / "metrics.csv")
    held = venue_metrics[(venue_metrics["split"] == "test") & (venue_metrics["season"] == "ALL")].copy()
    held = held.sort_values("rps")
    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    summary_path = RESULTS_DIR / "held_out_metrics.csv"
    held.to_csv(summary_path, index=False)
    payload = {
        "evaluation": {
            "competition": "English Premier League",
            "source": "openfootball/england CC0 scores",
            "split": "chronological walk-forward",
            "validation_seasons": ["2015/16", "2016/17", "2017/18"],
            "held_out_seasons": [
                "2018/19",
                "2019/20",
                "2020/21",
                "2021/22",
                "2022/23",
                "2023/24",
                "2024/25",
                "2025/26",
                "2026/27",
            ],
            "held_out_cutoff_2026_27": "2026-10-12",
            "primary_metric": "three-outcome ranked probability score (RPS)",
        },
        "held_out": held.to_dict(orient="records"),
    }
    (RESULTS_DIR / "held_out_metrics.json").write_text(
        json.dumps(payload, indent=2) + "\n", encoding="utf-8"
    )
    protocol_src = OUTPUT_DIR / "venue_strength" / "protocol.json"
    if protocol_src.exists():
        shutil.copyfile(protocol_src, RESULTS_DIR / "protocol.json")
    return summary_path


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Download CC0 openfootball scores and reproduce the walk-forward Premier League results."
    )
    parser.parse_args()

    from download_openfootball import main as download_main
    from parse_premier_league import main as parse_main
    from paths import FIGURES_DIR
    from plot_results import main as plot_main
    from train_results_only import main as train_results_main
    from train_venue_strength import main as train_venue_main
    from validate_fixtures import main as validate_main

    print("1/6 downloading openfootball Premier League files", flush=True)
    download_main()
    print("2/6 parsing the fixture table", flush=True)
    parse_main()
    print("3/6 validating fixtures", flush=True)
    status = validate_main()
    if status != 0:
        return status
    print("4/6 training results-only models", flush=True)
    status = train_results_main()
    if status != 0:
        return status
    print("5/6 training Venue Strength Ratings", flush=True)
    status = train_venue_main()
    if status != 0:
        return status
    print("6/6 writing figures and compact results", flush=True)
    plot_main()
    summary = _write_summary()
    from bootstrap_held_out import write_bootstrap

    bootstrap_path = write_bootstrap()
    print(f"wrote {summary}")
    print(f"wrote {bootstrap_path}")
    print(f"wrote figures under {FIGURES_DIR}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
