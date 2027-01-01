#!/usr/bin/env python3
"""Validate the Premier League fixture table for duplicate fixtures and missing teams."""

from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

ENGINE_ROOT = Path(__file__).resolve().parents[1]
FIXTURES_PATH = ENGINE_ROOT / "data" / "processed" / "premier_league_fixtures.parquet"
TEAM_MAP_PATH = ENGINE_ROOT / "data" / "processed" / "team_name_map.parquet"

EXPECTED_TEAMS = {
    "1992/93": 22,
    "1993/94": 22,
    "1994/95": 22,
}
DEFAULT_TEAMS = 20
CUTOFF = pd.Timestamp("2026-10-12")


def fail(message: str, errors: list[str]) -> None:
    errors.append(message)
    print(f"FAIL: {message}")


def main() -> int:
    errors: list[str] = []
    if not FIXTURES_PATH.exists():
        print(f"FAIL: missing fixture table {FIXTURES_PATH}")
        return 1

    fixtures = pd.read_parquet(FIXTURES_PATH)
    team_map = pd.read_parquet(TEAM_MAP_PATH) if TEAM_MAP_PATH.exists() else None

    required = [
        "season",
        "match_date",
        "kickoff",
        "home_team",
        "away_team",
        "home_team_source",
        "away_team_source",
        "home_score",
        "away_score",
        "scored",
        "unscored_in_source",
    ]
    missing_cols = [col for col in required if col not in fixtures.columns]
    if missing_cols:
        fail(f"missing columns: {missing_cols}", errors)

    # Missing teams: blank source or canonical names, or home == away.
    for col in ["home_team_source", "away_team_source", "home_team", "away_team"]:
        blank = fixtures[col].isna() | (fixtures[col].astype(str).str.strip() == "")
        if blank.any():
            fail(f"{int(blank.sum())} rows have missing {col}", errors)

    same_team = fixtures["home_team"].notna() & (fixtures["home_team"] == fixtures["away_team"])
    if same_team.any():
        fail(f"{int(same_team.sum())} rows have identical home and away teams", errors)

    unmapped = fixtures["home_team"].isna() | fixtures["away_team"].isna()
    if unmapped.any():
        fail(f"{int(unmapped.sum())} rows have unmapped team names", errors)

    if team_map is not None:
        unmapped_map = team_map["canonical_name"].isna() | (team_map["mapped"] == False)  # noqa: E712
        # Only source names that actually appear in the fixture table must map.
        used = set(fixtures["home_team_source"]).union(set(fixtures["away_team_source"]))
        used_unmapped = team_map[team_map["source_name"].isin(used) & unmapped_map]
        if not used_unmapped.empty:
            fail(
                "unmapped source names: " + ", ".join(used_unmapped["source_name"].tolist()),
                errors,
            )

    # Duplicate fixtures: same season, canonical home, canonical away.
    pair_dupes = fixtures.duplicated(["season", "home_team", "away_team"], keep=False)
    if pair_dupes.any():
        fail(f"{int(pair_dupes.sum())} rows are duplicate season home-away fixtures", errors)

    date_dupes = fixtures.duplicated(
        ["season", "match_date", "home_team", "away_team"], keep=False
    )
    if date_dupes.any():
        fail(f"{int(date_dupes.sum())} rows are duplicate dated fixtures", errors)

    # Each club should appear, and season club counts should match the league size.
    for season, group in fixtures.groupby("season"):
        teams = set(group["home_team"]).union(set(group["away_team"]))
        expected = EXPECTED_TEAMS.get(season, DEFAULT_TEAMS)
        if len(teams) != expected:
            fail(f"{season} has {len(teams)} teams, expected {expected}", errors)
        expected_matches = expected * (expected - 1)
        if len(group) != expected_matches:
            fail(
                f"{season} has {len(group)} fixtures, expected {expected_matches}",
                errors,
            )

    season_2026 = fixtures[fixtures["season"] == "2026/27"]
    if season_2026.empty:
        fail("2026/27 season is missing", errors)
    else:
        after = season_2026["match_date"] > CUTOFF
        unflagged_after = after & ~season_2026["unscored_in_source"]
        if unflagged_after.any():
            fail(
                f"{int(unflagged_after.sum())} 2026/27 rows after 12 October 2026 are not flagged unscored in the CC0 source",
                errors,
            )
        later_scored = after & season_2026["scored"]
        if later_scored.any():
            if "score_source" not in season_2026.columns:
                fail("later 2026/27 scores are present without a score_source column", errors)
            else:
                bad_source = later_scored & (season_2026["score_source"] != "wikipedia")
                if bad_source.any():
                    fail(
                        f"{int(bad_source.sum())} scored 2026/27 rows after 12 October 2026 are not marked as Wikipedia scores",
                        errors,
                    )
        invented = (~season_2026["scored"]) & (
            season_2026["home_score"].notna() | season_2026["away_score"].notna()
        )
        if invented.any():
            fail(
                f"{int(invented.sum())} unscored 2026/27 rows have scores filled in",
                errors,
            )
        scored_without_source_score = season_2026["scored"] & (
            season_2026["home_score"].isna() | season_2026["away_score"].isna()
        )
        if scored_without_source_score.any():
            fail(
                f"{int(scored_without_source_score.sum())} scored 2026/27 rows are missing scores",
                errors,
            )

    scored_missing = fixtures["scored"] & (
        fixtures["home_score"].isna() | fixtures["away_score"].isna()
    )
    if scored_missing.any():
        fail(f"{int(scored_missing.sum())} scored rows are missing a full-time score", errors)

    print(f"rows: {len(fixtures)}")
    print(f"seasons: {fixtures['season'].nunique()}")
    print(
        "2026/27 unscored: "
        f"{int(((fixtures['season'] == '2026/27') & fixtures['unscored_in_source']).sum())}"
    )
    if errors:
        print(f"validation: FAILED ({len(errors)} checks)")
        return 1
    print("validation: PASSED")
    print("duplicate fixtures: none")
    print("missing teams: none")
    return 0


if __name__ == "__main__":
    sys.exit(main())
