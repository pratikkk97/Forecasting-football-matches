#!/usr/bin/env python3
"""Join Wikipedia 2026/27 Premier League scores onto the CC0 fixture table.

The Wikipedia results grid has home and away scores, not dates. Each score is
joined to the openfootball fixture list by home and away club. Existing CC0
scores are kept. Scores are never invented.

Wikipedia text is CC BY-SA 4.0. The cited revision is 1394442324.
"""

from __future__ import annotations

import json
import re
from datetime import datetime, timezone
from pathlib import Path

import pandas as pd

ENGINE_ROOT = Path(__file__).resolve().parents[1]
FIXTURES_PATH = ENGINE_ROOT / "data" / "processed" / "premier_league_fixtures.parquet"
WIKI_DIR = ENGINE_ROOT / "data" / "raw" / "wikipedia"
WIKI_TEXT_PATH = WIKI_DIR / "2026-27_Premier_League.wiki"
WIKI_MANIFEST_PATH = WIKI_DIR / "download_manifest.json"
JOIN_REPORT_PATH = ENGINE_ROOT / "outputs" / "app" / "wikipedia_join.json"
SOURCE_NOTE_PATH = ENGINE_ROOT / "SOURCE.md"

SEASON = "2026/27"
CUTOFF = pd.Timestamp("2026-10-12")
REVISION_ID = 1394442324
ARTICLE_URL = "https://en.wikipedia.org/wiki/2026%E2%80%9327_Premier_League"
REVISION_URL = "https://en.wikipedia.org/w/index.php?oldid=1394442324"
LICENCE = "CC BY-SA 4.0"
LICENCE_URL = "https://creativecommons.org/licenses/by-sa/4.0/"

WIKI_CODE_TO_TEAM = {
    "ARS": "Arsenal",
    "AVL": "Aston Villa",
    "BHA": "Brighton & Hove Albion",
    "BOU": "AFC Bournemouth",
    "BRE": "Brentford",
    "CHE": "Chelsea",
    "COV": "Coventry City",
    "CRY": "Crystal Palace",
    "EVE": "Everton",
    "FUL": "Fulham",
    "HUL": "Hull City",
    "IPS": "Ipswich Town",
    "LEE": "Leeds United",
    "LIV": "Liverpool",
    "MCI": "Manchester City",
    "MUN": "Manchester United",
    "NEW": "Newcastle United",
    "NFO": "Nottingham Forest",
    "SUN": "Sunderland",
    "TOT": "Tottenham Hotspur",
}

MATCH_RE = re.compile(r"\|match_([A-Z]{3})_([A-Z]{3})=(.*)")
SCORE_RE = re.compile(r"(\d+)\s*[–-]\s*(\d+)")


def parse_wikipedia_scores(wikitext: str) -> pd.DataFrame:
    rows = []
    for home_code, away_code, raw in MATCH_RE.findall(wikitext):
        if home_code not in WIKI_CODE_TO_TEAM or away_code not in WIKI_CODE_TO_TEAM:
            raise RuntimeError(f"unknown Wikipedia team code in match_{home_code}_{away_code}")
        score = SCORE_RE.search(raw)
        if score is None:
            continue
        rows.append(
            {
                "home_team": WIKI_CODE_TO_TEAM[home_code],
                "away_team": WIKI_CODE_TO_TEAM[away_code],
                "wiki_home_score": int(score.group(1)),
                "wiki_away_score": int(score.group(2)),
                "wiki_cell": raw.strip(),
            }
        )
    scores = pd.DataFrame(rows)
    if scores.empty:
        raise RuntimeError("no Wikipedia scores parsed")
    if scores.duplicated(["home_team", "away_team"]).any():
        raise RuntimeError("duplicate Wikipedia home-away scores")
    return scores


def apply_scores(fixtures: pd.DataFrame, wiki_scores: pd.DataFrame) -> tuple[pd.DataFrame, dict]:
    updated = fixtures.copy()
    if "score_source" not in updated.columns:
        updated["score_source"] = pd.NA
    if "score_licence" not in updated.columns:
        updated["score_licence"] = pd.NA

    season_mask = updated["season"] == SEASON
    season = updated.loc[season_mask].copy()
    joined = season.merge(wiki_scores, on=["home_team", "away_team"], how="left")
    if joined["wiki_home_score"].notna().sum() != len(wiki_scores):
        missing = wiki_scores.merge(
            season[["home_team", "away_team"]],
            on=["home_team", "away_team"],
            how="left",
            indicator=True,
        )
        raise RuntimeError(
            "Wikipedia scores did not all join to the fixture list: "
            + missing.loc[missing["_merge"] != "both", ["home_team", "away_team"]].to_string(index=False)
        )

    cc0_mask = joined["scored"] & (pd.to_datetime(joined["match_date"]) <= CUTOFF)
    mismatch = joined.loc[
        cc0_mask
        & joined["wiki_home_score"].notna()
        & (
            (joined["home_score"] != joined["wiki_home_score"])
            | (joined["away_score"] != joined["wiki_away_score"])
        )
    ]
    if not mismatch.empty:
        raise RuntimeError(
            "Wikipedia scores disagree with existing CC0 scores; CC0 scores were kept and ingest stopped:\n"
            + mismatch[
                ["match_date", "home_team", "away_team", "home_score", "away_score", "wiki_home_score", "wiki_away_score"]
            ].to_string(index=False)
        )

    cc0_season = season_mask & updated["scored"] & (pd.to_datetime(updated["match_date"]) <= CUTOFF)
    updated.loc[cc0_season, "score_source"] = "openfootball"
    updated.loc[cc0_season, "score_licence"] = "CC0-1.0"
    earlier = updated["season"] != SEASON
    updated.loc[earlier & updated["scored"], "score_source"] = "openfootball"
    updated.loc[earlier & updated["scored"], "score_licence"] = "CC0-1.0"

    added = 0
    for idx, row in joined.iterrows():
        if pd.Timestamp(row.match_date) <= CUTOFF or pd.isna(row.wiki_home_score):
            continue
        if bool(row.scored) and str(row.get("score_source", "")) == "openfootball":
            continue
        fixture_idx = season.index[idx]
        updated.at[fixture_idx, "home_score"] = int(row.wiki_home_score)
        updated.at[fixture_idx, "away_score"] = int(row.wiki_away_score)
        updated.at[fixture_idx, "scored"] = True
        updated.at[fixture_idx, "score_source"] = "wikipedia"
        updated.at[fixture_idx, "score_licence"] = LICENCE
        added += 1

    season_after = updated[updated["season"] == SEASON]
    report = {
        "wikipedia_revision": REVISION_ID,
        "wikipedia_scores_parsed": int(len(wiki_scores)),
        "cc0_scores_kept": int(((season_after["score_source"] == "openfootball") & season_after["scored"]).sum()),
        "wikipedia_scores_added": added,
        "scored_2026_27": int(season_after["scored"].sum()),
        "unscored_2026_27": int((~season_after["scored"]).sum()),
        "latest_scored_date": pd.Timestamp(season_after.loc[season_after["scored"], "match_date"].max())
        .date()
        .isoformat(),
        "cc0_wikipedia_mismatches": 0,
        "leeds_everton": season_after.loc[
            (season_after["home_team"] == "Leeds United") & (season_after["away_team"] == "Everton"),
            ["match_date", "home_score", "away_score", "score_source"],
        ]
        .astype({"match_date": str})
        .to_dict(orient="records"),
    }
    return updated, report


def write_source_note(fixtures: pd.DataFrame, report: dict) -> None:
    seasons = (
        fixtures.groupby("season", sort=True)
        .agg(matches=("season", "size"), scored=("scored", "sum"))
        .reset_index()
    )
    season_lines = "\n".join(
        f"- {row.season}: {int(row.matches)} fixtures, {int(row.scored)} scored"
        for row in seasons.itertuples(index=False)
    )
    season_2026 = fixtures[fixtures["season"] == SEASON]
    note = f"""# Source note: Premier League fixture table

- Fixture list and historical scores: [openfootball/england](https://github.com/openfootball/england), CC0 1.0
- Download time (UTC): 2027-01-01T17:32:20Z
- Source ref: `master` at commit `00cad7f57d557747f29980b0879f358a9386b89b`
- Raw files: `data/raw/openfootball/england/` (bytes stored unchanged)
- Later 2026/27 scores: [2026–27 Premier League]({ARTICLE_URL}), revision [{REVISION_ID}]({REVISION_URL}), {LICENCE} ({LICENCE_URL})
- Wikipedia raw extract: `data/raw/wikipedia/2026-27_Premier_League.wiki`
- Analytical table: `data/processed/premier_league_fixtures.parquet`
- Team-name map: `data/processed/team_name_map.parquet` and `data/processed/team_name_map.csv`

The Wikipedia results grid has scores but not dates. Each Wikipedia score was joined to the CC0 fixture list by home and away club. Existing CC0 scores were kept. No scores were invented.

Added Wikipedia scores are CC BY-SA 4.0. Attribution: Wikipedia contributors, “2026–27 Premier League”, revision {REVISION_ID}. Share-alike applies to adapted Wikipedia material.

## Loaded seasons

{season_lines}

Total fixtures: {len(fixtures)}
2026/27 scored rows: {int(season_2026["scored"].sum())}
2026/27 unscored rows: {int((~season_2026["scored"]).sum())}
2026/27 scores added from Wikipedia: {report["wikipedia_scores_added"]}
Latest scored 2026/27 date: {report["latest_scored_date"]}
"""
    SOURCE_NOTE_PATH.write_text(note, encoding="utf-8")


def main() -> None:
    if not WIKI_TEXT_PATH.exists():
        raise FileNotFoundError(f"missing Wikipedia extract {WIKI_TEXT_PATH}")
    if not WIKI_MANIFEST_PATH.exists():
        raise FileNotFoundError(f"missing Wikipedia manifest {WIKI_MANIFEST_PATH}")
    manifest = json.loads(WIKI_MANIFEST_PATH.read_text(encoding="utf-8"))
    if int(manifest["revision_id"]) != REVISION_ID:
        raise RuntimeError(f"expected Wikipedia revision {REVISION_ID}, found {manifest['revision_id']}")

    wiki_scores = parse_wikipedia_scores(WIKI_TEXT_PATH.read_text(encoding="utf-8"))
    fixtures = pd.read_parquet(FIXTURES_PATH)
    updated, report = apply_scores(fixtures, wiki_scores)
    for col in ["home_score", "away_score", "ht_home_score", "ht_away_score"]:
        updated[col] = updated[col].astype("Int64")
    updated.to_parquet(FIXTURES_PATH, index=False)
    write_source_note(updated, report)
    JOIN_REPORT_PATH.parent.mkdir(parents=True, exist_ok=True)
    report["joined_at_utc"] = datetime.now(timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")
    JOIN_REPORT_PATH.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(report, indent=2))
    print(f"wrote {FIXTURES_PATH}")
    print(f"wrote {SOURCE_NOTE_PATH}")
    print(f"wrote {JOIN_REPORT_PATH}")


if __name__ == "__main__":
    main()
