#!/usr/bin/env python3
"""Parse openfootball/england Premier League files into a chronological fixture table."""

from __future__ import annotations

import json
import re
from datetime import date
from pathlib import Path

import pandas as pd

from team_names import TEAM_NAME_MAP, canonical_team_name

ENGINE_ROOT = Path(__file__).resolve().parents[1]
RAW_ROOT = ENGINE_ROOT / "data" / "raw" / "openfootball" / "england"
MANIFEST_PATH = ENGINE_ROOT / "data" / "raw" / "openfootball" / "download_manifest.json"
PROCESSED_DIR = ENGINE_ROOT / "data" / "processed"
FIXTURES_PATH = PROCESSED_DIR / "premier_league_fixtures.parquet"
TEAM_MAP_PATH = PROCESSED_DIR / "team_name_map.parquet"
TEAM_MAP_CSV_PATH = PROCESSED_DIR / "team_name_map.csv"
SOURCE_NOTE_PATH = ENGINE_ROOT / "SOURCE.md"

CUTOFF_2026_27 = date(2026, 10, 12)

MONTHS = {
    "Jan": 1,
    "Feb": 2,
    "Mar": 3,
    "Apr": 4,
    "May": 5,
    "Jun": 6,
    "Jul": 7,
    "Aug": 8,
    "Sep": 9,
    "Oct": 10,
    "Nov": 11,
    "Dec": 12,
}

DATE_RE = re.compile(
    r"^(?:Mon|Tue|Wed|Thu|Fri|Sat|Sun)\s+"
    r"([A-Z][a-z]{2})\s+(\d{1,2})(?:\s+(\d{4}))?\s*$"
)
V_RE = re.compile(
    r"^(?:(\d{1,2}:\d{2})\s+)?"
    r"(.+?)\s+v\s+(.+?)"
    r"(?:\s+(\d+)\s*-\s*(\d+)(?:\s+\((\d+)\s*-\s*(\d+)\))?)?\s*$"
)
SCORE_RE = re.compile(
    r"^(?:(\d{1,2}:\d{2})\s+)?"
    r"(.+?)\s+(\d+)\s*-\s*(\d+)"
    r"(?:\s+\((\d+)\s*-\s*(\d+)\))?\s+"
    r"(.+?)\s*$"
)
SCORER_CONTINUATION_RE = re.compile(r".*'\s*(?:\([^)]*\))?\)\s*$")


def season_label(folder: str) -> tuple[str, int, int]:
    start_s, end_s = folder.split("-")
    start_year = int(start_s)
    end_year = start_year + 1
    return f"{start_year}/{end_s}", start_year, end_year


def discover_season_files() -> list[tuple[str, Path]]:
    files: list[tuple[str, Path]] = []
    for path in sorted(RAW_ROOT.glob("archive/1990s/*/1-premierleague.txt")):
        files.append((path.parent.name, path))
    for path in sorted(RAW_ROOT.glob("20*/1-premierleague.txt")):
        files.append((path.parent.name, path))
    if not files:
        raise FileNotFoundError(f"No Premier League source files under {RAW_ROOT}")
    return files


def parse_date_line(text: str, start_year: int, end_year: int) -> date | None:
    match = DATE_RE.match(text)
    if not match:
        return None
    month = MONTHS[match.group(1)]
    day = int(match.group(2))
    year_s = match.group(3)
    if year_s:
        year = int(year_s)
    else:
        # August-December belong to the opening year; January-July to the closing year.
        # 2019/20 ran into July 2020, so July must use the closing year.
        year = start_year if month >= 8 else end_year
    return date(year, month, day)


def parse_match_line(text: str) -> dict | None:
    if " v " in text:
        match = V_RE.match(text)
        if not match:
            return None
        kickoff, home, away, home_score, away_score, ht_home, ht_away = match.groups()
    else:
        match = SCORE_RE.match(text)
        if not match:
            return None
        kickoff, home, home_score, away_score, ht_home, ht_away, away = match.groups()
    return {
        "kickoff": kickoff,
        "home_team_source": home.strip(),
        "away_team_source": away.strip(),
        "home_score": int(home_score) if home_score is not None else None,
        "away_score": int(away_score) if away_score is not None else None,
        "ht_home_score": int(ht_home) if ht_home is not None else None,
        "ht_away_score": int(ht_away) if ht_away is not None else None,
    }


def parse_season_file(folder: str, path: Path) -> list[dict]:
    season, start_year, end_year = season_label(folder)
    current_date: date | None = None
    current_kickoff: str | None = None
    source_order = 0
    rows: list[dict] = []
    try:
        relpath = str(path.relative_to(RAW_ROOT))
    except ValueError:
        relpath = path.name

    for line_no, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        text = raw.strip()
        if not text:
            continue
        if text.startswith(("=", "#", "▪")):
            continue
        if text.startswith("(") or SCORER_CONTINUATION_RE.match(text):
            continue

        parsed_date = parse_date_line(text, start_year, end_year)
        if parsed_date is not None:
            current_date = parsed_date
            current_kickoff = None
            continue

        parsed = parse_match_line(text)
        if parsed is None:
            raise ValueError(f"Unparsed line {relpath}:{line_no}: {raw}")
        if current_date is None:
            raise ValueError(f"Match before any date {relpath}:{line_no}: {raw}")

        if parsed["kickoff"]:
            current_kickoff = parsed["kickoff"]
        kickoff = parsed["kickoff"] or current_kickoff

        home_source = parsed["home_team_source"]
        away_source = parsed["away_team_source"]
        home_score = parsed["home_score"]
        away_score = parsed["away_score"]
        has_score = home_score is not None and away_score is not None

        # 2026/27: flag every match after 12 October 2026 as unscored in this source.
        # Scores are kept only when the source file actually contains them.
        after_cutoff = season == "2026/27" and current_date > CUTOFF_2026_27
        unscored_in_source = (not has_score) or after_cutoff

        source_order += 1
        rows.append(
            {
                "season": season,
                "match_date": current_date,
                "kickoff": kickoff,
                "home_team_source": home_source,
                "away_team_source": away_source,
                "home_team": canonical_team_name(home_source),
                "away_team": canonical_team_name(away_source),
                "home_score": home_score,
                "away_score": away_score,
                "ht_home_score": parsed["ht_home_score"] if has_score else None,
                "ht_away_score": parsed["ht_away_score"] if has_score else None,
                "scored": has_score,
                "unscored_in_source": unscored_in_source,
                "after_2026_10_12": after_cutoff,
                "source_file": relpath,
                "source_line": line_no,
                "source_order": source_order,
            }
        )
    return rows


def write_team_map(fixtures: pd.DataFrame) -> pd.DataFrame:
    source_names = sorted(
        set(fixtures["home_team_source"]).union(set(fixtures["away_team_source"]))
    )
    rows = []
    for source_name in source_names:
        rows.append(
            {
                "source_name": source_name,
                "canonical_name": TEAM_NAME_MAP.get(source_name),
                "mapped": source_name in TEAM_NAME_MAP,
            }
        )
    # Keep the full dictionary as well, so unused aliases remain documented.
    known = {row["source_name"] for row in rows}
    for source_name, canonical in sorted(TEAM_NAME_MAP.items()):
        if source_name not in known:
            rows.append(
                {
                    "source_name": source_name,
                    "canonical_name": canonical,
                    "mapped": True,
                }
            )
    team_map = pd.DataFrame(rows).sort_values(["canonical_name", "source_name"], na_position="last")
    team_map.to_parquet(TEAM_MAP_PATH, index=False)
    team_map.to_csv(TEAM_MAP_CSV_PATH, index=False)
    return team_map


def write_source_note(manifest: dict, fixtures: pd.DataFrame) -> None:
    seasons = (
        fixtures.groupby("season", sort=True)
        .agg(matches=("season", "size"), scored=("scored", "sum"))
        .reset_index()
    )
    season_lines = "\n".join(
        f"- {row.season}: {int(row.matches)} fixtures, {int(row.scored)} scored"
        for row in seasons.itertuples(index=False)
    )
    unscored_2026 = int(
        ((fixtures["season"] == "2026/27") & fixtures["unscored_in_source"]).sum()
    )
    after_cutoff = int(
        ((fixtures["season"] == "2026/27") & fixtures["after_2026_10_12"]).sum()
    )
    note = f"""# Source note: Premier League fixture table

- Source: [openfootball/england](https://github.com/openfootball/england)
- Licence: CC0 1.0 Universal (`LICENSE.md` in the raw download)
- Download time (UTC): {manifest["downloaded_at_utc"]}
- Source ref: `{manifest["ref"]}` at commit `{manifest["commit_sha"]}`
- Raw files: `data/raw/openfootball/england/` (bytes stored unchanged)
- Analytical table: `data/processed/premier_league_fixtures.parquet`
- Team-name map: `data/processed/team_name_map.parquet` and `data/processed/team_name_map.csv`

Scores are taken only from the source files. No scores were invented.
For 2026/27, every match after 12 October 2026 is flagged unscored in this source.

## Loaded seasons

{season_lines}

Total fixtures: {len(fixtures)}
2026/27 unscored rows: {unscored_2026}
2026/27 rows after 12 October 2026: {after_cutoff}
"""
    SOURCE_NOTE_PATH.write_text(note, encoding="utf-8")


def main() -> None:
    if not MANIFEST_PATH.exists():
        raise FileNotFoundError(f"Missing download manifest: {MANIFEST_PATH}")
    manifest = json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))

    rows: list[dict] = []
    for folder, path in discover_season_files():
        season_rows = parse_season_file(folder, path)
        rows.extend(season_rows)
        scored = sum(1 for row in season_rows if row["scored"])
        print(f"{season_label(folder)[0]}: {len(season_rows)} fixtures, {scored} scored")

    fixtures = pd.DataFrame(rows)
    fixtures["match_date"] = pd.to_datetime(fixtures["match_date"])
    for col in ["home_score", "away_score", "ht_home_score", "ht_away_score"]:
        fixtures[col] = fixtures[col].astype("Int64")
    fixtures = fixtures.sort_values(
        ["match_date", "kickoff", "season", "source_order"],
        kind="mergesort",
        na_position="last",
    ).reset_index(drop=True)

    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)
    fixtures.to_parquet(FIXTURES_PATH, index=False)
    write_team_map(fixtures)
    write_source_note(manifest, fixtures)
    print(f"wrote {FIXTURES_PATH} ({len(fixtures)} rows)")
    print(f"wrote {TEAM_MAP_PATH}")
    print(f"wrote {TEAM_MAP_CSV_PATH}")
    print(f"wrote {SOURCE_NOTE_PATH}")


if __name__ == "__main__":
    main()
