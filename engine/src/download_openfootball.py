#!/usr/bin/env python3
"""Download openfootball/england Premier League Football.TXT files unchanged."""

from __future__ import annotations

import hashlib
import json
import urllib.request
from datetime import datetime, timezone
from pathlib import Path

ENGINE_ROOT = Path(__file__).resolve().parents[1]
RAW_ROOT = ENGINE_ROOT / "data" / "raw" / "openfootball" / "england"
MANIFEST_PATH = ENGINE_ROOT / "data" / "raw" / "openfootball" / "download_manifest.json"

REPO = "openfootball/england"
REF = "master"
RAW_BASE = f"https://raw.githubusercontent.com/{REPO}/{REF}"
API_COMMIT = f"https://api.github.com/repos/{REPO}/commits/{REF}"

# Premier League seasons present in openfootball/england as of this build.
ARCHIVE_SEASONS = [
    "1992-93",
    "1993-94",
    "1994-95",
    "1995-96",
    "1996-97",
    "1997-98",
    "1998-99",
    "1999-00",
]
CURRENT_SEASONS = [f"{year}-{str(year + 1)[-2:]}" for year in range(2000, 2027)]

USER_AGENT = "Forecasting-football-matches-engine/0.1 (CC0 fixture ingest)"


def season_relpath(season_folder: str) -> str:
    if season_folder in ARCHIVE_SEASONS:
        return f"archive/1990s/{season_folder}/1-premierleague.txt"
    return f"{season_folder}/1-premierleague.txt"


def fetch_bytes(url: str) -> bytes:
    request = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
    with urllib.request.urlopen(request, timeout=60) as response:
        return response.read()


def fetch_commit_sha() -> str:
    payload = json.loads(fetch_bytes(API_COMMIT).decode("utf-8"))
    return payload["sha"]


def main() -> None:
    RAW_ROOT.mkdir(parents=True, exist_ok=True)
    downloaded_at = datetime.now(timezone.utc).replace(microsecond=0)
    commit_sha = fetch_commit_sha()

    files = []
    extra_paths = ["LICENSE.md"]
    relpaths = extra_paths + [season_relpath(season) for season in ARCHIVE_SEASONS + CURRENT_SEASONS]

    for relpath in relpaths:
        url = f"{RAW_BASE}/{relpath}"
        data = fetch_bytes(url)
        dest = RAW_ROOT / relpath
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_bytes(data)
        files.append(
            {
                "path": relpath,
                "url": url,
                "bytes": len(data),
                "sha256": hashlib.sha256(data).hexdigest(),
            }
        )
        print(f"saved {relpath} ({len(data)} bytes)")

    manifest = {
        "source": "openfootball/england",
        "source_url": f"https://github.com/{REPO}",
        "licence": "CC0-1.0",
        "licence_url": "https://creativecommons.org/publicdomain/zero/1.0/",
        "ref": REF,
        "commit_sha": commit_sha,
        "downloaded_at_utc": downloaded_at.isoformat().replace("+00:00", "Z"),
        "files": files,
    }
    MANIFEST_PATH.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    print(f"manifest {MANIFEST_PATH}")
    print(f"downloaded_at_utc {manifest['downloaded_at_utc']}")
    print(f"commit_sha {commit_sha}")


if __name__ == "__main__":
    main()
