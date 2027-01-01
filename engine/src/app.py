#!/usr/bin/env python3
"""Small Premier League prediction app.

Serves upcoming fixtures, Dixon-Coles model probabilities, scored 2026/27
matches, and the held-out comparison already computed for Dixon-Coles, Venue
Strength Ratings, Elo, and the frequency baseline. Predictions are labelled as
model output. Wikipedia scores are attributed as CC BY-SA 4.0.
"""

from __future__ import annotations

import argparse
import html
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import urlparse

import pandas as pd

ENGINE_ROOT = Path(__file__).resolve().parents[1]
FIXTURES_PATH = ENGINE_ROOT / "data" / "processed" / "premier_league_fixtures.parquet"
PREDICTIONS_PATH = ENGINE_ROOT / "outputs" / "app" / "upcoming_predictions.csv"
META_PATH = ENGINE_ROOT / "outputs" / "app" / "forecast_meta.json"
FRESHNESS_PATH = ENGINE_ROOT / "outputs" / "app" / "score_freshness.json"
COMPARISON_PATH = ENGINE_ROOT / "outputs" / "venue_strength" / "metrics.csv"
STYLE_PATH = ENGINE_ROOT / "app" / "style.css"

SEASON = "2026/27"
CUTOFF = pd.Timestamp("2026-10-12")
WIKI_REVISION_URL = "https://en.wikipedia.org/w/index.php?oldid=1394442324"
WIKI_LICENCE_URL = "https://creativecommons.org/licenses/by-sa/4.0/"

MODEL_LABELS = {
    "dixon_coles": "Dixon-Coles",
    "Dixon-Coles": "Dixon-Coles",
    "venue_strength": "Venue Strength Ratings",
    "Venue Strength Ratings": "Venue Strength Ratings",
    "elo": "Elo",
    "Elo": "Elo",
    "frequency": "Frequency baseline",
    "Frequency baseline": "Frequency baseline",
}
MODEL_ORDER = [
    "Dixon-Coles",
    "Venue Strength Ratings",
    "Elo",
    "Frequency baseline",
]


def load_freshness() -> dict:
    if FRESHNESS_PATH.exists():
        return json.loads(FRESHNESS_PATH.read_text(encoding="utf-8"))
    return {
        "later_scores_used": False,
        "summary": "2026/27 fixtures after 12 October 2026 are unscored in the engine data.",
    }


def load_predictions() -> pd.DataFrame:
    if not PREDICTIONS_PATH.exists():
        raise FileNotFoundError(
            f"missing {PREDICTIONS_PATH}; run PYTHONPATH=engine/src python3 engine/src/forecast_upcoming.py"
        )
    frame = pd.read_csv(PREDICTIONS_PATH)
    frame["match_date"] = pd.to_datetime(frame["match_date"])
    return frame


def load_season_fixtures() -> pd.DataFrame:
    fixtures = pd.read_parquet(FIXTURES_PATH)
    season = fixtures[fixtures["season"] == SEASON].copy()
    season["match_date"] = pd.to_datetime(season["match_date"])
    return season.sort_values(["match_date", "kickoff"], kind="mergesort")


def load_comparison() -> pd.DataFrame:
    metrics = pd.read_csv(COMPARISON_PATH)
    held = metrics[(metrics["split"] == "test") & (metrics["season"] == "ALL")].copy()
    held["model_label"] = held["model"].map(lambda name: MODEL_LABELS.get(str(name), str(name)))
    held["order"] = held["model_label"].map(lambda name: MODEL_ORDER.index(name) if name in MODEL_ORDER else 99)
    return held.sort_values(["order", "rps"]).reset_index(drop=True)


def pct(value: float) -> str:
    return f"{100.0 * float(value):.1f}%"


def attribution_html() -> str:
    return (
        "<p>Fixture list and scores through 12 October 2026: "
        '<a href="https://github.com/openfootball/england">openfootball/england</a>, CC0 1.0. '
        "Later 2026/27 scores: Wikipedia contributors, "
        f'<a href="{WIKI_REVISION_URL}">2026–27 Premier League</a>, revision 1394442324, '
        f'<a href="{WIKI_LICENCE_URL}">CC BY-SA 4.0</a>. '
        "The added scores are CC BY-SA 4.0. Original dissertation files are not used.</p>"
    )


def layout(title: str, body: str, active: str) -> bytes:
    nav = []
    for href, label, key in (
        ("/", "Upcoming fixtures", "fixtures"),
        ("/results", "Scored matches", "results"),
        ("/unscored", "All unscored fixtures", "unscored"),
        ("/comparison", "Held-out comparison", "comparison"),
        ("/about", "About the model", "about"),
    ):
        cls = "active" if key == active else ""
        nav.append(f'<a class="{cls}" href="{href}">{html.escape(label)}</a>')
    page = f"""<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>{html.escape(title)}</title>
  <link rel="stylesheet" href="/style.css">
</head>
<body>
  <header>
    <p class="kicker">Premier League 2026/27</p>
    <h1>Match probability app</h1>
    <p class="lede">Dixon-Coles is the current model because it had the best held-out RPS. Every percentage on this site is model output, not a certainty.</p>
    <nav>{"".join(nav)}</nav>
  </header>
  <main>
    {body}
  </main>
  <footer>
    {attribution_html()}
  </footer>
</body>
</html>
"""
    return page.encode("utf-8")


def freshness_banner(freshness: dict) -> str:
    summary = html.escape(str(freshness.get("summary", "")))
    wiki = freshness.get("wikipedia_cc_by_sa")
    extra = ""
    if wiki:
        extra = f"<p>{html.escape(str(wiki))}</p>"
    return f'<section class="banner"><p>{summary}</p>{extra}</section>'


def fixture_table(rows: pd.DataFrame) -> str:
    if rows.empty:
        return "<p>No fixtures in this view.</p>"
    parts = [
        "<table>",
        "<thead><tr>"
        "<th>Date</th><th>Kick-off</th><th>Home</th><th>Away</th>"
        "<th>Home win</th><th>Draw</th><th>Away win</th>"
        "</tr></thead><tbody>",
    ]
    for _, row in rows.iterrows():
        kickoff = "" if pd.isna(row.kickoff) else str(row.kickoff)
        parts.append(
            "<tr>"
            f"<td>{html.escape(pd.Timestamp(row.match_date).date().isoformat())}</td>"
            f"<td>{html.escape(kickoff)}</td>"
            f"<td>{html.escape(str(row.home_team))}</td>"
            f"<td>{html.escape(str(row.away_team))}</td>"
            f"<td>{pct(row.p_home)}</td>"
            f"<td>{pct(row.p_draw)}</td>"
            f"<td>{pct(row.p_away)}</td>"
            "</tr>"
        )
    parts.append("</tbody></table>")
    parts.append(
        '<p class="note">Home win, draw, and away win columns are Dixon-Coles model output. They are not certainties, tips, or guaranteed results.</p>'
    )
    return "\n".join(parts)


def results_table(rows: pd.DataFrame) -> str:
    if rows.empty:
        return "<p>No scored matches in this view.</p>"
    parts = [
        "<table>",
        "<thead><tr>"
        "<th>Date</th><th>Kick-off</th><th>Home</th><th>Score</th><th>Away</th><th>Score source</th>"
        "</tr></thead><tbody>",
    ]
    for _, row in rows.iterrows():
        kickoff = "" if pd.isna(row.kickoff) else str(row.kickoff)
        source = str(row.score_source) if "score_source" in row and pd.notna(row.score_source) else ""
        licence = str(row.score_licence) if "score_licence" in row and pd.notna(row.score_licence) else ""
        source_label = f"{source} ({licence})" if licence else source
        parts.append(
            "<tr>"
            f"<td>{html.escape(pd.Timestamp(row.match_date).date().isoformat())}</td>"
            f"<td>{html.escape(kickoff)}</td>"
            f"<td>{html.escape(str(row.home_team))}</td>"
            f"<td>{int(row.home_score)}–{int(row.away_score)}</td>"
            f"<td>{html.escape(str(row.away_team))}</td>"
            f"<td>{html.escape(source_label)}</td>"
            "</tr>"
        )
    parts.append("</tbody></table>")
    return "\n".join(parts)


def page_fixtures(predictions: pd.DataFrame, freshness: dict, upcoming_only: bool) -> bytes:
    if upcoming_only:
        latest = predictions["history_last_date"].max() if "history_last_date" in predictions.columns else None
        rows = predictions.copy()
        if latest and not pd.isna(latest):
            rows = predictions[predictions["match_date"] > pd.Timestamp(latest)].copy()
        title = "Upcoming fixtures"
        intro = (
            "<p>Unscored fixtures after the latest scored match, taken from the fixture table. "
            "Each probability uses only scored matches on earlier dates.</p>"
        )
        active = "fixtures"
    else:
        rows = predictions.copy()
        title = "All unscored fixtures"
        intro = (
            "<p>Every 2026/27 fixture that is still unscored. "
            "Scores were added only where Wikipedia recorded a result that joined to the CC0 fixture list.</p>"
        )
        active = "unscored"
    body = (
        f"<h2>{html.escape(title)}</h2>"
        + freshness_banner(freshness)
        + intro
        + f"<p>{len(rows)} fixtures.</p>"
        + fixture_table(rows)
    )
    return layout(title, body, active)


def page_results(season: pd.DataFrame, freshness: dict) -> bytes:
    scored = season[season["scored"]].copy()
    later = scored[scored["match_date"] > CUTOFF].copy()
    body = (
        "<h2>Scored matches</h2>"
        + freshness_banner(freshness)
        + f"<p>{len(scored)} scored 2026/27 matches. "
        + f"{len(later)} of those are after 12 October 2026 and use Wikipedia CC BY-SA 4.0 scores joined to the CC0 fixture dates.</p>"
        + "<h3>Matches after 12 October 2026</h3>"
        + results_table(later)
        + "<h3>All scored 2026/27 matches</h3>"
        + results_table(scored)
    )
    return layout("Scored matches", body, "results")


def page_comparison(held: pd.DataFrame) -> bytes:
    parts = [
        "<h2>Held-out comparison</h2>",
        "<p>These scores were already computed on 3,100 held-out matches from 2018/19 through the 60 scored 2026/27 matches on or before 12 October 2026. Lower RPS, log loss, and Brier are better. Accuracy is reported but is a weak primary metric. This comparison was not recomputed after the later Wikipedia scores were added.</p>",
        "<table>",
        "<thead><tr><th>Model</th><th>n</th><th>RPS</th><th>Log loss</th><th>Brier</th><th>Accuracy</th></tr></thead><tbody>",
    ]
    best = held.loc[held["rps"].idxmin(), "model_label"]
    for _, row in held.iterrows():
        label = str(row.model_label)
        mark = " current" if label == best else ""
        current = " (current model)" if label == "Dixon-Coles" else ""
        parts.append(
            f'<tr class="{mark.strip()}">'
            f"<td>{html.escape(label + current)}</td>"
            f"<td>{int(row.n)}</td>"
            f"<td>{float(row.rps):.4f}</td>"
            f"<td>{float(row.log_loss):.4f}</td>"
            f"<td>{float(row.brier):.4f}</td>"
            f"<td>{float(row.accuracy):.4f}</td>"
            "</tr>"
        )
    parts.append("</tbody></table>")
    parts.append(
        "<p>Dixon-Coles is the current model because it had the best held-out RPS (0.2007). Venue Strength Ratings, Elo, and the frequency baseline are shown for comparison on the same matches.</p>"
    )
    return layout("Held-out comparison", "\n".join(parts), "comparison")


def page_about(meta: dict, freshness: dict) -> bytes:
    last_scored = html.escape(str(meta.get("last_scored_date", "unknown")))
    generated = html.escape(str(meta.get("generated_at_utc", "unknown")))
    n_scored = html.escape(str(meta.get("n_scored_2026_27", "unknown")))
    body = f"""
    <h2>About the model</h2>
    {freshness_banner(freshness)}
    <p>The current model is Dixon-Coles, a goals model mapped to home win, draw, and away win from the score grid. It is current because it had the best held-out ranked probability score among the models already compared.</p>
    <ul>
      <li>Fixture list and scores through 12 October 2026: CC0 openfootball results in <code>engine/data</code>.</li>
      <li>Later 2026/27 scores: Wikipedia revision 1394442324, CC BY-SA 4.0, joined to the CC0 fixture list.</li>
      <li>Scored 2026/27 matches: {n_scored}.</li>
      <li>Last scored 2026/27 match in that table: {last_scored}.</li>
      <li>Time decay: xi = 0.003 per day, 8-year fitting window.</li>
      <li>A fixture is predicted from scored matches on earlier dates only.</li>
      <li>Forecasts generated at {generated} UTC.</li>
    </ul>
    <p>The percentages are model output. They are not certainties. football-data.co.uk, Solio, ESPN, FBref, paid APIs, Understat, and scraped sites are not used.</p>
    """
    return layout("About the model", body, "about")


class AppHandler(BaseHTTPRequestHandler):
    predictions: pd.DataFrame
    comparison: pd.DataFrame
    freshness: dict
    meta: dict
    season: pd.DataFrame

    def log_message(self, format: str, *args) -> None:  # noqa: A003
        sys_stderr = __import__("sys").stderr
        sys_stderr.write("%s - %s\n" % (self.address_string(), format % args))

    def do_GET(self) -> None:  # noqa: N802
        parsed = urlparse(self.path)
        path = parsed.path
        if path == "/style.css":
            self._send(STYLE_PATH.read_bytes(), "text/css; charset=utf-8")
            return
        if path == "/":
            self._send(page_fixtures(self.predictions, self.freshness, upcoming_only=True), "text/html; charset=utf-8")
            return
        if path == "/results":
            self._send(page_results(self.season, self.freshness), "text/html; charset=utf-8")
            return
        if path == "/unscored":
            self._send(page_fixtures(self.predictions, self.freshness, upcoming_only=False), "text/html; charset=utf-8")
            return
        if path == "/comparison":
            self._send(page_comparison(self.comparison), "text/html; charset=utf-8")
            return
        if path == "/about":
            self._send(page_about(self.meta, self.freshness), "text/html; charset=utf-8")
            return
        if path == "/health":
            payload = json.dumps({"ok": True, "fixtures": int(len(self.predictions))}).encode("utf-8")
            self._send(payload, "application/json")
            return
        self._send(b"Not found", "text/plain; charset=utf-8", status=404)

    def _send(self, body: bytes, content_type: str, status: int = 200) -> None:
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Serve the Premier League prediction app")
    parser.add_argument("--host", default="127.0.0.1")
    parser.add_argument("--port", type=int, default=8765)
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    AppHandler.predictions = load_predictions()
    AppHandler.comparison = load_comparison()
    AppHandler.freshness = load_freshness()
    AppHandler.season = load_season_fixtures()
    AppHandler.meta = json.loads(META_PATH.read_text(encoding="utf-8")) if META_PATH.exists() else {}
    server = ThreadingHTTPServer((args.host, args.port), AppHandler)
    print(f"serving http://{args.host}:{args.port}", flush=True)
    server.serve_forever()


if __name__ == "__main__":
    main()
