from datetime import date
from pathlib import Path

from parse_premier_league import parse_date_line, parse_match_line, parse_season_file
from team_names import canonical_team_name

SAMPLE = """= English Premier League 2018/19

▪ Matchday 1
Fri Aug 10
  20:00  Manchester United        2-1 (1-0)  Leicester City
Sat Aug 11
  12:30  Newcastle United         1-2 (1-2)  Tottenham Hotspur
         Fulham FC                0-2 (0-1)  Crystal Palace
Sun Aug 12
         Arsenal FC               v  Manchester City
"""


def test_canonical_team_names() -> None:
    assert canonical_team_name("Arsenal FC") == "Arsenal"
    assert canonical_team_name("Tottenham") == "Tottenham Hotspur"
    assert canonical_team_name("Unknown Athletic") is None


def test_parse_date_and_score_lines() -> None:
    assert parse_date_line("Fri Aug 10", 2018, 2019) == date(2018, 8, 10)
    assert parse_date_line("Sat Jan 12", 2018, 2019) == date(2019, 1, 12)
    scored = parse_match_line("20:00  Manchester United        2-1 (1-0)  Leicester City")
    assert scored is not None
    assert scored["home_score"] == 2
    assert scored["away_score"] == 1
    upcoming = parse_match_line("Arsenal FC               v  Manchester City")
    assert upcoming is not None
    assert upcoming["home_score"] is None


def test_parse_season_file_reads_scores_and_unscored_fixtures(tmp_path: Path) -> None:
    path = tmp_path / "1-premierleague.txt"
    path.write_text(SAMPLE, encoding="utf-8")
    rows = parse_season_file("2018-19", path)
    assert len(rows) == 4
    assert rows[0]["home_team"] == "Manchester United"
    assert rows[0]["scored"] is True
    assert rows[-1]["home_team"] == "Arsenal"
    assert rows[-1]["scored"] is False
    assert rows[-1]["home_score"] is None
