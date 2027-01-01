# Premier League fixture engine

This directory holds a chronological Premier League fixture table built from
[openfootball/england](https://github.com/openfootball/england) (CC0), plus a
first results-only 1X2 model trial on those scores.

Original repository files on `main` (`GAP_model_AUG_2022v2/`, `README.md`,
`SUMMARY.md`, `Dissertation Abstract.pdf`) are left unchanged.

## Rebuild

```bash
python3 -m pip install -r engine/requirements.txt
python3 engine/src/download_openfootball.py
PYTHONPATH=engine/src python3 engine/src/parse_premier_league.py
PYTHONPATH=engine/src python3 engine/src/validate_fixtures.py
```

## Outputs

- `data/raw/openfootball/england/` — raw Football.TXT downloads, unchanged
- `data/processed/premier_league_fixtures.parquet` — season, date, kick-off, teams, scores where present
- `data/processed/team_name_map.parquet` and `team_name_map.csv` — source label to canonical club name
- `SOURCE.md` — source, licence, and download time

2026/27 matches after 12 October 2026 are unscored in the CC0 openfootball
source. Later scores may be joined from the cited Wikipedia article under
CC BY-SA 4.0. Scores are never invented.

## Results-only models

```bash
python3 -m pip install -r engine/requirements.txt
PYTHONPATH=engine/src python3 engine/src/train_results_only.py
```

The trial uses only the CC0 scores already stored in `engine/data`. It does not
download or train on football-data.co.uk, StatsBomb, FBref, Understat, odds, or
xG. GAP is not fit: goals alone cannot identify GAP ratings.

Models:

1. Expanding historical home/draw/away frequencies
2. Elo ratings mapped to 1X2 with an ordinal logit
3. Dixon-Coles goals model mapped to 1X2 from the score grid, with an 8-year window and time decay

Validation is chronological walk-forward. Hyperparameters are chosen on
2015/16-2017/18. Held-out scores are 2018/19 through the 60 scored 2026/27
matches on or before 12 October 2026.

Outputs are written to `outputs/results_only/`.

## Venue Strength Ratings

```bash
PYTHONPATH=engine/src python3 engine/src/train_venue_strength.py
```

Venue Strength Ratings keep four ratings per team: home attack, home defence,
away attack, and away defence. Attack is goals scored in that venue. Defence is
goals conceded in that venue. A match is predicted from the home team's home
ratings and the away team's away ratings, and the prediction is written before
the ratings are updated. This model is not GAP.

The same chronological protocol is used: history through 2014/15,
hyperparameters on 2015/16-2017/18, held-out test from 2018/19 through the 60
scored 2026/27 matches on or before 12 October 2026. Comparison scores for
Dixon-Coles, Elo, and the frequency baseline are the existing results-only
forecasts on the same matches.

Outputs are written to `outputs/venue_strength/`.

## Prediction app

```bash
python3 -m pip install -r engine/requirements.txt
PYTHONPATH=engine/src python3 engine/src/forecast_upcoming.py
PYTHONPATH=engine/src python3 engine/src/app.py --host 127.0.0.1 --port 8765
```

Then open `http://127.0.0.1:8765/`.

The app shows upcoming fixtures from the fixture table, Dixon-Coles home win,
draw, and away win probabilities from earlier scored matches only, scored
2026/27 matches, and the held-out comparison already computed for Dixon-Coles,
Venue Strength Ratings, Elo, and the frequency baseline. Dixon-Coles is the
current model because it had the best held-out RPS. Probabilities are labelled
as model output, not as certainties.

To add the cited Wikipedia scores:

```bash
PYTHONPATH=engine/src python3 engine/src/ingest_wikipedia_scores.py
PYTHONPATH=engine/src python3 engine/src/forecast_upcoming.py
```

The fixture list and scores through 12 October 2026 stay CC0 openfootball.
Later 2026/27 scores come from Wikipedia revision 1394442324 and are
CC BY-SA 4.0. The app attributes Wikipedia and notes that licence. Scores are
never invented.
