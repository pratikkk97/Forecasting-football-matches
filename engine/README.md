# Premier League fixture engine

First data component only. This directory holds a chronological Premier League
fixture table built from [openfootball/england](https://github.com/openfootball/england)
(CC0). It does not train a model.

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

2026/27 matches after 12 October 2026 are flagged unscored in this source.
Scores are never invented.
