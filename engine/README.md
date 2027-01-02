# Premier League forecasting engine

This directory contains the modern walk-forward engine. It downloads CC0
Premier League scores from [openfootball/england](https://github.com/openfootball/england),
builds a chronological fixture table, and scores results-only 1X2 models.

The original 2022 GAP dissertation is in `GAP_model_AUG_2022v2/` and is a
separate piece of work. GAP ratings are not fitted here: goals alone cannot
identify attacking-performance ratings.

## Reproduce

From the repository root:

```bash
python3 -m pip install -r requirements.txt
python3 -m pip install -e .
football-forecast
```

The same pipeline can be run without installing the console script:

```bash
PYTHONPATH=engine/src python3 engine/src/reproduce.py
```

## Existing module interfaces

The modelling modules keep their original names so later work can still import
them with `PYTHONPATH=engine/src`:

- `download_openfootball.py`
- `parse_premier_league.py`
- `validate_fixtures.py`
- `metrics.py`
- `results_models.py`
- `venue_strength.py`
- `train_results_only.py`
- `train_venue_strength.py`

## Models

1. Expanding historical home/draw/away frequencies
2. Elo ratings mapped to 1X2 with an ordinal logit
3. Dixon-Coles goals model mapped to 1X2 from the score grid
4. Venue Strength Ratings: home/away attack and defence updated from goals

Validation is chronological walk-forward. Hyperparameters are chosen on
2015/16-2017/18. Held-out scores are 2018/19 through the scored 2026/27
matches on or before 12 October 2026. Every model predicts all matches on a
date before any result from that date is used. Kick-off times are stored and
are not used to update a model within the same day.

`pip install -e .` is the documented install. A non-editable `pip install .`
also works when the command is run from the repository root, or when
`FOOTBALL_FORECAST_ROOT` points at the clone. `football-forecast --help`
does not need the repository to be present.

Scores are never invented. A later local prediction app exists on another
branch and is intentionally not part of this engine snapshot.
