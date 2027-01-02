# Forecasting football match outcomes

This repository holds two related pieces of work by Pratik Shetty. The first is his 2022 Loughborough MSc dissertation on Generalised Attacking Performance (GAP) ratings, supervised by Dr Daniel Read. The second is a modern Premier League forecasting engine that scores walk-forward 1X2 probabilities from public match results. Together they show both the original research question — whether predicted performance is more useful than goals alone — and a walk-forward evaluation pipeline that can be rerun from a fresh clone with `football-forecast`.

## What is interesting here

The dissertation asked whether GAP ratings built from attacking statistics such as xG, shots on target, smart passes and penalty-area touches can forecast match outcomes more reliably than goals. GAP needs those performance statistics, so the modern engine does not pretend to refit GAP on scores alone. Instead it builds a chronological Premier League fixture table from CC0 openfootball data and compares four results-only models under the same walk-forward protocol: a frequency baseline, Elo, Dixon-Coles, and Venue Strength Ratings. Venue Strength Ratings keep separate home and away attack and defence ratings, which is closer in spirit to the dissertation’s venue-specific GAP ratings, but the input is still goals.

## Headline results

These figures come from a walk-forward run of this repository on 1 January 2027, repeated the same day after every model was put on one information set. Hyperparameters were chosen on 2015/16–2017/18. The held-out set is 3,100 Premier League matches from 2018/19 through the 60 scored 2026/27 matches on or before 12 October 2026. Every model predicts all matches on a date before any result from that date is used. Kick-off times are stored, and they are not used to update a model within the same day.

Primary metric: three-outcome ranked probability score (RPS) on the ordered scale home win, draw, away win. Lower is better. Log loss is the second strictly proper score. Multiclass Brier is the mean of \(\sum_k (p_k - o_k)^2\) and ranges from 0 to 2. Accuracy is reported only as a secondary diagnostic.

| Model | n | Log loss | RPS | Brier | Accuracy |
| --- | ---: | ---: | ---: | ---: | ---: |
| Dixon-Coles | 3100 | 0.9732 | 0.2007 | 0.5778 | 0.5335 |
| Venue Strength Ratings | 3100 | 0.9776 | 0.2021 | 0.5811 | 0.5323 |
| Elo | 3100 | 0.9811 | 0.2032 | 0.5833 | 0.5335 |
| Frequency baseline | 3100 | 1.0724 | 0.2350 | 0.6490 | 0.4384 |

Dixon-Coles has the lowest held-out RPS. A paired bootstrap on the 3,100 held-out matches puts the Dixon-Coles advantage over Venue Strength Ratings at 0.00141 RPS, with a 95% interval from 0.00005 to 0.00276. The Venue Strength advantage over Elo is 0.00112 RPS, and its 95% interval from -0.00080 to 0.00302 includes zero, so that ranking is not distinguishable from noise on this sample. Both rating models beat the frequency baseline. The bootstrap uses seed 0 and 5,000 paired resamples of the held-out matches. The forecasts are in [`results/held_out_forecasts.csv`](results/held_out_forecasts.csv), and the intervals are in [`results/paired_rps_bootstrap.json`](results/paired_rps_bootstrap.json). `PYTHONPATH=engine/src python3 engine/src/bootstrap_held_out.py` recomputes them. On the validation seasons, Venue Strength Ratings had the lowest RPS, 0.1959, ahead of Elo at 0.1969 and Dixon-Coles at 0.1971. The held-out ranking is the one reported above. Compact copies of these scores are in [`results/held_out_metrics.csv`](results/held_out_metrics.csv). The validation search grids are in `engine/outputs/results_only/hyperparameter_search.json` and `engine/outputs/venue_strength/hyperparameter_search.json`.

![Held-out RPS by model](docs/figures/rps_by_model.png)

![Held-out RPS by model and season](docs/figures/rps_by_model_season.png)

![Dixon-Coles home-win calibration](docs/figures/calibration_dixon_coles.png)

The charts above are committed from that run. Regenerating them with `engine/src/plot_results.py` needs the held-out prediction files, which are written by the training scripts and are not committed.

## Architecture

```mermaid
flowchart LR
  A[openfootball/england CC0 files] --> B[Download pinned commit]
  B --> C[Parse chronological fixture table]
  C --> D[Validate seasons, teams and scores]
  D --> E[Walk-forward results-only models]
  D --> F[Walk-forward Venue Strength Ratings]
  E --> G[Held-out RPS, log loss, Brier]
  F --> G
  G --> H[README figures and compact metrics]
  I[2022 GAP dissertation R scripts] -.-> J[Licensed Wyscout extracts, not redistributed]
```

## Quickstart

Python 3.11 or later is required. The reproduce command downloads the pinned openfootball snapshot, rebuilds the fixture table, trains the models, and writes the figures. GitHub Actions runs lint and the unit tests. It does not rerun that full training pipeline.

```bash
python3 -m pip install -r requirements.txt
python3 -m pip install -e .
football-forecast
```

A non-editable install also works. `football-forecast --help` can run from another directory. The full reproduce command still needs the repository, either as the working directory or through `FOOTBALL_FORECAST_ROOT`:

```bash
python3 -m pip install .
FOOTBALL_FORECAST_ROOT=/path/to/Forecasting-football-matches football-forecast
```

The same pipeline can be run without the console script:

```bash
PYTHONPATH=engine/src python3 engine/src/reproduce.py
```

Unit tests do not download data:

```bash
python3 -m pip install -r requirements-dev.txt
python3 -m pytest
python3 -m ruff check engine/src tests
```

The original dissertation analysis is separate. It needs licensed Wyscout files, which are not shipped here. See [`GAP_model_AUG_2022v2/README.md`](GAP_model_AUG_2022v2/README.md).

```bash
Rscript GAP_model_AUG_2022v2/install_packages.R
Rscript GAP_model_AUG_2022v2/main.R
```

## Project structure

```
.
├── GAP_model_AUG_2022v2/     Original 2022 MSc analysis
├── engine/                   Modern Premier League forecasting engine
│   ├── src/                  Download, parse, models, training, plots
│   └── outputs/              Compact reports from the published run
├── tests/                    Unit tests for metrics, ratings and leakage
├── results/                  Compact held-out metrics
├── docs/figures/             Charts generated by the pipeline
├── docs/DATA.md              Data sources and licensing
├── Dissertation Abstract.pdf Original dissertation abstract
└── pyproject.toml            Pinned Python package metadata
```

## Original MSc work

`GAP_model_AUG_2022v2/` is labelled as the original dissertation code. `main.R` now resolves paths relative to that directory. The hard-coded OneDrive `setwd()` has been removed, and the CRAN packages are listed in `DESCRIPTION` and `install_packages.R`.

When the licensed Wyscout extracts were present locally, the original script was re-run on 1 January 2027. On the GAP-predicted home-win models, AICc selected xG + shots on target + smart passes + touches in the penalty area. That diagnostic is in-sample: the same matches are used to fit and score the regressions. Home and away probabilities come from separate binary models, and the draw probability is the residual `1 - p_home - p_away`. On that local rerun the residual draws stayed between 0 and 1, but the script scores three binary RPS values rather than one ordered three-outcome RPS. Those numbers are therefore not comparable with the engine’s held-out RPS. The original rating initialisation also has defects, which are listed in [`GAP_model_AUG_2022v2/README.md`](GAP_model_AUG_2022v2/README.md). The 2022 scientific code was left unchanged.

## Data licensing

Premier League scores used by the engine come from [openfootball/england](https://github.com/openfootball/england) and are dedicated to the public domain under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). The published run uses commit `00cad7f57d557747f29980b0879f358a9386b89b`. Please credit openfootball when reusing the scores.

Wyscout match statistics are proprietary. They are not in the working tree, and the proprietary CSVs (including root-level `Brazil_new.csv` from commit `98d5944` and the dissertation extracts under `GAP_model_AUG_2022v2/`) have been removed from rewritten branch history. Closed pull-request refs, other pre-rewrite SHAs, and GitHub caches may still hold those blobs until GitHub Support purges them. See [`docs/DATA.md`](docs/DATA.md).

## Limitations and next steps

- The engine uses Premier League scores only. It does not use xG, odds, or Wyscout event data.
- GAP is not refitted in Python, because goals alone cannot identify attacking-performance ratings.
- Venue Strength Ratings are a goals-based cousin of the dissertation ratings, not a reimplementation of GAP.
- 2026/27 is only partly scored in the pinned openfootball snapshot.
- Hyperparameter search is a grid on three validation seasons, not a nested seasonal refit of every modelling choice.
- The original R evaluation is in-sample and uses proprietary data.
- The original GAP initialisation sets an established team's defence ratings from that team's own attacking means. That 2022 code is preserved and documented rather than rewritten.

Useful next steps are a public xG source with a clear licence, a GAP refit once such data can be redistributed, and a calibration comparison across models. A local prediction app exists on another branch and is outside this snapshot.

## Author

**Pratik Shetty**  
MSc Sport Analytics & Technologies, Loughborough University  
Dissertation supervisor: Dr Daniel Read

## Licence

Code is released under the MIT licence. That licence does not cover third-party data. See [`LICENSE`](LICENSE).
