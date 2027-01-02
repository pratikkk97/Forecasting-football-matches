# Data sources and licensing

## openfootball (used by the Python engine)

- Source: [openfootball/england](https://github.com/openfootball/england)
- Licence: [CC0 1.0 Universal](https://creativecommons.org/publicdomain/zero/1.0/)
- What is used: Premier League Football.TXT fixture and score files
- How it is obtained: `engine/src/download_openfootball.py` downloads a pinned
  commit. Raw files are not committed.

The openfootball project states that its schema, data, and scripts are
dedicated to the public domain. The downloaded `LICENSE.md` is the CC0 1.0
text. Please credit openfootball when reusing the scores.

The published results use commit
`00cad7f57d557747f29980b0879f358a9386b89b`.

## Wyscout (used only by the 2022 dissertation)

Wyscout match statistics are proprietary. The working tree does not ship the
original CSVs or the derived tables `data_all.csv`, `data_all_season.csv`, and
`data_all_modified.csv`.

Most of those paths under `GAP_model_AUG_2022v2/` were removed from rewritten
branch history. One extract remains reachable from the current branches: the
root-level `Brazil_new.csv` introduced in commit `98d5944` and later deleted
from the tree. Closed pull-request refs and other pre-rewrite SHAs can still
reach more of the old files. Anyone who already cloned that history may still
hold the files locally.

See `GAP_model_AUG_2022v2/DATA.md` for the file names the R script expects.

## Code licence

Source code is MIT-licensed. That licence does not cover third-party data.
