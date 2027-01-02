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

All proprietary Wyscout CSVs, including the root-level `Brazil_new.csv` from
commit `98d5944` and the dissertation extracts under `GAP_model_AUG_2022v2/`,
have been removed from rewritten branch history (`main` and every `cursor/*`
branch tip). A fresh clone that only fetches those branches cannot reach the
files.

Closed pull-request refs (for example the heads of closed PRs #1 and #2),
other pre-rewrite SHAs, and GitHub caches can still hold or serve the old
blobs until GitHub Support purges them. Anyone who already cloned that history
may still hold the files locally.

See `GAP_model_AUG_2022v2/DATA.md` for the file names the R script expects.

## Code licence

Source code is MIT-licensed. That licence does not cover third-party data.
