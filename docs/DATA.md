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

Wyscout match statistics are proprietary. The original CSVs and the derived
tables `data_all.csv`, `data_all_season.csv`, and `data_all_modified.csv` are
not in the working tree or in the rewritten history of the published branches.
A clone of a current branch does not contain those files.

GitHub may still retain commits from before the rewrite. It can serve them by
SHA, and the closed pull-request refs from before the rewrite can still reach
that history. Those commits are not part of the current branches. Anyone who
already cloned the old history may still hold the files locally.

See `GAP_model_AUG_2022v2/DATA.md` for the file names the R script expects.

## Code licence

Source code is MIT-licensed. That licence does not cover third-party data.
