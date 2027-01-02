# Dissertation data

The 2022 MSc analysis used Wyscout match statistics. Wyscout (now part of Hudl)
treats those extracts as proprietary platform content. The original CSV files
are **not** shipped in the current working tree, and they have been removed from
rewritten branch history.

## Files the R script expects

Place legally obtained Wyscout extracts here, using the original file names:

```
GAP_model_AUG_2022v2/data/Brazil_new.csv
GAP_model_AUG_2022v2/data/Mexico_new.csv
GAP_model_AUG_2022v2/data/Colombia_new.csv
GAP_model_AUG_2022v2/data/England_new.csv
GAP_model_AUG_2022v2/data/Italy_new.csv
GAP_model_AUG_2022v2/data/Spain_new.csv
GAP_model_AUG_2022v2/data_all_modified.csv
```

`data_all_modified.csv` is a derived table used only for the historical-mean
MAE baseline. It is also Wyscout-derived and is not redistributed.

## How to obtain the data

Wyscout data are available only under a Wyscout / Hudl licence, typically
through a university, club, or commercial subscription. This repository cannot
provide a public download.

The modern Python engine does **not** use Wyscout. It downloads CC0 Premier
League scores from [openfootball/england](https://github.com/openfootball/england).

## Git history

All proprietary CSVs under `GAP_model_AUG_2022v2/`, plus the root-level
`Brazil_new.csv` from commit `98d5944`, have been removed from rewritten
branch history (`main` and every `cursor/*` branch tip). A fresh clone that
only fetches those branches cannot reach the files.

Closed pull-request refs (for example the heads of closed PRs #1 and #2),
other pre-rewrite SHAs, and GitHub caches can still hold or serve the old
blobs until GitHub Support purges them. Existing clones of that history may
still contain them.
