# Original MSc dissertation (2022)

This directory is Pratik Shetty's Loughborough University MSc dissertation
analysis:

> Using the GAP rating to provide a more accurate prediction of the probability
> of a football match outcome

Supervisor: Dr Daniel Read.

The scripts estimate Generalised Attacking Performance (GAP) ratings from
Wyscout match statistics, then fit ordinal logistic and linear models for
match outcomes and goals. This is the original 2022 research code. The modern
walk-forward engine lives in `engine/` and does not replace this analysis.

## Running the analysis

Wyscout CSVs are proprietary and are not included. See [DATA.md](DATA.md).

```bash
Rscript GAP_model_AUG_2022v2/install_packages.R
# after placing the licensed Wyscout extracts listed in DATA.md:
Rscript GAP_model_AUG_2022v2/main.R
```

`main.R` now resolves paths relative to this directory. The original hard-coded
OneDrive `setwd()` has been removed. Interactive `view()` calls are skipped
when the script is run with `Rscript`.

Package requirements are listed in [DESCRIPTION](DESCRIPTION).
