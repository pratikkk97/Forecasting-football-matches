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
when the script is run with `Rscript`. The scientific code is otherwise the
2022 analysis, including defects that were present then:

- In `get_initial_GAP_new.R`, a team that played last season starts with home
  defence equal to its own home attacking mean, and away defence equal to its
  own away attacking mean. The promoted-team branch calls `which()` with a
  second argument, which R ignores.
- Home and away outcome models are binary. Draw probability is the residual
  `1 - p_home - p_away`. The script reports separate binary RPS values, and
  the evaluation is in-sample.
- The model confidence set and `rankProbScore` steps are skipped when those
  functions or objects are unavailable.

Package requirements are listed in [DESCRIPTION](DESCRIPTION). The repository
licence is the root [`LICENSE`](../LICENSE) file.
