
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tidyhte

<!-- badges: start -->

[![Lifecycle:
maturing](https://img.shields.io/badge/lifecycle-maturing-blue.svg)](https://lifecycle.r-lib.org/articles/stages.html#maturing)
[![lint](https://github.com/ddimmery/tidyhte/actions/workflows/lint.yaml/badge.svg)](https://github.com/ddimmery/tidyhte/actions/workflows/lint.yaml)
[![codecov](https://codecov.io/gh/ddimmery/tidyhte/branch/main/graph/badge.svg?token=AHT3X4S2KQ)](https://app.codecov.io/gh/ddimmery/tidyhte)
[![R-CMD-check](https://github.com/ddimmery/tidyhte/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ddimmery/tidyhte/actions/workflows/R-CMD-check.yaml)
[![CRAN
Status](https://www.r-pkg.org/badges/version/tidyhte)](https://cran.r-project.org/package=tidyhte)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/license/mit)
[![DOI](https://zenodo.org/badge/375330850.svg)](https://zenodo.org/badge/latestdoi/375330850)
[![JOSS](https://joss.theoj.org/papers/10.21105/joss.XXXXX/status.svg)](https://joss.theoj.org/papers/10.21105/joss.XXXXX)
[![](https://dcbadge.limes.pink/api/server/MrxjbHc3jD?style=flat)](https://discord.com/invite/MrxjbHc3jD)
<!-- badges: end -->

`tidyhte` provides tidy semantics for estimation of heterogeneous
treatment effects through the use of [Kennedy’s (2023) doubly-robust
learner](https://doi.org/10.1214/23-EJS2157).

The package includes comprehensive automated tests and continuous
integration across multiple platforms, ensuring reliability for
production research use.

## Why tidyhte?

While heterogeneous treatment effect estimation has become increasingly
important in applied research, existing tools often require substantial
statistical expertise to implement correctly. Researchers must navigate
complex decisions about cross-validation, model selection, and valid
inference. `tidyhte` addresses these challenges by:

1.  Implementing state-of-the-art doubly-robust methods with automatic
    cross-validation
2.  Using intuitive “recipe” semantics familiar to R users
3.  Scaling easily from single to multiple outcomes and moderators
4.  Providing built-in diagnostics for model quality
5.  Returning results in tidy formats for easy visualization

This makes modern HTE methods accessible to applied researchers who need
to understand treatment effect variation but may not be causal inference
and machine learning experts.

## Research Applications

`tidyhte` is designed to support research across multiple domains where
understanding treatment effect variation is crucial:

- **Clinical Trials**: Identify patient subgroups that benefit most from
  medical treatments
- **Policy Evaluation**: Understand which populations are most affected
  by policy interventions
- **Technology & A/B Testing**: Optimize product features for different
  user segments
- **Economics**: Study heterogeneous effects of economic policies across
  demographics
- **Education**: Evaluate differential impacts of educational
  interventions

## Getting Started

The best place to start for learning how to use `tidyhte` are the
vignettes which run through example analyses from start to finish:
`vignette("experimental_analysis")` and
`vignette("observational_analysis")`. There is also a writeup
summarizing the method and implementation in
`vignette("methodological_details")`, which includes a quasi-real world
example using the Palmer Penguins dataset.

### Minimal Example

For a quick start with default settings, simply use `basic_config()`:

``` r
library(tidyhte)

# Use all defaults - linear models for nuisance functions
results <- data |>
  attach_config(basic_config()) |>
  make_splits(user_id) |>
  produce_plugin_estimates(outcome, treatment, x1, x2, x3) |>
  construct_pseudo_outcomes(outcome, treatment) |>
  estimate_QoI(x1, x2)
```

### Model Selection Guide

When choosing machine learning algorithms for the ensemble, consider a
progression like the following based on your subject-matter expertise:

- **Start simple**: `"SL.glm"` (linear models) for initial exploration
- **Add interactions**: `"SL.glm.interaction"` when you expect treatment
  effects to vary with covariates
- **Regularization**: `"SL.glmnet"` for higher-dimensional data
  (e.g. many interactions, note `SL.glmnet.interaction`) or when
  overfitting is a concern
- **Flexible models**: `"SL.ranger"` (random forests) or `"SL.xgboost"`
  (gradient boosting) when relationships are complex

The SuperLearner ensemble will automatically weight these models. Start
with 2-3 algorithms and add complexity as needed. See
`SuperLearner::listWrappers()` for all available options. Adding any
`SL.*` learner requires the optional `SuperLearner` package; `tidyhte`
will offer to install it if it is missing.

# Installation

Install the released version of tidyhte from
[CRAN](https://CRAN.R-project.org):

``` r
install.packages("tidyhte")
```

Or install the development version from [GitHub](https://github.com/):

``` r
# install.packages("devtools")
devtools::install_github("ddimmery/tidyhte")
```

## Optional dependencies

The core estimation pipeline only depends on a small set of tidyverse
packages. Several features rely on optional packages which are only
loaded when used; `tidyhte` will prompt you to install them the first
time they are needed:

- `SuperLearner`: machine learning ensembles for the nuisance models
  (`SLEnsemble_cfg`, `add_*_model()`). Without it you can still use the
  default models of `basic_config()`, which are single base-R GLMs
  (`GLM_cfg`); anything that needs it (adding learners, non-linear
  variable importance) offers to install it in interactive sessions and
  errors otherwise.
- `vimp` and `quadprog`: non-linear variable importance (`add_vimp()`
  with the default `linear_only = FALSE`).
- `nprobust`: kernel-smoothed effect surfaces for continuous moderators
  (`add_moderator("KernelSmooth", ...)`).
- `quickblock`: stratified cross-validation splits (`make_splits()` with
  stratification covariates).
- `WeightedROC`: the `AUC` propensity-score diagnostic.
- `glmnet`: the `SL.glmnet` and `SL.glmnet.interaction` learners.

To install everything at once:

``` r
install.packages(c("SuperLearner", "vimp", "quadprog", "nprobust", "quickblock", "WeightedROC", "glmnet"))
```

# Setting up a configuration

To set up a simple configuration, it’s straightforward to use the Recipe
API. For complete examples with data, see
`vignette("experimental_analysis")` and
`vignette("observational_analysis")`.

``` r
library(tidyhte)
library(dplyr)

hte_cfg <- basic_config() |>
  add_propensity_score_model("SL.glmnet") |>
  add_outcome_model("SL.glmnet") |>
  add_effect_model("SL.glmnet") |>
  add_moderator("Stratified", "x1", "x2") |>
  add_moderator("KernelSmooth", "x3") |>
  add_vimp(sample_splitting = FALSE)
```

The `basic_config` includes a number of defaults: the treatment, outcome
and effect models are single base-R GLMs (`GLM_cfg`), whatever packages
are installed, and a warning is emitted when an analysis fits these
defaults. Adding a learner (as above) replaces that model with a
`SuperLearner` ensemble starting from a linear model (`"SL.glm"`).
Variable importance defaults to the linear-only estimator; `add_vimp()`
requests the non-linear estimator, which needs an effect-model ensemble.

# Running an Analysis

``` r
data <- data |>
  attach_config(hte_cfg) |>
  make_splits(userid, .num_splits = 12) |>
  produce_plugin_estimates(
    outcome_variable,
    treatment_variable,
    covariate1, covariate2, covariate3, covariate4, covariate5, covariate6
  ) |>
  construct_pseudo_outcomes(outcome_variable, treatment_variable)

results <- data |>
  estimate_QoI(covariate1, covariate2)
```

Getting information on estimated CATEs for a moderator not included
previously would just require rerunning the final line:

``` r
results <- data |>
  estimate_QoI(covariate3)
```

Replicating this on a new outcome would be as simple as running the
following, with no reconfiguration necessary.

``` r
results <- data |>
  attach_config(hte_cfg) |>
  produce_plugin_estimates(
    second_outcome_variable,
    treatment_variable,
    covariate1, covariate2, covariate3, covariate4, covariate5, covariate6
  ) |>
  construct_pseudo_outcomes(second_outcome_variable, treatment_variable) |>
  estimate_QoI(covariate1, covariate2)
```

This leads to the ability to easily chain together analyses across many
outcomes in an easy way:

``` r
library("foreach")

data <- data |>
  attach_config(hte_cfg) |>
  make_splits(userid, .num_splits = 12)

foreach(outcome_str = list_of_outcome_strs, .combine = "bind_rows") %do% {
  data |>
    produce_plugin_estimates(
      all_of(outcome_str),
      treatment_variable,
      covariate1, covariate2, covariate3, covariate4, covariate5, covariate6
    ) |>
    construct_pseudo_outcomes(all_of(outcome_str), treatment_variable) |>
    estimate_QoI(covariate1, covariate2) |>
    mutate(outcome = outcome_str)
}
```

Columns are chosen as in `dplyr::select()`: type their names directly, or, when the names are held in character vectors (as `outcome_str` is here), wrap them in `all_of()`. This works for every column argument, including sets of covariates and moderators (e.g. `estimate_QoI(all_of(moderator_strs))`).

The function `estimate_QoI` returns results in a tibble format which
makes it easy to manipulate or plot results.

## Performance Considerations

HTE estimation with cross-validation and ensemble machine learning can
be computationally intensive. Plan accordingly for larger datasets or
analyses with many outcomes.

Parallelism is not currently managed through the package directly, but
can be easily supported using a parallel backend with `foreach`:

``` r
library(doParallel)
registerDoParallel(cores = 4)

foreach(outcome_str = list_of_outcome_strs, .combine = "bind_rows") %dopar% {
  data |>
    produce_plugin_estimates(all_of(outcome_str), treatment, all_of(covariate_strs)) |>
    construct_pseudo_outcomes(all_of(outcome_str), treatment) |>
    estimate_QoI(all_of(moderator_strs)) |>
    mutate(outcome = outcome_str)
}
```

# Getting help

There are two main ways to get help:

## GitHub Issues

If you have a problem, feel free to [open an issue on
GitHub](https://github.com/ddimmery/tidyhte/issues/new/choose). Please
try to provide a [minimal reproducible
example](https://stackoverflow.com/help/minimal-reproducible-example).
If that isn’t possible, explain as clearly and simply why that is, along
with all of the relevant debugging steps you’ve already taken.

## Discord

Support for the package will also be provided in the Experimentation
Community Discord:
[![](https://dcbadge.limes.pink/api/server/MrxjbHc3jD?theme=clean&compact=true)](https://discord.com/invite/MrxjbHc3jD)

You are welcome to come in and get support for your usage in the
`tidyhte` channel. Keep in mind that everyone is volunteering their time
to help, so try to come prepared with the debugging steps you’ve already
taken.

## Code of Conduct

Please note that the tidyhte project is released with a [Contributor
Code of
Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
