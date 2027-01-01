# tidyhte (current)

* Columns are now chosen by tidy selection, as in `dplyr::select()`, in every user-facing
  function: `make_splits()`, `produce_plugin_estimates()`, `construct_pseudo_outcomes()` and
  `estimate_QoI()` (#13). Bare column names work as before. When column names are held in
  character vectors, wrap them in `all_of()`, e.g.
  `produce_plugin_estimates(data, all_of(outcome_name), treatment, all_of(covariate_names))`.
  Strings and selection helpers such as `starts_with()` are accepted too. Previously the
  programmatic forms were supported inconsistently: for example `.data[[name]]` worked for the
  outcome of `produce_plugin_estimates()` but not for its treatment, nor in
  `construct_pseudo_outcomes()` or `make_splits()`. See the "Selecting columns" section of
  `?produce_plugin_estimates`.
* `add_moderator()` now takes the names of moderators as strings or character vectors, e.g.
  `add_moderator(cfg, "Stratified", "x1", "x2")` or `add_moderator(cfg, "Stratified", mods)`.
  It only records names (there is no data to select from when a configuration is built), so
  this matches the rest of the recipe API. Unquoted names, e.g.
  `add_moderator(cfg, "Stratified", x1)`, are deprecated: they still work, with a warning.
* Fixed the multi-outcome `foreach` examples in the README, one of which passed an undefined
  `outcome` variable (#13); they now use `all_of()`.
* Fixed silently wrong predictions for character (and logical) covariates under cross-fitting
  (#12). Design matrices were built separately for every fold, so a fold lacking a level of a
  covariate was encoded differently from the data the model was fit on, and the predictors
  zero-filled the difference. Categorical covariates are now encoded once, with the levels found
  in the full data, for every training, held-out and PCATE counterfactual data set.
  `Model_data$new()` gains a `.xlev` argument (and an `xlevels` field) for this, and predicting
  from features which do not match those a model was fit on is now an error. This also fixes the
  "contrasts can be applied only to factors with 2 or more levels" error for PCATEs of character
  moderators.
* `tidyhte` now uses the native pipe (`|>`) throughout its code, documentation and vignettes, and
  so requires R >= 4.1.0. `magrittr` is no longer a direct dependency (#11).
* `SuperLearner` is now an optional dependency (moved from `Imports` to `Suggests`). It is only
  required when a `SuperLearner` ensemble is actually configured or fit, at which point `tidyhte`
  prompts to install it if it is missing (via `rlang::check_installed()`). `vimp` is likewise only
  required when non-linear variable importance is requested.
* Added `GLM_cfg`, a nuisance-model configuration backed by a single base-R `stats::glm`, which
  requires no optional packages.
* **Changed defaults:** the default treatment, outcome and effect models of `basic_config()` and
  `HTE_cfg$new()` are now `GLM_cfg` (previously a `SuperLearner` ensemble containing only
  `SL.glm`, which fits the same linear model), whatever packages are installed, so a configuration
  always describes exactly what is run. A warning is emitted when an analysis fits these default
  models. `basic_config()` now requests linear-only variable importance and no longer requests
  `SL_risk`/`SL_coefs` diagnostics up front; adding a learner to a default model with
  `add_*_model()` turns it into a `SuperLearner` ensemble and requests those diagnostics.
* Anything that needs `SuperLearner` (adding learners, non-linear variable importance) errors if it
  is missing, after offering to install it in interactive sessions.
* `estimate_QoI()` no longer fails when `predictions = TRUE` is set on a `QoI_cfg` without a
  `PCATE_cfg`: the effect model is then fit on the moderators passed to `estimate_QoI()` (#10).
* The `"Predicted CATE"` rows returned by `estimate_QoI()` now carry each unit's identifier in
  `level`, rather than the name of the identifier column, so predictions can be matched to units
  even when listwise deletion drops rows (#19).
* `add_vimp()` now honours its `linear_only` argument (previously it was silently ignored).
  Non-linear variable importance without a `SuperLearner` effect model is reported as a
  configuration error when `produce_plugin_estimates()` starts, before any model is fit.
* `add_effect_model()` now upgrades a non-ensemble effect model to an `SLEnsemble_cfg`, matching
  `add_propensity_score_model()` and `add_outcome_model()`.
* Diagnostics that cannot be computed (`SL_risk`/`SL_coefs` on non-`SuperLearner` models, `AUC` on
  non-binary labels, or without `WeightedROC`) are now skipped with a message instead of
  producing spurious rows of `NA`s in the results.
* Examples, tests and vignettes now use optional packages conditionally, and CI checks the package
  with only its hard dependencies installed.
* Fixed `StratifiedPredictor` point estimates ignoring case weights while standard errors used them (#15).
* Refactored diagnostics calculation.
* Fixed lint warnings (including switching project to 2-space tabs)

# tidyhte (1.0.4)

* Reduce packaged vignette file sizes.

* Update maintainer email.

# tidyhte (1.0.3)

* Update links to comply with new CRAN policies.

# tidyhte (1.0.2)

* Update documentation to better abide with CRAN policies.

# tidyhte (1.0.1)

* Fix CRAN NOTEs.

# tidyhte (1.0.0)

* Improved documentation.

* Fix errors introduced by new release of VIMP.

* Reduce lint warnings.

* Removes unnecessary `.data$<var>` in tidyselect.

* Miscellaneous fixes to unit-tests.

# tidyhte 0.2.0

* Add methods to configs which allow the addition of models and moderators after the initial instantiation. This is a first step towards the eventual recipe API.

* If no moderators are specified in call to `estimate_QoI`, then all moderators listed in the MCATE definition are used.

* First version of the recipe API is available for use!

* Move joint effect model config to a single unified location in `HTE_cfg`.

* Save the names of features used in SuperLearner ensembles so that when out-of-sample predictions are requested, columns of all zeros can be imputed for features that do not exist. This imputation will simply eliminate errors when there is a factor variable with a level observed in training but not in testing. This error would never appear in the case of a continuous covariate, because it will always exist across splits, so it only eliminates errors due to one-hot-encoding factor variables.

* Add an initial draft of a vignette on methodological details undergirding the package.

* Adds a linear-only version of variable importance that calculates the reduction in residual MSE from including a particular moderator.

* Adds a Regression ROC Curve diagnostic for regression models.

* Allows access to predictions from effect regression.

# tidyhte 0.1.5

* Fixes to VIMP. Arguments to `cv_vim` were previously constructed incorrectly.

* Allows users to specify whether VIMP uses sample splitting (and is therefore has inference robust to zero variable importance) or not (lower variance of estimates). The default is to use sample splitting.

# tidyhte 0.1.4

* Export `attach_config`.

* Clean up vignette a little.

* Add support for different pseudo-outcomes, for example based on an IPW (only), or direct-estimation (only) in addition to the (default) doubly-robust method.

# tidyhte 0.1.2

* Fix error when using `glmnet` as a model in the VIMP regression by setting the (unused) censoring model to be `SL.mean` (a constant model, which is fast and easy to estimate).

# tidyhte 0.1.1

* Greatly increase speed of calculating VIMP.

# tidyhte 0.1.0

* Increment to first minor version number. The package is generally feature-complete enough for general usage, although there are still lots of things to do before an initial major version release.

* Public API no longer constantly passes in the `HTE_cfg`. Instead, a new public function is added, `attach_config`, which adds metadata to a given dataframe expressing how HTEs should be calculated.

* Listwise deletion no longer fully drops rows from the dataset. It instead will drop rows at each step based on the columns that are necessary to be non-missing in that particular step.

* `soft_require` now uses the underlying `rlang::check_installed` to also prompt the end-user to install necessary packages.

## Population weights

Adds support for population weights. This is a large change affecting a lot of functionality.

* Discrete MCATEs now support population weights.

* Continuous MCATEs will thrown an error indicating that `nprobust` does not support weights, currently. A subsequent release will provide other ways to smooth a final estimate with, e.g., binscatter methods.

* `calculate_ate` now returns both a SATE and (when weights are given) a PATE.

* Diagnostics now support weighting and will return the population version of themselves (e.g. AUC / MSE). This entailed switching AUC calculation from the `pROC` package to `WeightedROC`.

* An additional suite of tests have been added to check that weighted analyses work correctly and have at least some modicum of correctness.

# tidyhte 0.0.0.13

* Add tests for `check_identifier`, splitting multiple times on a dataset, `soft_require`, output of `SLPredictor`.

* Test for correctness of clustered standard error estimates (against `estimatr::lm_robust`).

* Force progress bar to print even if the stream doesn't seem to support it. This may cause some log-spew when used in batch mode, but will at least be informative about the place in the fitting process.

# tidyhte 0.0.0.12

* Add tests for VIMP, `listwise_deletion`

* Add validity checking for the identifier column.

* Fix R CMD check issue with VIMP not having SuperLearner attached.

* Fix VIMP issue from using `make_splits` after a `.split_id` column already exists in the data.

# tidyhte 0.0.0.11

* Add sorting to API Reference web page

* Add NEWS.md

* A small selection of stylistic changes to remove lint messages.

* Bandwidth selection in kernel smoothing for PCATEs now uses the appropriate
evaluation points.

* Adds a message to the user when a lack of `quickblock` installed causes reversion to
un-stratified CV.

# tidyhte 0.0.0.10

* This is the first release of `tidyhte` documented in NEWS.md

## Bug Fixes

* Lots of them
