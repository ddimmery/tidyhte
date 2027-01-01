---
title: 'tidyhte: Tidy Estimation of Heterogeneous Treatment Effects in R'
tags:
  - R
  - causal inference
  - heterogeneous treatment effects
  - machine learning
  - experimental design
authors:
  - name: Drew Dimmery
    orcid: 0000-0001-9602-6325
    affiliation: 1
  - name: Edward Kennedy
    orcid: 0000-0002-0227-158X
    affiliation: 2
affiliations:
 - name: Hertie School Data Science Lab, Germany
   index: 1
   ror: 0473a4773
 - name: Department of Statistics and Data Science, Carnegie Mellon University, USA
   index: 2
   ror: 05x2bcf33
date: 17 December 2026
bibliography: paper.bib
---

# Summary

Heterogeneous treatment effects (HTE) describe how the impact of an intervention varies across individuals or subgroups. Understanding this variation is central to targeting interventions, allocating resources and probing the mechanisms through which a treatment works. `tidyhte` is an R package that estimates HTEs with modern machine learning while retaining valid statistical inference. It implements the doubly-robust learner (DR-learner) of @kennedy2023towards: nuisance functions for the outcome and the treatment propensity are estimated with cross-fitting, combined into doubly-robust pseudo-outcomes, and those pseudo-outcomes are then summarized along the moderators an analyst cares about.

Users describe an analysis with a declarative "recipe" that names the learners for each nuisance function, the moderators of interest and the quantities to report. `tidyhte` then handles sample splitting, cross-fitting, ensemble model selection, diagnostics and the construction of quantities of interest. Results are returned as tidy data frames [@wickham2014tidy], so they slot directly into the wider tidyverse [@wickham2019welcome] for plotting and reporting. The package supports common features of applied work, including survey weights for population-average effects, clustered treatment assignment, known propensity scores in randomized experiments, and analyses that span many outcomes and moderators.

# Statement of need

Estimating HTEs credibly requires a chain of decisions that are easy to get wrong: how to split the sample for cross-fitting, which learners to use for each nuisance function and how to choose among them, how to combine nuisance estimates into an estimator that is robust to their errors, and how to obtain valid confidence intervals for summaries of an inherently high-dimensional effect surface. Each decision is well studied in the methodological literature, but applied researchers often have to assemble the pieces themselves from packages with inconsistent interfaces.

`tidyhte` packages these decisions into a single workflow aimed at applied researchers in the social, health and data sciences. It (1) implements the DR-learner with automatic cross-fitting; (2) uses recipe semantics familiar from `recipes` [@recipes_package] and `parsnip` [@parsnip_package]; (3) works for both experimental and observational data; (4) reuses a single configuration across many outcomes and moderators; (5) reports built-in diagnostics on nuisance model quality; and (6) returns tidy output for downstream analysis. The aim is to make a rigorous, well-understood estimator the easy default, rather than to offer a large menu of estimators.

# State of the field

Software for HTE estimation has grown rapidly, and most packages are organized around a particular estimator or model family. In R, `grf` [@grf_package; @grf; @wager2018estimation] implements causal forests, together with tools for summarizing the estimated effect function. `bcf` [@bcf_package; @bcf] implements Bayesian causal forests, and `FindIt` [@FindIt_package; @imai2013estimating] uses regularized regression to find treatment effect heterogeneity in randomized experiments. `rlearner` [@rlearner_package] provides the R-learner of @nie2021quasi, along with S-, T-, U- and X-learner baselines on lasso, boosting and kernel backends. `causalToolbox` [@causaltoolbox_package] implements the metalearners of @kunzel2019metalearners, using random forest and BART base learners. `DoubleML` [@doubleml] provides an object-oriented implementation of double/debiased machine learning [@chernozhukov2018double] on top of `mlr3`, targeting low-dimensional causal parameters such as average effects. In Python, `EconML` [@econml] and `CausalML` [@causalml] collect a wide range of HTE estimators, including doubly-robust learners, behind scikit-learn style interfaces.

`tidyhte` fills a gap that none of these covers. First, it is learner-agnostic: the nuisance functions can use any of the learners available through SuperLearner [@van2007super], and the ensemble chooses among them by cross-validated risk. Estimators tied to a single model family, such as `grf` and `bcf`, cannot offer this. Second, its target is inference on interpretable summaries of the effect surface, such as effects conditional on one moderator at a time and the variable importance of each moderator, rather than unit-level predictions alone. Third, it is designed for analyses that apply one configuration across many outcomes, with weights and clustering handled throughout.

We built a new package rather than contributing to an existing one for three reasons. Adding a learner-agnostic DR-learner to `grf` or `bcf` would cut across their forest-specific designs. `DoubleML` is organized around low-dimensional target parameters rather than effect surfaces and moderator summaries. `EconML` and `CausalML` are not available natively to the R users this package is aimed at. Finally, the recipe-and-pipeline interface, which we regard as central to making the method usable at scale, would require changing the user-facing API of any of these packages.

# Software design

The design of `tidyhte` rests on two ideas: a declarative recipe that fully describes an analysis, and a family of R6 [@r6_package] classes that give every modelling task the same interface.

**Recipe configuration.** An analysis is described by an `HTE_cfg` object, built up step by step with pipe-friendly functions:

```r
cfg <- basic_config() %>%
  add_propensity_score_model("SL.glmnet") %>%
  add_outcome_model("SL.glmnet") %>%
  add_outcome_model("SL.ranger") %>%
  add_moderator("Stratified", "group") %>%
  add_moderator("KernelSmooth", "age") %>%
  add_vimp()
```

The configuration is attached to the data, and estimation proceeds as a sequence of verbs: `make_splits()` assigns cross-fitting folds at the level of a unit or cluster identifier, `produce_plugin_estimates()` fits the nuisance models out-of-fold, `construct_pseudo_outcomes()` forms the doubly-robust pseudo-outcomes, and `estimate_QoI()` computes the requested quantities. Separating *what* to estimate (the recipe) from *which data* to estimate it on (the pipeline arguments) is what lets one configuration be reused across dozens of outcomes. Rerunning the last verb with a different set of moderators requires no refitting of the nuisance models. The trade-off is that the recipe encodes one estimation strategy, the DR-learner, instead of exposing a menu of estimators. We think this opinionated default is the right choice for the applied audience the package targets.

**Consistent R6 interfaces to modelling surfaces.** Every component that learns a function of the data is represented by a configuration class inheriting from `Model_cfg`. Each configuration is turned into an R6 `Predictor` object with the same `fit()`, `predict()` and `predict_se()` methods. Concrete predictors include SuperLearner ensembles for nuisance and joint effect models, known propensity scores for randomized experiments, stratified means for discrete moderators, and local polynomial regression with robust bias-corrected inference from `nprobust` [@calonico2019nprobust] for continuous moderators. Data are passed to predictors through a common `Model_data` class that carries labels, features, weights, cluster identifiers and fold assignments. Because the estimation code depends only on this interface, adding a new modelling backend means writing one configuration class and one predictor class; the cross-fitting, pseudo-outcome and summary code does not change. Quantities of interest are configured in the same object-oriented way (`MCATE_cfg`, `PCATE_cfg`, `VIMP_cfg`, `Diagnostics_cfg`, collected in `QoI_cfg`). Variable importance uses the algorithm-agnostic framework of @williamson2021nonparametric and @williamson2023general. Diagnostics report ensemble risks and weights, mean squared error, AUC, and regression ROC curves [@hernandez2013roc].

R6 gives reference semantics and explicit inheritance, so configurations can be extended and validated in one place. The cost is a less idiomatic object system than S3 for casual R users. We hide this cost behind the recipe functions, so most users never construct an R6 object directly.

# Research impact statement

`tidyhte` was developed in tandem with, and stress-tested by, the US 2020 Facebook and Instagram Election Study, a large-scale academic–industry collaboration that ran randomized experiments on Facebook and Instagram during the 2020 US presidential election. `tidyhte` was used to estimate heterogeneous effects in experimental studies from this project published in *Science* and *Nature* [@guess2023social; @guess2023reshares; @nyhan2023like]. These analyses estimated treatment effect heterogeneity across roughly ten moderators and dozens of outcomes. This many-outcome, many-moderator setting motivated the recipe design, and it showed that the package could deliver reproducible heterogeneity analyses at the scale of a major field experiment.

The package has been available on CRAN since August 2023. Its vignettes walk through complete experimental and observational analyses, providing templates that researchers can adapt directly.

# AI usage disclosure

Versions of `tidyhte` released before August 2025 were developed without generative AI. Since then, Claude Code (Anthropic) has assisted with parts of the package's development, including refactoring, tests, continuous-integration configuration and documentation, and with drafting this manuscript. Models have included Claude 4-family models in 2025 (exact versions were not recorded) and Claude Fable 5.1 and Claude Opus 5.5 in 2026. All AI-assisted code was reviewed by the authors, with additional AI-assisted code review, and was checked against the package's test suite and R CMD check on Windows, macOS and Linux. The core test suite (99% line coverage) was written by the authors between 2021 and 2023, before any AI use. The methodology was checked by the second author. The authors reviewed and edited all AI-assisted text, verified all references, and made all design and methodological decisions.

# Author contributions

DD designed, implemented and maintains the software. EK advised on the development of the package and checked the implementation for methodological accuracy.

# Acknowledgements

We gratefully acknowledge the US 2020 Facebook and Instagram Election Study team for serving as a testbed for the initial versions of `tidyhte`. We particularly thank Pablo Barberá for testing the package during development and providing valuable feedback on its design and functionality. We received no financial support for this software project.

# References
