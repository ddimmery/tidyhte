#' Create a basic config for HTE estimation
#'
#' This provides a basic recipe for HTE estimation that can
#' be extended by providing additional information about models
#' to be estimated and what quantities of interest should be
#' returned based on those models. This basic model includes
#' only linear models for nuisance function estimation, and
#' basic diagnostics.
#'
#' Additional models, diagnostics and quantities of interest should
#' be added using their respective helper functions provided as part
#' of the Recipe API.
#'
#' To see an example analysis, read `vignette("experimental_analysis")` in the context
#' of an experiment, `vignette("observational_analysis")` for an observational study, or
#' `vignette("methodological_details")` for a deeper dive under the hood.
#'
#' @section Optional dependencies:
#' When the `SuperLearner` package is installed, the nuisance models start as
#' `SLEnsemble_cfg` ensembles containing a single linear learner (`"SL.glm"`),
#' `SL_risk`/`SL_coefs` diagnostics are requested, and (if `vimp` is installed)
#' non-linear variable importance is requested.
#'
#' When `SuperLearner`, `vimp` or `quadprog` is missing, an interactive session
#' first offers to install them (at most once per session). If `SuperLearner`
#' is still not installed (the offer was declined, installation failed, or the
#' session is not interactive), this function warns and falls back to
#' `GLM_cfg`: a single base-R `stats::glm` per nuisance model, with `MSE`/`AUC`
#' diagnostics and linear-only variable importance. This is a far less flexible
#' model than an ensemble; install `SuperLearner` (and `vimp`) to
#' get the defaults described above. Adding a learner with
#' `add_propensity_score_model()`, `add_outcome_model()` or `add_effect_model()`
#' always upgrades that model to a `SuperLearner` ensemble and will prompt to
#' install `SuperLearner` if needed.
#'
#' @seealso [add_propensity_score_model()], [add_known_propensity_score()],
#' [add_propensity_diagnostic()], [add_outcome_model()], [add_outcome_diagnostic()],
#' [add_effect_model()], [add_effect_diagnostic()], [add_moderator()], [add_vimp()]
#' @examples
#' basic_config()
#' @examplesIf rlang::is_installed(c("SuperLearner", "nprobust", "vimp", "quadprog"))
#' library("dplyr")
#' basic_config() %>%
#'    add_known_propensity_score("ps") %>%
#'    add_outcome_model("SL.glm.interaction") %>%
#'    add_outcome_model("SL.glmnet", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) %>%
#'    add_outcome_model("SL.glmnet.interaction", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) %>%
#'    add_outcome_diagnostic("RROC") %>%
#'    add_effect_model("SL.glm.interaction") %>%
#'    add_effect_model("SL.glmnet", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) %>%
#'    add_effect_model("SL.glmnet.interaction", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) %>%
#'    add_effect_diagnostic("RROC") %>%
#'    add_moderator("Stratified", x2, x3) %>%
#'    add_moderator("KernelSmooth", x1, x4, x5) %>%
#'    add_vimp(sample_splitting = FALSE) -> hte_cfg
#' @return `HTE_cfg` object
#' @export
basic_config <- function() {
  # Offer (once per session, interactive sessions only) to install everything the
  # default configuration uses; fall back with warnings for whatever is missing.
  offer_install(
    c("SuperLearner", "vimp", "quadprog"),
    reason = "to use SuperLearner ensembles and non-linear variable importance in `basic_config()`."
  )
  sl_present <- package_present("SuperLearner")
  if (!sl_present) warn_sl_fallback(linear_vimp = TRUE)
  trt_cfg <- default_model_cfg()
  reg_cfg <- default_model_cfg()
  fx_cfg <- default_model_cfg()
  # Non-linear VIMP needs `vimp`/`quadprog` and a SuperLearner effect model.
  vimp_present <- package_present("vimp") && package_present("quadprog")
  if (sl_present && !vimp_present) warn_vimp_fallback()
  sl_diags <- if (sl_present) c("SL_risk", "SL_coefs") else character()
  qoi_cfg <- QoI_cfg$new(
    ate = TRUE,
    vimp = VIMP_cfg$new(sample_splitting = TRUE, linear_only = !(sl_present && vimp_present)),
    diag = Diagnostics_cfg$new(
      ps = c("AUC", "MSE", sl_diags),
      outcome = c("MSE", sl_diags),
      effect = c("MSE", sl_diags)
    )
  )
  hte_cfg <- HTE_cfg$new(
    treatment = trt_cfg,
    outcome = reg_cfg,
    effect = fx_cfg,
    qoi = qoi_cfg
  )
  invisible(hte_cfg)
}

#' Coerce a model configuration to a SuperLearner ensemble
#'
#' Returns `cfg` unchanged if it is already an `SLEnsemble_cfg`; otherwise
#' constructs a fresh `SLEnsemble_cfg` (prompting to install `SuperLearner` if
#' it is missing), carrying over the `family` of a `GLM_cfg` if present.
#' @noRd
#' @keywords internal
ensure_sl_ensemble <- function(cfg) {
  if (checkmate::test_r6(cfg, classes = "SLEnsemble_cfg")) return(cfg)
  if (checkmate::test_r6(cfg, classes = "GLM_cfg")) {
    return(SLEnsemble_cfg$new(family = cfg$family))
  }
  SLEnsemble_cfg$new()
}

#' Add an additional model to the propensity score ensemble
#'
#' This adds a learner to the ensemble used for estimating propensity
#' scores.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param model_name Character indicating the name of the model to
#' incorporate into the propensity score ensemble. Possible values
#' use `SuperLearner` naming conventions. A full list is available
#' with `SuperLearner::listWrappers("SL")`
#' @param ... Parameters over which to grid-search for this model class.
#' @details If the current model is not a `SuperLearner` ensemble (e.g. a
#' `GLM_cfg` fallback), it is replaced with a new `SLEnsemble_cfg`. This
#' requires the optional `SuperLearner` package and will prompt to install it
#' if it is missing.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() %>%
#'    add_propensity_score_model("SL.glmnet", alpha = c(0, 0.5, 1)) -> hte_cfg
#' @export
add_propensity_score_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  hte_cfg$treatment <- ensure_sl_ensemble(hte_cfg$treatment)
  hte_cfg$treatment$add_sublearner(model_name, hps)
  invisible(hte_cfg)
}

#' Uses a known propensity score
#'
#' This replaces the propensity score model with a known value
#' of the propensity score.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param covariate_name Character indicating the name of the covariate
#' name in the dataframe corresponding to the known propensity score.
#' @return Updated `HTE_cfg` object
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    add_known_propensity_score("ps") -> hte_cfg
#' @export
add_known_propensity_score <- function(hte_cfg, covariate_name) {
  hte_cfg$treatment <- Known_cfg$new(covariate_name)
  hte_cfg$qoi$diag <- Diagnostics_cfg$new(
    outcome = hte_cfg$qoi$diag$outcome,
    effect = hte_cfg$qoi$diag$effect
  )
  invisible(hte_cfg)
}

#' Add an additional diagnostic to the propensity score
#'
#' This adds a diagnostic to the propensity score.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param diag Character indicating the name of the diagnostic
#' to include. Possible values are `"MSE"`, `"AUC"` and, for
#' `SuperLearner` ensembles, `"SL_risk"` and `"SL_coefs"`.
#' @return Updated `HTE_cfg` object
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    add_propensity_diagnostic(c("AUC", "MSE")) -> hte_cfg
#' @export
add_propensity_diagnostic <- function(hte_cfg, diag) {
  hte_cfg$qoi$diag$add(ps = diag)
  invisible(hte_cfg)
}

#' Add an additional model to the outcome ensemble
#'
#' This adds a learner to the ensemble used for estimating a model
#' of the conditional expectation of the outcome.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param model_name Character indicating the name of the model to
#' incorporate into the outcome ensemble. Possible values
#' use `SuperLearner` naming conventions. A full list is available
#' with `SuperLearner::listWrappers("SL")`
#' @param ... Parameters over which to grid-search for this model class.
#' @details If the current model is not a `SuperLearner` ensemble (e.g. a
#' `GLM_cfg` fallback), it is replaced with a new `SLEnsemble_cfg`. This
#' requires the optional `SuperLearner` package and will prompt to install it
#' if it is missing.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() %>%
#'    add_outcome_model("SL.glm.interaction") -> hte_cfg
#' @export
add_outcome_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  hte_cfg$outcome <- ensure_sl_ensemble(hte_cfg$outcome)
  hte_cfg$outcome$add_sublearner(model_name, hps)
  invisible(hte_cfg)
}

#' Add an additional diagnostic to the outcome model
#'
#' This adds a diagnostic to the outcome model.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param diag Character indicating the name of the diagnostic
#' to include. Possible values are `"MSE"`, `"RROC"` and, for
#' `SuperLearner` ensembles, `"SL_risk"` and `"SL_coefs"`.
#' @return Updated `HTE_cfg` object
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    add_outcome_diagnostic("RROC") -> hte_cfg
#' @export
add_outcome_diagnostic <- function(hte_cfg, diag) {
  hte_cfg$qoi$diag$add(outcome = diag)
  invisible(hte_cfg)
}

#' Add an additional model to the joint effect ensemble
#'
#' This adds a learner to the ensemble used for estimating a model
#' of the conditional expectation of the pseudo-outcome.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param model_name Character indicating the name of the model to
#' incorporate into the joint effect ensemble. Possible values
#' use `SuperLearner` naming conventions. A full list is available
#' with `SuperLearner::listWrappers("SL")`
#' @param ... Parameters over which to grid-search for this model class.
#' @details If the current model is not a `SuperLearner` ensemble (e.g. a
#' `GLM_cfg` fallback), it is replaced with a new `SLEnsemble_cfg`. This
#' requires the optional `SuperLearner` package and will prompt to install it
#' if it is missing.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() %>%
#'    add_effect_model("SL.glm.interaction") -> hte_cfg
#' @export
add_effect_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  hte_cfg$effect <- ensure_sl_ensemble(hte_cfg$effect)
  hte_cfg$effect$add_sublearner(model_name, hps)
  invisible(hte_cfg)
}

#' Add an additional diagnostic to the effect model
#'
#' This adds a diagnostic to the effect model.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param diag Character indicating the name of the diagnostic
#' to include. Possible values are `"MSE"`, `"RROC"` and, for
#' `SuperLearner` ensembles, `"SL_risk"` and `"SL_coefs"`.
#' @return Updated `HTE_cfg` object
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    add_effect_diagnostic("RROC") -> hte_cfg
#' @export
add_effect_diagnostic <- function(hte_cfg, diag) {
  hte_cfg$qoi$diag$add(effect = diag)
  invisible(hte_cfg)
}

#' Adds moderators to the configuration
#'
#' This adds a definition about how to display a moderators to
#' the MCATE config. A moderator is any variable that you want to view information
#' about CATEs with respect to.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param model_type Character indicating the model type for these moderators.
#' Currently two model types are supported: `"Stratified"` for discrete moderators
#' and `"KernelSmooth"` for continuous ones.
#' @param ... The (unquoted) names of the moderator variables.
#' @param .model_arguments A named list from argument name to value to pass into the
#' constructor for the model. See `Stratified_cfg` and `KernelSmooth_cfg` for more details.
#' @note For moderators with many levels and limited sample per level, estimates may be noisy.
#' Consider whether other encodings would be more appropriate.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("nprobust")
#' library("dplyr")
#' basic_config() %>%
#'    add_moderator("Stratified", x2, x3) %>%
#'    add_moderator("KernelSmooth", x1, x4, x5) -> hte_cfg
#' @export
add_moderator <- function(hte_cfg, model_type, ..., .model_arguments = NULL) {
  moderators <- rlang::enexprs(...)

  discrete <- tolower(model_type) == "stratified"
  if (discrete) {
    model_cls <- Stratified_cfg
  } else if (tolower(model_type) == "kernelsmooth") {
    model_cls <- KernelSmooth_cfg
  } else {
    abort_config("Unknown `model_type`.")
  }

  qoi_list <- rlang::list2()
  for (moderator in moderators) {
    mod_name <- rlang::as_name(moderator)
    if (discrete) {
      qoi_list[[mod_name]] <- model_cls$new(covariate = mod_name)
    } else {
      if (is.null(.model_arguments)) .model_arguments <- list()
      qoi_list[[mod_name]] <- do.call(model_cls$new, .model_arguments)
    }
  }

  if (is.null(hte_cfg$qoi$mcate)) {
    hte_cfg$qoi$mcate <- MCATE_cfg$new(qoi_list)
  } else {
    for (var in names(qoi_list)) {
      hte_cfg$qoi$mcate$add_moderator(var, qoi_list[[var]])
    }
  }
  invisible(hte_cfg)
}

#' Adds variable importance information
#'
#' This adds a variable importance quantity of interest to the outputs.
#' @param hte_cfg `HTE_cfg` object to update.
#' @param sample_splitting Logical indicating whether to use sample splitting or not.
#' Choosing not to use sample splitting means that inference will only be valid for
#' moderators with non-null importance.
#' @param linear_only Logical indicating whether the variable importance should use only a single
#' linear-only model. Variable importance measure will only be consistent for the population
#' quantity if the true model of pseudo-outcomes is linear. Non-linear variable
#' importance requires the optional `vimp` and `SuperLearner` packages;
#' `linear_only = TRUE` requires neither.
#' @details
#' Non-linear variable importance re-fits the effect model with `SuperLearner`, so
#' it requires the effect model to be a `SuperLearner` ensemble. If the effect model
#' is anything else (for example the `GLM_cfg` that [basic_config()] uses when
#' `SuperLearner` is not installed), `add_vimp()` errors immediately rather than
#' after all nuisance models have been fit. Add learners with [add_effect_model()]
#' before calling `add_vimp()`, or use `linear_only = TRUE`.
#' @return Updated `HTE_cfg` object
#' @references
#' * Williamson, B. D., Gilbert, P. B., Carone, M., & Simon, N. (2021).
#' Nonparametric variable importance assessment using machine learning techniques.
#' Biometrics, 77(1), 9-22.
#' * Williamson, B. D., Gilbert, P. B., Simon, N. R., & Carone, M. (2021).
#' A general framework for inference on algorithm-agnostic variable importance.
#' Journal of the American Statistical Association, 1-14.
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    add_vimp(linear_only = TRUE) -> hte_cfg
#' @examplesIf rlang::is_installed(c("SuperLearner", "vimp", "quadprog"))
#' basic_config() %>%
#'    add_vimp(sample_splitting = FALSE) -> hte_cfg
#' @export
add_vimp <- function(hte_cfg, sample_splitting = TRUE, linear_only = FALSE) {
  if (!linear_only && !identical(hte_cfg$effect$model_class, "SL")) {
    abort_config(paste0(
      "Non-linear variable importance requires a SuperLearner ensemble (`SLEnsemble_cfg`) ",
      "for the effect model, but the effect model has class '", hte_cfg$effect$model_class,
      "'. Add learners with `add_effect_model()` before calling `add_vimp()`, or use ",
      "`add_vimp(linear_only = TRUE)`."
    ))
  }
  hte_cfg$qoi$vimp <- VIMP_cfg$new(
    sample_splitting = sample_splitting,
    linear_only = linear_only
  )
  invisible(hte_cfg)
}

#' Removes variable importance information
#'
#' This removes the variable importance quantity of interest
#' from an `HTE_cfg`.
#' @param hte_cfg `HTE_cfg` object to update.
#' @return Updated `HTE_cfg` object
#' @examples
#' library("dplyr")
#' basic_config() %>%
#'    remove_vimp() -> hte_cfg
#' @export
remove_vimp <- function(hte_cfg) {
  hte_cfg$qoi$vimp <- NULL
  invisible(hte_cfg)
}
