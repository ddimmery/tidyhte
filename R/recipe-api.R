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
#' @section Default models and optional dependencies:
#' The default treatment, outcome and effect models are single base-R GLMs
#' (`GLM_cfg`), whatever packages are installed, so a configuration always
#' describes exactly what is run. They need no optional packages but are not
#' flexible: a warning is emitted when an analysis fits them. Variable
#' importance defaults to the linear-only estimator, and the diagnostics are
#' `AUC` and `MSE` for the propensity score and `MSE` for the other models.
#'
#' Adding a learner with `add_propensity_score_model()`, `add_outcome_model()`
#' or `add_effect_model()` replaces that default GLM with a `SuperLearner`
#' ensemble (starting from the linear `"SL.glm"` learner) and requests its
#' `SL_risk`/`SL_coefs` diagnostics. Anything that needs `SuperLearner`
#' (ensembles, and non-linear variable importance via `add_vimp()`) errors if
#' it is not installed; in an interactive session you are first offered to
#' install it. The `AUC` diagnostic needs `WeightedROC`: it is offered when the
#' analysis starts and, if unavailable, skipped with a message.
#'
#' @seealso [add_propensity_score_model()], [add_known_propensity_score()],
#' [add_propensity_diagnostic()], [add_outcome_model()], [add_outcome_diagnostic()],
#' [add_effect_model()], [add_effect_diagnostic()], [add_moderator()], [add_vimp()]
#' @examples
#' basic_config()
#' @examplesIf rlang::is_installed(c("SuperLearner", "nprobust", "vimp", "quadprog"))
#' library("dplyr")
#' basic_config() |>
#'    add_known_propensity_score("ps") |>
#'    add_outcome_model("SL.glm.interaction") |>
#'    add_outcome_model("SL.glmnet", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) |>
#'    add_outcome_model("SL.glmnet.interaction", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) |>
#'    add_outcome_diagnostic("RROC") |>
#'    add_effect_model("SL.glm.interaction") |>
#'    add_effect_model("SL.glmnet", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) |>
#'    add_effect_model("SL.glmnet.interaction", alpha = c(0.05, 0.15, 0.2, 0.25, 0.5, 0.75)) |>
#'    add_effect_diagnostic("RROC") |>
#'    add_moderator("Stratified", "x2", "x3") |>
#'    add_moderator("KernelSmooth", "x1", "x4", "x5") |>
#'    add_vimp(sample_splitting = FALSE) -> hte_cfg
#' @return `HTE_cfg` object
#' @export
basic_config <- function() {
  qoi_cfg <- QoI_cfg$new(
    ate = TRUE,
    vimp = VIMP_cfg$new(sample_splitting = TRUE, linear_only = TRUE),
    diag = Diagnostics_cfg$new(
      ps = c("AUC", "MSE"),
      outcome = c("MSE"),
      effect = c("MSE")
    )
  )
  hte_cfg <- HTE_cfg$new(
    treatment = default_model_cfg(),
    outcome = default_model_cfg(),
    effect = default_model_cfg(),
    qoi = qoi_cfg
  )
  invisible(hte_cfg)
}

#' Coerce a model configuration to a SuperLearner ensemble
#'
#' Returns `cfg` unchanged if it is already an `SLEnsemble_cfg`; otherwise
#' constructs a fresh `SLEnsemble_cfg` (which requires `SuperLearner`, offering
#' to install it in interactive sessions and erroring otherwise), carrying over
#' the `family` of a `GLM_cfg` if present.
#' @noRd
#' @keywords internal
ensure_sl_ensemble <- function(cfg) {
  if (checkmate::test_r6(cfg, classes = "SLEnsemble_cfg")) return(cfg)
  if (checkmate::test_r6(cfg, classes = "GLM_cfg")) {
    return(SLEnsemble_cfg$new(family = cfg$family))
  }
  SLEnsemble_cfg$new()
}

#' Add a learner to one of the nuisance models of an `HTE_cfg`
#'
#' Upgrades the model in `slot` to a `SuperLearner` ensemble if needed. When it
#' replaces the default GLM of `basic_config()`, the ensemble's `SL_risk` and
#' `SL_coefs` diagnostics are requested too.
#' @noRd
#' @keywords internal
add_learner <- function(hte_cfg, slot, diag_field, model_name, hps) {
  was_default <- isTRUE(hte_cfg[[slot]]$is_default)
  hte_cfg[[slot]] <- ensure_sl_ensemble(hte_cfg[[slot]])
  hte_cfg[[slot]]$add_sublearner(model_name, hps)
  if (was_default && !is.null(hte_cfg$qoi$diag)) {
    diags <- hte_cfg$qoi$diag[[diag_field]]
    new_diags <- setdiff(c("SL_risk", "SL_coefs"), diags)
    hte_cfg$qoi$diag[[diag_field]] <- c(diags, new_diags)
  }
  invisible(hte_cfg)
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
#' @details If the current model is not a `SuperLearner` ensemble (e.g. the
#' default `GLM_cfg` of [basic_config()]), it is replaced with a new
#' `SLEnsemble_cfg` starting from the linear `"SL.glm"` learner; replacing the
#' default GLM also requests the `SL_risk` and `SL_coefs` diagnostics. This
#' requires the optional `SuperLearner` package: in an interactive session you
#' are offered to install it, and otherwise this errors.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() |>
#'    add_propensity_score_model("SL.glmnet", alpha = c(0, 0.5, 1)) -> hte_cfg
#' @export
add_propensity_score_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  add_learner(hte_cfg, "treatment", "ps", model_name, hps)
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
#' basic_config() |>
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
#' basic_config() |>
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
#' @details If the current model is not a `SuperLearner` ensemble (e.g. the
#' default `GLM_cfg` of [basic_config()]), it is replaced with a new
#' `SLEnsemble_cfg` starting from the linear `"SL.glm"` learner; replacing the
#' default GLM also requests the `SL_risk` and `SL_coefs` diagnostics. This
#' requires the optional `SuperLearner` package: in an interactive session you
#' are offered to install it, and otherwise this errors.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() |>
#'    add_outcome_model("SL.glm.interaction") -> hte_cfg
#' @export
add_outcome_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  add_learner(hte_cfg, "outcome", "outcome", model_name, hps)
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
#' basic_config() |>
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
#' @details If the current model is not a `SuperLearner` ensemble (e.g. the
#' default `GLM_cfg` of [basic_config()]), it is replaced with a new
#' `SLEnsemble_cfg` starting from the linear `"SL.glm"` learner; replacing the
#' default GLM also requests the `SL_risk` and `SL_coefs` diagnostics. This
#' requires the optional `SuperLearner` package: in an interactive session you
#' are offered to install it, and otherwise this errors.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("SuperLearner")
#' library("dplyr")
#' basic_config() |>
#'    add_effect_model("SL.glm.interaction") -> hte_cfg
#' @export
add_effect_model <- function(hte_cfg, model_name, ...) {
  hps <- rlang::dots_list(..., .named = TRUE)
  if (length(hps) == 0) hps <- NULL
  add_learner(hte_cfg, "effect", "effect", model_name, hps)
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
#' basic_config() |>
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
#' @param ... Names of the moderator variables, as strings or character vectors
#' (e.g. `"x1", "x2"` or `c("x1", "x2")`). Unquoted names are deprecated. Moderators are only
#' recorded by name here (there is no data to select from), so selection helpers such as
#' `starts_with()` cannot be used.
#' @param .model_arguments A named list from argument name to value to pass into the
#' constructor for the model. See `Stratified_cfg` and `KernelSmooth_cfg` for more details.
#' @note For moderators with many levels and limited sample per level, estimates may be noisy.
#' Consider whether other encodings would be more appropriate.
#' @return Updated `HTE_cfg` object
#' @examplesIf rlang::is_installed("nprobust")
#' library("dplyr")
#' basic_config() |>
#'    add_moderator("Stratified", "x2", "x3") |>
#'    add_moderator("KernelSmooth", "x1", "x4", "x5") -> hte_cfg
#' @export
add_moderator <- function(hte_cfg, model_type, ..., .model_arguments = NULL) {
  moderator_names <- moderator_names(
    rlang::enquos(...), env = rlang::current_env(), user_env = rlang::caller_env()
  )

  discrete <- tolower(model_type) == "stratified"
  if (discrete) {
    model_cls <- Stratified_cfg
  } else if (tolower(model_type) == "kernelsmooth") {
    model_cls <- KernelSmooth_cfg
  } else {
    abort_config("Unknown `model_type`.")
  }

  qoi_list <- rlang::list2()
  for (mod_name in moderator_names) {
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

#' Names of moderators given to `add_moderator`
#'
#' Moderators are given as character vectors of column names. Unquoted names
#' are deprecated: a bare symbol which does not evaluate to a character vector
#' is taken to be the name of a column, with a deprecation warning.
#' @param quos List of quosures.
#' @param env,user_env Environments of `add_moderator` and of its caller.
#' @return Character vector of moderator names.
#' @noRd
#' @keywords internal
moderator_names <- function(quos, env = rlang::caller_env(), user_env = rlang::caller_env(2)) {
  nms <- lapply(quos, function(quo) {
    value <- tryCatch(rlang::eval_tidy(quo), error = function(e) e)
    if (rlang::quo_is_symbol(quo) && !is.character(value)) {
      name <- rlang::as_name(quo)
      lifecycle::deprecate_warn(
        "1.0.5",
        I("Passing unquoted moderator names to `add_moderator()`"),
        details = paste0(
          "Please use strings instead, e.g. `add_moderator(hte_cfg, \"Stratified\", \"",
          name, "\")`."
        ),
        env = env,
        user_env = user_env
      )
      return(name)
    }
    if (inherits(value, "error")) rlang::cnd_signal(value)
    if (!is.character(value) || anyNA(value)) {
      abort_config("Moderators must be given as character vectors of column names.")
    }
    value
  })
  unique(unlist(nms, use.names = FALSE))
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
#' Non-linear variable importance (the default here) needs the optional `vimp`
#' and `quadprog` packages (you are offered to install them in an interactive
#' session; otherwise this errors) and re-fits the effect model with
#' `SuperLearner`, so the effect model must be a `SuperLearner` ensemble (see
#' [add_effect_model()]). That is checked when [produce_plugin_estimates()]
#' starts, before any model is fit, so the order of the recipe steps does not
#' matter. [basic_config()] uses `linear_only = TRUE`.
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
#' basic_config() |>
#'    add_vimp(linear_only = TRUE) -> hte_cfg
#' @examplesIf rlang::is_installed(c("SuperLearner", "vimp", "quadprog"))
#' basic_config() |>
#'    add_effect_model("SL.glm.interaction") |>
#'    add_vimp(sample_splitting = FALSE) -> hte_cfg
#' @export
add_vimp <- function(hte_cfg, sample_splitting = TRUE, linear_only = FALSE) {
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
#' basic_config() |>
#'    remove_vimp() -> hte_cfg
#' @export
remove_vimp <- function(hte_cfg) {
  hte_cfg$qoi$vimp <- NULL
  invisible(hte_cfg)
}
