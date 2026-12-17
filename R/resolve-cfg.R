#' Resolve defaults that depend on optional packages
#'
#' Called when [produce_plugin_estimates()] starts, before any model is fit.
#' Works on a deep copy, so the user's `HTE_cfg` is never modified; the resolved
#' copy travels with the data to the later steps of the analysis.
#'
#' * Default models created without `SuperLearner` (`GLM_cfg` with `auto = TRUE`)
#'   become the default `SLEnsemble_cfg` if `SuperLearner` is available (offering
#'   to install it in interactive sessions). Otherwise they stay GLMs, their
#'   `SL_*` diagnostics are dropped and a single warning is emitted.
#' * Default variable importance (`VIMP_cfg` with `auto = TRUE`) is non-linear if
#'   the effect model is a `SuperLearner` ensemble and `vimp`/`quadprog` are
#'   available (offering to install them), and linear-only otherwise.
#' * Explicitly requested non-linear variable importance without a
#'   `SuperLearner` effect model is a configuration error.
#' * If an AUC diagnostic is requested, offers to install `WeightedROC`.
#' @param cfg An `HTE_cfg`.
#' @return A resolved deep copy of `cfg`.
#' @noRd
#' @keywords internal
resolve_hte_cfg <- function(cfg) {
  cfg <- cfg$clone(deep = TRUE)
  slots <- c(treatment = "ps", outcome = "outcome", effect = "effect")

  is_auto <- vapply(names(slots), function(slot) {
    isTRUE(cfg[[slot]]$auto) && identical(cfg[[slot]]$model_class, "GLM")
  }, logical(1))
  auto_vimp <- !is.null(cfg$qoi$vimp) && isTRUE(cfg$qoi$vimp$auto)

  if (any(is_auto)) {
    sl_ready <- offer_install(
      "SuperLearner",
      reason = "to fit the default nuisance models as SuperLearner ensembles."
    )
    if (sl_ready) {
      for (slot in names(slots)[is_auto]) {
        cfg[[slot]] <- SLEnsemble_cfg$new(family = cfg[[slot]]$family)
      }
    } else {
      warn_sl_fallback(
        names(slots)[is_auto],
        linear_vimp = auto_vimp && is_auto[["effect"]]
      )
      if (!is.null(cfg$qoi$diag)) {
        for (slot in names(slots)[is_auto]) {
          field <- slots[[slot]]
          diags <- cfg$qoi$diag[[field]]
          cfg$qoi$diag[[field]] <- diags[!tolower(diags) %in% c("sl_risk", "sl_coefs")]
        }
      }
    }
  }

  vimp_cfg <- cfg$qoi$vimp
  if (!is.null(vimp_cfg)) {
    effect_is_sl <- identical(cfg$effect$model_class, "SL")
    if (auto_vimp) {
      nonlinear <- effect_is_sl && offer_install(
        c("vimp", "quadprog"),
        reason = "to estimate non-linear variable importance."
      )
      if (effect_is_sl && !nonlinear) warn_vimp_fallback()
      vimp_cfg$linear <- !nonlinear
    } else if (!vimp_cfg$linear && !effect_is_sl) {
      abort_config(paste0(
        "Non-linear variable importance requires a SuperLearner ensemble ",
        "(`SLEnsemble_cfg`) for the effect model, but the effect model has class '",
        cfg$effect$model_class, "'. Install `SuperLearner` (and add learners with ",
        "`add_effect_model()`), or use `add_vimp(linear_only = TRUE)`."
      ))
    }
  }

  diag_cfg <- cfg$qoi$diag
  if (!is.null(diag_cfg)) {
    all_diags <- tolower(c(diag_cfg$ps, diag_cfg$outcome, diag_cfg$effect))
    if ("auc" %in% all_diags) {
      offer_install("WeightedROC", reason = "to calculate the AUC diagnostic.")
    }
  }

  cfg
}
