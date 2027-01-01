#' Check an `HTE_cfg` before any model is fit
#'
#' Called when [produce_plugin_estimates()] starts. It never changes the
#' configuration:
#' * explicitly requested non-linear variable importance without a
#'   `SuperLearner` effect model is a configuration error;
#' * default (simple GLM) models trigger a single warning;
#' * if an AUC diagnostic is requested, `WeightedROC` is offered for
#'   installation (in interactive sessions); without it AUC is skipped later
#'   with a message.
#' @param cfg An `HTE_cfg`.
#' @return `cfg`, invisibly.
#' @noRd
#' @keywords internal
check_hte_cfg_requirements <- function(cfg) {
  vimp_cfg <- cfg$qoi$vimp
  if (!is.null(vimp_cfg) && !isTRUE(vimp_cfg$linear) &&
        !identical(cfg$effect$model_class, "SL")) {
    abort_config(paste0(
      "Non-linear variable importance requires a SuperLearner ensemble ",
      "(`SLEnsemble_cfg`) for the effect model, but the effect model has class '",
      cfg$effect$model_class, "'. Add learners with `add_effect_model()`, or use ",
      "`add_vimp(linear_only = TRUE)`."
    ))
  }

  slots <- c("treatment", "outcome", "effect")
  is_default <- vapply(slots, function(slot) isTRUE(cfg[[slot]]$is_default), logical(1))
  warn_default_models(slots[is_default])

  diag_cfg <- cfg$qoi$diag
  if (!is.null(diag_cfg)) {
    all_diags <- tolower(c(diag_cfg$ps, diag_cfg$outcome, diag_cfg$effect))
    if ("auc" %in% all_diags) {
      offer_install("WeightedROC", reason = "to calculate the AUC diagnostic.")
    }
  }
  invisible(cfg)
}
