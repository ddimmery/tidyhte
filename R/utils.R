#' @noRd
#' @keywords internal
muffle_warnings <- function(expr, ...) {
  regex <- paste(..., sep = "|")
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl(regex, conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' @noRd
#' @keywords internal
muffle_messages <- function(expr, ...) {
  regex <- paste(..., sep = "|")
  withCallingHandlers(
    expr,
    message = function(m) {
      if (grepl(regex, conditionMessage(m))) {
        invokeRestart("muffleMessage")
      }
    }
  )
}

#' @noRd
#' @keywords internal
#' @importFrom rlang check_installed
soft_require <- function(package, load = FALSE, reason = NULL) {
  rlang::check_installed(package, reason = reason)
  if (load) {
    for (pkg in package) try(attachNamespace(pkg), silent = TRUE)
  }
}

#' @noRd
#' @keywords internal
package_present <- function(package) {
  rlang::is_installed(package)
}

#' @noRd
#' @keywords internal
interactive_session <- function() {
  rlang::is_interactive()
}

# Session-level state; `declined` records optional packages the user was offered
# but did not install, so that they are not asked again in the same session.
.tidyhte_state <- new.env(parent = emptyenv())

#' Forget which optional packages the user declined to install this session.
#' @noRd
#' @keywords internal
reset_install_prompts <- function() {
  .tidyhte_state$declined <- character()
  invisible()
}

#' Offer to install optional packages, returning whether they are all available.
#'
#' Unlike `soft_require()`, this never errors. In an interactive session, the
#' user is offered (once, via `rlang::check_installed()`) to install whichever of
#' `packages` are missing. Packages that are still missing afterwards (declined,
#' or the installation failed) are remembered and not offered again during this
#' session. Outside interactive sessions nobody is asked. Availability is checked
#' again after installing rather than trusting that the installation succeeded.
#' @param packages Character vector of package names.
#' @param reason Passed to `rlang::check_installed()`; should start with "to".
#' @return `TRUE` if every package in `packages` is installed afterwards.
#' @noRd
#' @keywords internal
offer_install <- function(packages, reason = NULL) {
  present <- function(pkgs) vapply(pkgs, package_present, logical(1), USE.NAMES = FALSE)
  missing <- packages[!present(packages)]
  if (length(missing) == 0) return(TRUE)
  declined <- .tidyhte_state$declined
  if (is.null(declined)) declined <- character()
  to_offer <- setdiff(missing, declined)
  if (length(to_offer) > 0 && interactive_session()) {
    tryCatch(soft_require(to_offer, reason = reason), error = function(e) NULL)
    .tidyhte_state$declined <- union(declined, to_offer[!present(to_offer)])
  }
  all(present(packages))
}

#' Warn that SuperLearner is unavailable and base-R GLMs will be used instead.
#' @param models Names of the default models that fall back to a GLM.
#' @param linear_vimp Whether default variable importance also falls back to
#' the linear-only estimator.
#' @noRd
#' @keywords internal
warn_sl_fallback <- function(models = c("treatment", "outcome", "effect"), linear_vimp = FALSE) {
  rlang::warn(
    c(
      paste0(
        "`SuperLearner` is not installed, so the default ",
        paste0("`", models, "`", collapse = ", "),
        " model", if (length(models) > 1) "s are" else " is",
        " fit with a simple base-R GLM."
      ),
      "!" = paste(
        "A single GLM is not a flexible ensemble. It is the same linear model as the default",
        "single-learner ensemble, but flexible learners need `SuperLearner`."
      ),
      "!" = if (linear_vimp) "Variable importance will use the linear-only estimator.",
      "i" = paste(
        "Run `install.packages(\"SuperLearner\")`, add learners with `add_*_model()`",
        "and re-run the analysis to use ensembles."
      )
    ),
    class = "tidyhte_warning_sl_fallback"
  )
}

#' Warn that variable importance falls back to the linear-only estimator.
#' @noRd
#' @keywords internal
warn_vimp_fallback <- function() {
  rlang::warn(
    c(
      paste(
        "`vimp` or `quadprog` is not installed, so variable importance",
        "will use the linear-only estimator."
      ),
      "!" = paste(
        "This compares nested linear models of the pseudo-outcome without sample splitting;",
        "it is only consistent if the true effect model is linear."
      ),
      "i" = paste(
        "Run `install.packages(c(\"vimp\", \"quadprog\"))` for non-parametric",
        "variable importance."
      )
    ),
    class = "tidyhte_warning_vimp_fallback"
  )
}

#' @noRd
#' @keywords internal
check_hte_cfg <- function(cfg) {
  checkmate::check_r6(cfg, classes = "HTE_cfg")
}

#' @noRd
#' @keywords internal
zero_range <- function(x, tol = .Machine$double.eps ^ 0.5) {
  if (length(x) == 1) return(TRUE)
  x <- range(x) / mean(x)
  isTRUE(all.equal(x[1], x[2], tolerance = tol))
}

#' @noRd
#' @keywords internal
#' @importFrom stats weighted.mean
clustered_se_of_mean <- function(y, cluster, weights = rep(1, length(y))) {
  n <- length(y)
  weights <- weights / sum(weights) * n
  H <- length(unique(cluster))
  yhat <- stats::weighted.mean(y, weights)
  if (H < n) {
    dplyr::tibble(r = y - yhat, w = weights, cl = cluster) %>%
      dplyr::group_by(.data$cl) %>%
      dplyr::summarize(r = sum(tcrossprod(.data$w) * tcrossprod(.data$r))) %>%
      dplyr::select("r") %>%
      unlist() -> cl_resids
  } else {
    cl_resids <- weights ^ 2 * (y - yhat) ^ 2
  }
  sqrt(sum(cl_resids) / n ^ 2 * H / (H - 1))
}
