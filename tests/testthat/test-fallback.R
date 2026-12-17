set.seed(20051920)

n <- 300
data <- dplyr::tibble(uid = 1:n) %>%
  dplyr::mutate(
    a = rbinom(n, 1, 0.5),
    ps = rep(0.5, n),
    x1 = rnorm(n),
    x2 = factor(sample(1:3, n, replace = TRUE)),
    x3 = rnorm(n),
    y = a + x1 + 0.5 * a * x1 + as.double(x2) + rnorm(n)
  )

# Pretend that no optional package is installed for the rest of the calling test.
mock_no_suggests <- function(.env = parent.frame()) {
  testthat::local_mocked_bindings(
    package_present = function(package) FALSE,
    .package = "tidyhte",
    .env = .env
  )
}

# Pretend that only the named optional packages are missing.
mock_missing <- function(..., .env = parent.frame()) {
  missing <- c(...)
  testthat::local_mocked_bindings(
    package_present = function(package) !(package %in% missing),
    .package = "tidyhte",
    .env = .env
  )
}

# Simulate an interactive session in which `missing` packages are not installed.
# Offering to install them records the request; if `accept` is TRUE they then
# count as installed, otherwise the offer fails like a declined prompt (or, with
# `accept = NA`, "succeeds" without the package becoming available).
# Returns an environment whose `offered` element lists each offer made.
local_install_prompt <- function(missing, accept = FALSE, .env = parent.frame()) {
  state <- new.env()
  state$offered <- list()
  state$installed <- character()
  present <- function(package) !(package %in% missing) || package %in% state$installed
  testthat::local_mocked_bindings(
    interactive_session = function() TRUE,
    package_present = present,
    soft_require = function(package, load = FALSE, reason = NULL) {
      if (all(vapply(package, present, logical(1)))) return(invisible())
      state$offered <- c(state$offered, list(package))
      if (isTRUE(accept)) {
        state$installed <- c(state$installed, package)
      } else if (isFALSE(accept)) {
        rlang::abort("declined", class = "rlib_error_package_not_found")
      }
      invisible()
    },
    .package = "tidyhte",
    .env = .env
  )
  reset_install_prompts()
  do.call(base::on.exit, list(quote(reset_install_prompts()), add = TRUE), envir = .env)
  state
}

count_warnings <- function(expr, class) {
  n <- 0
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, class)) n <<- n + 1
      invokeRestart("muffleWarning")
    }
  )
  n
}

test_that("basic_config never prompts or warns, and marks defaults as auto", {
  prompt <- local_install_prompt(c("SuperLearner", "vimp", "quadprog", "WeightedROC"))
  expect_no_warning(cfg <- basic_config())
  expect_length(prompt$offered, 0)
  for (slot in c("treatment", "outcome", "effect")) {
    checkmate::expect_r6(cfg[[slot]], classes = c("GLM_cfg", "Model_cfg"))
    expect_true(cfg[[slot]]$auto)
  }
  expect_true(cfg$qoi$vimp$auto)
  expect_true(cfg$qoi$vimp$linear)
  expect_true(all(c("AUC", "MSE", "SL_risk", "SL_coefs") %in% cfg$qoi$diag$ps))
})

test_that("HTE_cfg defaults never prompt or warn", {
  prompt <- local_install_prompt("SuperLearner")
  qoi <- QoI_cfg$new(ate = TRUE, diag = Diagnostics_cfg$new(ps = "MSE"))
  expect_no_warning(cfg <- HTE_cfg$new(qoi = qoi))
  expect_length(prompt$offered, 0)
  for (slot in c("treatment", "outcome", "effect")) {
    checkmate::expect_r6(cfg[[slot]], "GLM_cfg")
    expect_true(cfg[[slot]]$auto)
  }
})

test_that("default_model_cfg follows package availability", {
  local({
    mock_no_suggests()
    cfg <- default_model_cfg()
    checkmate::expect_r6(cfg, "GLM_cfg")
    expect_true(cfg$auto)
  })
  expect_false(GLM_cfg$new()$auto)
  skip_if_no_superlearner()
  checkmate::expect_r6(default_model_cfg(), "SLEnsemble_cfg")
})

test_that("resolve_hte_cfg falls back with one warning and leaves the config untouched", {
  mock_no_suggests()
  cfg <- basic_config()
  warnings <- character()
  withCallingHandlers(
    resolved <- resolve_hte_cfg(cfg),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "`treatment`, `outcome`, `effect` models are fit with a simple base-R GLM")
  expect_match(warnings, "linear-only")
  for (slot in c("treatment", "outcome", "effect")) {
    checkmate::expect_r6(resolved[[slot]], "GLM_cfg")
  }
  expect_false(any(tolower(resolved$qoi$diag$outcome) %in% c("sl_risk", "sl_coefs")))
  expect_true(resolved$qoi$vimp$linear)
  # The user's configuration keeps its SuperLearner diagnostics.
  expect_true(all(c("SL_risk", "SL_coefs") %in% cfg$qoi$diag$outcome))
})

test_that("resolve_hte_cfg leaves explicit GLM_cfg models alone", {
  prompt <- local_install_prompt(c("SuperLearner", "WeightedROC"))
  qoi <- QoI_cfg$new(ate = TRUE, diag = Diagnostics_cfg$new(outcome = c("MSE", "SL_risk")))
  cfg <- HTE_cfg$new(
    treatment = Known_cfg$new("ps"), outcome = GLM_cfg$new(), effect = GLM_cfg$new(), qoi = qoi
  )
  expect_no_warning(resolved <- resolve_hte_cfg(cfg))
  expect_length(prompt$offered, 0)
  expect_equal(resolved$qoi$diag$outcome, c("MSE", "SL_risk"))
})

test_that("resolve_hte_cfg offers each package once, then falls back when declined", {
  prompt <- local_install_prompt(c("SuperLearner", "vimp", "quadprog", "WeightedROC"))
  cfg <- basic_config()
  expect_equal(count_warnings(resolve_hte_cfg(cfg), "tidyhte_warning_sl_fallback"), 1)
  # vimp is not offered: non-linear VIMP is impossible without a SuperLearner effect model.
  expect_equal(prompt$offered, list("SuperLearner", "WeightedROC"))
  # Not asked again this session, but the fallback is still reported for each analysis.
  expect_equal(count_warnings(resolve_hte_cfg(cfg), "tidyhte_warning_sl_fallback"), 1)
  expect_length(prompt$offered, 2)
})

test_that("resolve_hte_cfg uses the full defaults once the offered packages are installed", {
  skip_if_no_superlearner()
  cfg <- local({
    mock_no_suggests()
    basic_config()
  })
  prompt <- local_install_prompt(
    c("SuperLearner", "vimp", "quadprog", "WeightedROC"),
    accept = TRUE
  )
  expect_no_warning(resolved <- resolve_hte_cfg(cfg))
  expect_equal(prompt$offered, list("SuperLearner", c("vimp", "quadprog"), "WeightedROC"))
  for (slot in c("treatment", "outcome", "effect")) {
    checkmate::expect_r6(resolved[[slot]], "SLEnsemble_cfg")
  }
  expect_false(resolved$qoi$vimp$linear)
  expect_true(all(c("SL_risk", "SL_coefs") %in% resolved$qoi$diag$outcome))
  # The configuration was built while nothing was installed, yet is not locked to that state.
  checkmate::expect_r6(cfg$outcome, "GLM_cfg")
})

test_that("resolve_hte_cfg falls back to linear VIMP with a warning when vimp is declined", {
  skip_if_no_superlearner()
  prompt <- local_install_prompt(c("vimp", "quadprog"))
  cfg <- basic_config()
  checkmate::expect_r6(cfg$effect, "SLEnsemble_cfg")
  expect_warning(resolved <- resolve_hte_cfg(cfg), class = "tidyhte_warning_vimp_fallback")
  expect_equal(prompt$offered, list(c("vimp", "quadprog")))
  expect_true(resolved$qoi$vimp$linear)
})

test_that("explicit non-linear VIMP without SuperLearner fails before fitting", {
  prompt <- local_install_prompt("SuperLearner")
  # `add_vimp()` no longer depends on the order of the recipe steps...
  cfg <- basic_config() %>% add_vimp(sample_splitting = FALSE)
  expect_false(cfg$qoi$vimp$auto)
  # ...the requirement is checked when the analysis starts.
  expect_error(
    suppressWarnings(resolve_hte_cfg(cfg)),
    class = "tidyhte_error_config"
  )
  d <- attach_config(data, cfg) %>% make_splits(uid, .num_splits = 4)
  expect_error(
    suppressWarnings(produce_plugin_estimates(d, y, a, x1, x2, x3)),
    "linear_only = TRUE"
  )
  cfg <- basic_config() %>% add_vimp(linear_only = TRUE)
  expect_true(suppressWarnings(resolve_hte_cfg(cfg))$qoi$vimp$linear)
})

test_that("the full pipeline runs with GLM nuisance models and no optional packages", {
  mock_no_suggests()
  cfg <- basic_config() %>%
    add_moderator("Stratified", x2, x3)

  d <- attach_config(data, cfg) %>% make_splits(uid, .num_splits = 4)
  n_warn <- count_warnings(
    d <- produce_plugin_estimates(d, y, a, x1, x2, x3),
    "tidyhte_warning_sl_fallback"
  )
  expect_equal(n_warn, 1)
  checkmate::expect_r6(attr(d, "HTE_cfg")$treatment, "GLM_cfg")
  expect_true(all(c(".pi_hat", ".mu1_hat", ".mu0_hat") %in% names(d)))
  expect_false(any(is.na(d$.mu1_hat)))
  d <- construct_pseudo_outcomes(d, y, a)
  expect_no_warning(result <- estimate_QoI(d, x2, x3))
  checkmate::expect_data_frame(result)
  expect_true(all(c("SATE", "MCATE", "VIMP", "MSE") %in% result$estimand))
  # AUC is skipped (with a message) because `WeightedROC` is treated as absent.
  expect_false("AUC" %in% result$estimand)
  # No spurious rows from diagnostics that could not be computed.
  expect_false(any(is.na(result$estimate)))
  ate <- dplyr::filter(result, estimand == "SATE")
  expect_gt(ate$estimate, 0.5)
  expect_lt(ate$estimate, 1.5)

  # The effect model (only fit for PCATEs / predictions) also works as a GLM.
  fx <- fit_fx_predictor(
    d, .weights, ".pseudo_outcome", x1, x2, x3,
    .pcate.cfg = NULL, .Model_cfg = attr(d, "HTE_cfg")$effect
  )
  expect_false(any(is.na(fx$data$.pseudo_outcome_hat)))
  # The user's configuration object was not modified by the analysis.
  expect_true(cfg$outcome$auto)
  expect_true("SL_risk" %in% cfg$qoi$diag$outcome)
})

test_that("with a known propensity score only the other default models fall back", {
  mock_no_suggests()
  cfg <- basic_config() %>%
    add_known_propensity_score("ps")
  d <- attach_config(data, cfg) %>% make_splits(uid, .num_splits = 4)
  expect_warning(
    d <- produce_plugin_estimates(d, y, a, x1, x2, x3),
    "`outcome`, `effect` models are fit"
  )
  d <- construct_pseudo_outcomes(d, y, a)
  expect_no_warning(result <- estimate_QoI(d, x1, x3))
  checkmate::expect_data_frame(result)
  expect_true(all(c("SATE", "VIMP", "MSE") %in% result$estimand))
  expect_false("AUC" %in% result$estimand)
})

test_that("AUC diagnostic offers to install WeightedROC before degrading", {
  prompt <- local_install_prompt("WeightedROC")
  df <- dplyr::tibble(y = rbinom(100, 1, 0.5), p = rep(0.5, 100), w = rep(1, 100))
  attr(df, "weights") <- "w"
  expect_message(
    result <- calculate_auc_diagnostic(df, "y", "p"),
    "`WeightedROC` is not installed"
  )
  expect_null(result)
  expect_equal(prompt$offered, list("WeightedROC"))
})

test_that("offer_install returns TRUE without prompting when the package is present", {
  testthat::local_mocked_bindings(
    soft_require = function(...) stop("should not be called"),
    .package = "tidyhte"
  )
  expect_true(offer_install("rlang"))
})

test_that("offer_install never prompts outside interactive sessions", {
  mock_no_suggests()
  testthat::local_mocked_bindings(
    interactive_session = function() FALSE,
    soft_require = function(...) stop("should not be called"),
    .package = "tidyhte"
  )
  reset_install_prompts()
  on.exit(reset_install_prompts(), add = TRUE)
  expect_false(offer_install(c("SuperLearner", "vimp")))
  expect_length(.tidyhte_state$declined, 0)
})

test_that("offer_install asks once per session for all missing packages", {
  prompt <- local_install_prompt(c("SuperLearner", "vimp"))
  expect_false(offer_install(c("SuperLearner", "vimp", "rlang")))
  expect_equal(prompt$offered, list(c("SuperLearner", "vimp")))
  # A declined package is not offered again, but a new one still is.
  expect_false(offer_install("SuperLearner"))
  expect_false(offer_install(c("vimp", "SuperLearner")))
  expect_length(prompt$offered, 1)
  reset_install_prompts()
  expect_false(offer_install("SuperLearner"))
  expect_length(prompt$offered, 2)
})

test_that("offer_install re-checks availability after a failed installation", {
  prompt <- local_install_prompt("SuperLearner", accept = NA)
  expect_false(offer_install("SuperLearner"))
  expect_false(offer_install("SuperLearner"))
  expect_length(prompt$offered, 1)
})

test_that("offer_install returns TRUE once the packages are installed", {
  prompt <- local_install_prompt(c("SuperLearner", "vimp"), accept = TRUE)
  expect_true(offer_install(c("SuperLearner", "vimp")))
  expect_true(offer_install("SuperLearner"))
  expect_length(prompt$offered, 1)
})

test_that("AUC diagnostic degrades with a message when WeightedROC is absent", {
  mock_no_suggests()
  df <- dplyr::tibble(y = rbinom(100, 1, 0.5), p = rep(0.5, 100), w = rep(1, 100))
  attr(df, "weights") <- "w"
  expect_message(
    result <- calculate_auc_diagnostic(df, "y", "p"),
    "`WeightedROC` is not installed"
  )
  expect_null(result)
})
