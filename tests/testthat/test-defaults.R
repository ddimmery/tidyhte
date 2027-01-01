set.seed(20051920)

n <- 300
data <- dplyr::tibble(uid = 1:n) |>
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

expect_default_glms <- function(cfg) {
  for (slot in c("treatment", "outcome", "effect")) {
    checkmate::expect_r6(cfg[[slot]], classes = c("GLM_cfg", "Model_cfg"))
    expect_true(cfg[[slot]]$is_default)
  }
}

test_that("basic_config uses simple GLMs and never prompts or warns", {
  prompt <- local_install_prompt(c("SuperLearner", "vimp", "quadprog", "WeightedROC"))
  expect_no_warning(cfg <- basic_config())
  expect_length(prompt$offered, 0)
  expect_default_glms(cfg)
  expect_true(cfg$qoi$vimp$linear)
  expect_equal(cfg$qoi$diag$ps, c("AUC", "MSE"))
  expect_equal(cfg$qoi$diag$outcome, "MSE")
  expect_equal(cfg$qoi$diag$effect, "MSE")
})

test_that("basic_config is the same whatever is installed", {
  without <- local({
    mock_no_suggests()
    basic_config()
  })
  with <- basic_config()
  expect_default_glms(with)
  expect_equal(with$qoi$vimp$linear, without$qoi$vimp$linear)
  expect_equal(with$qoi$diag$ps, without$qoi$diag$ps)
})

test_that("HTE_cfg defaults are simple GLMs and never prompt or warn", {
  prompt <- local_install_prompt("SuperLearner")
  qoi <- QoI_cfg$new(ate = TRUE, diag = Diagnostics_cfg$new(ps = "MSE"))
  expect_no_warning(cfg <- HTE_cfg$new(qoi = qoi))
  expect_length(prompt$offered, 0)
  expect_default_glms(cfg)
})

test_that("only default models are marked as defaults", {
  expect_true(default_model_cfg()$is_default)
  expect_false(GLM_cfg$new()$is_default)
})

test_that("SuperLearner learners error when SuperLearner is unavailable", {
  prompt <- local_install_prompt("SuperLearner")
  cfg <- basic_config()
  expect_error(add_outcome_model(cfg, "SL.glmnet"), class = "rlib_error_package_not_found")
  expect_equal(prompt$offered, list("SuperLearner"))
  # The recipe is left as it was.
  expect_default_glms(cfg)
  expect_equal(cfg$qoi$diag$outcome, "MSE")
})

test_that("non-linear variable importance errors when vimp is unavailable", {
  prompt <- local_install_prompt(c("vimp", "quadprog"))
  cfg <- basic_config()
  expect_error(add_vimp(cfg), class = "rlib_error_package_not_found")
  expect_equal(prompt$offered, list(c("vimp", "quadprog")))
  expect_true(cfg$qoi$vimp$linear)
  checkmate::expect_r6(add_vimp(cfg, linear_only = TRUE), "HTE_cfg")
})

test_that("adding a learner to a default model requests the SuperLearner diagnostics", {
  skip_if_no_superlearner()
  cfg <- basic_config() |> add_outcome_model("SL.glmnet")
  checkmate::expect_r6(cfg$outcome, "SLEnsemble_cfg")
  expect_equal(cfg$outcome$SL.library, c("SL.glm", "SL.glmnet"))
  expect_equal(cfg$qoi$diag$outcome, c("MSE", "SL_risk", "SL_coefs"))
  expect_equal(cfg$qoi$diag$ps, c("AUC", "MSE"))
  # Adding another learner does not duplicate them.
  add_outcome_model(cfg, "SL.mean")
  expect_equal(cfg$qoi$diag$outcome, c("MSE", "SL_risk", "SL_coefs"))
  # An explicitly chosen GLM_cfg is upgraded without changing the diagnostics.
  qoi <- QoI_cfg$new(ate = TRUE, diag = Diagnostics_cfg$new(outcome = "MSE"))
  explicit <- HTE_cfg$new(
    treatment = GLM_cfg$new(), outcome = GLM_cfg$new(), effect = GLM_cfg$new(), qoi = qoi
  )
  add_outcome_model(explicit, "SL.glmnet")
  expect_equal(explicit$qoi$diag$outcome, "MSE")
})

test_that("checking the configuration warns once about default models", {
  mock_no_suggests()
  cfg <- basic_config()
  warnings <- character()
  withCallingHandlers(
    check_hte_cfg_requirements(cfg),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "`treatment`, `outcome`, `effect` models are the default")
  expect_match(warnings, "install.packages")
  # Explicitly chosen GLMs do not warn.
  qoi <- QoI_cfg$new(ate = TRUE, diag = Diagnostics_cfg$new(ps = "MSE"))
  explicit <- HTE_cfg$new(
    treatment = Known_cfg$new("ps"), outcome = GLM_cfg$new(), effect = GLM_cfg$new(), qoi = qoi
  )
  expect_no_warning(check_hte_cfg_requirements(explicit))
})

test_that("checking the configuration only lists the models that are still defaults", {
  skip_if_no_superlearner()
  cfg <- basic_config() |>
    add_known_propensity_score("ps") |>
    add_outcome_model("SL.glmnet")
  expect_warning(check_hte_cfg_requirements(cfg), "The `effect` model is the default")
})

test_that("checking the configuration offers WeightedROC when AUC is requested", {
  prompt <- local_install_prompt("WeightedROC")
  cfg <- basic_config()
  suppressWarnings(check_hte_cfg_requirements(cfg))
  expect_equal(prompt$offered, list("WeightedROC"))
  cfg <- basic_config() |> add_known_propensity_score("ps")
  reset_install_prompts()
  suppressWarnings(check_hte_cfg_requirements(cfg))
  expect_length(prompt$offered, 1)
})

test_that("non-linear VIMP without a SuperLearner effect model fails before fitting", {
  mock_no_suggests()
  cfg <- basic_config()
  cfg$qoi$vimp$linear <- FALSE
  expect_error(check_hte_cfg_requirements(cfg), class = "tidyhte_error_config")
  d <- attach_config(data, cfg) |> make_splits(uid, .num_splits = 4)
  expect_error(produce_plugin_estimates(d, y, a, x1, x2, x3), "linear_only = TRUE")
})

test_that("non-linear VIMP may be requested before the effect model is added", {
  skip_if_no_superlearner()
  cfg <- basic_config()
  cfg$qoi$vimp$linear <- FALSE
  cfg <- add_effect_model(cfg, "SL.glm")
  expect_no_error(suppressWarnings(check_hte_cfg_requirements(cfg)))
})

test_that("the full pipeline runs with the default GLMs and no optional packages", {
  mock_no_suggests()
  cfg <- basic_config() |>
    add_moderator("Stratified", "x2", "x3")

  d <- attach_config(data, cfg) |> make_splits(uid, .num_splits = 4)
  n_warn <- count_warnings(
    d <- produce_plugin_estimates(d, y, a, x1, x2, x3),
    "tidyhte_warning_default_model"
  )
  expect_equal(n_warn, 1)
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
    .pcate.cfg = NULL, .Model_cfg = cfg$effect
  )
  expect_false(any(is.na(fx$data$.pseudo_outcome_hat)))
})

test_that("predictions can be requested without a PCATE config", {
  mock_no_suggests()
  cfg <- basic_config() |> remove_vimp()
  cfg$qoi$predictions <- TRUE
  expect_null(cfg$qoi$pcate)

  d <- attach_config(data, cfg) |> make_splits(uid, .num_splits = 4)
  d <- suppressWarnings(produce_plugin_estimates(d, y, a, x1, x2, x3))
  d <- construct_pseudo_outcomes(d, y, a)
  # The effect model is fit on the moderators when there are no PCATE covariates.
  expect_no_warning(result <- estimate_QoI(d, x1, x2))
  preds <- dplyr::filter(result, estimand == "Predicted CATE")
  expect_equal(nrow(preds), n)
  expect_false(any(is.na(preds$estimate)))
  expect_false("PCATE" %in% result$estimand)
  # The true CATE is 1 + 0.5 * x1, so predictions should track x1.
  expect_gt(cor(preds$estimate, data$x1), 0.5)

  # Each prediction is labelled with its unit's identifier.
  expect_identical(preds$level, as.character(data$uid))

  # With no moderators at all there is nothing to fit the effect model on.
  expect_error(
    suppressMessages(estimate_QoI(d)),
    "require covariates for the effect model",
    class = "tidyhte_error_config"
  )
})

test_that("predictions carry unit identifiers through listwise deletion", {
  mock_no_suggests()
  cfg <- basic_config() |> remove_vimp()
  cfg$qoi$predictions <- TRUE

  # Non-sequential ids, so that they cannot be confused with row positions.
  data_ids <- dplyr::mutate(data, uid = paste0("unit-", rev(uid)))
  d <- attach_config(data_ids, cfg) |> make_splits(uid, .num_splits = 4)
  d <- suppressWarnings(produce_plugin_estimates(d, y, a, x1, x2, x3))
  d <- construct_pseudo_outcomes(d, y, a)
  # A moderator missing for some units drops them from estimation.
  dropped <- c(3, 57, 211)
  d$x1[dropped] <- NA
  expect_message(result <- estimate_QoI(d, x1, x2), "listwise deletion")
  preds <- dplyr::filter(result, estimand == "Predicted CATE")
  expect_identical(preds$level, d$uid[-dropped])

  # Joined back by id, predictions track the true CATE (1 + 0.5 * x1) of their unit.
  joined <- dplyr::inner_join(preds, data_ids, by = c("level" = "uid"))
  expect_equal(nrow(joined), n - length(dropped))
  expect_gt(cor(joined$estimate, joined$x1), 0.5)
})

test_that("with a known propensity score only the other default models are reported", {
  mock_no_suggests()
  cfg <- basic_config() |>
    add_known_propensity_score("ps")
  d <- attach_config(data, cfg) |> make_splits(uid, .num_splits = 4)
  expect_warning(
    d <- produce_plugin_estimates(d, y, a, x1, x2, x3),
    "`outcome`, `effect` models are the default"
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
