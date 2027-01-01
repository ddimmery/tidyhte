# Regression tests for #12: design matrices built per fold must share one encoding.
set.seed(20051920)

n <- 400
d <- dplyr::tibble(
  uid = seq_len(n),
  x1 = rnorm(n),
  a = rbinom(n, 1, 0.5),
  g = sample(c("a", "b", "c"), n, replace = TRUE),
  h = sample(c("u", "v", "w"), n, replace = TRUE)
)
d <- make_splits(d, uid, .num_splits = 4)
# The baseline level of `h` ("u") only occurs in the first two splits, so it is
# absent from the other held-out folds (but present in every training set).
d$h[d$h == "u" & d$.split_id > 2] <- "v"
d$y <- d$x1 + d$a * (1 + (d$g == "b")) + 2 * (d$h == "v") + 4 * (d$h == "w") +
  rnorm(n, sd = 0.1)

predictor_cfgs <- function() {
  cfgs <- list(GLM = GLM_cfg$new())
  if (rlang::is_installed("SuperLearner")) {
    cfgs$SL <- SLEnsemble_cfg$new(learner_cfgs = list(SLLearner_cfg$new("SL.glm")))
  }
  cfgs
}

test_that("Model_data encodes subsets with the supplied levels", {
  full <- Model_data$new(d, y, x1, g, h)
  expect_equal(full$xlevels, list(g = c("a", "b", "c"), h = c("u", "v", "w")))

  fold <- dplyr::filter(d, h != "u")
  expect_false("hv" %in% colnames(Model_data$new(fold, y, x1, g, h)$features))
  encoded <- Model_data$new(fold, y, x1, g, h, .xlev = full$xlevels)
  expect_equal(colnames(encoded$features), colnames(full$features))
  expect_equal(encoded$features, full$features[d$h != "u", ], ignore_attr = TRUE)
  # The model frame keeps the original columns.
  expect_type(encoded$model_frame$h, "character")

  # A single-valued column (as in PCATE counterfactuals) is no longer an error.
  constant <- dplyr::mutate(d, h = "w")
  expect_error(Model_data$new(constant, y, x1, g, h), "contrasts")
  encoded <- Model_data$new(constant, y, x1, g, h, .xlev = full$xlevels)
  expect_equal(colnames(encoded$features), colnames(full$features))
  expect_true(all(encoded$features[, "hw"] == 1))

  # Logical and factor columns are handled in the same way.
  lgl <- dplyr::mutate(d, l = h == "w", f = factor(g))
  full_lgl <- Model_data$new(lgl, y, x1, f, l)
  sub_lgl <- Model_data$new(
    dplyr::filter(lgl, l, f != "a"), y, x1, f, l, .xlev = full_lgl$xlevels
  )
  expect_equal(colnames(sub_lgl$features), colnames(full_lgl$features))

  # Values outside of the supplied levels are an error rather than silently dropped.
  expect_error(
    Model_data$new(d, y, x1, g, h, .xlev = list(h = c("u", "v"))),
    "not among its known levels",
    class = "tidyhte_error_data"
  )
})

test_that("predictors are correct when a held-out fold lacks the baseline level", {
  for (cfg in predictor_cfgs()) {
    pred <- predictor_factory(cfg)
    train <- Model_data$new(d, y, x1, g, h)
    pred$fit(train)
    full <- pred$predict(train)$estimate

    keep <- d$h != "u"
    fold <- Model_data$new(d[keep, ], y, x1, g, h, .xlev = train$xlevels)
    expect_equal(pred$predict(fold)$estimate, full[keep])

    # Without the shared levels the columns differ: an error, not a zero-fill.
    expect_error(
      pred$predict(Model_data$new(d[keep, ], y, x1, g, h)),
      "do not match",
      class = "tidyhte_error_model"
    )
    # Likewise for a fold lacking a level of the first (fully dummy-coded) column.
    expect_error(
      pred$predict(Model_data$new(d[d$g != "a", ], y, x1, g, h)),
      "Missing: ga",
      class = "tidyhte_error_model"
    )
  }
})

test_that("cross-fit nuisance estimates use one encoding for every fold", {
  fct <- dplyr::mutate(d, g = factor(g), h = factor(h))
  ref <- rep(NA_real_, n)
  for (split_id in 1:4) {
    train <- fct[fct$.split_id != split_id & fct$a == 1, ]
    mod <- stats::lm(y ~ x1 + g + h, data = train)
    held <- fct$.split_id == split_id
    ref[held] <- suppressWarnings(stats::predict(mod, newdata = fct[held, ]))
  }
  for (cfg in predictor_cfgs()) {
    hte_cfg <- HTE_cfg$new(
      treatment = GLM_cfg$new(family = stats::binomial()), outcome = cfg,
      effect = GLM_cfg$new(), qoi = QoI_cfg$new(vimp = VIMP_cfg$new(linear_only = TRUE))
    )
    est <- suppressWarnings(
      produce_plugin_estimates(attach_config(d, hte_cfg), y, a, x1, g, h)
    )
    expect_equal(est$.mu1_hat, ref, tolerance = 1e-6, ignore_attr = TRUE)
    expect_type(est$h, "character")
  }
})

test_that("PCATE counterfactuals of a character moderator are encoded correctly", {
  for (cfg in predictor_cfgs()) {
    # A noise-free effect surface, so that the fitted effects are exact.
    fx_data <- dplyr::mutate(
      d, .weights = 1,
      .pseudo_outcome = x1 + (g == "b") + 2 * (h == "v") + 4 * (h == "w")
    )
    fx <- fit_fx_predictor(
      fx_data, .weights, ".pseudo_outcome", x1, g, h,
      .pcate.cfg = list(num_mc_samples = list(h = n)), .Model_cfg = cfg
    )
    expect_equal(fx$model$xlevels, list(g = c("a", "b", "c"), h = c("u", "v", "w")))
    expect_false(any(is.na(fx$data$.pseudo_outcome_hat)))

    # Setting the moderator to a single value for every row used to fail.
    expect_no_error(o <- fx$model$predict(fx$data, rlang::sym("h")))
    expect_equal(nrow(o), 3 * n)
    expect_false(any(is.na(o$.hte)))
    # Where the counterfactual equals the observed value, the prediction is the
    # cross-fit prediction for that unit.
    obs <- o$covariate_value == fx$data$h[match(o$.id, fx$data$uid)]
    expect_equal(o$.hte[obs], fx$data$.pseudo_outcome_hat[match(o$.id[obs], fx$data$uid)])
    # The effect of moving from "v" to "w" is 2 for every unit.
    by_value <- tapply(o$.hte, o$covariate_value, mean)
    expect_equal(unname(by_value["w"] - by_value["v"]), 2)
    expect_equal(unname(by_value["v"] - by_value["u"]), 2)
  }
})
