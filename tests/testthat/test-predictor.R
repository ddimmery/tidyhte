
test_that("predictor factory (SuperLearner)", {
  skip_if_no_superlearner()
  model_cfg <- SLEnsemble_cfg$new()
  checkmate::expect_r6(predictor_factory(model_cfg), classes = c("SLPredictor", "Predictor"))
})

test_that("predictor factory", {
  model_cfg <- GLM_cfg$new()
  checkmate::expect_r6(predictor_factory(model_cfg), classes = c("GLMPredictor", "Predictor"))

  model_cfg <- Constant_cfg$new()
  checkmate::expect_r6(predictor_factory(model_cfg), classes = "Predictor")

  model_cfg <- Known_cfg$new("test")
  checkmate::expect_r6(predictor_factory(model_cfg), classes = "Predictor")

  model_cfg <- Model_cfg$new()
  expect_error(predictor_factory(model_cfg), class = "tidyhte_error_model")

  expect_error(predictor_factory(list(model_class = "test")), class = "tidyhte_error_model")

  expect_error(predictor_factory("test"), class = "tidyhte_error_model")
})

test_that("base Predictor class", {
  expect_warning(pred <- Predictor$new(), "Not Implemented")
  expect_error(pred$fit(y, x), class = "tidyhte_error_not_implemented")
  expect_error(pred$predict(data), class = "tidyhte_error_not_implemented")
  expect_error(pred$predict_se(data), class = "tidyhte_error_not_implemented")
})

test_that("check check_nuisance_models", {
  df <- dplyr::tibble(a = 1:10, b = letters[1:10])
  expect_error(
    check_nuisance_models(df),
    class = "tidyhte_error_data"
  )
})

test_that("SL_predictor gives expected output", {
  skip_if_no_superlearner()
  slpred <- predictor_factory(
    SLEnsemble_cfg$new(learner_cfgs = list(
      SLLearner_cfg$new("SL.glm"), SLLearner_cfg$new("SL.gam")
    ))
  )
  df <- dplyr::tibble(
    uid = 1:100,
    x1 = rnorm(100),
    x2 = rnorm(100),
    x3 = sample(4, 100, replace = TRUE)
  ) %>% dplyr::mutate(
    y = x1 + x2 + x3 + rnorm(100),
    x3 = factor(x3)
  )
  df <- make_splits(df, uid, .num_splits = 5)
  data <- Model_data$new(df, y, x1, x2, x3)
  slpred$fit(data)
  expect_error(o <- slpred$predict(data), NA)
  checkmate::expect_data_frame(o, nrows = 100)
  expect_true(all(is.na(o$x)))

  data <- Model_data$new(df, y, x1)
  slpred$fit(data)
  expect_error(o <- slpred$predict(data), NA)
  checkmate::expect_data_frame(o, nrows = 100)
  expect_true(cor.test(o$x, o$estimate)$p.value < 0.05)
  expect_true(all(!is.na(o$x)))
  expect_equal(o$x, df$x1, ignore_attr = TRUE)
})

test_that("StratifiedPredictor uses weights for point estimates", {
  df <- dplyr::tibble(
    uid = 1:6,
    x = factor(c("a", "a", "a", "b", "b", "b")),
    y = c(1, 2, 10, 1, 2, 10),
    w = c(1, 1, 10, 10, 1, 1)
  )
  attr(df, "identifier") <- "uid"
  data <- Model_data$new(df, y, x, .weight_col = w)
  pred <- predictor_factory(Stratified_cfg$new("x"))
  pred$fit(data)

  expected_a <- stats::weighted.mean(c(1, 2, 10), c(1, 1, 10))
  expected_b <- stats::weighted.mean(c(1, 2, 10), c(10, 1, 1))

  out <- pred$predict(data)
  expect_equal(out$estimate[out$x == "a"], expected_a)
  expect_equal(out$estimate[out$x == "b"], expected_b)

  out_se <- pred$predict_se(data)
  expect_equal(out_se$estimate[out_se$x == "a"], expected_a)
  expect_equal(out_se$estimate[out_se$x == "b"], expected_b)
  expect_equal(
    out_se$std_error[out_se$x == "a"],
    clustered_se_of_mean(c(1, 2, 10), 1:3, weights = c(1, 1, 10))
  )
})
