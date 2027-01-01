#' @noRd
#' @keywords internal
predictor_factory <- function(cfg, ...) {
  if (!("model_class" %in% names(cfg))) {
    abort_model("Model configuration must include 'model_class' field.")
  } else if (cfg$model_class == "known") {
    KnownPredictor$new(cfg$covariate_name)
  } else if (cfg$model_class == "SL") {
    SLPredictor$new(cfg$SL.library, cfg$SL.env, family = cfg$family, ...)
  } else if (cfg$model_class == "KernelSmooth") {
    KernelSmoothPredictor$new(neval = cfg$neval, eval_min_quantile = cfg$eval_min_quantile)
  } else if (cfg$model_class == "Stratified") {
    StratifiedPredictor$new(cfg$covariate)
  } else if (cfg$model_class == "Constant") {
    ConstantPredictor$new()
  } else if (cfg$model_class == "GLM") {
    GLMPredictor$new(family = cfg$family)
  } else {
    abort_model(paste0("Unknown model class: '", cfg$model_class, "'."))
  }
}

#' @seealso [KnownPredictor], [ConstantPredictor], [SLPredictor], [KernelSmoothPredictor],
#' [StratifiedPredictor], [Model_cfg]
#' @keywords internal
Predictor <- R6::R6Class("Predictor",
  list(
    initialize = function(...) {
      warning("Not Implemented")
    },
    fit = function(labels, features) {
      abort_not_implemented("fit() method not implemented for base Predictor class")
    },
    predict = function(features) {
      abort_not_implemented("predict() method not implemented for base Predictor class")
    },
    predict_se = function(features) {
      abort_not_implemented("predict_se() method not implemented for base Predictor class")
    }
  )
)

#' @noRd
#' @keywords internal
KnownPredictor <- R6::R6Class("KnownPredictor",
  inherit = Predictor,
  public = list(
    model = NULL,
    covariate = character(),
    initialize = function(covariate) {
      self$covariate <- covariate
    },
    fit = function(data) {
      invisible(self)
    },
    predict = function(data) {
      dplyr::tibble(
        x = rep(NA_real_, nrow(data$model_frame)),
        estimate = data$model_frame[[self$covariate]],
        sample_size = rep(NA_real_, nrow(data$model_frame))
      )
    }
  )
)

#' @noRd
#' @keywords internal
ConstantPredictor <- R6::R6Class("ConstantPredictor",
  inherit = Predictor,
  public = list(
    model = NULL,
    covariate = character(),
    initialize = function() {
    },
    fit = function(data) {
      self$model <- dplyr::tibble(
        x = NA,
        estimate = weighted.mean(data$label, data$weights),
        sample_size = length(unique(data$cluster))
      )
      invisible(self)
    },
    predict = function(data) {
      self$model
    }
  )
)

# Returns the design matrix with exactly the columns seen at fit time. A mismatch
# means the two datasets were encoded differently, which must never be patched up.
#' @noRd
#' @keywords internal
align_features <- function(features, model_features) {
  missing_features <- setdiff(model_features, colnames(features))
  extra_features <- setdiff(colnames(features), model_features)
  if (length(missing_features) + length(extra_features) > 0) {
    msg <- "Features at prediction time do not match those the model was fit on."
    if (length(missing_features) > 0) {
      msg <- paste0(msg, " Missing: ", paste(missing_features, collapse = ", "), ".")
    }
    if (length(extra_features) > 0) {
      msg <- paste0(msg, " Unexpected: ", paste(extra_features, collapse = ", "), ".")
    }
    abort_model(paste(
      msg, "Encode both datasets with the same levels via the `.xlev` argument of `Model_data`."
    ))
  }
  features[, model_features, drop = FALSE]
}

#' @noRd
#' @keywords internal
SLPredictor <- R6::R6Class("SLPredictor",
  inherit = Predictor,
  public = list(
    model = list(),
    model_features = character(),
    SL.library = character(),
    SL.env = NULL,
    family = list(),
    initialize = function(SL.library, SL.env, family = stats::gaussian()) {
      self$SL.library <- SL.library
      self$SL.env <- SL.env
      self$family <- family
    },
    fit = function(data) {
      soft_require("SuperLearner", reason = "to fit a SuperLearner ensemble.")
      X_df <- tibble::as_tibble(data$features)
      self$model_features <- names(X_df)
      self$model <- muffle_warnings(SuperLearner::SuperLearner(
        Y = data$label, X = X_df, family = self$family,
        SL.library = self$SL.library, env = self$SL.env, cvControl = data$SL_cv_control(),
        obsWeights = data$weights
      ), "rank-deficient fit")
      invisible(self)
    },
    predict = function(data) {
      X_df <- tibble::as_tibble(align_features(data$features, self$model_features))
      pred <- muffle_warnings(
        drop(predict(self$model, newdata = X_df)$pred),
        "rank-deficient fit"
      )
      covs <- rep(NA_real_, length(pred))
      if (ncol(data$model_frame) == 1) covs <- drop(unlist(data$model_frame))
      dplyr::tibble(
        x = covs,
        estimate = pred,
        sample_size = rep(1, length(pred))
      )
    }
  )
)

#' @noRd
#' @keywords internal
GLMPredictor <- R6::R6Class("GLMPredictor",
  inherit = Predictor,
  public = list(
    model = NULL,
    model_features = character(),
    family = list(),
    initialize = function(family = stats::gaussian()) {
      self$family <- family
    },
    fit = function(data) {
      X <- as.matrix(data$features)
      self$model_features <- colnames(X)
      X <- cbind("(Intercept)" = 1, X)
      # Weights are normalized to mean one by `Model_data`, so they are typically
      # non-integer; for a binomial family `stats::glm.fit` warns about this
      # even though the weighted estimates are the intended ones.
      self$model <- muffle_warnings(
        stats::glm.fit(X, data$label, weights = data$weights, family = self$family),
        "non-integer #successes"
      )
      invisible(self)
    },
    predict = function(data) {
      X <- cbind("(Intercept)" = 1, align_features(data$features, self$model_features))
      # Aliased (rank-deficient) coefficients are `NA`; they contribute nothing.
      coefs <- self$model$coefficients
      coefs[is.na(coefs)] <- 0
      pred <- self$family$linkinv(drop(X %*% coefs))
      covs <- rep(NA_real_, length(pred))
      if (ncol(data$model_frame) == 1) covs <- drop(unlist(data$model_frame))
      dplyr::tibble(
        x = covs,
        estimate = unname(pred),
        sample_size = rep(1, length(pred))
      )
    }
  )
)

#' @noRd
#' @keywords internal
KernelSmoothPredictor <- R6::R6Class("KernelSmoothPredictor",
  inherit = Predictor,
  list(
    model = NULL,
    label = character(),
    covariates = character(),
    neval = integer(),
    eval_min_quantile = double(),
    initialize = function(neval, eval_min_quantile) {
      self$neval <- neval
      self$eval_min_quantile <- eval_min_quantile
    },
    fit = function(data) {
      self$label <- data$label
      self$covariates <- drop(data$features)
      if (any(data$weights != 1)) abort_package("`nprobust` does not support the use of weights.")
      eval_pts <- quantile(
        self$covariates,
        probs = seq(self$eval_min_quantile, 1 - self$eval_min_quantile, length = self$neval)
      )
      if (length(unique(self$covariates)) == length(self$covariates)) {
        self$model <- nprobust::lprobust(
          self$label,
          self$covariates,
          eval = eval_pts
        )
      } else {
        agg_tbl <- dplyr::tibble(y = self$label, x = self$covariates) |>
          dplyr::group_by(x) |>
          dplyr::summarize(y = mean(y), n = dplyr::n())
        agg_y <- agg_tbl$y
        agg_x <- agg_tbl$x
        bws <- nprobust::lpbwselect(agg_y, agg_x, eval = eval_pts, bwselect = "imse-dpi")
        self$model <- nprobust::lprobust(
          self$label,
          self$covariates,
          eval = eval_pts,
          # cluster = data$cluster, # no-lint
          h = bws$bws[, "h"]
        )
      }
      invisible(self)
    },
    predict = function(data) {
      ests <- self$model$Estimate[, c("eval", "tau.bc", "N")]
      dplyr::tibble(
        x = ests[, 1],
        estimate = ests[, 2],
        sample_size = ests[, 3]
      )
    },
    predict_se = function(data) {
      ests <- self$model$Estimate[, c("eval", "tau.bc", "se.rb", "N")]
      dplyr::tibble(
        x = ests[, 1],
        estimate = ests[, 2],
        std_error = ests[, 3],
        sample_size = ests[, 4]
      )
    }
  )
)

#' @noRd
#' @importFrom stats sd
#' @keywords internal
StratifiedPredictor <- R6::R6Class("StratifiedPredictor",
  inherit = Predictor,
  list(
    model = NULL,
    covariate = character(),
    map = NULL,
    initialize = function(covariate) {
      self$covariate <- covariate
    },
    fit = function(data) {
      self$map <- dplyr::tibble(
        x = unlist(data$model_frame),
        y = data$label,
        cluster = data$cluster,
        weights = data$weights
      ) |>
        dplyr::group_by(x) |>
        dplyr::summarize(
          estimate = stats::weighted.mean(y, w = weights),
          std_error = clustered_se_of_mean(y, cluster, weights = weights),
          sample_size = length(unique(cluster))
        )
      invisible(self)
    },
    predict = function(data) {
      # return the means for the requested buckets
      # check the overlap between requested buckets and available ones
      unq_vals <- unique(unlist(data$model_frame))
      dplyr::tibble(x = unq_vals, idx = seq_along(unq_vals)) |>
        dplyr::inner_join(self$map, by = "x") |>
        dplyr::arrange(idx) |>
        dplyr::select(x, estimate, sample_size)
    },
    predict_se = function(data) {
      # return mean and std err for requested buckets
      unq_vals <- unique(unlist(data$model_frame))
      dplyr::tibble(x = unq_vals, idx = seq_along(unq_vals)) |>
        dplyr::inner_join(self$map, by = "x") |>
        dplyr::arrange(idx) |>
        dplyr::select(x, estimate, std_error, sample_size)
    }
  )
)
