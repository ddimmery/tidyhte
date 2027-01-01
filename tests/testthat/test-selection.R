skip_if_missing_suggests("SuperLearner")

set.seed(20051920) # 20051920 is derived from 'test'

n <- 200
data <- dplyr::tibble(
  uid = 1:n,
  a = rbinom(n, 1, 0.5),
  w = runif(n, 0.5, 1.5),
  x1 = rnorm(n),
  x2 = factor(sample(1:3, n, replace = TRUE)),
  y1 = a + x1 + rnorm(n),
  y2 = x1 - a + rnorm(n)
)

cfg <- suppressWarnings(
  basic_config() |>
    add_moderator("Stratified", "x2") |>
    remove_vimp()
)

run <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("resolve_cols returns the selected column names", {
  nms <- c("x1", "y1")
  f <- function(...) resolve_cols(data, rlang::enquos(...))
  expect_identical(f(), character())
  expect_identical(f(x1, y1), c("x1", "y1"))
  expect_identical(f("x1", "y1"), c("x1", "y1"))
  expect_identical(f(dplyr::all_of(nms)), c("x1", "y1"))
  expect_identical(f(dplyr::starts_with("y")), c("y1", "y2"))
  expect_identical(f(!!!rlang::syms(nms)), c("x1", "y1"))
  expect_identical(f(x1, x1), "x1")
  expect_error(f(new = x1))
  expect_error(f(nope), "nope")
})

test_that("resolve_col requires exactly one column", {
  f <- function(col, ...) resolve_col(data, rlang::enquo(col), "col", ...)
  nm <- "y2"
  expect_identical(f(y1), "y1")
  expect_identical(f(dplyr::all_of(nm)), "y2")
  expect_error(f(c(y1, y2)), "`col` must select exactly one column, not 2")
  expect_error(f(dplyr::starts_with("zzz")), "not 0")
  expect_error(f(nope), "nope")
  expect_error(f(nope, missing_msg = "custom"), "custom", class = "tidyhte_error_data")
})

test_that("the pipeline gives the same results for names held in strings", {
  id <- "uid"
  trt <- "a"
  wts <- "w"
  covs <- c("x1", "x2")
  mods <- "x2"

  pipeline <- function(bare, outcome_str) {
    set.seed(1)
    d <- attach_config(data, cfg)
    if (bare) {
      d |>
        make_splits(uid, .num_splits = 2) |>
        produce_plugin_estimates(y2, a, x1, x2, .weights = w) |>
        construct_pseudo_outcomes(y2, a) |>
        estimate_QoI(x2)
    } else {
      d |>
        make_splits(dplyr::all_of(id), .num_splits = 2) |>
        produce_plugin_estimates(
          dplyr::all_of(outcome_str), dplyr::all_of(trt), dplyr::all_of(covs),
          .weights = dplyr::all_of(wts)
        ) |>
        construct_pseudo_outcomes(dplyr::all_of(outcome_str), dplyr::all_of(trt)) |>
        estimate_QoI(dplyr::all_of(mods))
    }
  }
  bare <- run(pipeline(TRUE))
  checkmate::expect_data_frame(bare, min.rows = 1)
  expect_equal(run(pipeline(FALSE, "y2")), bare)

  # A loop over outcomes, as in the README.
  results <- run(lapply(c("y1", "y2"), function(outcome_str) {
    dplyr::mutate(pipeline(FALSE, outcome_str), outcome = outcome_str)
  }))
  expect_equal(dplyr::select(results[[2]], -"outcome"), bare)
  expect_false(isTRUE(all.equal(results[[1]]$estimate, results[[2]]$estimate)))
  expect_true("y1" %in% results[[1]]$term)
})

test_that("strings and selection helpers are accepted", {
  set.seed(1)
  d <- run(
    attach_config(data, cfg) |>
      make_splits("uid", .num_splits = 2) |>
      produce_plugin_estimates("y1", "a", dplyr::starts_with("x"))
  )
  expect_identical(attr(d, "identifier"), "uid")
  expect_identical(attr(d, "weights"), ".weights")
  expect_true(all(c(".pi_hat", ".mu0_hat", ".mu1_hat") %in% names(d)))
})

test_that("invalid selections give informative errors", {
  d <- attach_config(data, cfg)
  expect_error(
    make_splits(d, nope, .num_splits = 2),
    "Invalid identifier", class = "tidyhte_error_data"
  )
  expect_error(
    make_splits(d, c(uid, a), .num_splits = 2),
    "`identifier` must select exactly one column"
  )
  d <- make_splits(d, uid, .num_splits = 2)
  expect_error(
    produce_plugin_estimates(d, c(y1, y2), a, x1),
    "`outcome` must select exactly one column"
  )
  expect_error(
    produce_plugin_estimates(d, y1, dplyr::starts_with("y"), x1),
    "`treatment` must select exactly one column"
  )
  expect_error(produce_plugin_estimates(d, y1, a, nope), "nope")
  expect_error(
    produce_plugin_estimates(d, y1, a, x1, .weights = nope),
    "Invalid weight column. Must exist in dataframe.", class = "tidyhte_error_data"
  )
})

test_that("add_moderator takes moderator names as strings", {
  mods <- c("x1", "x4")
  cfg_names <- function(cfg) names(cfg$qoi$mcate$cfgs)
  strings <- basic_config() |> add_moderator("Stratified", "x1", "x4")
  expect_true(all(mods %in% cfg_names(strings)))
  expect_identical(strings$qoi$mcate$cfgs$x1$covariate, "x1")
  expect_identical(
    cfg_names(basic_config() |> add_moderator("Stratified", c("x1", "x4"))),
    cfg_names(strings)
  )
  expect_identical(
    cfg_names(basic_config() |> add_moderator("Stratified", mods)),
    cfg_names(strings)
  )
  expect_identical(
    cfg_names(basic_config() |> add_moderator("Stratified", !!!mods)),
    cfg_names(strings)
  )
  expect_no_warning(basic_config() |> add_moderator("Stratified", mods, "x2"))
  expect_error(
    add_moderator(basic_config(), "Stratified", 1),
    "Moderators must be given as character vectors", class = "tidyhte_error_config"
  )
  expect_error(add_moderator(basic_config(), "Stratified", c(x1, x4)), "x1")
})

test_that("unquoted moderator names are deprecated but still work", {
  rlang::local_options(lifecycle_verbosity = "warning")
  expect_warning(
    bare <- basic_config() |> add_moderator("Stratified", x1, x4),
    class = "lifecycle_warning_deprecated"
  ) |>
    expect_warning(class = "lifecycle_warning_deprecated")
  strings <- basic_config() |> add_moderator("Stratified", "x1", "x4")
  expect_identical(names(bare$qoi$mcate$cfgs), names(strings$qoi$mcate$cfgs))
  expect_warning(
    add_moderator(basic_config(), "Stratified", x1),
    "add_moderator\\(hte_cfg, \"Stratified\", \"x1\"\\)"
  )
})
