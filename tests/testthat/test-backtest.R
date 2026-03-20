test_that("walk_forward_validation returns correct structure", {
  set.seed(42)
  n <- 300
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = n)
  data <- data.frame(
    date = dates,
    x1   = rnorm(n),
    x2   = rnorm(n),
    y    = rbinom(n, 1, 0.3)
  )

  # Simple logistic regression wrapper
  train_fn <- function(train_data, feature_cols, actual_col) {
    formula <- as.formula(paste(actual_col, "~",
                                paste(feature_cols, collapse = " + ")))
    glm(formula, data = train_data, family = binomial())
  }

  predict_fn <- function(model, new_data, feature_cols) {
    predict(model, newdata = new_data, type = "response")
  }

  result <- walk_forward_validation(
    data         = data,
    time_col     = "date",
    actual_col   = "y",
    feature_cols = c("x1", "x2"),
    train_fn     = train_fn,
    predict_fn   = predict_fn,
    n_splits     = 3
  )

  expect_type(result, "list")
  expect_true(all(c("splits", "predictions", "metrics") %in% names(result)))
  expect_s3_class(result$splits, "data.frame")
  expect_s3_class(result$predictions, "data.frame")
  expect_s3_class(result$metrics, "data.frame")
})

test_that("walk_forward_validation validates inputs", {
  data <- data.frame(x = 1:10, y = rbinom(10, 1, 0.5))

  dummy_train <- function(d, f, a) NULL
  dummy_pred <- function(m, d, f) rep(0.5, nrow(d))

  expect_error(walk_forward_validation(
    data = data, time_col = "nonexistent",
    actual_col = "y", feature_cols = "x",
    train_fn = dummy_train, predict_fn = dummy_pred
  ))
})

test_that("walk_forward_validation produces per-fold metrics", {
  set.seed(42)
  n <- 200
  data <- data.frame(
    date = seq(as.Date("2023-01-01"), by = "day", length.out = n),
    x1   = rnorm(n),
    y    = rbinom(n, 1, 0.3)
  )

  train_fn <- function(d, fc, ac) {
    glm(as.formula(paste(ac, "~", paste(fc, collapse = "+"))),
        data = d, family = binomial())
  }
  predict_fn <- function(m, d, fc) predict(m, newdata = d, type = "response")

  result <- walk_forward_validation(
    data = data, time_col = "date", actual_col = "y",
    feature_cols = "x1", train_fn = train_fn, predict_fn = predict_fn,
    n_splits = 4
  )

  expect_true(nrow(result$metrics) >= 1)
  expect_true(all(c("fold", "auc", "brier_score") %in%
                    names(result$metrics)))
})

test_that("cumulative_performance returns correct structure", {
  set.seed(42)
  n <- 200
  actual <- rbinom(n, 1, 0.3)
  predicted <- runif(n)
  time <- seq(as.Date("2023-01-01"), by = "day", length.out = n)

  result <- cumulative_performance(actual, predicted, time, n_windows = 5)

  expect_s3_class(result, "data.frame")
  expect_true(all(c("window", "n_obs", "cumulative_auc",
                     "cumulative_brier") %in% names(result)))
  expect_true(all(diff(result$n_obs) >= 0))  # monotonically increasing
})

test_that("plot_cumulative_performance returns ggplot", {
  set.seed(42)
  n <- 100
  actual <- rbinom(n, 1, 0.3)
  predicted <- runif(n)
  time <- seq(as.Date("2023-01-01"), by = "day", length.out = n)

  cum_perf <- cumulative_performance(actual, predicted, time, n_windows = 4)
  p <- plot_cumulative_performance(cum_perf)

  expect_s3_class(p, "ggplot")
})
