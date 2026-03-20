test_that("calibration_curve returns correct structure", {
  set.seed(42)
  actual <- rbinom(200, 1, 0.3)
  predicted <- runif(200, 0, 1)

  result <- calibration_curve(actual, predicted, n_bins = 5)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 5)
  expect_true(all(c("bin", "mean_predicted", "mean_observed", "n",
                     "lower", "upper") %in% names(result)))
})

test_that("calibration_curve with perfect calibration shows diagonal", {
  set.seed(123)
  n <- 5000
  predicted <- runif(n, 0.1, 0.9)
  actual <- rbinom(n, 1, predicted)

  result <- calibration_curve(actual, predicted, n_bins = 10)
  result <- result[!is.na(result$mean_observed), ]

  # For well-calibrated predictions, mean_predicted and mean_observed

  # should be close (within tolerance for random variation)
  max_diff <- max(abs(result$mean_predicted - result$mean_observed))
  expect_lt(max_diff, 0.15)
})

test_that("calibration_curve validates inputs", {
  expect_error(calibration_curve(c(0, 1), c(0.5)))
  expect_error(calibration_curve(c(0, 2), c(0.5, 0.5)))
  expect_error(calibration_curve(c(0, 1), c(-0.1, 0.5)))
})

test_that("hosmer_lemeshow_test returns correct structure", {
  set.seed(42)
  actual <- rbinom(300, 1, 0.4)
  predicted <- runif(300, 0, 1)

  result <- hosmer_lemeshow_test(actual, predicted, n_groups = 10)

  expect_type(result, "list")
  expect_true(all(c("statistic", "df", "p_value", "table") %in% names(result)))
  expect_equal(result$df, 8)
  expect_s3_class(result$table, "data.frame")
  expect_equal(nrow(result$table), 10)
})

test_that("hosmer_lemeshow_test detects poor calibration", {
  set.seed(99)
  n <- 500
  actual <- rbinom(n, 1, 0.5)
  # Deliberately miscalibrated predictions
  predicted <- ifelse(actual == 1, runif(n, 0.0, 0.3), runif(n, 0.7, 1.0))

  result <- hosmer_lemeshow_test(actual, predicted)
  # With reverse predictions, the test should strongly reject
  expect_lt(result$p_value, 0.05)
})

test_that("brier_score computes correctly", {
  actual <- c(1, 0, 1, 0)
  predicted <- c(0.9, 0.1, 0.8, 0.2)

  bs <- brier_score(actual, predicted)
  expected <- mean((predicted - actual)^2)

  expect_equal(bs, expected)
  expect_lt(bs, 0.1)  # Good predictions should have low Brier score
})

test_that("brier_score perfect predictions yield zero", {
  actual <- c(1, 0, 1, 0, 1)
  predicted <- c(1, 0, 1, 0, 1)

  expect_equal(brier_score(actual, predicted), 0)
})

test_that("plot_calibration returns ggplot", {
  set.seed(42)
  actual <- rbinom(100, 1, 0.3)
  predicted <- runif(100)
  cal <- calibration_curve(actual, predicted)

  p <- plot_calibration(cal)
  expect_s3_class(p, "ggplot")
})
