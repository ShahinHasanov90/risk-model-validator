test_that("compute_roc returns pROC roc object", {
  set.seed(42)
  actual <- rbinom(200, 1, 0.3)
  predicted <- ifelse(actual == 1, runif(200, 0.4, 1), runif(200, 0, 0.6))

  roc_obj <- compute_roc(actual, predicted)

  expect_s3_class(roc_obj, "roc")
  expect_true(as.numeric(pROC::auc(roc_obj)) > 0.5)
})

test_that("compute_auc_ci returns valid structure and interval", {
  set.seed(42)
  actual <- rbinom(300, 1, 0.4)
  predicted <- ifelse(actual == 1, runif(300, 0.3, 1), runif(300, 0, 0.7))

  result <- compute_auc_ci(actual, predicted)

  expect_type(result, "list")
  expect_true(all(c("auc", "ci_lower", "ci_upper", "conf_level") %in%
                    names(result)))
  expect_gte(result$auc, result$ci_lower)
  expect_lte(result$auc, result$ci_upper)
  expect_equal(result$conf_level, 0.95)
  expect_gte(result$ci_lower, 0)
  expect_lte(result$ci_upper, 1)
})

test_that("compute_gini returns value in expected range", {
  set.seed(42)
  actual <- rbinom(200, 1, 0.3)
  predicted <- ifelse(actual == 1, runif(200, 0.5, 1), runif(200, 0, 0.5))

  gini <- compute_gini(actual, predicted)

  expect_type(gini, "double")
  expect_gte(gini, -1)
  expect_lte(gini, 1)
  # With informative predictions, Gini should be positive
  expect_gt(gini, 0)
})

test_that("compute_ks returns correct structure", {
  set.seed(42)
  actual <- rbinom(200, 1, 0.3)
  predicted <- ifelse(actual == 1, runif(200, 0.4, 1), runif(200, 0, 0.6))

  result <- compute_ks(actual, predicted)

  expect_type(result, "list")
  expect_true(all(c("ks_statistic", "p_value", "ks_threshold") %in%
                    names(result)))
  expect_gte(result$ks_statistic, 0)
  expect_lte(result$ks_statistic, 1)
  expect_lt(result$p_value, 0.05)  # Informative model should separate classes
})

test_that("compute_ks with random predictions gives low KS", {
  set.seed(42)
  actual <- rbinom(500, 1, 0.5)
  predicted <- runif(500)

  result <- compute_ks(actual, predicted)

  # Random predictions should have KS near 0
  expect_lt(result$ks_statistic, 0.2)
})

test_that("precision_recall_curve returns valid data", {
  set.seed(42)
  actual <- rbinom(100, 1, 0.3)
  predicted <- runif(100)

  pr <- precision_recall_curve(actual, predicted)

  expect_s3_class(pr, "data.frame")
  expect_true(all(c("threshold", "precision", "recall", "f1_score") %in%
                    names(pr)))
  expect_true(all(pr$precision >= 0 & pr$precision <= 1))
  expect_true(all(pr$recall >= 0 & pr$recall <= 1))
  expect_true(all(pr$f1_score >= 0 & pr$f1_score <= 1))
})

test_that("plot_roc returns ggplot", {
  set.seed(42)
  actual <- rbinom(100, 1, 0.3)
  predicted <- runif(100)

  roc_obj <- compute_roc(actual, predicted)
  p <- plot_roc(roc_obj)

  expect_s3_class(p, "ggplot")
})

test_that("plot_precision_recall returns ggplot", {
  set.seed(42)
  actual <- rbinom(100, 1, 0.3)
  predicted <- runif(100)
  pr <- precision_recall_curve(actual, predicted)

  p <- plot_precision_recall(pr)
  expect_s3_class(p, "ggplot")
})
