test_that("compute_psi returns correct structure", {
  set.seed(42)
  reference <- rnorm(500, mean = 0.5, sd = 0.15)
  monitoring <- rnorm(500, mean = 0.5, sd = 0.15)

  result <- compute_psi(reference, monitoring)

  expect_type(result, "list")
  expect_true(all(c("psi", "bin_table", "status") %in% names(result)))
  expect_gte(result$psi, 0)
  expect_s3_class(result$bin_table, "data.frame")
})

test_that("compute_psi detects distributional shift", {
  set.seed(42)
  reference <- rnorm(1000, mean = 0.4, sd = 0.1)
  monitoring <- rnorm(1000, mean = 0.7, sd = 0.1)

  result <- compute_psi(reference, monitoring)

  # Large shift should produce high PSI
expect_gt(result$psi, 0.25)
  expect_equal(result$status, "Red")
})

test_that("compute_psi stable distributions produce low PSI", {
  set.seed(42)
  reference <- rnorm(1000, mean = 0.5, sd = 0.1)
  monitoring <- rnorm(1000, mean = 0.5, sd = 0.1)

  result <- compute_psi(reference, monitoring)

  expect_lt(result$psi, 0.10)
  expect_equal(result$status, "Green")
})

test_that("characteristic_stability_index works for multiple features", {
  set.seed(42)
  ref_df <- data.frame(
    feat1 = rnorm(500, 0, 1),
    feat2 = rnorm(500, 5, 2),
    feat3 = rnorm(500, 10, 3)
  )
  mon_df <- data.frame(
    feat1 = rnorm(500, 0, 1),       # stable
    feat2 = rnorm(500, 5, 2),       # stable
    feat3 = rnorm(500, 15, 3)       # shifted
  )

  result <- characteristic_stability_index(ref_df, mon_df)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 3)
  expect_true(all(c("feature", "csi", "status") %in% names(result)))

  # feat3 should have the highest CSI (shifted distribution)
  expect_equal(result$feature[1], "feat3")
})

test_that("detect_feature_drift identifies drifting features", {
  set.seed(42)
  ref_df <- data.frame(
    stable_feat = rnorm(500, 0, 1),
    drift_feat  = rnorm(500, 0, 1)
  )
  mon_df <- data.frame(
    stable_feat = rnorm(500, 0, 1),
    drift_feat  = rnorm(500, 5, 1)  # large shift
  )

  result <- detect_feature_drift(ref_df, mon_df)

  expect_s3_class(result, "data.frame")
  expect_true(all(c("feature", "ks_statistic", "p_value",
                     "drift_detected") %in% names(result)))

  drift_row <- result[result$feature == "drift_feat", ]
  stable_row <- result[result$feature == "stable_feat", ]

  expect_true(drift_row$drift_detected)
  expect_false(stable_row$drift_detected)
})
