#' @title Discrimination Metrics
#'
#' @description Evaluate how well a model separates positive from negative
#'   cases. Includes ROC curves, AUC with confidence intervals (DeLong method),
#'   Gini coefficient, Kolmogorov-Smirnov statistic, and precision-recall
#'   curves.
#'
#' @importFrom pROC roc auc ci.auc
#' @importFrom stats ks.test sd
#' @importFrom ggplot2 ggplot aes geom_line geom_abline geom_ribbon labs
#'   theme_minimal scale_color_manual
#' @name discrimination
NULL

#' Compute ROC Curve
#'
#' Build a receiver operating characteristic curve using the pROC package.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#'
#' @return A `pROC::roc` object.
#' @export
compute_roc <- function(actual, predicted) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))

  pROC::roc(response = actual, predictor = predicted, quiet = TRUE)
}

#' Plot ROC Curve
#'
#' Produce a ggplot of the ROC curve with AUC annotation.
#'
#' @param roc_obj A `pROC::roc` object returned by [compute_roc()].
#' @param title Character. Plot title.
#'
#' @return A `ggplot` object.
#' @export
plot_roc <- function(roc_obj, title = "ROC Curve") {
  roc_df <- data.frame(
    fpr = 1 - roc_obj$specificities,
    tpr = roc_obj$sensitivities
  )
  roc_df <- roc_df[order(roc_df$fpr), ]

  auc_val <- round(as.numeric(pROC::auc(roc_obj)), 4)
  label <- paste0("AUC = ", auc_val)

  ggplot2::ggplot(roc_df, ggplot2::aes(x = fpr, y = tpr)) +
    ggplot2::geom_line(color = "#2980B9", linewidth = 1) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                         color = "grey50") +
    ggplot2::annotate("text", x = 0.6, y = 0.2, label = label, size = 5,
                      color = "#2C3E50") +
    ggplot2::labs(
      title = title,
      x = "False Positive Rate (1 - Specificity)",
      y = "True Positive Rate (Sensitivity)"
    ) +
    ggplot2::theme_minimal()
}

#' AUC with Confidence Interval (DeLong Method)
#'
#' Compute the area under the ROC curve and a confidence interval using
#' DeLong's variance estimator.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#' @param conf_level Numeric. Confidence level (default 0.95).
#'
#' @return A list with elements `auc`, `ci_lower`, `ci_upper`, `conf_level`.
#' @export
compute_auc_ci <- function(actual, predicted, conf_level = 0.95) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(conf_level > 0 && conf_level < 1)

  roc_obj <- pROC::roc(response = actual, predictor = predicted, quiet = TRUE)
  ci_obj <- pROC::ci.auc(roc_obj, conf.level = conf_level, method = "delong")

  list(
    auc        = as.numeric(ci_obj[2]),
    ci_lower   = as.numeric(ci_obj[1]),
    ci_upper   = as.numeric(ci_obj[3]),
    conf_level = conf_level
  )
}

#' Gini Coefficient
#'
#' Compute the Gini coefficient, defined as `2 * AUC - 1`. Values range from
#' 0 (random) to 1 (perfect discrimination).
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#'
#' @return A single numeric value.
#' @export
compute_gini <- function(actual, predicted) {
  stopifnot(length(actual) == length(predicted))

  roc_obj <- pROC::roc(response = actual, predictor = predicted, quiet = TRUE)
  auc_val <- as.numeric(pROC::auc(roc_obj))
  2 * auc_val - 1
}

#' Kolmogorov-Smirnov Statistic
#'
#' Compute the KS statistic, which measures the maximum separation between
#' the cumulative distribution functions of predicted probabilities for
#' positive and negative cases.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{ks_statistic}{The maximum absolute difference between CDFs.}
#'     \item{p_value}{P-value from the two-sample KS test.}
#'     \item{ks_threshold}{The predicted probability at which the max
#'       separation occurs.}
#'   }
#'
#' @export
compute_ks <- function(actual, predicted) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))

  pos_scores <- predicted[actual == 1]
  neg_scores <- predicted[actual == 0]

  ks_result <- stats::ks.test(pos_scores, neg_scores)

  # Find the threshold of maximum separation
  all_thresholds <- sort(unique(predicted))
  ecdf_pos <- ecdf(pos_scores)
  ecdf_neg <- ecdf(neg_scores)
  diffs <- abs(ecdf_pos(all_thresholds) - ecdf_neg(all_thresholds))
  max_idx <- which.max(diffs)

  list(
    ks_statistic = as.numeric(ks_result$statistic),
    p_value      = ks_result$p.value,
    ks_threshold = all_thresholds[max_idx]
  )
}

#' Precision-Recall Curve
#'
#' Compute precision and recall at each unique threshold.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#'
#' @return A data.frame with columns `threshold`, `precision`, `recall`,
#'   `f1_score`.
#' @export
precision_recall_curve <- function(actual, predicted) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))

  thresholds <- sort(unique(predicted), decreasing = TRUE)

  results <- lapply(thresholds, function(t) {
    pred_class <- as.integer(predicted >= t)
    tp <- sum(pred_class == 1 & actual == 1)
    fp <- sum(pred_class == 1 & actual == 0)
    fn <- sum(pred_class == 0 & actual == 1)

    precision <- ifelse(tp + fp > 0, tp / (tp + fp), 0)
    recall    <- ifelse(tp + fn > 0, tp / (tp + fn), 0)
    f1        <- ifelse(precision + recall > 0,
                        2 * precision * recall / (precision + recall), 0)

    data.frame(
      threshold = t,
      precision = precision,
      recall    = recall,
      f1_score  = f1,
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results)
}

#' Plot Precision-Recall Curve
#'
#' @param pr_df A data.frame returned by [precision_recall_curve()].
#' @param title Character. Plot title.
#'
#' @return A `ggplot` object.
#' @export
plot_precision_recall <- function(pr_df, title = "Precision-Recall Curve") {
  df_long <- tidyr::pivot_longer(
    pr_df,
    cols = c("precision", "recall", "f1_score"),
    names_to = "metric",
    values_to = "value"
  )

  ggplot2::ggplot(pr_df, ggplot2::aes(x = recall, y = precision)) +
    ggplot2::geom_line(color = "#8E44AD", linewidth = 1) +
    ggplot2::geom_point(size = 0.8, color = "#8E44AD", alpha = 0.5) +
    ggplot2::labs(
      title = title,
      x = "Recall",
      y = "Precision"
    ) +
    ggplot2::theme_minimal()
}
