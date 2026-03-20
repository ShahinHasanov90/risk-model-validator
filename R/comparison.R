#' @title Model Comparison
#'
#' @description Statistical tests for comparing two competing risk scoring
#'   models. Includes paired AUC tests (DeLong), McNemar's test for
#'   classification agreement, and Net Reclassification Improvement (NRI).
#'
#' @importFrom pROC roc roc.test
#' @importFrom stats chisq.test
#' @importFrom dplyr bind_rows
#' @name comparison
NULL

#' Paired AUC Test (DeLong)
#'
#' Compare the AUCs of two models fitted on the same data using DeLong's
#' non-parametric test for correlated ROC curves.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted_a Numeric vector of predicted probabilities from Model A.
#' @param predicted_b Numeric vector of predicted probabilities from Model B.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{auc_a}{AUC for Model A.}
#'     \item{auc_b}{AUC for Model B.}
#'     \item{auc_diff}{Difference (A - B).}
#'     \item{z_statistic}{Test statistic.}
#'     \item{p_value}{Two-sided p-value.}
#'   }
#'
#' @export
paired_auc_test <- function(actual, predicted_a, predicted_b) {
  stopifnot(length(actual) == length(predicted_a))
  stopifnot(length(actual) == length(predicted_b))
  stopifnot(all(actual %in% c(0, 1)))

  roc_a <- pROC::roc(response = actual, predictor = predicted_a, quiet = TRUE)
  roc_b <- pROC::roc(response = actual, predictor = predicted_b, quiet = TRUE)

  test_result <- pROC::roc.test(roc_a, roc_b, method = "delong")

  list(
    auc_a       = as.numeric(pROC::auc(roc_a)),
    auc_b       = as.numeric(pROC::auc(roc_b)),
    auc_diff    = as.numeric(pROC::auc(roc_a)) - as.numeric(pROC::auc(roc_b)),
    z_statistic = as.numeric(test_result$statistic),
    p_value     = test_result$p.value
  )
}

#' McNemar's Test for Model Comparison
#'
#' Compare the classification decisions of two models using McNemar's test.
#' This evaluates whether the two models disagree in a systematic way.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted_a Numeric vector of predicted probabilities from Model A.
#' @param predicted_b Numeric vector of predicted probabilities from Model B.
#' @param threshold Numeric. Classification threshold (default 0.5).
#'
#' @return A list with elements:
#'   \describe{
#'     \item{statistic}{McNemar chi-squared statistic.}
#'     \item{p_value}{P-value.}
#'     \item{contingency}{A 2x2 matrix of classification agreement.}
#'     \item{accuracy_a}{Accuracy of Model A.}
#'     \item{accuracy_b}{Accuracy of Model B.}
#'   }
#'
#' @export
mcnemar_model_test <- function(actual, predicted_a, predicted_b,
                               threshold = 0.5) {
  stopifnot(length(actual) == length(predicted_a))
  stopifnot(length(actual) == length(predicted_b))

  class_a <- as.integer(predicted_a >= threshold)
  class_b <- as.integer(predicted_b >= threshold)

  correct_a <- as.integer(class_a == actual)
  correct_b <- as.integer(class_b == actual)

  # Contingency table: rows = Model A correct/incorrect,
  #                     cols = Model B correct/incorrect
  contingency <- matrix(0, nrow = 2, ncol = 2,
                        dimnames = list(
                          ModelA = c("Correct", "Incorrect"),
                          ModelB = c("Correct", "Incorrect")
                        ))
  contingency[1, 1] <- sum(correct_a == 1 & correct_b == 1)
  contingency[1, 2] <- sum(correct_a == 1 & correct_b == 0)
  contingency[2, 1] <- sum(correct_a == 0 & correct_b == 1)
  contingency[2, 2] <- sum(correct_a == 0 & correct_b == 0)

  # Discordant cells
  b <- contingency[1, 2]  # A correct, B incorrect
  c <- contingency[2, 1]  # A incorrect, B correct

  # McNemar statistic with continuity correction
  if (b + c == 0) {
    stat <- 0
    p_val <- 1
  } else {
    stat <- (abs(b - c) - 1)^2 / (b + c)
    p_val <- stats::pchisq(stat, df = 1, lower.tail = FALSE)
  }

  list(
    statistic   = stat,
    p_value     = p_val,
    contingency = contingency,
    accuracy_a  = mean(correct_a),
    accuracy_b  = mean(correct_b)
  )
}

#' Net Reclassification Improvement (NRI)
#'
#' Compute the categorical NRI to assess whether a new model improves risk
#' classification compared to a reference model, given a set of risk
#' thresholds.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted_old Numeric vector of predicted probabilities from the old
#'   (reference) model.
#' @param predicted_new Numeric vector of predicted probabilities from the new
#'   (candidate) model.
#' @param thresholds Numeric vector of risk category boundaries. For example,
#'   `c(0.2, 0.5)` creates three categories: low (\<0.2), medium (0.2--0.5),
#'   high (\>0.5). Defaults to `c(0.2, 0.5)`.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{nri}{Total NRI (events + non-events).}
#'     \item{nri_events}{NRI for events only.}
#'     \item{nri_nonevents}{NRI for non-events only.}
#'     \item{reclassification_table}{A data.frame showing movement between
#'       risk categories.}
#'   }
#'
#' @export
compute_nri <- function(actual, predicted_old, predicted_new,
                        thresholds = c(0.2, 0.5)) {
  stopifnot(length(actual) == length(predicted_old))
  stopifnot(length(actual) == length(predicted_new))
  stopifnot(all(actual %in% c(0, 1)))

  # Classify into risk categories
  classify <- function(p, thresh) {
    breaks <- c(-Inf, thresh, Inf)
    labels <- paste0("Cat_", seq_along(breaks)[-length(breaks)])
    cut(p, breaks = breaks, labels = labels, include.lowest = TRUE)
  }

  cat_old <- classify(predicted_old, thresholds)
  cat_new <- classify(predicted_new, thresholds)

  # For events: proportion moving up minus proportion moving down
  events_idx <- actual == 1
  nonevents_idx <- actual == 0

  old_events <- as.integer(cat_old[events_idx])
  new_events <- as.integer(cat_new[events_idx])
  old_non    <- as.integer(cat_old[nonevents_idx])
  new_non    <- as.integer(cat_new[nonevents_idx])

  nri_events <- (sum(new_events > old_events) -
                   sum(new_events < old_events)) / sum(events_idx)
  nri_nonevents <- (sum(new_non < old_non) -
                      sum(new_non > old_non)) / sum(nonevents_idx)

  nri_total <- nri_events + nri_nonevents

  # Reclassification table
  reclass_df <- data.frame(
    old_category = cat_old,
    new_category = cat_new,
    actual       = actual,
    stringsAsFactors = FALSE
  )

  list(
    nri                    = nri_total,
    nri_events             = nri_events,
    nri_nonevents          = nri_nonevents,
    reclassification_table = reclass_df
  )
}

#' Compare Models
#'
#' Convenience wrapper that runs all comparison analyses between two models
#' and returns a summary list.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted_a Numeric vector of predicted probabilities from Model A.
#' @param predicted_b Numeric vector of predicted probabilities from Model B.
#' @param threshold Classification threshold (default 0.5).
#' @param nri_thresholds Risk category thresholds for NRI (default
#'   `c(0.2, 0.5)`).
#'
#' @return A list with elements `paired_auc`, `mcnemar`, `nri`.
#' @export
compare_models <- function(actual, predicted_a, predicted_b,
                           threshold = 0.5,
                           nri_thresholds = c(0.2, 0.5)) {
  list(
    paired_auc = paired_auc_test(actual, predicted_a, predicted_b),
    mcnemar    = mcnemar_model_test(actual, predicted_a, predicted_b,
                                    threshold = threshold),
    nri        = compute_nri(actual, predicted_a, predicted_b,
                             thresholds = nri_thresholds)
  )
}
