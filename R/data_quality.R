#' @title Data Quality Checks
#'
#' @description Assess data quality prior to model validation. Includes missing
#'   value analysis, feature distribution summaries, class balance assessment,
#'   and outlier detection.
#'
#' @importFrom dplyr bind_rows mutate pull
#' @importFrom ggplot2 ggplot aes geom_bar labs theme_minimal element_text
#' @importFrom utils head
#' @name data_quality
NULL

#' Missing Value Analysis
#'
#' Compute per-column missing value counts and percentages for a data.frame.
#'
#' @param data A data.frame to assess.
#' @param feature_cols Character vector of column names to check. If `NULL`
#'   (default), all columns are checked.
#'
#' @return A data.frame with columns `feature`, `n_missing`, `pct_missing`,
#'   `n_total`.
#' @export
missing_value_analysis <- function(data, feature_cols = NULL) {
  stopifnot(is.data.frame(data))

  if (is.null(feature_cols)) {
    feature_cols <- names(data)
  }

  results <- lapply(feature_cols, function(col) {
    vals <- data[[col]]
    n_miss <- sum(is.na(vals))
    data.frame(
      feature     = col,
      n_missing   = n_miss,
      pct_missing = round(n_miss / length(vals) * 100, 2),
      n_total     = length(vals),
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results) |>
    dplyr::arrange(dplyr::desc(.data$pct_missing))
}

#' Assess Data Quality
#'
#' Produce a comprehensive data quality summary including distributional
#' statistics for each numeric feature: mean, standard deviation, min, max,
#' quantiles, and number of unique values.
#'
#' @param data A data.frame.
#' @param feature_cols Character vector of numeric column names (default: all
#'   numeric columns).
#'
#' @return A data.frame with one row per feature and summary statistics.
#' @export
assess_data_quality <- function(data, feature_cols = NULL) {
  stopifnot(is.data.frame(data))

  if (is.null(feature_cols)) {
    feature_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  }

  results <- lapply(feature_cols, function(col) {
    vals <- data[[col]]
    vals_clean <- vals[!is.na(vals)]
    n_total <- length(vals)
    n_missing <- sum(is.na(vals))
    n_unique <- length(unique(vals_clean))

    if (length(vals_clean) == 0) {
      return(data.frame(
        feature     = col,
        n_total     = n_total,
        n_missing   = n_missing,
        pct_missing = 100,
        n_unique    = 0L,
        mean        = NA_real_,
        sd          = NA_real_,
        min         = NA_real_,
        q25         = NA_real_,
        median      = NA_real_,
        q75         = NA_real_,
        max         = NA_real_,
        stringsAsFactors = FALSE
      ))
    }

    qs <- stats::quantile(vals_clean, probs = c(0.25, 0.5, 0.75))

    data.frame(
      feature     = col,
      n_total     = n_total,
      n_missing   = n_missing,
      pct_missing = round(n_missing / n_total * 100, 2),
      n_unique    = n_unique,
      mean        = round(mean(vals_clean), 4),
      sd          = round(stats::sd(vals_clean), 4),
      min         = min(vals_clean),
      q25         = qs[[1]],
      median      = qs[[2]],
      q75         = qs[[3]],
      max         = max(vals_clean),
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results)
}

#' Assess Class Balance
#'
#' Compute class distribution statistics for a binary outcome variable. Reports
#' counts, proportions, and an imbalance ratio.
#'
#' @param actual Numeric or factor vector of class labels. For binary
#'   classification, expected values are 0/1.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{class_counts}{A named integer vector of counts per class.}
#'     \item{class_proportions}{A named numeric vector of proportions.}
#'     \item{n_total}{Total number of observations.}
#'     \item{imbalance_ratio}{Ratio of majority to minority class size.}
#'     \item{minority_class}{The label of the minority class.}
#'     \item{is_imbalanced}{Logical. TRUE if imbalance ratio exceeds 4:1.}
#'   }
#'
#' @export
assess_class_balance <- function(actual) {
  stopifnot(length(actual) > 0)

  counts <- table(actual)
  proportions <- prop.table(counts)
  n_total <- length(actual)

  minority_idx <- which.min(counts)
  majority_idx <- which.max(counts)

  imbalance_ratio <- as.numeric(counts[majority_idx] / counts[minority_idx])

  list(
    class_counts      = as.integer(counts),
    class_proportions = as.numeric(proportions),
    n_total           = n_total,
    imbalance_ratio   = round(imbalance_ratio, 2),
    minority_class    = names(counts)[minority_idx],
    is_imbalanced     = imbalance_ratio > 4
  )
}
