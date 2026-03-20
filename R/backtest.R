#' @title Backtesting Framework
#'
#' @description Time-based train/test splitting, walk-forward validation, and
#'   cumulative performance tracking for risk scoring models.
#'
#' @importFrom dplyr bind_rows summarise group_by mutate n
#' @importFrom ggplot2 ggplot aes geom_line geom_point labs theme_minimal
#' @name backtest
NULL

#' Walk-Forward Validation
#'
#' Perform walk-forward (expanding or sliding window) cross-validation over
#' a time-ordered dataset. At each step the model is trained on historical
#' data and evaluated on the next time window.
#'
#' @param data A data.frame ordered by time.
#' @param time_col Character. Name of the date/time column.
#' @param actual_col Character. Name of the binary outcome column (0/1).
#' @param feature_cols Character vector of predictor column names.
#' @param train_fn A function with signature `function(train_data, feature_cols,
#'   actual_col)` that returns a fitted model object.
#' @param predict_fn A function with signature `function(model, new_data,
#'   feature_cols)` that returns a numeric vector of predicted probabilities.
#' @param n_splits Integer. Number of temporal splits (default 5).
#' @param window Character. Either `"expanding"` (default) or `"sliding"`.
#' @param min_train_frac Numeric. Minimum fraction of data in the first training
#'   window (default 0.3).
#'
#' @return A list with elements:
#'   \describe{
#'     \item{splits}{A data.frame with columns `fold`, `train_start`,
#'       `train_end`, `test_start`, `test_end`, `n_train`, `n_test`.}
#'     \item{predictions}{A data.frame with columns `fold`, `actual`,
#'       `predicted`.}
#'     \item{metrics}{A data.frame with per-fold AUC and Brier score.}
#'   }
#'
#' @export
walk_forward_validation <- function(data,
                                    time_col,
                                    actual_col,
                                    feature_cols,
                                    train_fn,
                                    predict_fn,
                                    n_splits = 5L,
                                    window = c("expanding", "sliding"),
                                    min_train_frac = 0.3) {
  window <- match.arg(window)
  stopifnot(is.data.frame(data))
  stopifnot(time_col %in% names(data))
  stopifnot(actual_col %in% names(data))
  stopifnot(all(feature_cols %in% names(data)))
  stopifnot(n_splits >= 2L)


  # Sort by time

data <- data[order(data[[time_col]]), ]
  n <- nrow(data)

  # Determine split boundaries
  min_train_size <- max(floor(n * min_train_frac), 2L)
  remaining <- n - min_train_size
  step_size <- max(floor(remaining / n_splits), 1L)

  splits_info <- list()
  all_preds <- list()

  for (i in seq_len(n_splits)) {
    test_end <- min(min_train_size + i * step_size, n)
    test_start <- min_train_size + (i - 1L) * step_size + 1L

    if (test_start > n || test_start >= test_end) break

    if (window == "expanding") {
      train_start <- 1L
    } else {
      # Sliding window: same size as the initial training set
      train_start <- max(1L, test_start - min_train_size)
    }
    train_end <- test_start - 1L

    train_data <- data[train_start:train_end, ]
    test_data <- data[test_start:test_end, ]

    # Fit model
    model <- train_fn(train_data, feature_cols, actual_col)

    # Predict
    preds <- predict_fn(model, test_data, feature_cols)

    splits_info[[i]] <- data.frame(
      fold        = i,
      train_start = data[[time_col]][train_start],
      train_end   = data[[time_col]][train_end],
      test_start  = data[[time_col]][test_start],
      test_end    = data[[time_col]][test_end],
      n_train     = nrow(train_data),
      n_test      = nrow(test_data),
      stringsAsFactors = FALSE
    )

    all_preds[[i]] <- data.frame(
      fold      = i,
      actual    = test_data[[actual_col]],
      predicted = preds,
      stringsAsFactors = FALSE
    )
  }

  splits_df <- dplyr::bind_rows(splits_info)
  preds_df <- dplyr::bind_rows(all_preds)

  # Compute per-fold metrics
  metrics <- compute_fold_metrics(preds_df)

  list(
    splits      = splits_df,
    predictions = preds_df,
    metrics     = metrics
  )
}

#' Compute per-fold metrics
#'
#' Internal helper that computes AUC and Brier score for each fold.
#'
#' @param preds_df A data.frame with `fold`, `actual`, `predicted`.
#' @return A data.frame with columns `fold`, `auc`, `brier_score`.
#' @keywords internal
compute_fold_metrics <- function(preds_df) {
  folds <- unique(preds_df$fold)
  metrics_list <- lapply(folds, function(f) {
    sub <- preds_df[preds_df$fold == f, ]
    auc_val <- tryCatch(
      as.numeric(pROC::auc(pROC::roc(sub$actual, sub$predicted, quiet = TRUE))),
      error = function(e) NA_real_
    )
    brier <- mean((sub$actual - sub$predicted)^2)
    data.frame(fold = f, auc = auc_val, brier_score = brier,
               stringsAsFactors = FALSE)
  })
  dplyr::bind_rows(metrics_list)
}

#' Cumulative Performance Tracking
#'
#' Compute running AUC and Brier score as more data accumulates over time.
#' Useful for monitoring whether model performance degrades over successive
#' scoring windows.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#' @param time A Date or POSIXct vector of observation timestamps.
#' @param n_windows Integer. Number of cumulative windows (default 10).
#'
#' @return A data.frame with columns `window`, `time_up_to`, `n_obs`,
#'   `cumulative_auc`, `cumulative_brier`.
#'
#' @export
cumulative_performance <- function(actual, predicted, time, n_windows = 10L) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(length(actual) == length(time))
  stopifnot(n_windows >= 2L)

  ord <- order(time)
  actual <- actual[ord]
  predicted <- predicted[ord]
  time <- time[ord]

  n <- length(actual)
  window_sizes <- unique(round(seq(max(floor(n * 0.1), 10), n,
                                   length.out = n_windows)))

  results <- lapply(window_sizes, function(k) {
    k <- min(k, n)
    a <- actual[1:k]
    p <- predicted[1:k]

    auc_val <- tryCatch(
      as.numeric(pROC::auc(pROC::roc(a, p, quiet = TRUE))),
      error = function(e) NA_real_
    )
    brier <- mean((a - p)^2)

    data.frame(
      window          = which(window_sizes == k),
      time_up_to      = as.character(time[k]),
      n_obs           = k,
      cumulative_auc  = auc_val,
      cumulative_brier = brier,
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results)
}

#' Plot Cumulative Performance
#'
#' Visualise cumulative AUC and Brier score over time windows.
#'
#' @param cum_perf A data.frame returned by [cumulative_performance()].
#'
#' @return A `ggplot` object.
#' @export
plot_cumulative_performance <- function(cum_perf) {
  df_long <- tidyr::pivot_longer(
    cum_perf,
    cols = c("cumulative_auc", "cumulative_brier"),
    names_to = "metric",
    values_to = "value"
  )
  df_long$metric <- gsub("cumulative_", "", df_long$metric)

  ggplot2::ggplot(df_long, ggplot2::aes(x = n_obs, y = value,
                                         color = metric)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(size = 2) +
    ggplot2::labs(
      title = "Cumulative Model Performance",
      x = "Number of Observations",
      y = "Metric Value",
      color = "Metric"
    ) +
    ggplot2::theme_minimal()
}
