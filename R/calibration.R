#' @title Calibration Analysis
#'
#' @description Assess whether predicted probabilities match observed event
#'   rates. Includes Hosmer-Lemeshow goodness-of-fit test, calibration curve
#'   construction, expected-vs-observed plots, and Brier score computation.
#'
#' @importFrom stats pchisq quantile
#' @importFrom dplyr summarise group_by mutate n
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_abline geom_errorbar
#'   labs theme_minimal
#' @name calibration
NULL

#' Calibration Curve
#'
#' Bin predicted probabilities and compute observed event rates per bin to
#' produce a calibration curve.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities in \[0, 1\].
#' @param n_bins Integer. Number of equally spaced bins (default 10).
#'
#' @return A data.frame with columns:
#'   \describe{
#'     \item{bin}{Integer bin index.}
#'     \item{mean_predicted}{Mean predicted probability in the bin.}
#'     \item{mean_observed}{Observed event rate in the bin.}
#'     \item{n}{Number of observations in the bin.}
#'     \item{lower}{Lower edge of the bin.}
#'     \item{upper}{Upper edge of the bin.}
#'   }
#'
#' @export
calibration_curve <- function(actual, predicted, n_bins = 10L) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))
  stopifnot(all(predicted >= 0 & predicted <= 1))
  stopifnot(n_bins >= 2L)

  breaks <- seq(0, 1, length.out = n_bins + 1L)
  bin_idx <- findInterval(predicted, breaks, all.inside = TRUE)

  df <- data.frame(actual = actual, predicted = predicted, bin = bin_idx,
                   stringsAsFactors = FALSE)

  result <- lapply(seq_len(n_bins), function(b) {
    sub <- df[df$bin == b, ]
    if (nrow(sub) == 0L) {
      return(data.frame(
        bin = b,
        mean_predicted = (breaks[b] + breaks[b + 1L]) / 2,
        mean_observed = NA_real_,
        n = 0L,
        lower = breaks[b],
        upper = breaks[b + 1L],
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      bin = b,
      mean_predicted = mean(sub$predicted),
      mean_observed = mean(sub$actual),
      n = nrow(sub),
      lower = breaks[b],
      upper = breaks[b + 1L],
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(result)
}

#' Plot Calibration Curve
#'
#' Produce a ggplot of predicted vs observed probabilities with a 45-degree
#' reference line indicating perfect calibration.
#'
#' @param cal_df A data.frame returned by [calibration_curve()].
#' @param title Character. Plot title (default "Calibration Curve").
#'
#' @return A `ggplot` object.
#' @export
plot_calibration <- function(cal_df, title = "Calibration Curve") {
  cal_df <- cal_df[!is.na(cal_df$mean_observed), ]

  ggplot2::ggplot(cal_df, ggplot2::aes(x = mean_predicted,
                                        y = mean_observed)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                         color = "grey50") +
    ggplot2::geom_point(ggplot2::aes(size = n), color = "#2C3E50") +
    ggplot2::geom_line(color = "#E74C3C", linewidth = 0.8) +
    ggplot2::labs(
      title = title,
      x = "Mean Predicted Probability",
      y = "Observed Event Rate",
      size = "Bin Size"
    ) +
    ggplot2::theme_minimal()
}

#' Hosmer-Lemeshow Goodness-of-Fit Test
#'
#' Assess calibration by comparing observed and expected event counts across
#' decile bins of predicted probability. The test statistic follows an
#' approximate chi-squared distribution with `n_groups - 2` degrees of freedom.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#' @param n_groups Integer. Number of groups (default 10).
#'
#' @return A list with elements:
#'   \describe{
#'     \item{statistic}{The Hosmer-Lemeshow chi-squared statistic.}
#'     \item{df}{Degrees of freedom.}
#'     \item{p_value}{P-value from the chi-squared distribution.}
#'     \item{table}{A data.frame of observed vs expected counts per group.}
#'   }
#'
#' @export
hosmer_lemeshow_test <- function(actual, predicted, n_groups = 10L) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))
  stopifnot(n_groups >= 2L)

  n <- length(actual)
  ord <- order(predicted)
  actual <- actual[ord]
  predicted <- predicted[ord]

  # Create groups of approximately equal size
  groups <- cut(seq_len(n),
                breaks = quantile(seq_len(n),
                                  probs = seq(0, 1, length.out = n_groups + 1L)),
                include.lowest = TRUE, labels = FALSE)

  tbl <- lapply(seq_len(n_groups), function(g) {
    idx <- which(groups == g)
    obs_events <- sum(actual[idx])
    obs_non    <- length(idx) - obs_events
    exp_events <- sum(predicted[idx])
    exp_non    <- length(idx) - exp_events

    data.frame(
      group       = g,
      n           = length(idx),
      obs_events  = obs_events,
      exp_events  = exp_events,
      obs_non     = obs_non,
      exp_non     = exp_non,
      stringsAsFactors = FALSE
    )
  })

  tbl_df <- dplyr::bind_rows(tbl)

  # Chi-squared statistic
  hl_stat <- sum(
    (tbl_df$obs_events - tbl_df$exp_events)^2 /
      pmax(tbl_df$exp_events, 1e-10) +
      (tbl_df$obs_non - tbl_df$exp_non)^2 /
      pmax(tbl_df$exp_non, 1e-10)
  )

  df <- n_groups - 2L
  p_value <- stats::pchisq(hl_stat, df = df, lower.tail = FALSE)

  list(
    statistic = hl_stat,
    df        = df,
    p_value   = p_value,
    table     = tbl_df
  )
}

#' Brier Score
#'
#' Compute the Brier score, which measures the mean squared difference between
#' predicted probabilities and binary outcomes. Lower is better; 0 is perfect.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#'
#' @return A single numeric value (the Brier score).
#'
#' @export
brier_score <- function(actual, predicted) {

  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))

  mean((predicted - actual)^2)
}
