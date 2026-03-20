#' @title Model Stability Metrics
#'
#' @description Detect distributional shifts between development and monitoring
#'   samples. Includes Population Stability Index (PSI), Characteristic
#'   Stability Index (CSI), feature drift detection, and covariate shift tests.
#'
#' @importFrom stats ks.test quantile
#' @importFrom dplyr bind_rows arrange
#' @name stability
NULL

#' Population Stability Index (PSI)
#'
#' Measure the distributional shift of a score between a reference (development)
#' sample and a monitoring (production) sample. Guideline thresholds:
#' PSI < 0.10 (no significant shift), 0.10--0.25 (moderate), > 0.25 (major).
#'
#' @param reference Numeric vector. Score distribution in the reference sample.
#' @param monitoring Numeric vector. Score distribution in the monitoring sample.
#' @param n_bins Integer. Number of bins (default 10).
#' @param bins Optional numeric vector of bin edges. Overrides `n_bins` if
#'   provided.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{psi}{The total PSI value.}
#'     \item{bin_table}{A data.frame with per-bin proportions and contributions.}
#'     \item{status}{Character: "Green", "Amber", or "Red" based on thresholds.}
#'   }
#'
#' @export
compute_psi <- function(reference, monitoring, n_bins = 10L, bins = NULL) {
  stopifnot(is.numeric(reference), is.numeric(monitoring))
  stopifnot(length(reference) >= 1, length(monitoring) >= 1)

  if (is.null(bins)) {
    bins <- stats::quantile(reference,
                            probs = seq(0, 1, length.out = n_bins + 1L),
                            na.rm = TRUE)
    bins[1] <- -Inf
    bins[length(bins)] <- Inf
  }

  ref_counts <- as.numeric(table(cut(reference, breaks = bins,
                                      include.lowest = TRUE)))
  mon_counts <- as.numeric(table(cut(monitoring, breaks = bins,
                                      include.lowest = TRUE)))

  ref_pct <- ref_counts / sum(ref_counts)
  mon_pct <- mon_counts / sum(mon_counts)

  # Replace zeros with small constant to avoid log(0)
  epsilon <- 1e-4
  ref_pct <- pmax(ref_pct, epsilon)
  mon_pct <- pmax(mon_pct, epsilon)

  psi_contributions <- (mon_pct - ref_pct) * log(mon_pct / ref_pct)

  bin_table <- data.frame(
    bin         = seq_along(ref_pct),
    ref_pct     = ref_pct,
    mon_pct     = mon_pct,
    psi_contrib = psi_contributions,
    stringsAsFactors = FALSE
  )

  total_psi <- sum(psi_contributions)

  status <- if (total_psi < 0.10) {
    "Green"
  } else if (total_psi < 0.25) {
    "Amber"
  } else {
    "Red"
  }

  list(
    psi       = total_psi,
    bin_table = bin_table,
    status    = status
  )
}

#' Characteristic Stability Index (CSI)
#'
#' Compute PSI-style stability index for individual model features. This helps
#' pinpoint which covariates are drifting.
#'
#' @param reference_df A data.frame of features from the reference period.
#' @param monitoring_df A data.frame of features from the monitoring period.
#' @param feature_cols Character vector of column names to evaluate. Defaults to
#'   all shared numeric columns.
#' @param n_bins Integer. Number of bins per feature (default 10).
#'
#' @return A data.frame with columns `feature`, `csi`, `status`.
#' @export
characteristic_stability_index <- function(reference_df,
                                           monitoring_df,
                                           feature_cols = NULL,
                                           n_bins = 10L) {
  stopifnot(is.data.frame(reference_df), is.data.frame(monitoring_df))

  if (is.null(feature_cols)) {
    shared <- intersect(names(reference_df), names(monitoring_df))
    feature_cols <- shared[vapply(reference_df[shared], is.numeric,
                                  logical(1))]
  }

  results <- lapply(feature_cols, function(feat) {
    ref_vals <- reference_df[[feat]]
    mon_vals <- monitoring_df[[feat]]

    if (all(is.na(ref_vals)) || all(is.na(mon_vals))) {
      return(data.frame(feature = feat, csi = NA_real_, status = "Unknown",
                        stringsAsFactors = FALSE))
    }

    psi_result <- compute_psi(ref_vals[!is.na(ref_vals)],
                              mon_vals[!is.na(mon_vals)],
                              n_bins = n_bins)

    data.frame(
      feature = feat,
      csi     = psi_result$psi,
      status  = psi_result$status,
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results) |>
    dplyr::arrange(dplyr::desc(.data$csi))
}

#' Detect Feature Drift
#'
#' Apply two-sample Kolmogorov-Smirnov tests to each feature to detect
#' statistically significant distributional shifts between two periods.
#'
#' @param reference_df A data.frame of features from the reference period.
#' @param monitoring_df A data.frame of features from the monitoring period.
#' @param feature_cols Character vector of column names (default: all shared
#'   numeric columns).
#' @param alpha Significance level for drift detection (default 0.05).
#'
#' @return A data.frame with columns `feature`, `ks_statistic`, `p_value`,
#'   `drift_detected`.
#' @export
detect_feature_drift <- function(reference_df,
                                 monitoring_df,
                                 feature_cols = NULL,
                                 alpha = 0.05) {
  stopifnot(is.data.frame(reference_df), is.data.frame(monitoring_df))

  if (is.null(feature_cols)) {
    shared <- intersect(names(reference_df), names(monitoring_df))
    feature_cols <- shared[vapply(reference_df[shared], is.numeric,
                                  logical(1))]
  }

  results <- lapply(feature_cols, function(feat) {
    ref_vals <- reference_df[[feat]][!is.na(reference_df[[feat]])]
    mon_vals <- monitoring_df[[feat]][!is.na(monitoring_df[[feat]])]

    if (length(ref_vals) < 2 || length(mon_vals) < 2) {
      return(data.frame(
        feature        = feat,
        ks_statistic   = NA_real_,
        p_value        = NA_real_,
        drift_detected = NA,
        stringsAsFactors = FALSE
      ))
    }

    ks_res <- stats::ks.test(ref_vals, mon_vals)

    data.frame(
      feature        = feat,
      ks_statistic   = as.numeric(ks_res$statistic),
      p_value        = ks_res$p.value,
      drift_detected = ks_res$p.value < alpha,
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(results) |>
    dplyr::arrange(.data$p_value)
}
