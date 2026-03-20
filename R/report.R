#' @title Automated Report Generation
#'
#' @description Generate comprehensive model validation reports in HTML or PDF
#'   format using R Markdown templates. Reports include all standard metrics,
#'   diagnostic plots, and regulatory-ready formatting.
#'
#' @name report
NULL

#' Generate Validation Report
#'
#' Render a full model validation report from the included R Markdown template.
#' The report covers discrimination, calibration, stability, and data quality
#' metrics.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#' @param reference_scores Optional numeric vector of scores from the reference
#'   (development) period for stability analysis.
#' @param model_name Character. Name of the model (default "Risk Scoring
#'   Model").
#' @param output Character. Output file path (default
#'   "validation_report.html").
#' @param output_format Character. Either `"html_document"` (default) or
#'   `"pdf_document"`.
#' @param template Character. Path to a custom R Markdown template. If `NULL`,
#'   the built-in template is used.
#'
#' @return The output file path (invisibly).
#' @export
generate_validation_report <- function(actual,
                                       predicted,
                                       reference_scores = NULL,
                                       model_name = "Risk Scoring Model",
                                       output = "validation_report.html",
                                       output_format = "html_document",
                                       template = NULL) {
  stopifnot(length(actual) == length(predicted))
  stopifnot(all(actual %in% c(0, 1)))

  if (is.null(template)) {
    template <- system.file("rmd", "validation_report.Rmd",
                            package = "RiskModelValidator")
    if (template == "") {
      stop("Built-in report template not found. ",
           "Ensure the package is properly installed.", call. = FALSE)
    }
  }

  # Prepare parameters for the template
  params <- list(
    actual           = actual,
    predicted        = predicted,
    reference_scores = reference_scores,
    model_name       = model_name
  )

  output_dir <- dirname(output)
  output_file <- basename(output)

  rmarkdown::render(
    input       = template,
    output_file = output_file,
    output_dir  = output_dir,
    output_format = output_format,
    params      = params,
    envir       = new.env(parent = globalenv()),
    quiet       = TRUE
  )

  message("Validation report generated: ", output)
  invisible(output)
}

#' Collect All Validation Metrics
#'
#' Compute a comprehensive set of validation metrics in a single call. Useful
#' for programmatic access or feeding into custom report templates.
#'
#' @param actual Numeric vector of binary outcomes (0/1).
#' @param predicted Numeric vector of predicted probabilities.
#' @param reference_scores Optional numeric vector for PSI calculation.
#'
#' @return A named list of all computed metrics.
#' @keywords internal
collect_validation_metrics <- function(actual, predicted,
                                       reference_scores = NULL) {
  metrics <- list()

  # Discrimination
  metrics$auc <- compute_auc_ci(actual, predicted)
  metrics$gini <- compute_gini(actual, predicted)
  metrics$ks <- compute_ks(actual, predicted)

  # Calibration
  metrics$brier_score <- brier_score(actual, predicted)
  metrics$hosmer_lemeshow <- hosmer_lemeshow_test(actual, predicted)
  metrics$calibration_curve <- calibration_curve(actual, predicted)

  # Stability

  if (!is.null(reference_scores)) {
    metrics$psi <- compute_psi(reference_scores, predicted)
  }

  # Data quality
  metrics$n_obs <- length(actual)
  metrics$event_rate <- mean(actual)
  metrics$missing_predicted <- sum(is.na(predicted))

  metrics
}
