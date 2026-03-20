# Risk Model Validator

![R](https://img.shields.io/badge/R-%3E%3D%204.3-blue.svg)
![License](https://img.shields.io/badge/license-MIT-green.svg)

## Overview

Comprehensive ML model validation toolkit for trade risk scoring systems. Provides a
backtesting framework, calibration curves, discrimination analysis, stability metrics,
and regulatory compliance reports. Designed for customs and financial model governance
workflows where rigorous, auditable validation is required.

## Features

- **ROC/AUC Analysis** -- Receiver operating characteristic curves with confidence
  intervals via DeLong's method, Gini coefficient computation.
- **Calibration Plots** -- Hosmer-Lemeshow goodness-of-fit test, expected vs observed
  probability plots, Brier score decomposition.
- **Kolmogorov-Smirnov Test** -- Two-sample KS statistic for score distribution
  separation between classes.
- **Population Stability Index (PSI)** -- Detect distributional shifts between
  development and monitoring samples; includes Characteristic Stability Index (CSI)
  for individual features.
- **Characteristic Analysis** -- Feature-level performance breakdowns, weight-of-evidence
  tables, information value computation.
- **Model Comparison** -- Paired AUC tests, McNemar's test for classification agreement,
  Net Reclassification Improvement (NRI), and Integrated Discrimination Improvement (IDI).
- **Backtesting Framework** -- Time-based train/test splits, walk-forward validation,
  cumulative performance tracking across temporal windows.
- **Automated Reports** -- R Markdown templates for full model validation reports with
  all metrics, plots, and regulatory-ready formatting.

## Installation

```r
# Install from source
devtools::install()

# Or install dependencies and load
devtools::load_all()
```

## Quick Start

```r
library(RiskModelValidator)

# Load your scored dataset
data <- read.csv("scored_portfolio.csv")

# Discrimination analysis
roc_result <- compute_roc(data$actual, data$predicted)
plot_roc(roc_result)

# Calibration assessment
cal <- calibration_curve(data$actual, data$predicted, n_bins = 10)
plot_calibration(cal)

# Population stability
psi <- compute_psi(data$predicted[train_idx], data$predicted[test_idx])

# Generate full validation report
generate_validation_report(
  actual    = data$actual,
  predicted = data$predicted,
  output    = "validation_report.html"
)
```

## Project Structure

```
risk-model-validator/
+-- R/
|   +-- backtest.R        # Walk-forward backtesting
|   +-- calibration.R     # Calibration curves & Hosmer-Lemeshow
|   +-- comparison.R      # Paired model comparison tests
|   +-- data_quality.R    # Data quality & class balance checks
|   +-- discrimination.R  # ROC, AUC, Gini, KS
|   +-- report.R          # Automated report generation
|   +-- stability.R       # PSI, CSI, drift detection
+-- tests/testthat/       # Unit tests
+-- inst/rmd/             # R Markdown report templates
+-- vignettes/            # Long-form documentation
```

## Testing

```bash
make test       # Run testthat suite
make check      # R CMD check
make build      # Build source package
make document   # Generate roxygen2 docs
```

## License

MIT License. See [LICENSE](LICENSE) for details.
