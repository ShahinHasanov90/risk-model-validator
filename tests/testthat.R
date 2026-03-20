# This file is part of the standard R package testing infrastructure.
# It is run by R CMD check and invokes testthat.

library(testthat)
library(RiskModelValidator)

test_check("RiskModelValidator")
