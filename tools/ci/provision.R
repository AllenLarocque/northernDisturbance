# CI provisioning: bootstrap Require, then install the test packages through Require.
# Kept out of the workflow file so that fixes do not need a workflow edit.

.repos <- c(
  PredictiveEcology = "https://predictiveecology.r-universe.dev",
  CRAN = "https://packagemanager.posit.co/cran/__linux__/noble/latest"
)

# Bootstrap: only `repos` is set. pkgType = "both" is invalid for install.packages() on Linux,
# so it must wait until Require is present.
options(repos = .repos)
source("https://raw.githubusercontent.com/PredictiveEcology/pemisc/refs/heads/development/R/getOrUpdatePkg.R")
getOrUpdatePkg("Require", "1.0.1.9003")

Require::setupOff()
options(pkgType = "both", repos = .repos)

# A package that could not be installed is a failure, not a warning.
.failed <- FALSE
withCallingHandlers(
  Require::Require(c("curl", "data.table", "digest", "jsonlite", "reproducible (>= 3.2.1.9095)",
                     "terra", "testthat", "pkgload", "withr"), require = FALSE),
  warning = function(w) {
    if (grepl("could not be installed", conditionMessage(w), fixed = TRUE)) {
      message("PROVISIONING FAILURE: ", conditionMessage(w))
      .failed <<- TRUE
    }
    invokeRestart("muffleWarning")
  })
if (.failed) quit(status = 1L)
