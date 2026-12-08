# Fast test runner for the review pipeline: unit tests on Analysis/utils.R.
# No data in generated_data/ is needed and no Stan model is compiled or fitted.
#
# Usage (from the repo root):
#   Rscript tests/run_all.R
#
# Prints one line "FAIL n, PASS m, SKIP k" and exits 1 when a test fails.

Sys.setenv(TESTTHAT_EDITION = "3")  # no DESCRIPTION file: set the edition here
suppressPackageStartupMessages(library(testthat))

res <- as.data.frame(test_dir(
  here::here("tests/testthat"),
  reporter = "summary",
  stop_on_failure = FALSE
))

n_fail <- sum(res$failed) + sum(res$error)
n_skip <- sum(res$skipped)
n_pass <- sum(res$nb) - sum(res$failed) - n_skip
cat(sprintf("FAIL %d, PASS %d, SKIP %d\n", n_fail, n_pass, n_skip))
quit(status = as.integer(n_fail > 0))
