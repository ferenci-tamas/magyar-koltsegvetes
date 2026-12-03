# Runs the tests of tests/testthat (see tests/README.md), from the folder of the
# project:
#
#   source("tests/testthat.R")
#
# or, as a command, which fails unless they all pass:
#
#   Rscript tests/testthat.R
#
# The test that compares the EU27's averages with Eurostat's own needs the internet:
# it's skipped offline, or with the environment variable KIADAS_TESTS_OFFLINE=true

# Showing every failure (testthat stops after the first 10 by default)
withr::with_options(
  list(testthat.progress.max_fails = Inf),
  testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = !interactive())
)
