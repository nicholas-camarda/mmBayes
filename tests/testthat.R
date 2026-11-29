library(testthat)

# Test files run in parallel, one R process per file (Config/testthat/parallel
# in DESCRIPTION); TESTTHAT_CPUS sets the number of workers.
if (!nzchar(Sys.getenv("TESTTHAT_CPUS"))) {
    Sys.setenv(TESTTHAT_CPUS = max(1L, min(4L, parallel::detectCores() - 1L)))
}
results <- test_local(".", reporter = "summary", stop_on_failure = TRUE)
