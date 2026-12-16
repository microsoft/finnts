# Reuse with feature selection, seasonal periods and external regressors
# (R/agent_model_reuse.R). Shared fixtures are in helper-agent-model-reuse.R.

test_that("feature selection runs only for trained models and reuse matches a full rerun", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  for (package in c("Boruta", "corrr", "ranger", "vip")) skip_if_not_installed(package)
  calls <- 0
  real <- run_feature_selection
  # real selection without its slow leave-one-feature-out step
  local_mocked_bindings(run_feature_selection = function(..., fast) {
    calls <<- calls + 1
    real(..., fast = TRUE)
  })
  first <- list(models = c("meanf", "glmnet"), feature_selection = TRUE)
  second <- list(models = c("snaive", "glmnet"), feature_selection = TRUE)
  result <- reuse_compare(first, second)
  expect_identical(result$fits, c(1, 0))
  # the source and the full rerun select features; the reusing iteration
  # trains only snaive, which doesn't use them
  expect_identical(calls, 2)
  expect_reuse_outputs_identical(result$reused, result$fresh)
})

test_that("a seasonal period change retrains only seasonal models", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  data <- reuse_series(regressor = TRUE)
  settings <- function(period) {
    list(models = c("stlm-ets", "glmnet"), data = data, external_regressors = "x1", seasonal_period = period)
  }
  result <- reuse_compare(settings(12), settings(6))
  # stlm-ets trains again; glmnet uses the regressor but not seasonal_period
  expect_identical(result$fits, c(1, 0))
  expect_reuse_outputs_identical(result$reused, result$fresh)
})
