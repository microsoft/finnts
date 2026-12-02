# Reuse of tuned models under differencing, Box-Cox and two recipes
# (R/agent_model_reuse.R). Shared fixtures are in helper-agent-model-reuse.R.

test_that("a tuned model reused under differencing and Box-Cox matches a full rerun", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  first <- list(models = c("meanf", "glmnet"), stationary = TRUE, box_cox = TRUE)
  second <- list(models = c("snaive", "glmnet"), stationary = TRUE, box_cox = TRUE)
  result <- reuse_compare(first, second)
  # only snaive trains; glmnet's tuned, undifferenced and inverted forecasts are copied
  expect_identical(result$fits, c(1, 0))
  expect_reuse_outputs_identical(result$reused, result$fresh)
})

test_that("quarterly R1 and R2 models reused together match a full rerun", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  data <- reuse_series(periods = 28, by = "quarter")
  settings <- function(models) {
    list(models = models, recipes = c("R1", "R2"), date_type = "quarter", data = data)
  }
  result <- reuse_compare(settings(c("meanf", "glmnet")), settings(c("snaive", "glmnet")))
  expect_identical(result$fits, c(1, 0))
  expect_reuse_outputs_identical(result$reused, result$fresh)
})
