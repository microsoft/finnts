# Custom Agent searches with model reuse on and off (R/agent_model_reuse.R).
# Shared fixtures are in helper-agent-model-reuse.R and
# helper-agent-custom-models.R.

test_that("custom models are copied until missing-value cleaning changes their C1 data", {
  skip_on_cran()
  custom <- list(business_mean = custom_agent_model())
  responses <- c(
    reuse_proposal(models_to_run = "business_mean---naive"),
    # snaive replaces naive; built-in choices never change the custom model's C1 data
    reuse_proposal(models_to_run = "business_mean---snaive"),
    # differencing changes built-in preparation only
    reuse_proposal(models_to_run = "business_mean---snaive", stationary = "TRUE"),
    # imputing missing values changes C1, so the custom model trains again
    reuse_proposal(models_to_run = "business_mean---snaive", stationary = "TRUE", clean_missing_values = "TRUE")
  )
  on <- reuse_agent_loop(responses, reuse = TRUE, max_iter = 4, custom_models = custom)
  off <- reuse_agent_loop(responses, reuse = FALSE, max_iter = 4, custom_models = custom, summarize = FALSE)

  iterations <- expect_reuse_loops_identical(on, off)
  expect_length(iterations, 4)
  expect_identical(off$fits[["custom"]], 4)
  expect_identical(on$fits[["custom"]], 2)
  summaries <- get_summarized_models(on$info)
  expect_true(any(summaries$name == "version_id"))
  expect_false(any(summaries$section == "error"))
})
