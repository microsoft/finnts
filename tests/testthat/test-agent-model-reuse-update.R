# Forecast updates from a winning iteration that copied models
# (R/agent_model_reuse.R). Shared fixtures are in helper-agent-model-reuse.R
# and helper-agent-custom-models.R.

test_that("a forecast update from an iteration with copied custom outputs matches one without reuse", {
  skip_on_cran()
  custom <- list(business_mean = custom_agent_model())
  responses <- c(
    reuse_proposal(models_to_run = "business_mean---meanf"),
    # the custom model is copied into this better, winning iteration
    reuse_proposal(models_to_run = "business_mean---naive")
  )
  on <- reuse_agent_loop(responses, reuse = TRUE, max_iter = 2, custom_models = custom)
  off <- reuse_agent_loop(responses, reuse = FALSE, max_iter = 2, custom_models = custom)
  expect_reuse_loops_identical(on, off)
  expect_identical(on$fits[["custom"]], 1)
  expect_identical(sub(".*_", "", get_best_agent_run(on$info)$best_run_name), "1")

  # the update audits and refits the winner from the copied artifacts
  expect_identical(reuse_agent_update(on), reuse_agent_update(off))
})
