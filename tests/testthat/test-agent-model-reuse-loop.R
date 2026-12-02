# Scripted local Agent searches with model reuse on and off
# (R/agent_model_reuse.R). Shared fixtures are in helper-agent-model-reuse.R.

test_that("a scripted Agent search records the same iterations with fewer fits when reusing", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  responses <- c(
    reuse_proposal(models_to_run = "meanf---snaive---glmnet"),
    # lags change glmnet only
    reuse_proposal(models_to_run = "meanf---snaive---glmnet", lag_periods = "1---2"),
    # ets is new; snaive and glmnet (with these lags) were trained before
    reuse_proposal(models_to_run = "snaive---glmnet---ets", lag_periods = "1---2")
  )
  on <- reuse_agent_loop(responses, reuse = TRUE)
  off <- reuse_agent_loop(responses, reuse = FALSE, summarize = FALSE)

  iterations <- expect_reuse_loops_identical(on, off)
  expect_length(iterations, 3)
  expect_identical(off$fits[c("untuned", "tuned")], c(untuned = 6, tuned = 3))
  # iteration 2 trains glmnet; iteration 3 trains ets
  expect_identical(on$fits[c("untuned", "tuned")], c(untuned = 3, tuned = 2))
  # model summaries read the winning iteration's fits, copied or not
  summaries <- get_summarized_models(on$info)
  expect_true(nrow(summaries) > 0)
  expect_false(any(summaries$section == "error"))
})
