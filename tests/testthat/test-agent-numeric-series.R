# Agent searches and forecast updates on a series whose name looks like a
# number. CSV type guessing reads "123" as the number 123, whose hash names no
# file that preparation or selection uses. Shared fixtures are in
# helper-agent-model-reuse.R and helper-agent-custom-models.R.

test_that("an Agent search and forecast update keep a numeric-looking series name", {
  skip_on_cran()
  responses <- c(
    reuse_proposal(models_to_run = "meanf---snaive"),
    reuse_proposal(models_to_run = "meanf---snaive", lag_periods = "1---2")
  )
  loop <- reuse_agent_loop(responses, reuse = TRUE, max_iter = 2, id = "123")
  expect_identical(nrow(get_best_agent_run(loop$info)), 1L)

  forecast <- reuse_agent_update(loop)
  expect_true(nrow(forecast) > 0)
  expect_identical(unique(as.character(forecast$Combo)), "123")
  files <- list.files(loop$args$project_info$path, recursive = TRUE)
  expect_false(any(grepl(hash_data(123), files, fixed = TRUE)))
  expect_true(any(grepl(hash_data("123"), files, fixed = TRUE)))
})
