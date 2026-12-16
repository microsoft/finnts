# Prepare one stationary, outlier-cleaned multistep run of two monthly series
# once, then copy its logs and prepared artifacts into an isolated run root so
# every training arm starts from identical inputs. Models: multistep xgboost
# (two tuned candidates, also global) and snaive (no parameters). Shared by the
# training speed-up, restart and model-reuse tests.
# Input: destination path. Returns run info pointing there.
speedup_run <- local({
  cache <- new.env(parent = emptyenv())
  function(path) {
    if (is.null(cache$info)) {
      info <- set_run_info(
        project_name = "train-speedups", run_name = "test",
        path = withr::local_tempdir(.local_envir = cache),
        data_output = "csv", object_output = "rds", add_unique_id = FALSE
      )
      index <- seq_len(36)
      series_a <- 200 + 4 * index + 0.15 * index^2 + 12 * sin(2 * pi * index / 12)
      series_a[15] <- series_a[15] + 120
      series_b <- 500 - 3 * index + 20 * cos(2 * pi * index / 12) + (index %% 5) * 4
      prep_data(info,
        data.frame(
          Date = rep(seq(as.Date("2018-01-01"), by = "month", length.out = 36), 2),
          id = rep(c("A", "B"), each = 36), value = c(series_a, series_b)
        ),
        combo_variables = "id", target_variable = "value", date_type = "month",
        forecast_horizon = 2, recipes_to_run = "R1", multistep_horizon = TRUE,
        stationary = TRUE, box_cox = FALSE, clean_missing_values = FALSE, clean_outliers = TRUE
      )
      prep_models(info,
        models_to_run = c("xgboost", "snaive"), run_ensemble_models = FALSE,
        back_test_scenarios = 1, back_test_spacing = 1, num_hyperparameters = 2, pca = FALSE, seed = 123
      )
      cache$info <- info
    }
    info <- cache$info
    info$path <- path
    for (folder in c("logs", "prep_data", "prep_models")) {
      fs::dir_copy(fs::path(cache$info$path, folder), fs::path(path, folder))
    }
    fs::dir_create(fs::path(path, c("models", "forecasts")))
    info
  }
})
