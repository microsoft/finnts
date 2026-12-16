# Fixtures for model reuse between Agent iterations (R/agent_model_reuse.R).
# A later iteration copies models an earlier one trained on identical inputs;
# tests compare its saved forecasts, fits and logs with a full rerun's.

# One series with trend and seasonality, optionally with a regressor x1.
# Input: series id, number of periods, date step and whether to add x1.
# Returns a data frame with id, Date, value (and x1).
reuse_series <- function(id = "A", periods = 36, by = "month", regressor = FALSE) {
  index <- seq_len(periods)
  data <- data.frame(id = id, Date = seq(as.Date("2018-01-01"), by = by, length.out = periods),
    value = 100 + 2 * index + 10 * sin(2 * pi * index / 12))
  if (regressor) data$x1 <- 50 + index + 5 * cos(2 * pi * index / 6)
  data
}

# Run name of local Agent iteration `n` of run "rid" for series `id`.
reuse_run_name <- function(n, id = "A") {
  paste0("agent_rid_", hash_data(id), "_20260101T000000Z_", n)
}

# Prepare, train and finalize one local Agent-style iteration of one series,
# as submit_fcst_run() does. `reuse` is the in-memory plan train_models()
# gets; other arguments are the iteration's settings. Returns the run info.
reuse_iteration <- function(path, n, models, lag_periods = NULL, rolling_window_periods = NULL,
                            data_output = "csv", reuse = NULL, id = "A", data = reuse_series(id),
                            date_type = "month", recipes = "R1", stationary = FALSE, box_cox = FALSE,
                            seasonal_period = NULL, external_regressors = NULL, feature_selection = FALSE,
                            inner_parallel = FALSE, weekly_to_daily = FALSE) {
  info <- set_run_info(project_name = paste0("reuse_", hash_data(id)), run_name = reuse_run_name(n, id),
    path = path, data_output = data_output, object_output = "rds", add_unique_id = FALSE)
  info$combo <- hash_data(id)
  info$single_series_project <- TRUE
  prep_data(info, data, combo_variables = "id", target_variable = "value", date_type = date_type,
    forecast_horizon = 3, external_regressors = external_regressors, recipes_to_run = recipes,
    lag_periods = lag_periods, rolling_window_periods = rolling_window_periods, multistep_horizon = FALSE,
    stationary = stationary, box_cox = box_cox, clean_missing_values = FALSE, clean_outliers = FALSE)
  prep_models(info, models_to_run = models, run_ensemble_models = FALSE, back_test_scenarios = 2,
    back_test_spacing = 1, num_hyperparameters = 2, seasonal_period = seasonal_period)
  info$model_reuse <- reuse
  train_models(info, run_global_models = FALSE, run_local_models = TRUE, seed = 123,
    feature_selection = feature_selection, inner_parallel = inner_parallel)
  info$model_reuse <- NULL
  final_models(info, average_models = TRUE, max_model_average = 3, weekly_to_daily = weekly_to_daily)
  info
}

# Run name of global Agent iteration `n` of run "rid"; global runs put
# hash_data("all") where local runs put the series hash.
reuse_global_run_name <- function(n) {
  paste0("agent_rid_", hash_data("all"), "_20260101T000000Z_", n)
}

# Several monthly series with different levels and slopes, so a global
# model learns across them. Input: series ids. Returns id, Date and value.
reuse_global_data <- function(ids = c("A", "B", "C")) {
  dplyr::bind_rows(lapply(seq_along(ids), function(index) {
    data <- reuse_series(ids[[index]], periods = 30)
    data$value <- data$value * (1 + index / 4) + index * seq_len(nrow(data))
    data
  }))
}

# Four monthly series crossing two segments with two products, for a grouped
# hierarchy. Returns Segment, Product, Date and value.
reuse_hierarchy_data <- function() {
  grid <- tidyr::expand_grid(Segment = c("Commercial", "Consumer"), Product = c("Office", "Xbox"))
  dplyr::bind_rows(lapply(seq_len(nrow(grid)), function(index) {
    data <- reuse_series(periods = 30)
    data$value <- data$value * (1 + index / 4) + index * seq_len(nrow(data))
    data.frame(Segment = grid$Segment[[index]], Product = grid$Product[[index]], Date = data$Date,
      value = data$value)
  }))
}

# Write `n` one-row run logs (columns from `row(name, rare)`) into `path`'s
# logs folder under `project_name`, for runs named `name(i)`. The run whose
# file sorts second gets `rare = TRUE`: a combined read of more than 200
# files guesses column types from a sample of rows that skips the second, so
# its values are the ones a sampled read would lose. Returns that run's name
# and the sorted log paths.
write_logs_with_rare_row <- function(path, project_name, n, name, row) {
  fs::dir_create(fs::path(path, "logs"))
  info <- list(project_name = project_name, path = path)
  files <- vapply(seq_len(n), function(i) {
    info$run_name <- name(i)
    as.character(local_artifact_path(info, "logs", extension = "csv"))
  }, character(1))
  rare <- order(basename(files), method = "radix")[[2]]
  for (i in seq_len(n)) {
    utils::write.csv(row(name(i), i == rare), files[[i]], row.names = FALSE, na = "")
  }
  list(rare = name(rare), paths = sort(files, method = "radix"))
}

# Prepare, train and finalize one global Agent-style iteration over several
# series, as submit_fcst_run() does for the global search: global models
# only, trained once on every series. `reuse` is the in-memory plan
# train_models() gets; other arguments are the iteration's settings.
# `forecast_approach = "grouped_hierarchy"` trains on the hierarchy nodes of
# reuse_hierarchy_data() and reconciles them in final_models().
# Returns the run info.
reuse_global_iteration <- function(path, n, models = "xgboost", ids = c("A", "B", "C"), lag_periods = NULL,
                                   seasonal_period = NULL, stationary = FALSE, reuse = NULL,
                                   forecast_approach = "bottoms_up") {
  info <- set_run_info(project_name = paste0("reuse_", hash_data("all")), run_name = reuse_global_run_name(n),
    path = path, data_output = "csv", object_output = "rds", add_unique_id = FALSE)
  hierarchy <- forecast_approach != "bottoms_up"
  prep_data(info, if (hierarchy) reuse_hierarchy_data() else reuse_global_data(ids),
    combo_variables = if (hierarchy) c("Segment", "Product") else "id", target_variable = "value",
    date_type = "month", forecast_horizon = 3, recipes_to_run = "R1", lag_periods = lag_periods,
    multistep_horizon = FALSE, stationary = stationary, clean_missing_values = FALSE, clean_outliers = FALSE,
    forecast_approach = forecast_approach)
  prep_models(info, models_to_run = models, run_ensemble_models = FALSE, back_test_scenarios = 2,
    back_test_spacing = 1, num_hyperparameters = 1, seasonal_period = seasonal_period)
  info$model_reuse <- reuse
  train_models(info, run_global_models = TRUE, run_local_models = FALSE, global_model_recipes = "R1", seed = 123)
  info$model_reuse <- NULL
  final_models(info, average_models = FALSE, max_model_average = 3)
  info
}

# Global iteration 0 with default settings, trained once per R process and
# copied (every artifact folder) into `path` for each test that needs it as a
# reuse source; tests may then edit their copy. Returns run info pointing there.
reuse_global_source <- local({
  cache <- new.env(parent = emptyenv())
  function(path) {
    if (is.null(cache$info)) {
      cache$info <- reuse_global_iteration(withr::local_tempdir(.local_envir = cache), 0)
    }
    info <- cache$info
    info$path <- path
    for (folder in fs::dir_ls(cache$info$path, type = "directory")) {
      fs::dir_copy(folder, fs::path(path, fs::path_file(folder)))
    }
    info
  }
})

# Agent info and recorded history whose run logs are the given iterations'.
reuse_history <- function(infos, version = 1) {
  logs <- dplyr::bind_rows(lapply(infos, function(info) {
    log <- read_selection_file(info, "logs")
    log$agent_version <- version
    log
  }))
  history <- tibble::tibble(agent_version = version)
  attr(history, "run_logs") <- logs
  history
}

# Minimal Agent info for plan_agent_model_reuse(): run "rid", version 1 with
# reuse on, and the project's date type and weekly-to-daily setting (weekly
# projects converted to daily never reuse). Returns a list; no I/O.
reuse_agent <- function(weekly_to_daily = TRUE, date_type = "month") {
  list(run_id = "rid", agent_version = 1, model_reuse = TRUE,
    project_info = list(date_type = date_type, weekly_to_daily = weekly_to_daily))
}

# Text of one saved artifact of a run, for exact comparison.
reuse_file_text <- function(info, folder, suffix, id = "A") {
  extension <- if (folder == "models") info$object_output else info$data_output
  path <- local_artifact_path(info, folder, suffix, hash_data(id), extension = extension)
  if (extension == "csv") readLines(path) else unclass(read_exact_artifact(info, path))
}

# Count how many models train_models() fits: untuned models pass through the
# validation check and tuned ones through best-parameter selection.
reuse_fit_counter <- function(env = parent.frame()) {
  counts <- new.env()
  counts$untuned <- 0
  counts$tuned <- 0
  untuned <- check_untuned_validation
  tuned <- select_best_rmse
  testthat::local_mocked_bindings(
    check_untuned_validation = function(...) {
      counts$untuned <- counts$untuned + 1
      untuned(...)
    },
    select_best_rmse = function(...) {
      counts$tuned <- counts$tuned + 1
      tuned(...)
    },
    .env = env
  )
  counts
}

# Train iteration 0 with `first` settings, then iteration 1 with `second`
# settings twice: once copying from iteration 0 and once from scratch.
# Settings are reuse_iteration() arguments. Returns the reusing and fresh
# run infos and the (untuned, tuned) fits made while reusing.
reuse_compare <- function(first, second, id = "A", agent = reuse_agent(), env = parent.frame()) {
  path <- withr::local_tempdir(.local_envir = env)
  source <- do.call(reuse_iteration, c(list(path = path, n = 0, id = id), first))
  plan <- plan_agent_model_reuse(agent, hash_data(id), reuse_history(list(source)), reuse_run_name(1, id))
  counts <- reuse_fit_counter()
  reused <- do.call(reuse_iteration, c(list(path = path, n = 1, id = id, reuse = plan), second))
  fits <- c(counts$untuned, counts$tuned)
  fresh <- do.call(reuse_iteration, c(list(path = path, n = 2, id = id), second))
  list(reused = reused, fresh = fresh, fits = fits)
}

# Expect a reusing iteration's single-model and average forecast files to be
# byte-identical (CSV) or identical (other formats) to a full rerun's.
expect_reuse_outputs_identical <- function(reused, fresh, id = "A") {
  for (suffix in c("-single_models", "-average_models")) {
    testthat::expect_identical(reuse_file_text(reused, "forecasts", suffix, id),
      reuse_file_text(fresh, "forecasts", suffix, id))
  }
}

# One complete offline Agent proposal; `...` overrides settings (as text).
reuse_proposal <- function(...) {
  as.character(jsonlite::toJSON(utils::modifyList(list(
    models_to_run = "meanf", external_regressors = "NULL", clean_missing_values = "FALSE",
    clean_outliers = "FALSE", forecast_approach = "bottoms_up", stationary = "FALSE",
    feature_selection = "FALSE", multistep_horizon = "FALSE", seasonal_period = "NULL",
    recipes_to_run = "R1", lag_periods = "NULL", rolling_window_periods = "NULL",
    reasoning = "Scripted reuse test proposal."
  ), list(...)), auto_unbox = TRUE))
}

# Offline Chat stand-in answering successive reasoning prompts with the next
# scripted proposal (then repeating the last). Clones share the queue; no
# provider is contacted.
reuse_agent_chat <- function(responses, state = new.env(parent = emptyenv())) {
  if (is.null(state$calls)) state$calls <- 0L
  session <- new.env(parent = emptyenv())
  class(session) <- "Chat"
  session$turns <- list()
  session$clone <- function(deep = FALSE) reuse_agent_chat(responses, state)
  session$set_system_prompt <- function(prompt) session
  session$set_turns <- function(turns) {
    session$turns <- turns
    session
  }
  session$chat <- function(prompt, ...) {
    state$calls <- state$calls + 1L
    session$turns <- c(session$turns, list(prompt))
    responses[[min(state$calls, length(responses))]]
  }
  session
}

# Monthly series `id` with trend, seasonality and an irregular part, so no
# scripted iteration meets a tiny accuracy goal and stops the search early.
reuse_loop_data <- function(periods = 30, id = "A") {
  index <- seq_len(periods)
  data.frame(id = id, Date = seq(as.Date("2018-01-01"), by = "month", length.out = periods),
    value = 100 + 2 * index + 12 * sin(2 * pi * index / 12) + (index %% 5) * 3)
}

# Run a scripted local Agent search on one series (`id`, "A" by default) with
# reuse on or off, in a fresh project. `custom_models` enrolls custom models
# (forecast horizon 1). `summarize = FALSE` skips model summaries (most of a
# small run's time) for comparison runs that don't read them. Counts model fits
# (untuned, tuned and custom) while the search runs.
# Returns the agent info, the counts and the set_agent_info() arguments.
reuse_agent_loop <- function(responses, reuse, max_iter = 3, custom_models = NULL, summarize = TRUE,
                             id = "A", env = parent.frame()) {
  path <- withr::local_tempdir(.local_envir = env)
  args <- list(project_info = set_project_info(project_name = "reuse-loop", path = path,
    combo_variables = "id", target_variable = "value", date_type = "month"),
    llm = reuse_agent_chat(responses), input_data = reuse_loop_data(id = id),
    forecast_horizon = if (length(custom_models)) 1 else 2,
    back_test_scenarios = 1, run_global_models = FALSE, negative_forecast = length(custom_models) > 0)
  if (length(custom_models)) args$custom_models <- custom_models
  info <- load_agent_custom_state(do.call(set_agent_info, args))
  # a saved EDA artifact makes the version a valid forecast-update predecessor
  custom_update_eda(info)
  counts <- new.env()
  counts$untuned <- 0
  counts$tuned <- 0
  counts$custom <- 0
  untuned <- check_untuned_validation
  tuned <- select_best_rmse
  custom <- custom_run_fit_resamples
  summaries <- if (summarize) summarize_models else function(...) invisible(NULL)
  testthat::with_mocked_bindings(
    withr::with_options(list(finnts.agent_model_reuse = reuse),
      iterate_forecast(info, max_iter = max_iter, weighted_mape_goal = 0.0001, num_cores = 1)),
    get_eda_data = function(...) data.frame(done = TRUE),
    load_eda_results = function(...) "Offline EDA",
    get_foundation_model_suffix = function(...) "",
    summarize_models = summaries,
    check_untuned_validation = function(...) {
      counts$untuned <- counts$untuned + 1
      untuned(...)
    },
    select_best_rmse = function(...) {
      counts$tuned <- counts$tuned + 1
      tuned(...)
    },
    custom_run_fit_resamples = function(...) {
      counts$custom <- counts$custom + 1
      custom(...)
    },
    .package = "finnts"
  )
  list(info = info, fits = c(untuned = counts$untuned, tuned = counts$tuned, custom = counts$custom),
    args = args)
}

# Update a scripted Agent search's forecast with one more month of data, as a
# new Agent version, and return its final forecast.
reuse_agent_update <- function(loop) {
  args <- loop$args
  args$input_data <- rbind(args$input_data,
    data.frame(id = args$input_data$id[[1]], Date = as.Date("2020-07-01"), value = 170))
  args$overwrite <- TRUE
  current <- load_agent_custom_state(do.call(set_agent_info, args))
  testthat::with_mocked_bindings(
    update_forecast(current, allow_iterate_forecast = FALSE, num_cores = 1),
    eda_agent_workflow = custom_update_eda,
    get_eda_data = function(...) data.frame(done = TRUE),
    load_eda_results = function(...) "Offline EDA",
    get_foundation_model_suffix = function(...) "",
    wait_before_retry = function(...) invisible(NULL),
    .package = "finnts"
  )
  get_agent_forecast(current)
}

# Each recorded iteration of series "A", in order: its logged settings and
# metrics that don't name the run, and the text of its saved forecasts.
reuse_loop_iterations <- function(info) {
  child <- info$project_info
  child$project_name <- paste0(child$project_name, "_", hash_data("A"))
  logs <- list.files(file.path(child$path, "logs"), full.names = TRUE,
    pattern = paste0("^", hash_data(child$project_name), "-[0-9a-f]+\\.csv$"))
  logs <- lapply(logs, utils::read.csv, colClasses = "character")
  logs <- logs[order(vapply(logs, function(log) as.integer(sub(".*_", "", log$run_name)), integer(1)))]
  lapply(logs, function(log) {
    child$run_name <- log$run_name
    files <- vapply(c("-single_models", "-average_models"), function(suffix) {
      local_artifact_path(child, "forecasts", suffix, hash_data("A"))
    }, character(1))
    list(
      log = log[intersect(c("models_to_run", "lag_periods", "rolling_window_periods", "stationary",
        "clean_missing_values", "weighted_mape", "model_avg_wmape", "model_median_wmape",
        "model_std_wmape", "selection_status", "recipes_to_run"), names(log))],
      forecasts = lapply(files[file.exists(files)], readLines)
    )
  })
}

# Expect two Agent searches to have recorded the same iterations, forecasts,
# best run and final forecast.
expect_reuse_loops_identical <- function(on, off) {
  iterations <- reuse_loop_iterations(on$info)
  testthat::expect_identical(iterations, reuse_loop_iterations(off$info))
  best <- function(info) {
    run <- get_best_agent_run(info)
    run$best_run_name <- sub(".*_", "", run$best_run_name)
    run[intersect(c("combo", "model_type", "weighted_mape", "best_run_name", "max_iterations",
      "run_complete"), names(run))]
  }
  testthat::expect_identical(best(on$info), best(off$info))
  testthat::expect_identical(get_agent_forecast(on$info), get_agent_forecast(off$info))
  iterations
}
