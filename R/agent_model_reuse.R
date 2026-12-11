# Model reuse between Agent iterations.
#
# An Agent iteration is a new child run that prepares data and trains every
# requested model. When an earlier iteration of the same iterate_forecast()
# call trained a (model, recipe) with exactly the same effective inputs, the
# new iteration copies that model's saved forecasts and fit into its own run
# instead of training it again. Local iterations copy per-series models;
# global iterations copy the built-in global models (xgboost, chronos2,
# timegpt) trained on every series at once. Results equal a full rerun because
# each model is seeded and tuned independently of the others and every copy
# comes from the same installed finnts (see .claude/rules/agent-runtime.md,
# "Iteration Model Reuse", and tests/testthat/test-agent-model-reuse*.R).

#' Dependency class of a built-in model for iteration reuse
#'
#' The class names the prepared inputs a model's fit and predictions depend
#' on beyond the settings every model shares:
#' - `"univariate"`: `Target ~ Date` recipes; nothing else.
#' - `"seasonal"`: univariate models that also take `seasonal_period`.
#' - `"foundation"`: Date, Combo, Target and raw `_original` regressor columns,
#'   so they depend on the external regressors.
#' - `"multivariate"`: configurable recipes using every engineered predictor
#'   (regressors, lags, rolling windows, date features, multistep, PCA and
#'   feature selection).
#'
#' Custom models are not classified by name; [agent_reuse_key()] keys them
#' separately when the caller marks them as custom.
#'
#' @param model Character vector of model names.
#'
#' @return Character vector of classes, `NA` for unknown models, which are
#'   never reused. No I/O.
#' @noRd
agent_reuse_model_class <- function(model) {
  classes <- c(
    arima = "univariate", croston = "univariate", ets = "univariate", meanf = "univariate",
    naive = "univariate", nnetar = "univariate", prophet = "univariate", snaive = "univariate",
    theta = "univariate",
    "stlm-arima" = "seasonal", "stlm-ets" = "seasonal", tbats = "seasonal",
    "chronos-bolt-base" = "foundation", "chronos-bolt-tiny" = "foundation", timesfm = "foundation",
    chronos2 = "foundation", timegpt = "foundation",
    arimax = "multivariate", "arima-boost" = "multivariate", "prophet-boost" = "multivariate",
    "prophet-xregs" = "multivariate", "nnetar-xregs" = "multivariate", cubist = "multivariate",
    glmnet = "multivariate", mars = "multivariate", "svm-poly" = "multivariate",
    "svm-rbf" = "multivariate", xgboost = "multivariate"
  )
  unname(classes[as.character(model)])
}

#' Text form of one run-log value for a reuse key
#'
#' Run logs are CSV files read with type guessing, so the same logged value
#' can come back as text, a number, a logical or a date depending on the other
#' rows read with it. Values are compared as the text they were logged as.
#'
#' @param value One run-log cell (length 0 or 1), or `NULL`.
#' @param text_only When `TRUE`, the value must have been read as text or be
#'   missing. Used for names such as external regressors, where type guessing
#'   is ambiguous: `"3.0"` and `"3"` both read as the number 3.
#'
#' @return One string (`"NA"` for missing), or `NULL` when `text_only` and the
#'   value was read as another type, so no key can be built. No I/O.
#' @noRd
agent_reuse_value <- function(value, text_only = FALSE) {
  if (is.null(value) || !length(value)) {
    return("NA")
  }
  value <- value[[1]]
  if (is.na(value)) {
    return("NA")
  }
  if (text_only && !is.character(value)) {
    return(NULL)
  }
  if (inherits(value, "Date")) {
    return(format(value))
  }
  if (is.logical(value)) {
    return(if (value) "TRUE" else "FALSE")
  }
  if (is.numeric(value)) {
    return(format(value, digits = 15, scientific = FALSE, trim = TRUE))
  }
  trimws(as.character(value))
}

#' Effective-input key of one (model, recipe) in a run log
#'
#' Two iterations of one Agent version that produce the same key for a model
#' and recipe train it on identical inputs, so its forecasts and fit can be
#' copied. Keys compare logged values exactly, in logged order: lag order sets
#' the order multistep submodels are fitted in, and regressor and window order
#' sets predictor column order. Duplicate-proposal checks use their own
#' order-insensitive comparison.
#'
#' Every class shares the data, cleaning, transformation, seed, tuning and
#' back-test settings, the recipe, and whether R1 was prepared (back-test
#' splits are planned from the first prepared recipe). Classes then add the
#' settings their predictors use (see [agent_reuse_model_class()]). R1 lag
#' features depend on `multistep_horizon`; R2 lags do not.
#'
#' Custom models train on the raw `C1` recipe. [prep_data()] builds it from
#' the input data before outlier cleaning, Box-Cox or differencing, and
#' training skips those inverse steps for it, so `clean_outliers`,
#' `stationary` and `box_cox` don't affect a custom model, while
#' `clean_missing_values` does (it imputes gaps in `C1`). A custom key adds
#' the pinned contract (`custom_agent_contract_id`, which fixes each alias's
#' approved definition) and the series' `C1` source fingerprint
#' (`c1_source_id`); without both, a custom model can't be reused.
#'
#' @param log_row One-row run log with the training fields present.
#' @param model Model name.
#' @param recipe Recipe ID (`"R1"` or `"R2"`, or `"C1"` for custom models).
#' @param custom Whether `model` is a custom model alias of the run's pool.
#'
#' @return One string, or `NA` when the model can't be reused or a needed
#'   field is ambiguous. No I/O.
#' @noRd
agent_reuse_key <- function(log_row, model, recipe, custom = FALSE) {
  class <- if (custom) "custom" else agent_reuse_model_class(model)
  if (is.na(class) || !recipe %in% (if (custom) "C1" else c("R1", "R2"))) {
    return(NA_character_)
  }
  text_fields <- c("external_regressors", "custom_agent_contract_id", "c1_source_id")
  field <- function(name) {
    agent_reuse_value(if (name %in% names(log_row)) log_row[[name]] else NULL, name %in% text_fields)
  }
  common <- c(
    "date_type", "combo_variables", "forecast_horizon", "hist_start_date", "hist_end_date",
    "combo_cleanup_date", "fiscal_year_start", "forecast_approach", "clean_missing_values",
    "clean_outliers", "stationary", "box_cox", "negative_forecast", "seed", "num_hyperparameters",
    "back_test_scenarios", "back_test_spacing"
  )
  if (custom) {
    common <- setdiff(common, c("clean_outliers", "stationary", "box_cox"))
  }
  extra <- switch(class,
    univariate = character(),
    seasonal = "seasonal_period",
    foundation = "external_regressors",
    multivariate = c(
      "external_regressors", "lag_periods", "rolling_window_periods", "fourier_periods", "pca",
      "feature_selection", if (recipe == "R1") "multistep_horizon"
    ),
    custom = c("custom_agent_contract_id", "c1_source_id")
  )
  values <- lapply(c(common, extra), field)
  if (any(vapply(values, is.null, logical(1)))) {
    return(NA_character_)
  }
  identity <- unlist(values[c(common, extra) %in% c("custom_agent_contract_id", "c1_source_id")])
  if (any(identity == "NA")) {
    return(NA_character_)
  }
  recipes <- expand_recipes_to_run(
    strsplit(agent_reuse_value(log_row[["recipes_to_run"]]), "---", fixed = TRUE)[[1]] %>%
      setdiff("NA"),
    agent_reuse_value(log_row[["date_type"]])
  )
  paste(c(model, recipe, paste0("R1=", "R1" %in% recipes),
    paste0(c(common, extra), "=", unlist(values))), collapse = "|")
}

#' Choose earlier iterations that can supply models to a new one
#'
#' Runs in [submit_fcst_run()] before preparation, using only the run logs
#' already in memory from the reasoning history. Model-level matching happens
#' later in [train_models()], once the new run's own log is written.
#'
#' A source must be a recorded iterate iteration (not a forecast update child,
#' see [is_agent_iterate_run()]) of the same Agent run ID and version and the
#' same scope (the same series for local iterations, the global search for
#' global ones), whose training finished, created by the same
#' [iterate_forecast()] call. Iterations of one call share the call's
#' timestamp in their run names (`agent_<run ID>_<scope>_<timestamp>_<n>`), so
#' iterations from an earlier call, such as one before a restart or a finnts
#' upgrade, are never copied: their models may come from different training
#' code. Partial and rejected selections are valid sources: completeness is
#' checked per model. No reuse when it is disabled, for default re-forecasts,
#' or for weekly projects whose forecasts are converted to daily (those files
#' are overwritten with daily values that can't be converted back exactly).
#' Custom Agent runs reuse built-in and custom models locally; their pinned
#' contract is part of each custom model's key (see [agent_reuse_key()]).
#' Global iterations reuse built-in global models only; custom global models
#' always train again.
#'
#' @param agent_info Agent info. `model_reuse` is the kill switch read once by
#'   [iterate_forecast()] from `getOption("finnts.agent_model_reuse", TRUE)`.
#' @param combo Hashed series for local iterations; `NULL` for global ones,
#'   whose run names use `hash_data("all")` in its place.
#' @param run_history Formatted run history from [load_run_results()] (its
#'   `run_logs` attribute holds the full child logs), or `"No Previous Runs"`.
#' @param run_name The new iteration's run name, never its own source. Its
#'   name without the trailing iteration number identifies the call.
#'
#' @return `NULL` when nothing can be reused, else a list with `sources`, the
#'   eligible source run logs ordered newest first. No I/O.
#' @noRd
plan_agent_model_reuse <- function(agent_info, combo, run_history, run_name) {
  project <- agent_info$project_info
  weekly_daily <- identical(project$date_type, "week") && isTRUE(project$weekly_to_daily)
  if (!isTRUE(agent_info$model_reuse) || weekly_daily || isTRUE(agent_info$default_reforecast)) {
    return(NULL)
  }
  scope <- if (is.null(combo)) hash_data("all") else combo
  logs <- attr(run_history, "run_logs")
  if (!is.data.frame(logs) || !nrow(logs)) {
    return(NULL)
  }
  trained <- c("run_global_models", "run_local_models", "global_model_recipes", "feature_selection", "seed")
  if (!all(c("run_name", "agent_version", trained) %in% names(logs))) {
    return(NULL)
  }
  name <- as.character(logs$run_name)
  version <- suppressWarnings(as.numeric(logs$agent_version))
  weekly_source <- if (all(c("date_type", "weekly_to_daily") %in% names(logs))) {
    as.character(logs$date_type) %in% "week" & !as.logical(logs$weekly_to_daily) %in% FALSE
  } else {
    rep(FALSE, nrow(logs))
  }
  call_prefix <- sub("_[0-9]+$", "", run_name)
  keep <- startsWith(name, paste0("agent_", agent_info$run_id, "_", scope, "_")) &
    sub("_[0-9]+$", "", name) == call_prefix &
    is_agent_iterate_run(name) & name != run_name &
    !is.na(version) & version == as.numeric(agent_info$agent_version) &
    stats::complete.cases(as.data.frame(logs)[trained]) & !weekly_source
  sources <- logs[keep, , drop = FALSE]
  if (!nrow(sources)) {
    return(NULL)
  }
  list(sources = sources[rev(seq_len(nrow(sources))), , drop = FALSE])
}

#' Match a run's models to earlier iterations that trained them identically
#'
#' @param reuse In-memory reuse plan from [plan_agent_model_reuse()].
#' @param log_row The new run's log as [train_models()] read it, with the
#'   training arguments it was called with overlaid (that log gets them only
#'   after training finishes).
#' @param workflows The run's model workflows to match (`Model_Name`,
#'   `Model_Recipe`), one row each: local workflows for a local iteration,
#'   built-in global workflows for a global one.
#' @param custom_models Custom model aliases of the run's pool; their keys
#'   use the custom rule of [agent_reuse_key()].
#' @param model_type `"local"` or `"global"`: the type in the `Model_ID` the
#'   source saved each model under.
#'
#' @return Tibble with one row per reusable workflow and matching source:
#'   `Model_Name`, `Model_Recipe`, `Model_ID` (the built-in ID; the caller
#'   replaces custom aliases with their saved versioned IDs), `Source`
#'   (source run name) and `Rank` (1 for the newest source). Zero rows when
#'   nothing matches. No I/O.
#' @noRd
match_agent_model_reuse <- function(reuse, log_row, workflows, custom_models = character(),
                                    model_type = "local") {
  none <- tibble::tibble(Model_Name = character(), Model_Recipe = character(), Model_ID = character(),
    Source = character(), Rank = integer())
  if (is.null(reuse) || !nrow(workflows)) {
    return(none)
  }
  sources <- reuse$sources
  rows <- lapply(seq_len(nrow(workflows)), function(index) {
    model <- workflows$Model_Name[[index]]
    recipe <- workflows$Model_Recipe[[index]]
    custom <- model %in% custom_models
    key <- agent_reuse_key(log_row, model, recipe, custom)
    if (is.na(key)) {
      return(NULL)
    }
    matched <- vapply(seq_len(nrow(sources)), function(source) {
      source_row <- sources[source, , drop = FALSE]
      models <- strsplit(agent_reuse_value(source_row[["models_to_run"]]), "---", fixed = TRUE)[[1]]
      model %in% models && identical(agent_reuse_key(source_row, model, recipe, custom), key)
    }, logical(1))
    if (!any(matched)) {
      return(NULL)
    }
    tibble::tibble(Model_Name = model, Model_Recipe = recipe, Model_ID = paste(model, model_type, recipe, sep = "--"),
      Source = as.character(sources$run_name[matched]), Rank = which(matched))
  })
  dplyr::bind_rows(none, rows)
}

#' Expected forecast keys of a training task's splits
#'
#' Fresh training predicts every assessment row of each split that
#' [create_splits()] builds from the run's split table (back tests, the
#' future forecast and validation folds), so these are the keys a complete
#' model has. A global task's data holds every series, so its keys also name
#' the series.
#'
#' @param prep_data The task's prepared recipe data, as trained: one series
#'   for a local task, every series for the global one.
#' @param splits The run's train/test split table.
#' @param by_combo Whether to key rows by series too (global tasks).
#'
#' @return Tibble of unique `Train_Test_ID`, `Date`, the split's `Run_Type`
#'   and, with `by_combo`, `Combo` as text. No I/O.
#' @noRd
agent_reuse_expected_keys <- function(prep_data, splits, by_combo = FALSE) {
  resamples <- create_splits(prep_data, splits)
  keys <- lapply(seq_along(resamples$splits), function(index) {
    id <- as.numeric(resamples$id[[index]])
    assessment <- rsample::assessment(resamples$splits[[index]])
    keys <- tibble::tibble(
      Train_Test_ID = id,
      Date = as.Date(assessment$Date),
      Run_Type = as.character(splits$Run_Type[match(id, as.numeric(splits$Train_Test_ID))])
    )
    if (by_combo) keys$Combo <- as.character(assessment$Combo)
    keys
  })
  dplyr::distinct(dplyr::bind_rows(keys))
}

#' Whether a saved model's forecasts cover every expected key once
#'
#' Training silently drops a fold that errors (for example a transient
#' foundation-model API failure). Copying such a model would keep a failure a
#' retrain might fix, so it is reused only when complete.
#'
#' @param rows One model's saved forecast rows: one series' for a local task,
#'   every series' for the global one.
#' @param expected Keys from [agent_reuse_expected_keys()]; when they include
#'   `Combo`, rows are matched by series too.
#'
#' @return `TRUE` when the rows hold exactly the expected keys (`Train_Test_ID`,
#'   `Date` and, when expected, `Combo`), each once, and every back-test and
#'   future forecast, which selection scores, is finite. No I/O.
#' @noRd
agent_reuse_complete <- function(rows, expected) {
  by_combo <- "Combo" %in% names(expected)
  if (by_combo && !"Combo" %in% names(rows)) {
    return(FALSE)
  }
  key <- function(table) {
    parts <- paste(as.numeric(table$Train_Test_ID), as.Date(table$Date))
    if (by_combo) paste(parts, as.character(table$Combo)) else parts
  }
  keys <- key(rows)
  scored <- expected$Train_Test_ID[expected$Run_Type %in% c("Back_Test", "Future_Forecast")]
  nrow(rows) == nrow(expected) && !anyDuplicated(keys) &&
    setequal(keys, key(expected)) &&
    all(is.finite(rows$Forecast[as.numeric(rows$Train_Test_ID) %in% scored]))
}

#' Read reusable models from an earlier iteration
#'
#' Reads the source iteration's forecast files first, by exact path, and its
#' fitted-model file only when at least one pending model's forecasts are
#' complete, so a source with nothing reusable never pays for the fit file
#' (the `All-Data` fit of a global run can be large). A local task reads its
#' series' `-single_models` files; the global task reads every series'
#' `-global_models` forecasts and the source's `All-Data` fits. The source's
#' forecasts were rewritten by [final_models()]; [unfinalized_forecast_rows()]
#' removes the selection and interval columns it added. Rows keep the source's
#' values; the caller converts their column types to match freshly trained
#' rows.
#'
#' A recorded source has its files, so a missing file only means nothing (or,
#' for a missing series' global file, no incomplete model) is reused from it.
#' Storage, authentication and parsing errors propagate. On mounted Spark
#' storage, reads wait for files another node wrote recently. Remote (Blob or
#' OneDrive) reads are staged in fixed folders under `tempdir()`, one per
#' process, overwritten by the next reuse read, so repeated iterations don't
#' add copies.
#'
#' @param run_info The new run's run info; the source differs only in run name.
#' @param source Source run name.
#' @param combo_hash Hashed series identity used in artifact names, or
#'   `"All-Data"` for the global task.
#' @param models Reusable workflows from [match_agent_model_reuse()] for this
#'   source; `Model_ID` is the ID the source saved the model under.
#' @param expected Keys from [agent_reuse_expected_keys()], by recipe.
#' @param date_type Run date type.
#' @param series For the global task, the run's series (`Combo` values);
#'   `NULL` for a local task.
#' @param pool Per-series I/O pool from [series_io_pool()] for the global
#'   task's forecast reads, or `NULL` to read in this process.
#'
#' @return Named list (by workflow, `<Model_Name>--<local|global>--<recipe>`)
#'   of lists with `rows` (forecast rows without `Horizon`) and `fit` (the
#'   fitted workflow) for each complete model.
#' @noRd
read_agent_reuse_source <- function(run_info, source, combo_hash, models, expected, date_type, series = NULL,
                                    pool = NULL) {
  source_info <- run_info
  source_info$run_name <- source
  global <- !is.null(series)
  forecast_path <- if (global) {
    local_artifact_path(source_info, "forecasts", "-global_models", vapply(series, hash_data, character(1)))
  } else {
    local_artifact_path(source_info, "forecasts", "-single_models", combo_hash)
  }
  fit_path <- local_artifact_path(source_info, "models", "-single_models",
    if (global) hash_data("All-Data") else combo_hash, extension = run_info$object_output)
  # forked children share their parent's tempdir(), so the folder names the process
  staging <- fs::path(tempdir(), paste0("finnts-reuse-staging-", Sys.getpid()))
  missing <- function() {
    cli::cli_alert_info("Outputs of iteration {source} are missing; its models will be trained again.")
    list()
  }

  forecasts <- read_settled(
    function() read_agent_reuse_forecasts(source_info, forecast_path, pool, fs::path(staging, "forecasts")),
    function(value) {
      is.data.frame(value) && nrow(value) > 0 && (!global || all(series %in% as.character(value$Combo)))
    }, run_info$path, "reused model forecasts")
  if (!is.data.frame(forecasts) || !nrow(forecasts)) {
    return(missing())
  }
  forecasts <- unfinalized_forecast_rows(forecasts, date_type)
  model_type <- if (global) "global" else "local"
  complete <- list()
  for (index in seq_len(nrow(models))) {
    workflow_id <- paste(models$Model_Name[[index]], model_type, models$Model_Recipe[[index]], sep = "--")
    model_id <- models$Model_ID[[index]]
    rows <- forecasts[forecasts$Model_ID == model_id, , drop = FALSE]
    if (nrow(rows) && agent_reuse_complete(rows, expected[[models$Model_Recipe[[index]]]])) {
      complete[[workflow_id]] <- list(model_id = model_id,
        rows = rows[, setdiff(names(rows), "Horizon"), drop = FALSE])
    }
  }
  if (!length(complete)) {
    return(list())
  }

  fits <- read_settled(
    function() {
      read_exact_artifact(source_info, fit_path, allow_missing = TRUE, staging_dir = fs::path(staging, "fits"))
    },
    function(value) is.data.frame(value) && nrow(value) > 0, run_info$path, "reused model fits")
  if (!is.data.frame(fits) || !nrow(fits)) {
    return(missing())
  }
  result <- list()
  for (workflow_id in names(complete)) {
    fit <- fits$Model_Fit[fits$Model_ID == complete[[workflow_id]]$model_id]
    if (length(fit) == 1L) {
      result[[workflow_id]] <- list(rows = complete[[workflow_id]]$rows, fit = fit[[1]])
    }
  }
  result
}

#' Read a source iteration's forecast files for reuse
#'
#' One series' file, or every series' global file. With a pool (mounted
#' storage and many series, see [series_io_workers()]) the files are read in
#' chunks on its workers, which overlaps the mount's per-file waits; rows keep
#' the order of `paths`. A pool that can't run (a lost worker) falls back to
#' reading in this process; an error reading a file propagates either way.
#'
#' @param run_info Source run info.
#' @param paths Exact forecast file paths.
#' @param pool Pool from [series_io_pool()], or `NULL`.
#' @param staging_dir Fixed staging folder for remote reads (see
#'   [read_exact_artifact()]).
#'
#' @return The files' rows (`Combo`, `Combo_ID` and `Model_ID` as text), or
#'   `NULL` when none of the files exists.
#' @noRd
read_agent_reuse_forecasts <- function(run_info, paths, pool = NULL, staging_dir = NULL) {
  if (is.null(pool) || length(paths) < 2L) {
    return(read_exact_artifact(run_info, paths, allow_missing = TRUE,
      character_columns = c("Combo", "Combo_ID", "Model_ID"), staging_dir = staging_dir))
  }
  chunk_size <- ceiling(length(paths) / (4L * max(1L, length(pool))))
  chunks <- unname(split(paths, ceiling(seq_along(paths) / chunk_size)))
  items <- lapply(chunks, function(chunk) list(run_info = run_info, paths = chunk))
  results <- tryCatch(series_io_apply(pool, items, read_agent_reuse_chunk), error = function(e) NULL)
  if (is.null(results)) {
    return(read_agent_reuse_forecasts(run_info, paths, NULL, staging_dir))
  }
  for (result in results) {
    if (inherits(result, "error")) stop(result)
  }
  rows <- bind_rows_fill(results)
  if (is.data.frame(rows) && nrow(rows)) rows else NULL
}

#' Read one chunk of a source's forecast files on an I/O pool worker
#'
#' @param item List with `run_info` (source run info, local or mounted
#'   storage) and `paths` (exact file paths).
#'
#' @return The chunk's rows, or `NULL` when none of its files exists.
#' @noRd
read_agent_reuse_chunk <- function(item) {
  read_exact_artifact(item$run_info, item$paths, allow_missing = TRUE,
    character_columns = c("Combo", "Combo_ID", "Model_ID"))
}

#' Read every reusable model for one training task of a new Agent iteration
#'
#' Called inside [train_models()]'s task for one series (local iterations)
#' or for `All-Data` (global iterations). Sources are read newest first,
#' each once, and only for models not yet found complete in a newer one, so a
#' source whose copy is missing or incomplete falls back to an older
#' identical one. A model is reused only when its saved forecasts are
#' complete for the new run's own splits and, for global models, every
#' series. The global task reads its many per-series files through one
#' per-series I/O pool ([series_io_pool()]), started only on mounted Spark
#' storage with at least 100 series and stopped when this returns; a pool
#' that can't start leaves the reads in this process.
#'
#' @param run_info The new run's run info.
#' @param combo_hash Hashed series identity used in artifact names, or
#'   `"All-Data"` for the global task.
#' @param matches Matches from [match_agent_model_reuse()].
#' @param model_recipe_tbl The task's prepared recipe data (`Recipe`, `Data`).
#' @param splits The run's train/test split table.
#' @param date_type Run date type.
#'
#' @return Named list (by workflow, as from [read_agent_reuse_source()]);
#'   empty when nothing is reusable.
#' @noRd
read_agent_reuse_models <- function(run_info, combo_hash, matches, model_recipe_tbl, splits, date_type) {
  global <- identical(combo_hash, "All-Data")
  recipes <- unique(matches$Model_Recipe)
  data <- stats::setNames(lapply(recipes, function(recipe) {
    model_recipe_tbl %>%
      dplyr::filter(Recipe == recipe) %>%
      dplyr::select(Data) %>%
      tidyr::unnest(Data)
  }), recipes)
  expected <- lapply(data, agent_reuse_expected_keys, splits = splits, by_combo = global)
  series <- if (global) unique(as.character(unlist(lapply(data, function(recipe) recipe$Combo)))) else NULL
  pool <- if (global) tryCatch(series_io_pool(run_info, length(series)), error = function(e) NULL) else NULL
  on.exit(series_io_close(pool), add = TRUE)
  ids <- paste(matches$Model_Name, if (global) "global" else "local", matches$Model_Recipe, sep = "--")
  reused <- list()
  for (source in unique(matches$Source[order(matches$Rank)])) {
    pending <- matches[matches$Source == source & !ids %in% names(reused), , drop = FALSE]
    if (nrow(pending)) {
      reused <- c(reused, read_agent_reuse_source(run_info, source, combo_hash, pending, expected, date_type,
        series = series, pool = pool))
    }
  }
  reused
}

#' Convert reused forecast rows to the types and order fresh training makes
#'
#' Fresh rows come from the task's prepared data (whose `Combo` CSV type
#' guessing may read as a number) and the model's prediction path, whose
#' column order differs when multivariate forecasts are undifferenced.
#' Reused rows are read back from saved files, so they are converted before
#' binding with freshly trained rows. Fresh training lists each split's rows
#' in prepared-data order, so a series' rows of a split stay in date order;
#' reused rows are put in split, series and date order, which a global task's
#' per-series files (read one series at a time) don't keep on their own.
#'
#' @param rows Reused forecast rows without `Horizon`.
#' @param prep_data The task's prepared data used for fresh training.
#' @param undifferenced Whether fresh training would undifference this
#'   model's forecasts (stationary multivariate, non-foundation models).
#'   Custom models train on `C1`, which is never undifferenced, so they use
#'   the ordinary order.
#' @param hyperparameter_type Type of the run's `Hyperparameter_Combo` grid
#'   index (`typeof()`), which fresh training gives `Hyperparameter_ID`:
#'   `"integer"` when every model in the run is tuned, else `"double"`. A
#'   source with different models may have saved the other type in parquet.
#'
#' @return Tibble with the `Forecast_Tbl` columns of a freshly trained model:
#'   `Forecast`, `Train_Test_ID`, `Target`, `Combo`, `Date`,
#'   `Hyperparameter_ID`, in that path's order. No I/O.
#' @noRd
agent_reuse_forecast_tbl <- function(rows, prep_data, undifferenced, hyperparameter_type = "double") {
  columns <- if (undifferenced) {
    c("Train_Test_ID", "Combo", "Date", "Hyperparameter_ID", "Forecast", "Target")
  } else {
    c("Forecast", "Train_Test_ID", "Target", "Combo", "Date", "Hyperparameter_ID")
  }
  rows <- tibble::as_tibble(rows)
  rows$Combo <- if (is.numeric(prep_data$Combo)) as.numeric(rows$Combo) else as.character(rows$Combo)
  rows$Date <- as.Date(rows$Date)
  rows$Train_Test_ID <- as.numeric(rows$Train_Test_ID)
  rows$Forecast <- as.numeric(rows$Forecast)
  rows$Target <- as.numeric(rows$Target)
  rows$Hyperparameter_ID <- if (identical(hyperparameter_type, "integer")) {
    as.integer(rows$Hyperparameter_ID)
  } else {
    as.numeric(rows$Hyperparameter_ID)
  }
  series_order <- match(as.character(rows$Combo), unique(as.character(prep_data$Combo)))
  rows <- rows[order(rows$Train_Test_ID, series_order, rows$Date), , drop = FALSE]
  rows[, columns]
}
