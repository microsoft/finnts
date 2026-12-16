#' Get Final Forecast Data
#'
#' @details For non-agentic standard or grouped hierarchical runs, returns every
#'   successfully saved per-model reconciled forecast together with `Best-Model`.
#'   Filter `Best_Model == "Yes"` to retain only the reconciled selected forecast.
#'   `Best-Model` can combine different winning models or averages across series;
#'   it does not require one model family to win everywhere. Models that did not
#'   successfully produce a reconciled artifact are not added to the output.
#'
#'   Use [get_agent_forecast()] for final Agent results. Hierarchical Agent output
#'   contains only the reconciled selected forecast, because [iterate_forecast()]
#'   can run different model and recipe sets for different series. It is not an
#'   all-model reconciled comparison table.
#'
#' @param run_info run info using the [set_run_info()] function
#' @param return_type return type
#'
#' @return table of final forecast results. With `return_type = "df"`, `Combo`
#'   and the combo variable columns hold series names as text, so names such as
#'   "007" keep their leading zeros.
#'
#' @examples
#' \donttest{
#' data_tbl <- timetk::m4_monthly %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id)) %>%
#'   dplyr::filter(
#'     id == "M2",
#'     Date >= "2012-01-01",
#'     Date <= "2015-06-01"
#'   )
#'
#' run_info <- set_run_info(run_name = "get_forecast_data_example")
#'
#' prep_data(run_info,
#'   input_data = data_tbl,
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month",
#'   forecast_horizon = 3,
#'   recipes_to_run = "R1"
#' )
#'
#' prep_models(run_info,
#'   models_to_run = c("arima", "ets"),
#'   num_hyperparameters = 1
#' )
#'
#' train_models(run_info,
#'   run_local_models = TRUE
#' )
#'
#' final_models(run_info,
#'   average_models = FALSE
#' )
#'
#' fcst_tbl <- get_forecast_data(run_info)
#' }
#' @export
get_forecast_data <- function(run_info,
                              return_type = "df") {
  # check input values
  check_input_type("run_info", run_info, "list")
  check_input_type("return_type", return_type, "character", c("df", "sdf"))
  local_reads <- is.null(run_info$storage_object) && identical(return_type, "df") &&
    run_info$data_output %in% c("csv", "parquet", "rds")
  provider_reads <- inherits(run_info$storage_object, c("blob_container", "ms_drive")) &&
    identical(return_type, "df") && run_info$data_output %in% c("csv", "parquet", "rds")

  # get input values
  log_df <- if (local_reads) {
    read_local_artifacts(run_info, local_artifact_path(run_info, "logs", extension = "csv"))
  } else if (provider_reads) {
    read_exact_artifact(run_info, local_artifact_path(run_info, "logs", extension = "csv"))
  } else read_file(run_info,
    file_list = paste0(
      run_info$path, "/logs/",
      hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), ".csv"
    ) %>% fs::path_tidy(),
    return_type = "df"
  )

  combo_variables <- strsplit(log_df$combo_variables, split = "---")[[1]]
  forecast_approach <- log_df$forecast_approach
  local_hierarchy <- local_reads && !identical(forecast_approach, "bottoms_up")
  provider_hierarchy <- provider_reads && !identical(forecast_approach, "bottoms_up")
  single_combo <- local_reads && length(run_info$combo) == 1L &&
    identical(forecast_approach, "bottoms_up")

  # get train test split data
  model_train_test_tbl <- if (provider_reads) {
    read_exact_artifact(run_info, local_artifact_path(run_info, "prep_models", "-train_test_split"))
  } else read_file(run_info,
    path = paste0(
      "/prep_models/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
      "-train_test_split.", run_info$data_output
    ),
    return_type = return_type
  )
  model_train_test_tbl <- model_train_test_tbl %>%
    dplyr::select(Run_Type, Train_Test_ID) %>%
    dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID))

  # check if data has been condensed
  cond_path <- paste0(
    run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name), "*condensed", ".", run_info$data_output
  )

  condensed_files <- if (local_hierarchy || provider_hierarchy) {
    character()
  } else if (single_combo && isTRUE(run_info$single_series_project)) {
    # an Agent iteration's project holds one series, and only runs of more than
    # 3,000 series are condensed, so don't list the whole forecasts folder
    character()
  } else if (local_reads) {
    local_artifact_inventory(run_info, "forecasts", "*condensed")
  } else list_files(run_info$storage_object, fs::path(cond_path))

  if (length(condensed_files) > 0) {
    condensed <- TRUE
  } else {
    condensed <- FALSE
  }

  # get forecast data
  if (forecast_approach != "bottoms_up") {
    fcst_path <- paste0(
      "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*reconciled", ".", run_info$data_output
    )
  } else if (condensed) {
    fcst_path <- paste0(
      "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*condensed", ".", run_info$data_output
    )
  } else {
    fcst_path <- paste0(
      "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*models", ".", run_info$data_output
    )
  }

  # Files are listed once before reading: a finished Spark stage's forecasts can
  # be stale on a mount, and read_settled() then repeats only the read below.
  # Spark tables ("sdf") are read by Spark from storage, not through the mount,
  # so they keep the single wildcard-path read.
  # Combo stays text so numeric-looking series names keep their identity
  settle <- identical(return_type, "df")
  read_forecasts <- if (local_hierarchy) {
    reconciled_files <- unique(c(
      local_artifact_path(run_info, "forecasts", "-reconciled", hash_data("Best-Model")),
      local_artifact_inventory(run_info, "forecasts", "-*-reconciled")
    ))
    function() read_local_artifacts(run_info, reconciled_files, character_columns = "Combo")
  } else if (provider_hierarchy) {
    reconciled_files <- list_files(run_info$storage_object,
      local_artifact_path(run_info, "forecasts", "-*-reconciled"), fail_on_error = TRUE)
    if (inherits(run_info$storage_object, "ms_drive")) {
      reconciled_files <- fs::path(run_info$path, "forecasts", fs::path_file(reconciled_files))
    }
    reconciled_files <- unique(c(
      local_artifact_path(run_info, "forecasts", "-reconciled", hash_data("Best-Model")),
      reconciled_files
    ))
    function() read_exact_artifact(run_info, reconciled_files, character_columns = "Combo")
  } else if (local_reads && condensed && identical(forecast_approach, "bottoms_up")) {
    function() read_local_artifacts(run_info, condensed_files, character_columns = "Combo")
  } else if (single_combo) {
    function() {
      read_file(run_info,
        file_list = local_model_artifact_files(run_info, "forecasts"), strict = TRUE,
        character_columns = "Combo"
      )
    }
  } else {
    # the same listing read_file() would run; provider runs still download per read
    forecast_files <- if (settle && is.null(run_info$storage_object) && !is.null(run_info$path)) {
      list_files(NULL, fs::path(run_info$path, fcst_path))
    }
    function() {
      read_file(run_info,
        path = fcst_path,
        file_list = forecast_files,
        return_type = return_type,
        character_columns = "Combo"
      )
    }
  }
  forecast_tbl <- if (settle) {
    read_settled(read_forecasts, best_models_complete, run_info$path, "final forecasts")
  } else {
    read_forecasts()
  }
  forecast_tbl <- forecast_tbl %>%
    dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
    dplyr::left_join(model_train_test_tbl,
      by = "Train_Test_ID"
    ) %>%
    dplyr::relocate(Run_Type, .before = Train_Test_ID) %>%
    dplyr::select(-Combo_ID, -Hyperparameter_ID) %>%
    dplyr::relocate(Combo) %>%
    dplyr::arrange(Combo, dplyr::desc(Best_Model), Model_ID, Train_Test_ID, Date) %>%
    tidyr::separate(
      col = Combo,
      into = combo_variables,
      remove = FALSE,
      sep = "--"
    ) %>%
    base::suppressWarnings()

  validate_best_model(forecast_tbl, context = "get_forecast_data")

  return(forecast_tbl)
}

#' Get Final Trained Models
#'
#' @param run_info run info using the [set_run_info()] function
#'
#' @return table of final trained models
#'
#' @examples
#' \donttest{
#' data_tbl <- timetk::m4_monthly %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id)) %>%
#'   dplyr::filter(
#'     id == "M2",
#'     Date >= "2012-01-01",
#'     Date <= "2015-06-01"
#'   )
#'
#' run_info <- set_run_info(run_name = "get_trained_models_example")
#'
#' prep_data(run_info,
#'   input_data = data_tbl,
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month",
#'   forecast_horizon = 3,
#'   recipes_to_run = "R1"
#' )
#'
#' prep_models(run_info,
#'   models_to_run = c("arima", "ets"),
#'   num_hyperparameters = 1
#' )
#'
#' train_models(run_info,
#'   run_global_models = FALSE,
#'   run_local_models = TRUE
#' )
#'
#' final_models(run_info,
#'   average_models = FALSE
#' )
#'
#' models_tbl <- get_trained_models(run_info)
#' }
#' @export
get_trained_models <- function(run_info) {
  # check input values
  check_input_type("run_info", run_info, "list")

  if (is.null(run_info$storage_object) && length(run_info$combo) == 1L &&
    identical(run_info$object_output, "rds")) {
    return(read_file(run_info,
      file_list = local_model_artifact_files(run_info, "models", extension = run_info$object_output),
      strict = TRUE
    ))
  }

  # get trained files
  model_path <- paste0(
    "/models/*", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
    "-*_models.", run_info$object_output
  )

  trained_model_tbl <- read_file(run_info,
    path = model_path,
    return_type = "df"
  )

  return(trained_model_tbl)
}

#' Get Prepped Data
#'
#' @param run_info run info using the [set_run_info()] function
#' @param recipe recipe to return. Either a value of "R1" or "R2"
#' @param return_type return type
#'
#' @return table of prepped data. With `return_type = "df"`, `Combo` and the
#'   combo variable columns hold series names as text.
#'
#' @examples
#' \donttest{
#' data_tbl <- timetk::m4_monthly %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id)) %>%
#'   dplyr::filter(
#'     id == "M2",
#'     Date >= "2012-01-01",
#'     Date <= "2015-06-01"
#'   )
#'
#' run_info <- set_run_info(run_name = "get_prepped_data_example")
#'
#' prep_data(run_info,
#'   input_data = data_tbl,
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month",
#'   forecast_horizon = 3,
#'   recipes_to_run = "R1"
#' )
#'
#' R1_prepped_data_tbl <- get_prepped_data(run_info,
#'   recipe = "R1"
#' )
#' }
#' @export
get_prepped_data <- function(run_info,
                             recipe,
                             return_type = "df") {
  # check input values
  check_input_type("run_info", run_info, "list")
  check_input_type("recipe", recipe, "character", c("R1", "R2", "C1"))
  check_input_type("return_type", return_type, "character", c("df", "sdf"))
  local_reads <- is.null(run_info$storage_object) && identical(return_type, "df") &&
    run_info$data_output %in% c("csv", "parquet", "rds")

  # get input values
  log_df <- if (local_reads) {
    read_local_artifacts(run_info, local_artifact_path(run_info, "logs", extension = "csv"))
  } else read_file(run_info,
    file_list = paste0(
      run_info$path, "/logs/",
      hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), ".csv"
    ) %>% fs::path_tidy(),
    return_type = "df"
  )

  combo_variables <- strsplit(log_df$combo_variables, split = "---")[[1]]

  # get prepped data
  data_path <- paste0(
    "/prep_data/*", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name), "*", recipe, ".", run_info$data_output
  )

  prep_data_tbl <- if (local_reads && length(run_info$combo) == 1L) {
    read_local_artifacts(run_info,
      local_artifact_path(run_info, "prep_data", paste0("-", recipe), run_info$combo),
      character_columns = prep_data_character_columns(recipe)
    )
  } else read_file(run_info,
    path = data_path,
    return_type = return_type,
    character_columns = prep_data_character_columns(recipe)
  )
  prep_data_tbl <- prep_data_tbl %>%
    tidyr::separate(
      col = Combo,
      into = combo_variables,
      remove = FALSE,
      sep = "--"
    ) %>%
    base::suppressWarnings()

  return(prep_data_tbl)
}

#' Get Prepped Model Info
#'
#' @param run_info run info using the [set_run_info()] function
#'
#' @return table with data related to model workflows, hyperparameters, and back testing
#'
#' @examples
#' \donttest{
#' data_tbl <- timetk::m4_monthly %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id)) %>%
#'   dplyr::filter(
#'     id == "M2",
#'     Date >= "2012-01-01",
#'     Date <= "2015-06-01"
#'   )
#'
#' run_info <- set_run_info(run_name = "get_prepped_models_example")
#'
#' prep_data(run_info,
#'   input_data = data_tbl,
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month",
#'   forecast_horizon = 3,
#'   recipes_to_run = "R1"
#' )
#'
#' prep_models(run_info,
#'   models_to_run = c("arima", "ets"),
#'   num_hyperparameters = 1
#' )
#'
#' prepped_models_tbl <- get_prepped_models(run_info = run_info)
#' }
#' @export
get_prepped_models <- function(run_info) {
  # check input values
  check_input_type("run_info", run_info, "list")

  # get prepped model info
  data_path <- paste0(
    if (is.null(run_info$storage_object) && is.null(run_info$path)) tempdir() else run_info$path,
    "/prep_models/", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name)
  )

  train_test_tbl <- read_file(run_info,
    file_list = paste0(data_path, "-train_test_split.", run_info$data_output) %>% fs::path_tidy()
  )

  model_hyperparameters_tbl <- read_file(run_info,
    file_list = paste0(data_path, "-model_hyperparameters.", run_info$object_output) %>% fs::path_tidy()
  )

  model_workflows_tbl <- read_file(run_info,
    file_list = paste0(data_path, "-model_workflows.", run_info$object_output) %>% fs::path_tidy()
  )

  final_tbl <- tibble::tibble(
    Type = c("Model_Workflows", "Model_Hyperparameters", "Train_Test_Splits"),
    Data = list(model_workflows_tbl, model_hyperparameters_tbl, train_test_tbl)
  )

  return(final_tbl)
}

#' Hash run info in file name
#'
#' @param x object to hash
#'
#' @return hashed value
#' @noRd
hash_data <- function(x) {
  # normalize the string encoding marker so identical bytes hash the same
  # regardless of how the text was read (e.g. read.csv marks combos as
  # "unknown" while vroom marks them "UTF-8"), which otherwise produces
  # different digests for non-ASCII combo names and breaks file lookups
  if (is.character(x)) {
    Encoding(x) <- "unknown"
  }

  digest::digest(object = x, algo = "xxhash64")
}

#' Write data outputs to disk
#'
#' Log and final run-metadata writes omit the withdrawn global-update and
#' default-reforecast tracking columns in inherited metadata. Other columns,
#' values, artifact types and formats are unchanged. This does not migrate
#' existing files; removal happens only when a caller already requests a write.
#'
#' @param x object to write to disk
#' @param combo name of time series combo
#' @param run_info run info using [set_run_info()]
#' @param output_type type of data output written to disk
#' @param folder file path where outputs are written
#' @param suffix suffix value to add on the end of the file name
#'
#' @return Object written to disk.
#' @noRd
write_data <- function(x,
                       combo,
                       run_info,
                       output_type,
                       folder = NULL,
                       suffix = NULL) {
  if (identical(folder, "logs") ||
      (identical(folder, "final_output") && identical(suffix, "-run_metadata"))) {
    retired <- c("global_update_previous_selection", "global_update_selected",
      "global_update_recovered_sources", "global_update_concerned_sources", "global_update_status",
      "default_reforecast_status")
    if (any(retired %in% names(x))) {
      x <- dplyr::select(x, -dplyr::any_of(retired))
    }
  }
  if (output_type == "data") {
    file_type <- run_info$data_output
  } else if (output_type == "log") {
    file_type <- "csv"
  } else {
    file_type <- run_info$object_output
  }

  if (is.null(combo)) {
    combo_hash <- NULL
  } else {
    combo_hash <- paste0("-", hash_data(combo))
  }

  if (is.null(run_info$run_name)) {
    run_name <- NULL
  } else {
    run_name <- hash_data(run_info$run_name)
  }

  project_name <- hash_data(run_info$project_name)

  # write to temp folder
  temp_path <- NULL

  if (inherits(run_info$storage_object, c("blob_container", "ms_drive")) ||
    (inherits(run_info$storage_object, "NULL") & is.null(run_info$path))) {
    fs::dir_create(tempdir(), folder)

    temp_path <- paste0(fs::path(tempdir(), folder), "\\", project_name, "-", run_name, combo_hash, suffix, ".", file_type)

    write_data_type(x, temp_path, file_type)
  }

  # write to final folder output
  if (inherits(run_info$storage_object, c("blob_container", "ms_drive", "NULL")) & !is.null(run_info$path)) {
    if (is.null(run_info$storage_object)) {
      fs::dir_create(run_info$path, folder)
    }

    final_path <- paste0(fs::path(run_info$path, folder), "/", project_name, "-", run_name, combo_hash, suffix, ".", file_type)

    write_data_folder(
      x,
      run_info$storage_object,
      class(run_info$storage_object)[[1]],
      temp_path,
      final_path,
      file_type
    )
  }
}

#' Write object in specific file format
#'
#' One-row CSV files are written with `utils::write.csv()`; larger CSV files
#' with vroom, using the thread count from `csv_write_threads()`. The written
#' bytes don't depend on the thread count.
#'
#' @param x object to write to disk
#' @param folder file path where outputs are written
#' @param type type of data output written to disk
#'
#' @return Object written to disk.
#' @noRd
write_data_type <- function(x,
                            path,
                            type) {
  if (type == "csv") {
    if (nrow(x) == 1) {
      type <- "log"
    }
  }

  switch(type,
    rds = saveRDS(x, path),
    parquet = arrow::write_parquet(x, path),
    csv = vroom_with_threads(vroom::vroom_write, csv_write_threads(as.numeric(nrow(x)) * ncol(x)),
      x, path, delim = ",", progress = FALSE),
    log = utils::write.csv(x, path, row.names = FALSE),
    qs2 = qs2::qs_save(x, path)
  )
}

#' vroom threads for reading CSV artifacts
#'
#' vroom uses one thread per core by default, and starting them costs more
#' than reading a small file. On a 32-core Synapse node (2026-11-16), a
#' one-row CSV read took 118 ms with the default and 6 ms with one thread (199
#' vs 9 ms with 16 readers at once); 6.8 MB was fastest with 4 threads and
#' 68 MB with the default. The parsed data is identical.
#'
#' @param sizes Sizes in bytes of the files read together; their mean decides.
#'
#' @return 1 below 1 MiB (or when sizes are unknown), 4 below 50 MiB, otherwise
#'   `NULL` for vroom's default. Always `NULL` when the `VROOM_THREADS`
#'   environment variable is set, so a user's setting wins.
#' @noRd
csv_read_threads <- function(sizes) {
  if (nzchar(Sys.getenv("VROOM_THREADS"))) {
    return(NULL)
  }
  size <- mean(as.numeric(sizes))
  if (is.na(size) || size < 2^20) 1L else if (size < 50 * 2^20) 4L else NULL
}

#' vroom threads for writing CSV artifacts
#'
#' On the same Synapse node, writing 600 rows took 12 ms with one thread
#' and 108 ms with the default; 60,000 and 600,000 rows were fastest with 4
#' threads (38 and 174 ms vs 511 and 414 ms). The written bytes are identical.
#'
#' @param cells Rows times columns of the table to write.
#'
#' @return 1 below 100,000 cells, otherwise 4. `NULL` (vroom's default) when
#'   `VROOM_THREADS` is set.
#' @noRd
csv_write_threads <- function(cells) {
  if (nzchar(Sys.getenv("VROOM_THREADS"))) {
    return(NULL)
  }
  if (cells < 1e5) 1L else 4L
}

#' Call a vroom function with an optional thread count
#'
#' @param fun `vroom::vroom` or `vroom::vroom_write`.
#' @param threads Thread count, or `NULL` to leave vroom's default.
#' @param ... Arguments for `fun`.
#'
#' @return The value of `fun`.
#' @noRd
vroom_with_threads <- function(fun, threads, ...) {
  if (is.null(threads)) fun(...) else fun(..., num_threads = threads)
}

#' Write object final storage destination
#'
#' @param x object to write to disk
#' @param storage_object storage object used to write to azure
#' @param final_dest final file destination
#' @param temp_path temporary file destination
#' @param final_path final folder path
#' @param type type of data output written to disk
#'
#' @return Object written to disk.
#' @noRd
write_data_folder <- function(x,
                              storage_object,
                              final_dest,
                              temp_path,
                              final_path,
                              type) {
  options(azure_storage_progress_bar = FALSE)

  switch(final_dest,
    "NULL" = write_data_type(x, final_path, type),
    blob_container = AzureStor::storage_upload(storage_object, src = temp_path, dest = final_path),
    ms_drive = storage_object$upload_file(src = temp_path, dest = final_path)
  )
}

#' List files to either download up upload
#'
#' @param storage_object storage object used to write to azure
#' @param path file destination
#' @param fail_on_error Whether storage-provider listing errors should be
#'   propagated instead of treated as an empty listing.
#'
#' @return List of file names with path
#' @noRd
list_files <- function(storage_object,
                       path,
                       fail_on_error = FALSE) {
  if (fs::path_dir(path) %in% c("/prep_data", "/prep_models", "/models", "/logs", "/forecasts")) {
    fs::dir_create(tempdir(), fs::path_dir(path))
    dir <- fs::path_dir(paste0(tempdir(), path))
    file <- fs::path_file(path)
  } else {
    dir <- fs::path_dir(path)
    file <- fs::path_file(path)
  }

  files <- switch(class(storage_object)[[1]],
    "NULL" = if (grepl("*", file, fixed = TRUE)) {
      safe_dir_ls(path = dir, glob = file)
    } else {
      path
    },
    ms_drive = storage_object$list_files(dir) %>% dplyr::filter(grepl(utils::glob2rx(file), name)) %>% dplyr::pull(name),
    blob_container = tryCatch(
      AzureStor::list_storage_files(storage_object, dir) %>% dplyr::filter(grepl(utils::glob2rx(path), name)) %>% dplyr::pull(name),
      error = function(e) {
        if (isTRUE(fail_on_error)) {
          stop(conditionMessage(e), call. = FALSE)
        }
        NULL
      }
    )
  )

  return(files)
}

#' Retry-safe wrapper around fs::dir_ls for parallel / mounted filesystems
#'
#' Concurrent calls to fs::dir_ls on ADLS-mounted paths (e.g. Synapse Spark)
#' can trigger low-level C errors such as "Value of SET_STRING_ELT() must be a
#' 'CHARSXP' not a 'NULL'", and listing a shared folder of about 650k files
#' aborted R with "recursive gc invocation". Run-scoped globs therefore list
#' with base R (see `dir_ls_run_glob()`), which keeps only the matching names;
#' other globs use fs::dir_ls. This wrapper retries with a small random
#' back-off and coerces the result to a plain character vector, dropping any
#' NA entries.
#'
#' @param path directory to list
#' @param glob glob pattern passed to fs::dir_ls
#' @param max_retries maximum number of attempts (default 3)
#'
#' @return character vector of matching file paths
#' @noRd
safe_dir_ls <- function(path, glob, max_retries = 3L) {
  for (attempt in seq_len(max_retries)) {
    result <- tryCatch(
      {
        res <- dir_ls_run_glob(path, glob)
        if (is.null(res)) res <- fs::dir_ls(path = path, glob = glob)
        # coerce to plain character and drop any NA entries
        res <- as.character(res)
        if (any(is.na(res))) {
          res <- res[!is.na(res)]
        }
        res
      },
      error = function(e) {
        if (attempt < max_retries) {
          # random back-off to stagger concurrent retries
          Sys.sleep(stats::runif(1, min = 0.5, max = 2))
          NULL
        } else {
          stop(
            sprintf(
              "safe_dir_ls (fs::dir_ls) failed after %d attempts on path '%s' with glob '%s': %s",
              max_retries, path, glob, conditionMessage(e)
            ),
            call. = FALSE
          )
        }
      }
    )

    if (!is.null(result)) {
      return(result)
    }
  }

  # should not reach here, but return empty character as safe fallback
  character(0)
}

#' List a folder for a run-scoped glob without loading every file name into R
#'
#' fs::dir_ls() reads every entry of the folder into R and then matches the
#' glob (via `utils::glob2rx()`) against each full path. finnts' artifact
#' folders are shared by every run written to the same location, so on large
#' destinations that is hundreds of thousands of names for a handful of
#' matches. base `list.files()` applies the same regular expression (same
#' engine) to file names in C and returns only the matches.
#'
#' The two agree exactly when the glob starts with `*` followed by a literal
#' of letters, digits, `.`, `_` or `-` (which `utils::glob2rx()` keeps
#' literal), as finnts' run-scoped globs do (`*<project hash>-<run hash>...`),
#' and that literal does not occur in the directory path: the match must then
#' begin inside the file name, so matching the file name and matching the full
#' path select the same files. Other
#' globs, and directories that do not exist or cannot be read return `NULL` so
#' the caller keeps using fs::dir_ls(), which raises an error for them: base
#' `list.files()` silently returns nothing for a folder it cannot open. Read
#' access is checked with one `file.access()` call rather than a second
#' listing, so a transient open or read error on a readable mounted folder can
#' still go unnoticed by `list.files()`. Hidden files
#' are excluded and directories included, as in fs::dir_ls(). Paths are tidied
#' with fs::path_tidy() and sorted in byte order, the order fs::dir_ls()
#' returns on Linux.
#'
#' @param path Directory to list.
#' @param glob Glob for fs::dir_ls().
#'
#' @return Character vector of matching paths, or `NULL` when the glob or
#'   directory is not eligible.
#' @noRd
dir_ls_run_glob <- function(path, glob) {
  if (length(path) != 1L || length(glob) != 1L || is.na(path) || is.na(glob)) return(NULL)
  literal <- regmatches(glob, regexpr("^\\*[A-Za-z0-9._-]+", glob))
  if (!length(literal)) return(NULL)
  directory <- as.character(fs::path_expand(path))
  if (grepl(substring(literal, 2L), directory, fixed = TRUE) || !dir.exists(directory) ||
      file.access(directory, 4L) != 0L) {
    return(NULL)
  }
  names <- list.files(directory, pattern = utils::glob2rx(glob), all.files = FALSE, no.. = TRUE)
  names <- sort(names, method = "radix")
  as.character(fs::path_tidy(fs::path(directory, names)))
}

#' Download file
#'
#' @param storage_object Object for writing data to Azure
#' @param path file path
#' @param folder specific folder finnts writes outputs to
#'
#' @return file is downloaded
#' @noRd
download_file <- function(storage_object,
                          path,
                          folder) {
  options(azure_storage_progress_bar = FALSE)

  fs::dir_create(tempdir(), folder)

  dest_path <- fs::path(tempdir(), folder)

  if (inherits(storage_object, c("ms_drive", "NULL"))) {
    files <- list_files(storage_object, path)
  }

  switch(class(storage_object)[[1]],
    blob_container = if (grepl("*", fs::path_file(path), fixed = TRUE)) {
      AzureStor::storage_multidownload(storage_object, src = path, dest = dest_path, overwrite = TRUE)
    } else {
      AzureStor::storage_download(storage_object, src = path, dest = paste0(dest_path, "/", fs::path_file(path)), overwrite = TRUE)
    },
    ms_drive = for (file in files) {
      storage_object$download_file(src = fs::path(fs::path_dir(path), file), dest = paste0(dest_path, "/", fs::path_file(file)), overwrite = TRUE)
    }
  )
}

#' Write object final storage destination
#'
#' @param run_info run info using the [set_run_info()] function
#' @param path file path
#' @param file_list files
#' @param return_type type of data output read
#' @param schema column schema for arrow::open_dataset()
#' @param allow_missing whether a missing optional artifact returns an empty
#'   result instead of an error
#' @param strict whether CSV fallback metadata and read failures are errors
#' @param character_columns Optional CSV column names to parse as character in
#'   both readers, preserving opaque identifiers before type inference. Other
#'   columns retain inferred types; absent named columns and non-CSV reads ignore
#'   this argument. Callers remain responsible for required-column validation.
#' @param guess_max Rows vroom samples to guess each other CSV column's type,
#'   spread evenly across all files read together; 100 is vroom's default. Use
#'   `Inf` when a rare value outside the sample, such as `"1---2"` in a mostly
#'   empty settings column, would otherwise be parsed as the wrong type. The
#'   per-file fallback reader always uses every row; non-CSV reads ignore this.
#'
#' @return file read into memory. CSV files are read with the vroom thread count
#'   from `csv_read_threads()`; the parsed data doesn't depend on it. RDS and
#'   QS2 objects are read from the resolved (downloaded or listed) files, by
#'   their extension, for both `"df"` and `"object"` return types.
#' @noRd
read_file <- function(run_info,
                      path = NULL,
                      file_list = NULL,
                      return_type = "df",
                      schema = NULL,
                      allow_missing = FALSE,
                      strict = FALSE,
                      character_columns = NULL,
                      guess_max = 100) {
  storage_object <- run_info$storage_object

  if (!is.null(path)) {
    folder <- fs::path_dir(path)
    initial_path <- run_info$path
    file <- fs::path_file(path)
  }

  if (!is.null(file_list)) {
    files <- file_list
  } else if (inherits(storage_object, c("blob_container", "ms_drive"))) {
    download_file(storage_object, fs::path(initial_path, path), folder)
    final_path <- fs::path(tempdir(), folder)
    files <- list_files(NULL, fs::path(final_path, file))
  } else if (is.null(run_info$path)) {
    final_path <- fs::path(tempdir(), folder)
    files <- list_files(storage_object, fs::path(final_path, file))
  } else {
    files <- list_files(storage_object, fs::path(initial_path, path))
  }

  files <- as.character(files)
  files <- files[!is.na(files) & nzchar(files)]

  if (length(files) == 0) {
    if (allow_missing) {
      if (return_type == "df") {
        return(tibble::tibble())
      }

      return(NULL)
    }

    stop(
      paste0(
        "No files matched the requested Finn artifact. ",
        "The artifact may be missing, incomplete, or stored under an inconsistent cached identifier. ",
        "Start a new run or regenerate the missing workflow step before retrying."
      ),
      call. = FALSE
    )
  }

  if (!is.null(file_list)) {
    file_temp <- files[[1]]
    file_ext <- fs::path_ext(file_temp)
  } else if (fs::path_ext(file) == "*") {
    file_temp <- files[[1]]
    file_ext <- fs::path_ext(file_temp)
  } else {
    file_ext <- fs::path_ext(file)
  }

  if (return_type == "df") {
    switch(file_ext,
      rds = files %>% purrr::map_dfr(readRDS),
      parquet = files %>% purrr::map_dfr(read_parquet_artifact),
      csv = tryCatch(
        {
          col_types <- if (length(character_columns) > 0L) {
            do.call(vroom::cols, stats::setNames(
              rep(list(vroom::col_character()), length(character_columns)),
              character_columns
            ))
          } else {
            NULL
          }
          withCallingHandlers(
            vroom_with_threads(vroom::vroom, csv_read_threads(file.size(files)), files,
              show_col_types = FALSE, altrep = FALSE, delim = ",",
              col_types = col_types, guess_max = guess_max),
            vroom_mismatched_column_name = function(condition) {
              if (length(character_columns) > 0L) invokeRestart("muffleWarning")
            }
          )
        },
        error = function(e) {
          files %>%
            purrr::map(function(path) {
              tryCatch(
                {
                  # Check if file is empty or has no data rows
                  file_info <- file.info(path)
                  if (isTRUE(strict) && is.na(file_info$size)) {
                    stop("Cannot read Finn CSV artifact: ", path, ". ", conditionMessage(e),
                      call. = FALSE
                    )
                  }
                  if (is.na(file_info$size) || file_info$size == 0) {
                    return(tibble::tibble())
                  }

                  col_classes <- if (length(character_columns) > 0L) {
                    stats::setNames(rep("character", length(character_columns)), character_columns)
                  } else {
                    NA
                  }
                  df <- withCallingHandlers(
                    read.csv(path, stringsAsFactors = FALSE, colClasses = col_classes),
                    warning = function(condition) {
                      if (length(character_columns) > 0L && identical(conditionMessage(condition),
                        gettext("not all columns named in 'colClasses' exist", domain = "R-utils"))) {
                        invokeRestart("muffleWarning")
                      }
                    }
                  )
                  if (nrow(df) == 0) {
                    return(tibble::tibble())
                  }
                  df
                },
                error = function(inner_e) {
                  if (isTRUE(strict)) stop(inner_e)
                  warning(paste0("Skipping empty or unreadable file: ", path))
                  return(tibble::tibble())
                }
              )
            }) %>%
            purrr::compact() %>% # Remove NULL/empty results
            bind_rows_fill() %>%
            tibble::tibble()
        }
      ),
      qs2 = files %>% purrr::map_dfr(qs2::qs_read)
    )
  } else if (return_type == "sdf") {
    switch(file_ext,
      parquet = tryCatch(
        sparklyr::spark_read_parquet(sc, path = fs::path(initial_path, path) %>% stringr::str_replace("/dbfs", "")),
        error = function(e) {
          sparklyr::spark_read_parquet(sc, path = fs::path(initial_path, path) %>% stringr::str_replace("/synfs", "synfs:"))
        }
      ),
      csv = tryCatch(
        sparklyr::spark_read_csv(sc, path = fs::path(initial_path, path) %>% stringr::str_replace("/dbfs", "")),
        error = function(e) {
          sparklyr::spark_read_csv(sc, path = fs::path(initial_path, path) %>% stringr::str_replace("/synfs", "synfs:"))
        }
      )
    )
  } else if (return_type == "arrow") {
    switch(file_ext,
      parquet = arrow::open_dataset(
        sources = files,
        format = "parquet",
        schema = schema
      ),
      csv = arrow::open_dataset(
        sources = files,
        format = "csv",
        schema = schema,
        skip = ifelse(is.null(schema), 0, 1)
      )
    )
  } else if (return_type == "object") {
    if (identical(file_ext, "qs2")) qs2::qs_read(files) else readRDS(files)
  }
}

#' Read one Parquet artifact into memory
#'
#' Reads without memory-mapping: a mapped file stays open until R garbage
#' collects the result, and Windows refuses to overwrite an open mapped file,
#' which `final_models()` does when it rewrites the forecasts it just read.
#' Simple-average forecasts save `Hyperparameter_ID` as the text `"NA"`, while
#' model forecasts save numbers; Parquet keeps the text type, so such text is
#' converted to numbers with `"NA"` as missing, matching what CSV reads return
#' and letting model and average forecasts combine. Saved files are unchanged.
#'
#' @param path Local path of a Parquet file.
#'
#' @return A tibble.
#' @noRd
read_parquet_artifact <- function(path) {
  data <- arrow::read_parquet(path, mmap = FALSE)
  if ("Hyperparameter_ID" %in% names(data) && is.character(data$Hyperparameter_ID)) {
    ids <- data$Hyperparameter_ID
    ids[ids %in% "NA"] <- NA_character_
    data$Hyperparameter_ID <- as.numeric(ids)
  }
  data
}

#' Waits before re-reading a Spark stage's output on mounted storage
#'
#' Synapse mounts ADLS through blobfuse with a 120-second file cache by
#' default. After Spark executors create or overwrite a file, a node that looked
#' up or read that path earlier can keep seeing it as missing or stale: 37-98
#' seconds in the Phase 0 probe, over 180 seconds in runbook check A3. The waits
#' back off so repeated lookups stay sparse, and total 195 seconds, longer than
#' the cache. Databricks `/dbfs` is also a FUSE mount. Other paths, including
#' local folders and storage objects read through their APIs, never wait.
#'
#' @param path Run or project `path`.
#'
#' @return Seconds to wait before each re-read; empty when re-reads are off.
#' @noRd
settle_waits <- function(path) {
  if (is.character(path) && length(path) == 1L && grepl("^/(synfs|dbfs)/", path)) {
    c(5, 10, 20, 40, 60, 60)
  } else {
    numeric()
  }
}

# Per-process state of read_settled(): `active` is TRUE while a settled read
# runs, so reads nested inside it run once.
read_settled_state <- new.env(parent = emptyenv())

#' Read a finished Spark stage's output until it is complete
#'
#' Calls `read()` and returns the value once `ready(value)` is `TRUE`. On
#' mounted Spark storage (see [settle_waits()]), an incomplete value or a read
#' error is read again after each wait, with one message, so a stale mount cache
#' costs a short wait instead of a failed step or an Agent retry. Use it only for
#' files a finished Spark stage wrote, never to probe a path workers may write
#' later. Callers keep their own validation after this call: a value that is
#' still incomplete is returned unchanged so the caller raises its usual error,
#' and a read that still fails re-signals its last error. List unknown file
#' names before calling it so `read()` repeats only reads, never listings.
#' Elsewhere `read()` runs once with its errors unchanged. A `read_settled()`
#' call inside another one's `read()` also runs once, so nested reads never
#' multiply the waits.
#'
#' @param read Function with no arguments that reads and returns the value.
#' @param ready Function of the value returning `TRUE` when it is complete;
#'   an error counts as incomplete.
#' @param path Run or project `path`; decides whether re-reads happen.
#' @param what Short description of the artifact for the message.
#'
#' @return The first complete value, otherwise the last value read.
#' @noRd
read_settled <- function(read, ready, path, what) {
  waits <- settle_waits(path)
  if (!length(waits) || isTRUE(read_settled_state$active)) return(read())
  read_settled_state$active <- TRUE
  on.exit(read_settled_state$active <- FALSE, add = TRUE)
  attempt <- function() tryCatch(read(), error = identity)
  complete <- function(value) {
    !inherits(value, "error") && isTRUE(tryCatch(ready(value), error = function(e) FALSE))
  }
  value <- attempt()
  for (index in seq_along(waits)) {
    if (complete(value)) break
    if (index == 1L) {
      message("Re-reading ", what, ": files just written by Spark tasks are not visible yet on the mounted storage.")
    }
    Sys.sleep(waits[[index]])
    value <- attempt()
  }
  if (inherits(value, "error")) stop(value)
  value
}

download_exact_artifact <- function(storage_object, path, destination, allow_missing) {
  if (inherits(storage_object, "blob_container")) {
    return(tryCatch({
      AzureStor::storage_download(storage_object, src = path, dest = destination, overwrite = TRUE)
      TRUE
    }, http_404 = function(condition) {
      if (!allow_missing) stop(condition)
      AzureStor::get_storage_properties(storage_object)
      FALSE
    }))
  }
  if (inherits(storage_object, "ms_drive")) {
    item <- tryCatch(storage_object$get_item(path = path), http_404 = function(condition) {
      if (!allow_missing) stop(condition)
      storage_object$get_item(path = "/")
      NULL
    })
    if (is.null(item)) return(FALSE)
    if (item$is_folder()) stop("Finn artifact is not a regular file: ", path, call. = FALSE)
    item$download(dest = destination, overwrite = TRUE)
    return(TRUE)
  }
  stop("Unsupported storage object for an exact Finn artifact read.", call. = FALSE)
}

#' Read deterministic artifact paths without discovering their directory
#'
#' @param run_info Artifact storage and format settings.
#' @param file_list Exact artifact paths to read.
#' @param return_type Requested output format passed to read_file().
#' @param allow_missing Whether confirmed missing optional artifacts are allowed.
#' @param missing_value Value returned for confirmed missing optional artifacts.
#' @param character_columns Optional CSV identifier columns parsed as text.
#' @param guess_max CSV rows sampled for type guessing; see [read_file()].
#' @param staging_dir Optional fixed folder for staging remote paths. Each
#'   read stages its files there as `<position>.<extension>`, overwriting the
#'   previous read's files, so a caller that reads repeatedly (iteration
#'   reuse) keeps at most one copy per position. `NULL` stages each path in a
#'   new temporary directory. Local paths are never staged.
#' @return The requested output, or NULL when all optional paths are absent.
#'   Remote paths are staged once per distinct path, in new temporary
#'   directories or in `staging_dir`.
#'   Provider and strict read errors propagate; stored artifacts are not changed.
#' @noRd
read_exact_artifact <- function(run_info, file_list, return_type = "df", allow_missing = FALSE,
                                 character_columns = NULL, missing_value = NULL, guess_max = 100,
                                 staging_dir = NULL) {
  if (is.null(run_info$storage_object)) {
    if (allow_missing) {
      file_list <- local_artifact_files(file_list, allow_missing = TRUE)
      if (!length(file_list)) return(missing_value)
    }
    return(read_file(run_info, file_list = file_list, return_type = return_type, strict = TRUE,
      character_columns = character_columns, guess_max = guess_max))
  }
  staged <- character()
  paths <- unique(as.character(file_list))
  for (index in seq_along(paths)) {
    path <- paths[[index]]
    if (is.null(staging_dir)) {
      directory <- tempfile("finnts-artifact-")
      destination <- fs::path(directory, fs::path_file(path))
    } else {
      directory <- staging_dir
      destination <- fs::path(directory, paste0(index, ".", fs::path_ext(path)))
    }
    fs::dir_create(directory)
    if (download_exact_artifact(run_info$storage_object, path, destination, allow_missing)) {
      staged <- c(staged, destination)
    }
  }
  if (!length(staged) && allow_missing) return(missing_value)
  local_info <- run_info
  local_info$storage_object <- NULL
  read_local_artifacts(local_info, staged, return_type = return_type,
    character_columns = character_columns, guess_max = guess_max)
}

local_artifact_inventory <- function(run_info, folder, suffix = "*",
                                      extension = run_info$data_output) {
  pattern <- local_artifact_path(run_info, folder, suffix, extension = extension)
  list_files(NULL, fs::path(fs::path_dir(pattern), paste0("*", fs::path_file(pattern))))
}

#' List the run's built-in recipe files once per prep_models call
#'
#' Returns R1/R2 prep_data files. On a custom-only run (no R files) it falls
#' back to the C1 files so date-based back-test splits can still be built.
#' The result is cached in `run_info$recipe_inventory` when present.
#'
#' @param run_info Run info list with local storage.
#'
#' @return Character vector of recipe file paths.
#' @noRd
preparation_recipe_files <- function(run_info) {
  inventory <- run_info$recipe_inventory
  if (!is.null(inventory) && exists("files", envir = inventory, inherits = FALSE)) {
    return(inventory$files)
  }
  files <- local_artifact_inventory(run_info, "prep_data", "-*R*")
  if (!length(files)) {
    files <- local_artifact_inventory(run_info, "prep_data", "-*-C1")
  }
  if (!is.null(inventory)) inventory$files <- files
  files
}

#' List prep_data recipe files for training
#'
#' Lists R recipe files and, when custom models run, the C1 files as well, so
#' combo discovery and global All-Data assembly see every recipe. The `*R*`
#' pattern never matches C1 files because run and combo hashes are lowercase.
#'
#' @param run_info Run info list.
#' @param include_custom Logical; also list C1 files.
#'
#' @return Character vector of recipe file paths.
#' @noRd
recipe_artifact_files <- function(run_info, include_custom = FALSE) {
  prefix <- paste0(
    run_info$path, "/prep_data/*", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name)
  )
  files <- list_files(
    run_info$storage_object,
    paste0(prefix, "*R*.", run_info$data_output)
  )
  if (include_custom) {
    files <- c(files, list_files(
      run_info$storage_object,
      paste0(prefix, "-*-C1.", run_info$data_output)
    ))
  }
  unique(as.character(unlist(files)))
}

local_model_artifact_files <- function(run_info, folder,
                                        extension = run_info$data_output) {
  local_artifact_files(local_artifact_path(run_info, folder,
    suffix = paste0("-", c("average_models", "ensemble_models", "global_models", "single_models")),
    combo = run_info$combo, extension = extension
  ), allow_missing = TRUE)
}

local_artifact_path <- function(run_info, folder, suffix = "", combo = NULL,
                                 extension = run_info$data_output) {
  if (!is.null(combo) && length(combo) == 0L) return(character())
  root <- if (is.null(run_info$path)) tempdir() else run_info$path
  combo_suffix <- if (is.null(combo)) "" else paste0("-", combo)
  fs::path(root, folder, paste0(
    hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
    combo_suffix, suffix, ".", extension
  ))
}

local_artifact_files <- function(files, allow_missing = FALSE) {
  files <- as.character(files)
  info <- fs::file_info(files, fail = TRUE, follow = TRUE)
  present <- !is.na(info$type)
  invalid <- present & info$type != "file"
  if (any(invalid)) {
    stop("Finn artifact is not a regular file: ", paste(files[invalid], collapse = ", "),
      call. = FALSE
    )
  }
  if (!allow_missing && any(!present)) {
    stop("Missing required Finn artifact: ", paste(files[!present], collapse = ", "),
      call. = FALSE
    )
  }
  files <- files[present]
  unreadable <- file.access(files, mode = 4) != 0
  if (any(unreadable)) {
    stop("Cannot read Finn artifact: ", paste(files[unreadable], collapse = ", "),
      call. = FALSE
    )
  }
  files
}

#' Validate and read exact local artifact paths
#'
#' @param run_info Local storage and output-format settings.
#' @param file_list Exact local paths; no directory inventory is requested.
#' @param return_type Requested output format passed to read_file().
#' @param allow_missing Whether absent optional paths may produce empty output.
#' @param character_columns Optional CSV identifier columns parsed as text.
#' @param guess_max CSV rows sampled for type guessing; see [read_file()].
#' @return The requested output with strict read failures preserved. Path access
#'   and regular-file checks run before parsing; no artifacts are written.
#' @noRd
read_local_artifacts <- function(run_info, file_list, return_type = "df",
                                  allow_missing = FALSE, character_columns = NULL,
                                  guess_max = 100) {
  files <- local_artifact_files(file_list, allow_missing = allow_missing)
  read_file(run_info, file_list = files, return_type = return_type,
    allow_missing = allow_missing, strict = TRUE, character_columns = character_columns,
    guess_max = guess_max
  )
}

#' CSV columns a prepared-recipe read keeps as text
#'
#' Preparation names each series' files by the hash of its text label, and
#' training and selection name their outputs from the label they read back.
#' CSV type guessing reads a numeric-looking label such as "123" as the
#' number 123, whose hash differs, and can read "007" as 7, so training would
#' save fits and forecasts under names selection and Agent reads don't use. Every
#' recipe read therefore keeps `Combo` as text, in single- and multi-series
#' runs alike. C1 reads also keep the custom string drivers declared for C1.
#'
#' @param recipe Recipe ID being read.
#' @param character_columns Declared custom string drivers for C1.
#'
#' @return Character vector of columns to read as text. No I/O.
#' @noRd
prep_data_character_columns <- function(recipe, character_columns = NULL) {
  if (identical(recipe, "C1")) {
    return(unique(c("Combo", character_columns)))
  }
  "Combo"
}

#' Load recipe data into memory
#'
#' @param run_info run info using the [set_run_info()] function
#' @param combo how much recipe data to ready into memory
#' @param recipes resolved recipes when already available to the caller
#' @param file_list previously discovered recipe paths
#' @param character_columns Declared custom string drivers parsed as text on
#'   C1 CSV reads only. Native formats and ordinary recipes are unchanged.
#'
#' @return recipe data as data frame. Every recipe keeps `Combo` as text (see
#'   [prep_data_character_columns()]) so CSV labels such as "007" or "123"
#'   keep their identity.
#' @noRd
get_recipe_data <- function(run_info,
                            combo = "single",
                            recipes = NULL,
                            file_list = NULL,
                            character_columns = NULL) {
  local_reads <- is.null(run_info$storage_object) &&
    run_info$data_output %in% c("csv", "parquet", "rds")
  if (local_reads && identical(combo, "single") && length(run_info$combo) == 1L) {
    combo <- run_info$combo
  }

  get_combo <- function(df,
                        combo) {
    if (combo == "single") {
      df %>%
        dplyr::filter(Combo == .$Combo[[1]])
    } else if (combo == "All-Data") {
      df
    } else {
      df %>%
        dplyr::filter(Combo == combo)
    }
  }

  recipe_tbl <- tibble::tibble()

  if (local_reads && !combo %in% c("single", "All-Data")) {
    if (is.null(recipes)) {
      log_df <- read_local_artifacts(run_info,
        local_artifact_path(run_info, "logs", extension = "csv")
      )
      recipes <- logged_recipe_ids(log_df)
    }
    recipes <- sort(unique(recipes))
    file_name_tbl <- tibble::tibble(
      Path = local_artifact_path(run_info, "prep_data", paste0("-", recipes), combo),
      Recipe = recipes
    )
  } else {
    if (is.null(file_list) || !local_reads) {
      list_root <- if (local_reads && is.null(run_info$path)) tempdir() else run_info$path
      list_prefix <- paste0(
        list_root, "/prep_data/*", hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name)
      )
      file_list <- list_files(
        run_info$storage_object,
        paste0(list_prefix, "*R*.", run_info$data_output)
      )
      if ("C1" %in% recipes) {
        file_list <- c(file_list, list_files(
          run_info$storage_object,
          paste0(list_prefix, "-*-C1.", run_info$data_output)
        ))
      }
      file_list <- unique(as.character(unlist(file_list)))
    }
    file_name_tbl <- tibble::tibble(Path = file_list, File = fs::path_file(file_list)) %>%
      tidyr::separate(File, into = c("Project", "Run", "Combo", "Recipe"), sep = "-", remove = TRUE) %>%
      get_combo(combo) %>%
      dplyr::mutate(Recipe = substr(Recipe, 1, 2))
  }

  file_name_tbl <- dplyr::filter(
    file_name_tbl,
    Recipe %in% (if (is.null(recipes)) c("R1", "R2") else recipes)
  )

  for (recipe in unique(file_name_tbl$Recipe)) {
    temp_path <- file_name_tbl %>%
      dplyr::filter(Recipe == recipe)
    recipe_character_columns <- prep_data_character_columns(recipe, character_columns)

    if (local_reads) {
      temp_file_tbl <- read_local_artifacts(run_info, temp_path$Path,
        character_columns = recipe_character_columns
      )
      recipe_tbl <- dplyr::bind_rows(recipe_tbl,
        tibble::tibble(Recipe = recipe, Data = list(temp_file_tbl))
      )
      next
    }

    if (nrow(temp_path) > 1) {
      temp_path <- paste0(
        "/prep_data/*", hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name), "*", recipe, ".", run_info$data_output
      )
    } else {
      temp_path <- temp_path %>%
        dplyr::pull(Path)

      temp_path <- switch(class(run_info$storage_object)[[1]],
        "NULL" = gsub(fs::path(run_info$path), "", temp_path),
        blob_container = gsub(fs::path(run_info$path), "", temp_path),
        ms_drive = fs::path("/prep_data/", temp_path)
      )
    }

    temp_file_tbl <- read_file(run_info,
      path = temp_path,
      return_type = "df",
      character_columns = recipe_character_columns
    )

    temp_final_tbl <- tibble::tibble(
      Recipe = recipe,
      Data = list(temp_file_tbl)
    )

    recipe_tbl <- rbind(recipe_tbl, temp_final_tbl)
  }

  return(recipe_tbl)
}

#' Condense forecast output files into less files
#'
#' Combines the run's per-series forecast files into batches of up to 10,000
#' files, each saved as one `-condensed` file. `Combo`, `Combo_ID` and
#' `Model_ID` are read as text so the condensed copies keep the series names
#' exactly (for example `"007"` stays distinct from `"7"`).
#'
#' @param run_info run info using the [set_run_info()] function
#' @param parallel_processing type of parallel processing to run
#' @param num_cores number of cores to use
#'
#' @return nothing
#' @noRd
condense_data <- function(run_info,
                          parallel_processing = NULL,
                          num_cores = NULL) {
  # get initial list of files to condense
  initial_file_list <- list_files(
    run_info$storage_object,
    paste0(
      run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*_models.", run_info$data_output
    )
  )

  # Initialize an empty list to store the batches
  list_of_batches <- list()

  # Define the batch size
  batch_size <- 10000

  # Calculate the number of batches needed
  num_batches <- ceiling(length(initial_file_list) / batch_size)

  # Loop through the large list and create batches
  for (i in 1:num_batches) {
    start_index <- (i - 1) * batch_size + 1
    end_index <- min(i * batch_size, length(initial_file_list))
    batch_name <- paste0("batch_", i)
    list_of_batches[[batch_name]] <- initial_file_list[start_index:end_index]
  }

  # parallel run info
  par_info <- par_start(
    run_info = run_info,
    parallel_processing = parallel_processing,
    num_cores = min(length(names(list_of_batches)), num_cores),
    task_length = length(names(list_of_batches))
  )
  par_end_on_exit(par_info$cl)

  cl <- par_info$cl
  packages <- par_info$packages
  `%op%` <- par_info$foreach_operator

  # submit tasks
  condense_data_tbl <- foreach::foreach(
    batch = names(list_of_batches),
    .combine = "rbind",
    .packages = packages,
    .errorhandling = "stop",
    .verbose = FALSE,
    .inorder = FALSE,
    .multicombine = TRUE,
    .noexport = NULL
  ) %op% {
    files <- list_of_batches[[batch]]

    data <- read_file(run_info,
      file_list = files,
      return_type = "df",
      character_columns = c("Combo", "Combo_ID", "Model_ID")
    )

    write_data(
      x = data,
      combo = batch,
      run_info = run_info,
      output_type = "data",
      folder = "forecasts",
      suffix = "-condensed"
    )

    return(batch)
  }
}

#' Synapse-aware ls with glob + output style preserved
#' @param path Character like "/dir/*.csv" or "/synfs/notebook/.../*_models.parquet" or "synfs:/.../*.parquet"
#' @return character vector of full paths, formatted to match the input's synfs/dbfs style
#'
#' @noRd
custom_ls <- function(path) {
  stopifnot(is.character(path), length(path) == 1L)

  dir <- fs::path_dir(path)
  glob <- fs::path_file(path)
  if (!nzchar(glob) || is.na(glob)) glob <- "*"

  is_synapse_like <- function(p) {
    grepl("^(synfs:|/synfs|abfss://|dbfs:|/dbfs)", p)
  }

  # Non-Synapse: regular local listing
  if (!is_synapse_like(dir)) {
    return(safe_dir_ls(path = dir, glob = glob))
  }

  # Synapse: list with mssparkutils, then filter client-side
  res <- try(notebookutils::mssparkutils.fs.ls(dir), silent = TRUE)
  used_dir <- dir
  if ((inherits(res, "try-error") || length(res) == 0) && startsWith(dir, "/synfs")) {
    alt <- sub("^/synfs", "synfs:", dir)
    res2 <- try(notebookutils::mssparkutils.fs.ls(alt), silent = TRUE)
    if (!(inherits(res2, "try-error") || length(res2) == 0)) {
      res <- res2
      used_dir <- alt
    }
  }

  # Flatten nested list -> tibble -> paths
  paths <- character(0)
  if (!(inherits(res, "try-error") || length(res) == 0)) {
    df <- NULL
    if (is.list(res)) df <- try(dplyr::bind_rows(res), silent = TRUE)
    if (is.data.frame(res) && is.null(df)) df <- tibble::as_tibble(res)

    if (!is.null(df) && nrow(df) > 0) {
      if ("path" %in% names(df) && any(!is.na(df$path))) {
        paths <- df$path
      } else if ("name" %in% names(df)) {
        paths <- fs::path(used_dir, df$name)
      }
    } else if (is.character(res)) {
      paths <- res
    }
  }
  paths <- as.character(paths)
  if (!length(paths)) {
    return(paths)
  }

  # Apply filename glob (wildcards anywhere in the tail)
  rx <- utils::glob2rx(glob)
  paths <- paths[grepl(rx, basename(paths))]
  if (!length(paths)) {
    return(paths)
  }

  # Restore original synfs/dbfs formatting based on input
  in_style <- if (grepl("^synfs:", dir)) {
    "synfs_colon"
  } else if (grepl("^/synfs", dir)) {
    "synfs_slash"
  } else if (grepl("^dbfs:", dir)) {
    "dbfs_colon"
  } else if (grepl("^/dbfs", dir)) {
    "dbfs_slash"
  } else if (grepl("^abfss://", dir)) {
    "abfss"
  } else {
    "local"
  }

  paths <- switch(in_style,
    synfs_slash = sub("^synfs:", "/synfs", paths),
    synfs_colon = sub("^/synfs", "synfs:", paths),
    dbfs_slash  = sub("^dbfs:", "/dbfs", paths),
    dbfs_colon  = sub("^/dbfs", "dbfs:", paths),
    paths # abfss/local: no change
  )

  paths
}
