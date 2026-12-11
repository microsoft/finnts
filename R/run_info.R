#' Set up finnts submission
#'
#' Creates list object of information helpful in logging information
#'   about your run.
#'
#' @param project_name Name used to group similar runs under a
#'   single project name.
#' @param run_name Name to distinguish one run of Finn from another.
#' @param storage_object Used to store outputs during a run to other
#'   storage services in Azure. Could be a storage container object from
#'   the 'AzureStor' package to connect to ADLS blob storage or a
#'   OneDrive/SharePoint object from the 'Microsoft365R' package to connect
#'   to a OneDrive folder or SharePoint site. Default of NULL will save outputs
#'   to the local file system.
#' @param path String showing what file path the outputs should be written to.
#'   Default of NULL will write the outputs to a temporary directory within R,
#'   which will delete itself after the R session closes.
#' @param data_output String value describing the file type for data outputs.
#'   Default will write data frame outputs as csv files. The other option
#'   of 'parquet' will instead write parquet files.
#' @param object_output String value describing the file type for object
#'   outputs. Default will write object outputs like trained models as
#'   rds files. The other option of 'qs2' will instead serialize R objects
#'   as qs2 files by using the 'qs2' package.
#' @param add_unique_id Add a unique id to end of run_name based on submission time.
#'   Set to FALSE to supply your own unique run name, which is helpful in
#'   multistage ML pipelines.
#'
#' @return A list of run information
#' @examples
#' \donttest{
#' run_info <- set_run_info(
#'   project_name = "test_exp",
#'   run_name = "test_run_1"
#' )
#' }
#' @export
set_run_info <- function(project_name = "finn_project",
                         run_name = "finn_fcst",
                         storage_object = NULL,
                         path = NULL,
                         data_output = "csv",
                         object_output = "rds",
                         add_unique_id = TRUE) {
  # initial input checks
  check_input_type("data_output", data_output, "character", c("csv", "parquet"))
  check_input_type("object_output", object_output, "character", c("rds", "qs2"))

  if (!inherits(run_name, c("NULL", "character"))) {
    stop("`run_name` must either be a NULL or a string")
  }

  if (!inherits(storage_object, c("blob_container", "ms_drive", "NULL"))) {
    stop("`storage_object` must either be a NULL or a Azure Blob Storage,
          OneDrive, or SharePoint document library object")
  }

  if (!inherits(path, c("NULL", "character"))) {
    stop("`path` must either be a NULL or a string")
  }

  if (inherits(storage_object, c("blob_container", "ms_drive")) &
    is.null(path)) {
    path <- ""
  }

  # create dir paths

  prep_data_folder <- "prep_data"
  prep_models_folder <- "prep_models"
  models_folder <- "models"
  forecasts_folder <- "forecasts"

  if (is.null(path)) {
    path <- fs::path(tempdir())

    fs::dir_create(tempdir(), prep_data_folder)
    fs::dir_create(tempdir(), prep_models_folder)
    fs::dir_create(tempdir(), models_folder)
    fs::dir_create(tempdir(), forecasts_folder)
  } else if (is.null(storage_object) & substr(path, 1, 6) == "/synfs") {
    temp_path <- stringr::str_replace(path, "/synfs/", "synfs:/")

    if (!dir.exists(fs::path(path, prep_data_folder) %>% as.character())) {
      notebookutils::mssparkutils.fs.mkdirs(fs::path(temp_path, prep_data_folder) %>% as.character())
    }

    if (!dir.exists(fs::path(path, prep_models_folder) %>% as.character())) {
      notebookutils::mssparkutils.fs.mkdirs(fs::path(temp_path, prep_models_folder) %>% as.character())
    }

    if (!dir.exists(fs::path(path, models_folder) %>% as.character())) {
      notebookutils::mssparkutils.fs.mkdirs(fs::path(temp_path, models_folder) %>% as.character())
    }

    if (!dir.exists(fs::path(path, forecasts_folder) %>% as.character())) {
      notebookutils::mssparkutils.fs.mkdirs(fs::path(temp_path, forecasts_folder) %>% as.character())
    }
  } else if (is.null(storage_object)) {
    fs::dir_create(path, prep_data_folder)
    fs::dir_create(path, prep_models_folder)
    fs::dir_create(path, models_folder)
    fs::dir_create(path, forecasts_folder)
  } else if (inherits(storage_object, "blob_container")) {
    AzureStor::create_storage_dir(storage_object, fs::path(path, prep_data_folder))
    AzureStor::create_storage_dir(storage_object, fs::path(path, prep_models_folder))
    AzureStor::create_storage_dir(storage_object, fs::path(path, models_folder))
    AzureStor::create_storage_dir(storage_object, fs::path(path, forecasts_folder))
  } else if (inherits(storage_object, "ms_drive")) {
    try(storage_object$create_folder(fs::path(path, prep_data_folder)), silent = TRUE)
    try(storage_object$create_folder(fs::path(path, prep_models_folder)), silent = TRUE)
    try(storage_object$create_folder(fs::path(path, models_folder)), silent = TRUE)
    try(storage_object$create_folder(fs::path(path, forecasts_folder)), silent = TRUE)
  }

  # see if there is an existing log file to leverage
  if (add_unique_id) {
    run_name <- paste0(
      run_name, "-",
      format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
    )
  }

  temp_run_info <- list(
    project_name = project_name,
    run_name = run_name,
    storage_object = storage_object,
    path = path,
    data_output = data_output,
    object_output = object_output
  )

  log_df <- tryCatch(
    read_file(temp_run_info,
      path = paste0("logs/", hash_data(project_name), "-", hash_data(run_name), ".csv"),
      return_type = "df"
    ),
    error = function(e) {
      tibble::tibble()
    }
  ) %>%
    base::suppressWarnings()

  if (nrow(log_df) > 0 & add_unique_id == FALSE) {
    # check if input values have changed
    current_log_df <- tibble::tibble(
      project_name = project_name,
      run_name = run_name,
      path = gsub("synfs(/notebook)?/\\d+", "synfs", path), # remove synapse id to prevent issues
      data_output = data_output,
      object_output = object_output
    ) %>%
      data.frame()

    prev_log_df <- log_df %>%
      dplyr::select(colnames(current_log_df)) %>%
      dplyr::mutate(path = gsub("synfs(/notebook)?/\\d+", "synfs", path)) %>% # remove synapse id to prevent issues
      data.frame()

    if (hash_data(normalize_log_df(current_log_df)) != hash_data(normalize_log_df(prev_log_df))) {
      # separate path changes from other input changes
      current_no_path <- current_log_df[, colnames(current_log_df) != "path", drop = FALSE]
      prev_no_path <- prev_log_df[, colnames(prev_log_df) != "path", drop = FALSE]
      path_changed <- !identical(as.character(prev_log_df$path), as.character(current_log_df$path))
      other_changed <- hash_data(normalize_log_df(current_no_path)) != hash_data(normalize_log_df(prev_no_path))

      if (other_changed) {
        diff_details <- format_input_diff(prev_log_df, current_log_df)
        stop(
          "Inputs have recently changed in 'set_run_info'.\n",
          "The following inputs differ from the previous run:\n",
          diff_details, "\n",
          "Please revert back to original inputs or start a ",
          "new run with 'set_run_info'.",
          call. = FALSE
        )
      }

      if (path_changed) {
        warning(
          "The 'path' input has changed in 'set_run_info'.\n",
          "- 'path': expected '", as.character(prev_log_df$path),
          "', got '", as.character(current_log_df$path), "'\n",
          "Continuing with the new path.",
          call. = FALSE
        )
      }
    }

    output_list <- list(
      project_name = project_name,
      run_name = run_name,
      created = log_df$created,
      storage_object = storage_object,
      path = path,
      data_output = data_output,
      object_output = object_output
    )

    return(output_list)
  } else {
    created <- get_timestamp()

    output_list <- list(
      project_name = project_name,
      run_name = run_name,
      created = created,
      storage_object = storage_object,
      path = path,
      data_output = data_output,
      object_output = object_output
    )

    output_tbl <- tibble::tibble(
      project_name = project_name,
      run_name = run_name,
      created = created,
      path = path,
      data_output = data_output,
      object_output = object_output
    )

    write_data(
      x = output_tbl,
      combo = NULL,
      run_info = output_list,
      output_type = "log",
      folder = "logs",
      suffix = NULL
    )

    cli::cli_bullets(c(
      "Finn Submission Info",
      "*" = paste0("Project Name: ", project_name),
      "*" = paste0("Run Name: ", run_name),
      ""
    ))

    return(output_list)
  }
}

#' Get run info
#'
#' Lets you get all of the logging associated with a specific project or run.
#'
#' @param project_name Name used to group similar runs under a
#'   single project name.
#' @param run_name Name to distinguish one run of Finn from another.
#'   The current time in UTC is appended to the run name to ensure
#'   a unique run name is created.
#' @param storage_object Used to store outputs during a run to other
#'   storage services in Azure. Could be a storage container object from
#'   the 'AzureStor' package to connect to ADLS blob storage or a
#'   OneDrive/SharePoint object from the 'Microsoft365R' package to connect
#'   to a OneDrive folder or SharePoint site. Default of NULL will save outputs
#'   to the local file system.
#' @param path String showing what file path the outputs should be written to.
#'   Default of NULL will write the outputs to a temporary directory within R,
#'   which will delete itself after the R session closes.
#'
#' @return Data frame of run log information
#' @examples
#' \donttest{
#' run_info <- set_run_info(
#'   project_name = "finn_forecast",
#'   run_name = "test_run"
#' )
#'
#' run_info_tbl <- get_run_info(
#'   project_name = "finn_forecast"
#' )
#' }
#' @export
get_run_info <- function(project_name = NULL,
                         run_name = NULL,
                         storage_object = NULL,
                         path = NULL) {
  get_run_info_impl(project_name, run_name, storage_object, path)
}

#' Read run logs for get_run_info()
#'
#' Implements [get_run_info()]. Internal callers that read many logs together
#' pass `guess_max = Inf`: a column's type is guessed from a sample of rows
#' across all files, so a rarely used value outside the sample, such as
#' `"1---3"` in a mostly empty settings column, would otherwise read as missing.
#'
#' @inheritParams get_run_info
#' @param guess_max CSV rows sampled to guess each column's type; see
#'   [read_file()].
#'
#' @return Data frame of run log information, as from [get_run_info()].
#' @noRd
get_run_info_impl <- function(project_name = NULL,
                              run_name = NULL,
                              storage_object = NULL,
                              path = NULL,
                              guess_max = 100) {
  # input checks
  if (!inherits(run_name, c("NULL", "character"))) {
    stop("`run_name` must either be a NULL or a string")
  }

  if (!inherits(storage_object, c("blob_container", "ms_drive", "NULL"))) {
    stop("`storage_object` must either be a NULL or a Azure Blob Storage, OneDrive, or SharePoint document library object")
  }

  if (!inherits(path, c("NULL", "character"))) {
    stop("`path` must either be a NULL or a string")
  }

  if (inherits(storage_object, c("blob_container", "ms_drive")) & is.null(path)) {
    path <- ""
  }

  # run info formatting
  if (is.null(project_name)) {
    project_name_final <- "*"
  } else {
    project_name_final <- hash_data(project_name)
  }

  if (is.null(run_name)) {
    run_name_final <- "*"
  } else {
    run_name_final <- hash_data(run_name)
  }

  info_list <- list(
    storage_object = storage_object,
    path = path
  )

  if (is.null(storage_object) && !is.null(project_name) && !is.null(run_name)) {
    info_list$project_name <- project_name
    info_list$run_name <- run_name
    return(read_local_artifacts(info_list,
      local_artifact_path(info_list, "logs", extension = "csv")
    ))
  }

  # read run metadata
  if (!is.null(project_name) & !is.null(run_name) & !is.null(path)) {
    # read specific file path
    file_path <- paste0(
      path,
      "/logs/", project_name_final, "-",
      run_name_final, ".csv"
    ) %>%
      fs::path_tidy()

    run_tbl <- read_file(info_list,
      file_list = file_path,
      return_type = "df",
      guess_max = guess_max
    )
  } else {
    # read relative file path that contains wildcards
    file_path <- paste0(
      "/logs/*", project_name_final, "-",
      run_name_final, ".csv"
    )

    run_tbl <- read_file(info_list,
      path = file_path,
      return_type = "df",
      allow_missing = is.null(run_name),
      guess_max = guess_max
    )
  }

  return(run_tbl)
}
