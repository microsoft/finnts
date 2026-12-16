#' Update Forecast with Latest Data and Inputs
#'
#' This function updates the forecast agent with the latest data and inputs.
#' The default recovery behavior below applies to ordinary built-in runs;
#' approved custom pools use the bounded replay contract described in Details.
#' If new time series are detected in the data (up to 20\% of existing series,
#' with a floor of 10), simple forecasts are automatically created for them
#' using default local model inputs without LLM involvement. If the number
#' of new series exceeds the cap, an error directs the user to use
#' `iterate_forecast()` instead.
#'
#' If individual time series fail during the global or local model update
#' process, they are automatically re-forecast using default local model
#' inputs (the same treatment as new time series). If more than 20\% of
#' existing series (with a floor of 10) fail to update, an error is raised
#' directing the user to use `iterate_forecast()` instead.
#'
#' @param agent_info Agent info from `set_agent_info()`
#' @details Reused forecasts are checked against original-scale prepared actuals
#'   after refitting and retuning. Quality-rejected series receive one default
#'   reforecast through the same path as new series, without LLM quality judgments.
#'   Quality-only rejections do not count toward the ordinary execution-failure
#'   limit; existing data/provider failures retain that limit. Replacement models
#'   are evaluated using [final_models()] and cannot trigger an unbounded retry.
#'   Both new-series defaults and failed-update replacements may select a
#'   complete finite least-issues fallback with a warning. Existing rejected
#'   defaults are reconsidered from saved usable predictions without fitting.
#'   This fallback does not change ordinary update or retuning acceptance.
#'   Reused fits do not call `final_models()`; their components must pass hard
#'   eligibility and their selected combination must pass applicable quality checks
#'   before any reconciliation, including after retuning. Global updates recover
#'   each series' saved winning single model or average from existing source
#'   forecasts, refit the union of required components, and preserve each selected
#'   subset. Requested but unselected models are not added back to the average.
#'   All globally selected series must reference one winning global iteration.
#'   Mixed global iteration metadata is rejected before refitting rather than
#'   split into multiple global updates. Different model subsets within that
#'   single iteration and separately selected local winners remain supported.
#'   Missing or ambiguous saved winners or selected fits normally require
#'   restoring the original artifacts. For older hierarchical global updates
#'   whose source files are wholly absent, valid reconciled output and saved
#'   global fits permit an explicit compatibility path: reuse each actual fitted
#'   model/recipe component, averaging them equally at every source node when
#'   there is more than one. This warns once per global group; requested but
#'   unfitted models are never invented. Partial source sets, malformed content
#'   and storage failures cannot trigger that compatibility path. Earlier Agent
#'   versions are not searched to reconstruct lost per-node choices.
#'   These are checks on newly generated predictions, not repeated assessments of
#'   past iteration winners. A reused hierarchy that
#'   is incomplete or contains a rejected node is not reconciled; its covered
#'   current series follow the existing default-local forecast path. Existing
#'   nodes are matched by identity and surviving bottom membership, not position
#'   or node count. Standard-hierarchy parents are named by position (A, B,
#'   AA, ...). If an existing letter now names a different group, a
#'   standard-hierarchy Agent version's update stops and asks for the same
#'   parent groups or a new history with [iterate_forecast()]. A standard-hierarchy
#'   global model in a bottoms-up Agent version instead counts its series as
#'   failed updates: within the failure limit they receive default local
#'   forecasts, and above it the update stops with the same explanation.
#'   Grouped hierarchies, which name nodes by value, still
#'   route a reassigned label as a new node rather than inheriting another
#'   aggregate's selection. When every
#'   predecessor source node has the same selected model or average, new inner
#'   hierarchy source nodes inherit that uniform choice. Their component and
#'   average forecasts must pass the same checks before publication. This keeps
#'   existing global series usable without promoting newly added series to
#'   global winners: their ordinary new-series/default-local routing is unchanged.
#'   Heterogeneous selections are not extrapolated, removed nodes are not
#'   published, and reassigned-label safeguards still apply. An incomplete inner
#'   hierarchy continues to use default-local recovery. Stable default run
#'   identities and saved forecasts preserve restart safety without an additional
#'   acceptance-status column. Unpublished defaults are reassessed from saved
#'   predictions before reuse, without fitting. The
#'   selected mixture is then reconciled without post-reconciliation future
#'   evaluation, whole-set replacement, or late quality-triggered refitting.
#'   Legacy second-order differenced original targets without their own starting
#'   values require regeneration of prepared data from the original input.
#'   On restart, the driver checks fitted objects and required selected forecasts
#'   only for series with current best-run metadata. Missing or damaged current
#'   results remain eligible for refitting. Every selected forecast must match
#'   the expected dates and scenarios from saved preparation, including expanded
#'   weekly days. Required preparation and predecessor metadata access failures
#'   propagate rather than triggering default fitting. CSV identities remain text.
#'   Shared global results are checked and
#'   updated as one group, preserving valid local winners. Workers independently
#'   check current outputs before refitting and can finish missing best-run logging
#'   from complete saved forecasts and existing run-log metrics. Reuse does not
#'   repeat quality selection, date conversion, or forecast writes.
#'   Every accepted hierarchical global update saves and validates its component
#'   and selected-average source files before publishing best-run records.
#'   Unselected average files are overwritten with schema-correct empty tables
#'   to prevent stale winners after interrupted refits. Restart also checks
#'   per-node selections, not just the union of fitted models. Preparation
#'   caching and artifact formats are unchanged. Required predecessor and storage
#'   access failures remain errors. These checks do not coordinate concurrent
#'   writers or guarantee that another attempt cannot overwrite a checked file.
#'   Approved custom pools require explicit `allow_iterate_forecast = FALSE`,
#'   `overwrite = TRUE`, identical enrollment and approval evidence, cadence,
#'   regressors and enabled modes. New observations, positive whole-number
#'   horizons, historical windows, cutoffs and backtest settings are allowed
#'   in the new parent, subject to approved history and driver requirements.
#'   The raw C1 recipe, CSV data on supported storage, RDS objects and no inner parallelism
#'   remain required. The completed predecessor, exact selected components,
#'   current input signatures and replay controls are pinned before child fitting.
#'   Replay retains full custom version IDs and per-series global subsets. Every
#'   enrolled custom model compatible with a series' winning local or global run
#'   is also refit and returned beside the winner with `Best_Model = "No"`, even
#'   when it did not win, so it can be compared with Finn's selected model. These
#'   comparisons are never averaged into or substituted for the winner, do not
#'   gate its acceptance and are excluded from update accuracy metrics; their
#'   failures stop the update. Custom
#'   logic is never regenerated or tuned; mixed retuning reuses fixed custom
#'   results while retuning selected built-ins only. Temporal custom resampling
#'   evaluates complete horizons from existing predictors but preserves the
#'   original analysis cutoffs and scoring rows. New series and recoverable
#'   built-in fitting or forecast-quality failures use the existing default-local
#'   fallback with every compatible current-version custom model included first.
#'   Defaults also include enrolled foundation models whose credentials are
#'   available. Availability is checked once in the coordinator and passed to
#'   workers so both validate the same default model pool.
#'   Global custom models refit on the compatible current cohort, including new
#'   peers, but publish only to surviving series with saved global winners.
#'   New peers still receive default-local forecasts, not untested global winners.
#'   Changed cohorts never reuse the former fitted state. Source, provider,
#'   enrollment, identity and required-artifact failures remain hard errors;
#'   custom logic is never repaired or silently dropped. Complete outputs can
#'   resume missing completion logging without refits
#'   or forecast writes; conflicting or incomplete fitted outputs fail untouched.
#'   A completed compatible custom update can be the next update's predecessor.
#'   Ordinary EDA post-processing may still call its isolated LLM; approved source
#'   and approval payloads are excluded. Replay provenance is not authenticated
#'   approval, a sandbox or a concurrent-writer transaction. A built-in-only parent
#'   cannot adopt a custom predecessor without explicit enrollment.
#'
#' @param weighted_mape_goal Weighted MAPE goal the agent is trying to achieve for each time series
#' @param allow_iterate_forecast Logical indicating if the forecast iteration
#'   should be allowed if poor performance is detected, meaning >40% of
#'   time series with >20% worse weighted MAPE than previous agent run.
#'   Custom updates require this argument to be supplied explicitly as FALSE.
#' @param max_iter Numeric indicating the maximum number of iterations
#'   if iterate_forecast is ran
#' @param parallel_processing Default of NULL runs no parallel processing and
#'   forecasts each individual time series one after another. 'local_machine'
#'   leverages all cores on current machine Finn is running on. 'spark'
#'   runs time series in parallel on a spark cluster in Azure Databricks or
#'   Azure Synapse.
#' @param inner_parallel Run components of forecast process inside a specific
#'   time series in parallel. Can only be used if parallel_processing is
#'   set to NULL or 'spark'.
#' @param num_cores Number of cores to run when parallel processing is set up.
#'   Used when running parallel computations on local machine or within Azure.
#'   Default of NULL uses every available core minus one, respecting container
#'   CPU limits. With `parallel_processing = "spark"` and `inner_parallel =
#'   TRUE`, NULL instead gives each time series its share of the executor
#'   node's cores (see `vignette("parallel-processing")`). Can't be greater
#'   than the available cores minus one.
#' @param seed Set seed for random number generator. Numeric value.
#'
#' @return Nothing
#' @examples
#' \dontrun{
#' # load example data
#' hist_data <- timetk::m4_monthly %>%
#'   dplyr::filter(date >= "2013-01-01") %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id))
#'
#' # set up Finn project
#' project <- set_project_info(
#'   project_name = "Demo_Project",
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month"
#' )
#'
#' # set up LLM
#' llm <- ellmer::chat_azure_openai(model = "gpt-4o-mini")
#'
#' # set up agent info
#' agent_info <- set_agent_info(
#'   project_info = project,
#'   llm = llm,
#'   input_data = hist_data,
#'   forecast_horizon = 6,
#'   hist_end_date = as.Date("2014-12-01")
#' )
#'
#' # run the forecast iteration process
#' iterate_forecast(
#'   agent_info = agent_info,
#'   max_iter = 3,
#'   weighted_mape_goal = 0.03
#' )
#'
#' # update the forecast with latest data and inputs
#' agent_info <- set_agent_info(
#'   project_info = project,
#'   llm = llm,
#'   input_data = hist_data,
#'   forecast_horizon = 6,
#'   hist_end_date = as.Date("2014-12-01"),
#'   overwrite = TRUE # required to update the agent for latest data and inputs
#' )
#'
#' update_forecast(
#'   agent_info = agent_info,
#'   weighted_mape_goal = 0.03
#' )
#' }
#' @export
update_forecast <- function(agent_info,
                            weighted_mape_goal = 0.1,
                            allow_iterate_forecast = FALSE,
                            max_iter = 3,
                            parallel_processing = NULL,
                            inner_parallel = FALSE,
                            num_cores = NULL,
                            seed = 123) {
  message("[agent] Starting Forecast Update Process")

  # formatting checks
  check_agent_info(agent_info)

  agent_info <- load_agent_custom_state(agent_info)
  if (!is.null(agent_info$custom_agent_contract)) {
    agent_custom_preflight(agent_info, parallel_processing)
    if (missing(allow_iterate_forecast) || !identical(allow_iterate_forecast, FALSE)) stop("Custom Agent updates are unsupported unless allow_iterate_forecast = FALSE is explicit.", call. = FALSE)
  } else reject_agent_custom_update(agent_info)

  check_parallel_processing(
    run_info = agent_info$project_info,
    parallel_processing = parallel_processing,
    inner_parallel = inner_parallel
  )

  check_input_type("max_iter", max_iter, "numeric")
  check_input_type("weighted_mape_goal", weighted_mape_goal, "numeric")

  # get metadata
  project_info <- agent_info$project_info

  # agent info adjustments
  if (agent_info$forecast_approach != "bottoms_up") {
    agent_info$project_info$combo_variables <- "ID"
  }

  # run the workflow
  results <- update_fcst_agent_workflow(
    agent_info = agent_info,
    project_info = project_info,
    parallel_processing = parallel_processing,
    inner_parallel = inner_parallel,
    num_cores = num_cores,
    max_iter = max_iter,
    allow_iterate_forecast = allow_iterate_forecast,
    weighted_mape_goal = weighted_mape_goal,
    seed = seed
  )

  message("[agent] Forecast Update Process Complete")
}

#' Update Forecast Agent Workflow
#'
#' This function defines the workflow for updating the forecast agent.
#' Custom parents pin provenance before dispatch, bypass default recovery and
#' transport contracts through context references without interpolating source.
#' EDA receives a contract-free copy; ordinary built-in graphs are unchanged.
#' Local-model updates and default forecasts each retry three failed Spark
#' attempts once on the local machine with inner parallelism disabled and the
#' requested core count unchanged. Backend changes stay within the failing node;
#' quality-selection rejections are not retried. Non-Spark default forecasts
#' retain their three-attempt execution budget.
#'
#' @param agent_info A list containing the agent information.
#' @param project_info A list containing the project information.
#' @param parallel_processing Parallel backend: `NULL`, `"local_machine"`, or `"spark"`.
#' @param inner_parallel Logical indicating if inner parallel processing should be used.
#' @param num_cores Numeric indicating the number of cores to use for parallel processing.
#' @param max_iter Numeric indicating the maximum number of iterations for the workflow.
#' @param allow_iterate_forecast Logical indicating if the forecast iteration should be allowed.
#' @param weighted_mape_goal Numeric indicating the goal for the weighted MAPE.
#' @param seed Numeric seed for reproducibility.
#'
#' @return The final workflow context, including node results.
#' @noRd
update_fcst_agent_workflow <- function(agent_info,
                                       project_info,
                                       parallel_processing,
                                       inner_parallel,
                                       num_cores,
                                       max_iter = 3,
                                       allow_iterate_forecast = TRUE,
                                       weighted_mape_goal = 0.1,
                                       seed = 123) {
  agent_info <- load_agent_custom_state(agent_info)
  if (!is.null(agent_info$custom_agent_contract)) {
    agent_custom_preflight(agent_info, parallel_processing)
    if (!identical(allow_iterate_forecast, FALSE)) stop("Custom update requires allow_iterate_forecast = FALSE.", call. = FALSE)
    agent_info <- prepare_agent_custom_update(agent_info, seed)
  }
  # construct the workflow
  workflow <- list(
    start = list(
      fn = "initial_checks",
      `next` = NULL,
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info
      ),
      branch = function(ctx) {
        # extract the results from the current node
        results <- ctx$results$initial_checks
        forecast_approach <- ctx$agent_info$forecast_approach

        # check if initial checks passed
        if (is.list(results) && !is.data.frame(results)) {
          return(list(ctx = ctx, `next` = "update_global_models"))
        } else if (identical(results, "no updates required")) {
          # if no updates required, save run metadata then proceed to post-processing
          cli::cli_alert_info("No model updates required, saving run metadata before post-processing.")
          return(list(ctx = ctx, `next` = "save_best_agent_run"))
        } else {
          stop("Error in initial checks.", call. = FALSE)
        }
      }
    ),
    update_global_models = list(
      fn = "update_global_models",
      `next` = "update_local_models",
      retry_mode = "plain",
      max_retry = 3,
      args = list(
        agent_info = agent_info,
        previous_best_run_tbl = "{results$initial_checks$prev_best_runs_tbl}",
        parallel_processing = parallel_processing,
        inner_parallel = inner_parallel,
        num_cores = num_cores,
        seed = seed
      )
    ),
    update_local_models = list(
      fn = "update_local_models",
      `next` = "check_update_failures",
      retry_mode = "plain",
      max_retry = 3,
      args = list(
        agent_info = agent_info,
        previous_best_run_tbl = "{results$initial_checks$prev_best_runs_tbl}",
        parallel_processing = parallel_processing,
        inner_parallel = inner_parallel,
        num_cores = num_cores,
        seed = seed
      )
    ),
    check_update_failures = list(
      fn = "check_update_failures",
      `next` = "forecast_new_combos",
      retry_mode = "plain",
      max_retry = 1,
      args = list(
        agent_info = agent_info,
        previous_best_run_tbl = "{results$initial_checks$prev_best_runs_tbl}",
        current_run_combos = "{results$initial_checks$current_run_combos}",
        global_failed_combos = "{results$update_global_models$failed_combos}",
        local_failed_combos = "{results$update_local_models$failed_combos}",
        global_quality_rejected = "{results$update_global_models$quality_rejected_combos}",
        local_quality_rejected = "{results$update_local_models$quality_rejected_combos}",
        global_failure_reason = "{results$update_global_models$failure_reason}"
      )
    ),
    forecast_new_combos = list(
      fn = "forecast_new_combos",
      `next` = "save_best_agent_run",
      retry_mode = "plain",
      max_retry = if (identical(tolower(parallel_processing), "spark")) 3 else 2,
      args = list(
        agent_info = agent_info,
        new_combos = "{results$initial_checks$new_combos}",
        failed_combos = "{results$check_update_failures}",
        parallel_processing = parallel_processing,
        inner_parallel = inner_parallel,
        num_cores = num_cores,
        seed = seed
      )
    ),
    save_best_agent_run = list(
      fn = "save_best_agent_run",
      `next` = "analyze_results",
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info
      )
    ),
    analyze_results = list(
      fn = "analyze_results",
      `next` = NULL,
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info
      ),
      branch = function(ctx) {
        # extract the results from the current node
        results <- ctx$results
        perc_worse <- ctx$results$analyze_results
        forecast_approach <- ctx$agent_info$forecast_approach

        # check if forecast iteration should be ran again
        if (isTRUE(perc_worse >= 40) && allow_iterate_forecast) {
          cli::cli_alert_info("Poor performance detected: Running iterate_forecast() to improve results.")
          return(list(ctx = ctx, `next` = "iterate_forecast"))
        } else if (forecast_approach != "bottoms_up") {
          return(list(ctx = ctx, `next` = "reconcile_agent_forecast"))
        } else {
          return(list(ctx = ctx, `next` = "save_agent_forecast"))
        }
      }
    ),
    iterate_forecast = list(
      fn = "iterate_forecast",
      `next` = NULL,
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info,
        weighted_mape_goal = weighted_mape_goal,
        max_iter = max_iter,
        parallel_processing = parallel_processing,
        inner_parallel = inner_parallel,
        num_cores = num_cores,
        seed = seed
      ),
      branch = function(ctx) {
        # get forecast approach and determine next step
        forecast_approach <- ctx$agent_info$forecast_approach

        if (forecast_approach == "bottoms_up") {
          return(list(ctx = ctx, `next` = "save_agent_forecast"))
        } else {
          return(list(ctx = ctx, `next` = "reconcile_agent_forecast"))
        }
      }
    ),
    reconcile_agent_forecast = list(
      fn = "reconcile_agent_forecast",
      `next` = "save_hierarchy_summary",
      retry_mode = "plain",
      max_retry = 3,
      args = list(
        agent_info = agent_info,
        project_info = project_info
      )
    ),
    save_hierarchy_summary = list(
      fn = "summarize_hierarchy",
      `next` = "save_agent_forecast",
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info
      )
    ),
    save_agent_forecast = list(
      fn = "save_agent_forecast",
      `next` = "save_model_summaries",
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info
      )
    ),
    save_model_summaries = list(
      fn = "summarize_models",
      `next` = "eda_agent_workflow",
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info,
        parallel_processing = parallel_processing,
        num_cores = num_cores
      )
    ),
    eda_agent_workflow = list(
      fn = "eda_agent_workflow",
      `next` = "stop",
      retry_mode = "plain",
      max_retry = 2,
      args = list(
        agent_info = agent_info,
        parallel_processing = parallel_processing,
        num_cores = num_cores
      )
    ),
    stop = list(fn = NULL)
  )

  init_ctx <- list(
    node = "start",
    iter = 0, # iteration counter
    max_iter = max_iter, # loop limit
    results = list(), # where each tool's output will be stored
    attempts = list(), # retry bookkeeping for execute_node()
    agent_info = agent_info # agent information
  )

  if (!is.null(agent_info$custom_agent_contract)) {
    workflow$start$fn <- "initial_agent_custom_update"
    # Preserve completed replay; submit defaults only for routed recovery.
    workflow$check_update_failures$branch <- function(ctx) {
      pending <- c(ctx$results$initial_checks$new_combos, ctx$results$check_update_failures)
      list(ctx = ctx, `next` = if (length(pending)) "forecast_new_combos" else "save_best_agent_run")
    }
    init_ctx$custom_agent_info <- agent_info
    init_ctx$custom_eda_info <- agent_info[setdiff(names(agent_info), c("custom_agent_contract", "custom_agent_contract_id",
      "custom_agent_update", "custom_agent_update_id"))]
    for (node in names(workflow)) {
      if ("agent_info" %in% names(workflow[[node]]$args)) workflow[[node]]$args$agent_info <- "{ctx$custom_agent_info}"
    }
    workflow$eda_agent_workflow$args$agent_info <- "{ctx$custom_eda_info}"
    workflow$start$branch <- function(ctx) {
      result <- ctx$results$initial_agent_custom_update
      ctx$results$initial_checks <- result
      list(ctx = ctx, `next` = if (identical(result, "no updates required")) "save_best_agent_run" else "update_global_models")
    }
  } else {
    workflow$start$args$hierarchy_combo_variables <- project_info$combo_variables
  }

  # run the graph
  workflow_llm <- new_llm_session(agent_info$llm)
  run_graph(workflow_llm, workflow, init_ctx)
}

# Rebuild predecessor metadata from its saved version row, decoding the logged
# regressor list. Preserve its execution permissions rather than the current
# version's flags; an absent optional hierarchy flag remains NULL until custom
# enrollment supplies its trusted restriction. Malformed enrollment is rejected.
build_previous_agent_info <- function(agent_info, agent_run_tbl) {
  project_info <- agent_info$project_info
  regressors <- agent_run_tbl$external_regressors[1]
  regressors <- if (!length(regressors) || is.na(regressors)) NULL else strsplit(regressors, ", ", fixed = TRUE)[[1]]

  list(
    agent_version = agent_run_tbl$agent_version[1],
    project_info = project_info,
    run_id = agent_run_tbl$run_id[1],
    storage_object = project_info$storage_object,
    path = project_info$path,
    forecast_approach = agent_run_tbl$forecast_approach[1],
    llm = agent_info$llm,
    forecast_horizon = agent_run_tbl$forecast_horizon[1],
    external_regressors = regressors,
    negative_forecast = agent_run_tbl[["negative_forecast"]][1],
    allow_hierarchical_forecast = agent_run_tbl[["allow_hierarchical_forecast"]][1],
    hist_end_date = agent_run_tbl$hist_end_date[1],
    back_test_scenarios = agent_run_tbl$back_test_scenarios[1],
    back_test_spacing = agent_run_tbl$back_test_spacing[1],
    combo_cleanup_date = agent_run_tbl$combo_cleanup_date[1],
    run_global_models = agent_run_tbl$run_global_models[1],
    run_local_models = agent_run_tbl$run_local_models[1],
    overwrite = agent_info$overwrite
  )
}

validate_completed_run_metadata <- function(metadata, run_id) {
  required_columns <- c(
    "combo", "agent_run_id", "best_run_name", "model_type", "weighted_mape"
  )
  if (!all(required_columns %in% names(metadata))) {
    return(FALSE)
  }

  identifier_columns <- c("combo", "agent_run_id", "best_run_name")
  invalid_identifiers <- vapply(
    identifier_columns,
    function(column) {
      values <- as.character(metadata[[column]])
      any(is.na(values) | !nzchar(trimws(values)))
    },
    logical(1)
  )
  if (any(invalid_identifiers)) {
    return(FALSE)
  }

  if (any(as.character(metadata$agent_run_id) != run_id)) {
    return(FALSE)
  }

  if (any(!as.character(metadata$model_type) %in% c("local", "global"))) {
    return(FALSE)
  }

  if (!is.numeric(metadata$weighted_mape) ||
    any(!is.finite(metadata$weighted_mape) | metadata$weighted_mape < 0)) {
    return(FALSE)
  }

  if (anyDuplicated(as.character(metadata$combo)) > 0) {
    return(FALSE)
  }

  TRUE
}

# Load a saved version's required final outputs when it finished. A version
# without a recorded forecast approach cannot prove which outputs it needed and
# counts as incomplete. Returns the named outputs, or NULL when any is missing,
# empty or has invalid run metadata. Storage and read failures propagate.
load_completed_agent_run_outputs <- function(agent_info) {
  status <- agent_predecessor_status(agent_info, include_outputs = TRUE)
  if (status$complete) status$outputs else NULL
}

# Search saved version rows for completed predecessors, newest first (see
# agent_run_search_order()), so legacy run logs sharing a version number are
# all considered. Returns up to max_runs lists holding predecessor info, run
# metadata and hierarchy summary. Incomplete rows are skipped; storage and
# read failures propagate. No artifacts are written.
find_completed_previous_agent_runs <- function(agent_info,
                                               previous_agent_runs,
                                               max_runs = 1L) {
  completed_runs <- list()

  for (index in agent_run_search_order(previous_agent_runs)) {
    previous_agent_info <- build_previous_agent_info(
      agent_info = agent_info,
      agent_run_tbl = previous_agent_runs[index, , drop = FALSE]
    )
    final_outputs <- load_completed_agent_run_outputs(
      agent_info = previous_agent_info
    )

    if (is.null(final_outputs)) {
      next
    }

    completed_runs[[length(completed_runs) + 1L]] <- list(
      agent_info = previous_agent_info,
      best_runs_tbl = final_outputs$run_metadata,
      hierarchy_summary_tbl = final_outputs$hierarchy_summary
    )

    if (length(completed_runs) >= max_runs) {
      break
    }
  }

  return(completed_runs)
}

# Final outputs that prove an Agent version finished. Hierarchical versions
# also need their hierarchy summary. Returns suffixes in reporting order.
agent_run_required_suffixes <- function(forecast_approach) {
  required <- c("run_metadata", "forecast", "model_summary", "eda")
  if (!identical(as.character(forecast_approach), "bottoms_up")) {
    required <- c(required, "hierarchy_summary")
  }
  required
}

# TRUE when a saved forecast approach is a single nonblank value. NULL (absent
# column), NA and blank values mean the version's required outputs are unknown.
agent_forecast_approach_recorded <- function(forecast_approach) {
  length(forecast_approach) == 1L && !is.na(forecast_approach) &&
    nzchar(as.character(forecast_approach))
}

# Row order for predecessor searches: highest agent_version first, then latest
# created time (when logged), each run ID once. Ties without created times keep
# input order. Older parquet projects may hold several run logs that all say
# version 1. Returns row indices of the given run-log table.
agent_run_search_order <- function(agent_runs_tbl) {
  if (!NROW(agent_runs_tbl)) {
    return(integer())
  }
  versions <- as.numeric(agent_runs_tbl$agent_version)
  index <- if ("created" %in% names(agent_runs_tbl)) {
    order(versions, agent_runs_tbl$created, decreasing = TRUE)
  } else {
    order(versions, decreasing = TRUE)
  }
  index[!duplicated(as.character(agent_runs_tbl$run_id[index]))]
}

# Shared completion check for setup, predecessor selection and diagnostics.
# Reads each required output once by exact path, never listing its folder;
# missing or zero-row outputs count as lacking, and run metadata must be
# reusable, with its identifiers kept as text. Returns complete and problem
# phrases. include_outputs retains the already-read tables for the update
# consumer only. Provider/read failures propagate. Nothing is written.
agent_predecessor_status <- function(previous_agent_info, include_outputs = FALSE) {
  approach <- previous_agent_info$forecast_approach
  if (!agent_forecast_approach_recorded(approach)) {
    return(list(complete = FALSE, problems = "has no recorded forecast approach"))
  }

  required <- agent_run_required_suffixes(approach)
  info <- previous_agent_info$project_info
  info$run_name <- previous_agent_info$run_id
  outputs <- stats::setNames(lapply(required, function(suffix) {
    read_exact_artifact(info, local_artifact_path(info, "final_output", paste0("-", suffix)),
      allow_missing = TRUE, missing_value = tibble::tibble(),
      character_columns = if (identical(suffix, "run_metadata")) {
        c("combo", "agent_run_id", "best_run_name")
      }
    )
  }), required)
  present <- vapply(outputs, nrow, integer(1)) > 0L
  if (!all(present)) {
    return(list(complete = FALSE,
      problems = paste("lacks", paste(required[!present], collapse = ", "))))
  }

  if (!validate_completed_run_metadata(outputs$run_metadata, previous_agent_info$run_id)) {
    return(list(complete = FALSE, problems = "has invalid run_metadata"))
  }
  status <- list(complete = TRUE, problems = character())
  if (include_outputs) status$outputs <- outputs
  status
}

# Classify saved versions newest first. With stop_at_complete, checking ends at
# the first completed version, as the update gate needs. Returns the number of
# distinct run logs, checked statuses (version, complete, problems) and the
# first completed predecessor's info, or NULL. Read-only.
agent_predecessor_history <- function(agent_info, agent_runs_tbl,
                                      stop_at_complete = FALSE) {
  rows <- agent_run_search_order(agent_runs_tbl)
  statuses <- list()
  completed <- NULL
  for (index in rows) {
    previous_agent_info <- build_previous_agent_info(
      agent_info = agent_info,
      agent_run_tbl = agent_runs_tbl[index, , drop = FALSE]
    )
    status <- agent_predecessor_status(previous_agent_info)
    statuses[[length(statuses) + 1L]] <- c(
      list(version = previous_agent_info$agent_version), status
    )
    if (status$complete && is.null(completed)) {
      completed <- previous_agent_info
      if (stop_at_complete) break
    }
  }
  list(versions = length(rows), statuses = statuses, completed = completed)
}

# Build an actionable error for a missing or incomplete Agent history: the
# caller's headline, project and run-log search, version counts, up to five
# incomplete versions with their problems, and the next step. A NULL history
# means no previous run logs were read. Returns one message string.
format_agent_history_error <- function(headline, project_info, history = NULL) {
  statuses <- if (is.null(history)) list() else history$statuses
  versions <- if (is.null(history)) 0L else history$versions
  completed <- sum(vapply(statuses, function(status) isTRUE(status$complete), logical(1)))
  incomplete <- Filter(function(status) !isTRUE(status$complete), statuses)
  details <- vapply(utils::head(incomplete, 5L), function(status) {
    paste0("v", status$version, " ", paste(status$problems, collapse = ", "))
  }, character(1))
  if (length(incomplete) > 5L) {
    details <- c(details, paste("and", length(incomplete) - 5L, "more"))
  }
  project_path <- project_info$path %||% tempdir()

  paste0(
    headline, "\n",
    "Project '", project_info$project_name, "': searched '", project_path,
    "/logs' for run logs matching '", fs::path_file(agent_run_ledger_glob(project_info)), "'.\n",
    "Found ", versions, " previous Agent version", if (versions == 1L) "" else "s",
    "; ", completed, " completed.",
    if (length(details)) paste0("\nIncomplete versions: ", paste(details, collapse = "; "), ".") else "",
    "\nNext step: restore the Agent history under '", project_path,
    "' or start a new history with iterate_forecast()."
  )
}

# Gate a new update version on a completed predecessor before setup writes
# anything. Every saved version is a candidate; checking stops at the newest
# completed one with nonempty required outputs. Errors with diagnostics when
# none is complete; otherwise reports the selected version. Returns the
# predecessor info invisibly; nothing is written.
require_completed_agent_predecessor <- function(project_info, llm, agent_runs_tbl) {
  agent_info <- list(project_info = project_info, llm = llm, overwrite = TRUE)
  history <- agent_predecessor_history(agent_info, agent_runs_tbl, stop_at_complete = TRUE)

  if (is.null(history$completed)) {
    headline <- if (history$versions == 0L) {
      "Error in update_forecast(). No previous agent runs found."
    } else {
      "Error in update_forecast(). No completed previous agent run found."
    }
    stop(format_agent_history_error(headline, project_info, history), call. = FALSE)
  }

  versions <- history$versions
  latest <- history$completed$agent_version
  cli::cli_alert_info("Found {versions} Agent version{?s}; latest completed: v{latest}")
  invisible(history$completed)
}

#' Parse one local update CSV through a single connection
#'
#' @param path Exact local CSV path, including supported mounted paths.
#' @param character_columns Optional identifier column names to retain as text
#'   before base CSV type inference; other columns keep their inferred types.
#'   Absent schema columns are ignored, leaving required-field checks to callers.
#' @return A data frame parsed without altering its columns. The gzip-capable
#'   connection also accepts ordinary CSV and is closed on success or failure.
#' @noRd
read_update_csv <- function(path, character_columns = NULL) {
  connection <- gzfile(path, open = "rt", encoding = "UTF-8")
  on.exit(close(connection), add = TRUE)
  col_classes <- if (length(character_columns) > 0L) {
    stats::setNames(rep("character", length(character_columns)), character_columns)
  } else {
    NA
  }
  withCallingHandlers(
    utils::read.csv(connection, stringsAsFactors = FALSE, check.names = FALSE,
      colClasses = col_classes),
    warning = function(condition) {
      if (length(character_columns) > 0L && identical(conditionMessage(condition),
        gettext("not all columns named in 'colClasses' exist", domain = "R-utils"))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' Read an update artifact without mistaking storage failures for damage
#'
#' @param run_info Current or predecessor result storage and format information.
#' @param path One exact artifact path.
#' @param missing_value Value returned only for confirmed absence. Optional
#'   readers can distinguish this from recognized corruption, which stays NULL.
#'   Accessible local parent directories permit an exact absence check without
#'   opening a missing file; inaccessible paths retain the error-handling path.
#' @return The deserialized artifact, missing_value for an absent file, or NULL
#'   for recognized truncated/invalid serialization. Other errors retain their original cause.
#'   CSV series and model identities are parsed as text before type inference.
#' @noRd
read_update_artifact <- function(run_info, path, missing_value = NULL) {
  if (!is.null(missing_value) && is.null(run_info$storage_object) &&
      !file.exists(path) && dir.exists(dirname(path)) && file.access(dirname(path), mode = 5) == 0L) {
    return(missing_value)
  }
  tryCatch(
    suppressWarnings({
      if (!is.null(run_info$storage_object)) {
        directory <- tempfile("finnts-update-")
        fs::dir_create(directory)
        destination <- fs::path(directory, fs::path_file(path))
        if (!download_exact_artifact(run_info$storage_object, path, destination, TRUE)) return(missing_value)
        local_info <- run_info
        local_info$storage_object <- NULL
        return(read_update_artifact(local_info, destination, missing_value))
      }
      if (is.null(run_info$storage_object)) {
        extension <- fs::path_ext(path)
        if (extension == "rds") return(readRDS(path))
        if (extension == "qs2") return(qs2::qs_read(path))
        if (extension == "csv") {
          rows <- read_update_csv(path, character_columns = c("Combo", "Combo_ID", "Model_ID"))
          for (column in intersect(c("Date", "Date_Day"), names(rows))) {
            rows[[column]] <- as.Date(rows[[column]], format = "%Y-%m-%d")
          }
          return(rows)
        }
      }
      result <- read_exact_artifact(run_info, path, allow_missing = TRUE)
      if (is.null(result)) missing_value else result
    }),
    error = function(error) {
      if (is.null(run_info$storage_object) && !file.exists(path)) {
        directory <- dirname(path)
        while (!dir.exists(directory) && dirname(directory) != directory) directory <- dirname(directory)
        if (file.access(directory, mode = 5) == 0L) return(missing_value)
      }
      if (inherits(error, "simpleError") && is.null(run_info$storage_object) &&
          grepl("unknown input format|error reading from connection|invalid or incomplete compressed data|no lines available in input",
            conditionMessage(error), ignore.case = TRUE)) return(NULL)
      rlang::abort(paste0("Cannot read current update artifact '", path, "': ", conditionMessage(error)),
        class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
    }
  )
}

#' Read current update completion metadata with one discovery pass
#'
#' @param agent_info Current run identity and storage settings.
#' @return Current best-run records, or an empty table. Local one-row CSV files
#'   use the base parser to avoid per-file compression probes; malformed metadata
#'   and provider errors propagate. No model or forecast files are read here.
#'   Run, combo, and best-run identifiers remain text without adding payload reads.
#' @noRd
load_update_runs <- function(agent_info) {
  info <- agent_info$project_info
  if (!is.null(info$storage_object)) return(load_best_agent_run(agent_info))
  paths <- list_files(NULL, paste0(info$path, "/logs/*", hash_data(info$project_name),
    "-", hash_data(agent_info$run_id), "*-agent_best_run.csv"), fail_on_error = TRUE)
  if (!length(paths)) return(tibble::tibble())
  rows <- lapply(paths, function(path) {
    record <- read_update_csv(path,
      character_columns = c("combo", "agent_run_id", "best_run_name"))
    if (!nrow(record)) stop("Empty current best-run metadata: ", path, call. = FALSE)
    record
  })
  metadata <- bind_rows_fill(rows)
  validate_global_iteration(metadata)
  metadata
}

#' Check saved selected predictions against fitted components
#'
#' @param rows One series' finalized individual and optional average predictions.
#' @param models Readable fitted-model table, or NULL for reconciled rows whose
#'   source components have already been validated.
#' @param horizon Expected native forecast length.
#' @param expected Expected native scenario/date keys from saved preparation.
#' @param non_delivery_ids IDs explicitly declared Validation or Ensemble in
#'   the saved splits. These rows are excluded from winner/component checks;
#'   other IDs must occur in expected when authoritative keys are supplied.
#' @return TRUE for a complete selected result, otherwise FALSE. This only
#'   validates recorded output, never reselects models or evaluates quality.
#'   Every winning-model row must be selected; average components may remain No.
#' @noRd
valid_update_forecasts <- function(rows, models, horizon, expected = NULL,
                                    non_delivery_ids = numeric()) {
  required <- c("Combo", "Model_ID", "Train_Test_ID", "Date", "Forecast", "Best_Model")
  if (!is.data.frame(rows) || !nrow(rows) || !all(required %in% names(rows))) return(FALSE)
  if (!is.numeric(rows$Forecast) || !is.numeric(rows$Train_Test_ID) ||
      any(!is.finite(rows$Train_Test_ID)) || any(rows$Train_Test_ID < 1) ||
      any(rows$Train_Test_ID != trunc(rows$Train_Test_ID))) return(FALSE)
  if (!is.null(expected) && any(!rows$Train_Test_ID %in%
    c(expected$Train_Test_ID, non_delivery_ids))) return(FALSE)
  rows <- rows[!rows$Train_Test_ID %in% non_delivery_ids, , drop = FALSE]
  selected <- unique(as.character(rows$Model_ID[!is.na(rows$Best_Model) & rows$Best_Model == "Yes"]))
  if (length(selected) != 1L || is.na(selected) || !nzchar(selected)) return(FALSE)
  components <- if (is.null(models)) selected else strsplit(selected, "_", fixed = TRUE)[[1]]
  if (!is.null(models)) {
    fitted <- match(components, models$Model_ID)
    if (anyNA(fitted) || any(vapply(models$Model_Fit[fitted], is.null, logical(1)))) return(FALSE)
  }
  needed <- unique(c(components, selected))
  rows <- rows[rows$Model_ID %in% needed, , drop = FALSE]
  if (!setequal(unique(rows$Model_ID), needed) || any(!is.finite(rows$Forecast))) return(FALSE)
  date_column <- if ("Date_Day" %in% names(rows)) "Date_Day" else "Date"
  keys <- c("Train_Test_ID", date_column)
  if (anyNA(rows[, c("Model_ID", keys)]) || anyDuplicated(rows[, c("Model_ID", keys)])) return(FALSE)
    if (anyNA(as.Date(rows[[date_column]], format = "%Y-%m-%d")) ||
      anyNA(as.Date(rows$Date, format = "%Y-%m-%d"))) return(FALSE)
  winner <- rows[rows$Model_ID == selected, , drop = FALSE]
  if (anyNA(winner$Best_Model) || any(winner$Best_Model != "Yes")) return(FALSE)
  future <- winner[winner$Train_Test_ID == 1, , drop = FALSE]
    if (nrow(future) != horizon * (if (date_column == "Date_Day") 7L else 1L) ||
      !any(winner$Train_Test_ID == 2)) return(FALSE)
  if (date_column == "Date_Day") {
    weeks <- split(seq_len(nrow(winner)), paste(winner$Train_Test_ID, winner$Date))
    if (!all(vapply(weeks, function(indices) {
      dates <- sort(as.Date(winner$Date_Day[indices]))
      identical(as.numeric(dates), as.numeric(as.Date(winner$Date[indices[1]])) + 0:6)
    }, logical(1)))) return(FALSE)
  }
  native_keys <- unique(winner[, c("Train_Test_ID", "Date"), drop = FALSE])
  if (!is.null(expected) && !forecast_keys_complete(native_keys, expected)) return(FALSE)
  expected <- paste(winner$Train_Test_ID, winner[[date_column]])
  predictions <- lapply(components, function(component) {
    values <- rows[rows$Model_ID == component, , drop = FALSE]
    positions <- match(expected, paste(values$Train_Test_ID, values[[date_column]]))
    if (nrow(values) != length(expected) || anyNA(positions)) return(NULL)
    values$Forecast[positions]
  })
  if (any(vapply(predictions, is.null, logical(1)))) return(FALSE)
  if (length(components) > 1L && !isTRUE(all.equal(
    Reduce(`+`, predictions) / length(components), winner$Forecast,
    tolerance = 1e-6, check.attributes = FALSE))) return(FALSE)
  TRUE
}

# Read the authoritative native keys for one prepared run using exact paths.
# Shared global preparation has a common padded calendar; use one source series
# and reuse already loaded splits and recipe settings when supplied. Only dates
# are needed, so R2 contributes Horizon 1 without target or quality evaluation.
# Returns required future/backtest keys and declared non-delivery IDs separately.
# Scenario IDs must be unique positive integers with recognized split types.
# Missing or malformed required preparation remains a hard artifact error.
read_update_keys <- function(info, combo, splits = NULL, recipes = NULL) {
  if (is.null(splits)) {
    splits <- read_update_artifact(info, local_artifact_path(info, "prep_models", "-train_test_split"))
  }
  if (is.null(recipes)) {
    log <- read_update_artifact(info, local_artifact_path(info, "logs", extension = "csv"))
    if (!is.data.frame(log) || nrow(log) != 1L) {
      rlang::abort("Update completion requires the saved run log.", class = "finnts_update_artifact_error")
    }
    recipes <- log[["recipes_to_run"]]
  }
  if (!is.data.frame(splits) ||
      !all(c("Train_Test_ID", "Run_Type", "Train_End", "Test_End") %in% names(splits)) ||
      !is.numeric(splits$Train_Test_ID) || any(!is.finite(splits$Train_Test_ID)) ||
      any(splits$Train_Test_ID < 1 | splits$Train_Test_ID != trunc(splits$Train_Test_ID)) ||
      anyDuplicated(splits$Train_Test_ID) ||
      any(!splits$Run_Type %in% c("Future_Forecast", "Back_Test", "Validation", "Ensemble"))) {
    rlang::abort("Update completion requires the saved run log and train/test splits.",
      class = "finnts_update_artifact_error")
  }
  # Calendar comes from the first prepared recipe; R1 and C1 hold one row per date.
  saved_recipes <- if (is.null(recipes) || is.na(recipes)) character() else strsplit(recipes, "---", fixed = TRUE)[[1]]
  recipe <- if (!length(saved_recipes) || "all" %in% saved_recipes || "R1" %in% saved_recipes) "R1" else
    if ("C1" %in% saved_recipes && !"R2" %in% saved_recipes) "C1" else "R2"
  prepared <- read_update_artifact(info, local_artifact_path(info, "prep_data", paste0("-", recipe), hash_data(combo)))
  if (is.data.frame(prepared) && recipe == "R2" && "Horizon" %in% names(prepared)) {
    prepared <- prepared[!is.na(prepared$Horizon) & prepared$Horizon == 1, , drop = FALSE]
  }
  if (!is.data.frame(prepared) || !nrow(prepared) || !"Date" %in% names(prepared) ||
      anyNA(prepared$Date) || anyDuplicated(prepared$Date) ||
      !all(c("Future_Forecast", "Back_Test") %in% splits$Run_Type) ||
      anyNA(splits[, c("Train_Test_ID", "Run_Type", "Train_End", "Test_End")])) {
    rlang::abort("Update completion requires the saved preparation calendar and complete split boundaries.",
      class = "finnts_update_artifact_error")
  }
  context <- list(calendar = sort(as.Date(prepared$Date)), train_test_split = splits)
  list(required = dplyr::bind_rows(forecast_selection_keys(context, "Future_Forecast"),
    forecast_selection_keys(context, "Back_Test")),
    non_delivery_ids = splits$Train_Test_ID[splits$Run_Type %in% c("Validation", "Ensemble")])
}

# Require the completion logger's verified series set to match the requested
# hierarchical global group (or its missing-record resume subset). A normal
# logger return without those records is a hard publication error, not success.
# This check performs no reads or writes; the logger verifies each written file.
validate_global_update_publication <- function(result, combos) {
  if (!is.list(result) || !setequal(result$selected_combos, combos)) {
    rlang::abort("The update did not publish every requested global series. Restore complete forecast accuracy and completion records before continuing.",
      class = "finnts_update_artifact_error")
  }
  invisible(NULL)
}

#' Read a reusable current fitted result from exact paths
#'
#' @param info Result project/run/storage identity.
#' @param combos Expected series names belonging to this result.
#' @param global Whether fits are shared under All-Data.
#' @param horizon Native future length for each series.
#' @param approach Saved forecast approach; hierarchy identity is read only to
#'   locate its required source predictions, not to audit or repair preparation.
#' @param splits Optional already loaded prepared train/test splits.
#' @param recipes Optional recipe setting already loaded for this result.
#' @param selected_ids Optional named expected selection for each source node,
#'   including inherited uniform choices for newly added hierarchy sources.
#'   When supplied, matching the fitted model pool alone is insufficient: each
#'   current node must retain its choice unless source-artifact recovery is enabled.
#' @param previous_hierarchy Optional predecessor hierarchy for validating source
#'   identities when generated labels can be reused after membership changes.
#' @param allow_selection_recovery Whether a hierarchical update may reuse a
#'   changed choice recorded in its existing source forecast artifacts. These
#'   choices must match recovery from the saved predictions and prepared history
#'   using the predecessor's selections. Validation is in memory, without fitting,
#'   reconciliation, or additional run-log tracking.
#'   Missing, ambiguous, incomplete or invalid selected artifacts request refitting.
#' @param comparison_ids Optional always-run custom model IDs published beside
#'   the winners. Each one saved for a series, other than that series' winner
#'   components, must pass the same fit, key, uniqueness and finite-value checks
#'   as a winner, without taking part in winner selection. Absent comparisons
#'   are left to the caller's identity audit.
#' @return Loaded models and forecasts if complete, otherwise NULL. Shared fits
#'   are read once. Provider/access errors propagate; recognized damage does not.
#'   Declared validation/ensemble rows do not determine the selected artifact
#'   and are excluded from completion checks;
#'   optional averages are also inspected for stale selected flags. Missing
#'   unselected averages are allowed; recognized corrupt averages require refit.
#'   Returned predictions retain all saved rows without writes or conversion.
#'   Hierarchical results also return their already-read run log for resume.
#' @noRd
read_update_result <- function(info, combos, global, horizon, approach = "bottoms_up",
                               splits = NULL, recipes = NULL, selected_ids = NULL,
                               previous_hierarchy = NULL, allow_selection_recovery = FALSE,
                               comparison_ids = character()) {
  models <- read_update_artifact(info, local_artifact_path(info, "models", "-single_models",
    hash_data(if (global) "All-Data" else combos[[1]]), info$object_output))
  if (!is.data.frame(models) || !nrow(models) ||
      !all(c("Model_ID", "Model_Fit") %in% names(models)) ||
      anyNA(models$Model_ID) || anyDuplicated(models$Model_ID)) return(NULL)
  hierarchical <- global && !identical(approach, "bottoms_up")
  hierarchy <- if (hierarchical) read_selection_hierarchy(info) else NULL
  if (hierarchical && !is.null(previous_hierarchy) &&
      length(changed_update_hierarchy_sources(previous_hierarchy, hierarchy))) return(NULL)
  sources <- if (hierarchical) hierarchy$hts_combos else combos
  coverage <- NULL
  absent <- new.env(parent = emptyenv())
  forecasts <- vector("list", length(sources))
  source_selected <- stats::setNames(rep(NA_character_, length(sources)), sources)
  for (index in seq_along(sources)) {
    combo <- sources[[index]]
    combo_hash <- hash_data(combo)
    single <- read_update_artifact(info, local_artifact_path(info, "forecasts",
      if (global) "-global_models" else "-single_models", combo_hash))
    if (!is.data.frame(single) || !nrow(single) || !"Best_Model" %in% names(single)) return(NULL)
    if (is.null(coverage)) {
      coverage <- read_update_keys(info, sources[[1]], splits, recipes)
    }
    average <- read_update_artifact(info,
      local_artifact_path(info, "forecasts", "-average_models", combo_hash), missing_value = absent)
    if (identical(average, absent)) {
      rows <- single
    } else {
      if (!is.data.frame(average)) return(NULL)
      if (!nrow(average) && !all(c("Combo", "Model_ID", "Model_Name", "Model_Type",
        "Recipe_ID", "Train_Test_ID", "Date", "Forecast", "Target") %in% names(average))) return(NULL)
      rows <- if (nrow(average)) dplyr::bind_rows(single, average) else single
    }
    if (!all(rows$Combo == combo)) return(NULL)
    if (!valid_update_forecasts(rows, models, horizon, coverage$required,
      coverage$non_delivery_ids)) return(NULL)
    source_selected[[combo]] <- unique(as.character(rows$Model_ID[rows$Best_Model == "Yes" &
      !rows$Train_Test_ID %in% coverage$non_delivery_ids]))
    # Validate each saved comparison as if it were the only selected model.
    winner_components <- strsplit(source_selected[[combo]], "_", fixed = TRUE)[[1]]
    for (comparison in setdiff(intersect(comparison_ids, rows$Model_ID), winner_components)) {
      comparison_rows <- rows[rows$Model_ID == comparison, , drop = FALSE]
      comparison_rows$Best_Model <- "Yes"
      if (!valid_update_forecasts(comparison_rows, models, horizon, coverage$required,
        coverage$non_delivery_ids)) return(NULL)
    }
    forecasts[[index]] <- rows
  }
  log <- if (hierarchical) read_update_artifact(info, local_artifact_path(info, "logs", extension = "csv")) else NULL
  if (!is.null(selected_ids) && !identical(unname(source_selected), unname(selected_ids[sources]))) {
    if (!hierarchical || !allow_selection_recovery) return(NULL)
    if (!is.data.frame(log) || nrow(log) != 1L ||
        !all(c("date_type", "hist_end_date") %in% names(log))) return(NULL)
    maximum <- if (isTRUE(log$average_models)) log$max_model_average else 1L
    if (!is.numeric(maximum) || length(maximum) != 1L || !is.finite(maximum) || maximum < 1) return(NULL)
    if (is.null(splits)) splits <- read_selection_file(info, "prep_models", "-train_test_split")
    cache <- new.env(parent = emptyenv())
    expected <- selected_ids[sources]
    changed <- is.na(expected) | unname(source_selected) != unname(expected)
    for (index in which(changed)) {
      combo <- sources[[index]]
      components <- if (is.na(expected[[index]])) character() else {
        strsplit(expected[[index]], "_", fixed = TRUE)[[1]]
      }
      native <- native_forecast_rows(forecasts[[index]], log$date_type)
      native$Run_Type <- splits$Run_Type[match(native$Train_Test_ID, splits$Train_Test_ID)]
      choice <- recover_global_update_source(
        native,
        read_series_history(info, combo, log, cache), splits, components, maximum
      )
      if (!identical(choice$selection$selected_id, source_selected[[combo]])) return(NULL)
    }
  }
  rows <- dplyr::bind_rows(forecasts)
  if (hierarchical) {
    rows <- read_update_artifact(info, local_artifact_path(info, "forecasts", "-reconciled", hash_data("Best-Model")))
    if (!is.data.frame(rows) || !"Combo" %in% names(rows)) return(NULL)
    rows <- rows[rows$Combo %in% combos, , drop = FALSE]
    for (combo in combos) {
      if (!valid_update_forecasts(rows[rows$Combo == combo, , drop = FALSE], NULL,
        horizon, coverage$required, coverage$non_delivery_ids)) return(NULL)
    }
  }
  list(models = models, forecasts = rows, run_log = log)
}

#' Resume the logging tail of an already fitted current update
#'
#' @param agent_info Parent current-run identity and storage metadata.
#' @param info Current result identity; never a predecessor result.
#' @param combos Expected series for this local or shared global update.
#' @param global Whether the current update uses shared fits.
#' @param splits Existing prepared train/test splits.
#' @param components Model IDs selected for this update from its predecessor.
#' @param recipes Optional recipe setting used for the current preparation.
#' @param selected_ids Optional named source selections expected from the
#'   predecessor; a changed choice requires refitting unless recovery is
#'   explicitly enabled and reproducible from the saved source artifacts.
#' @param previous_hierarchy Optional predecessor topology; generated labels
#'   cannot certify reuse when their surviving bottom membership changed.
#' @param allow_selection_recovery Whether to accept valid saved global source
#'   recovery decisions rather than requiring the unchanged predecessor choices.
#' @param approach Saved forecast approach used to locate source and reconciled
#'   predictions. Saved preparation supplies coverage keys, without being changed.
#' @param comparison_ids Optional always-run custom model IDs saved beside the
#'   winners; they are validated like winners on read and excluded from the
#'   rebuilt model-pool metrics so restarts log the same winner-only statistics
#'   as a fresh update.
#' @return TRUE when complete outputs were reused, otherwise FALSE to refit.
#'   Missing completion records are rebuilt using existing settings and native
#'   aggregate accuracy. No predictions, fits or matching best records are written.
#'   Missing or recognized damaged run logs request refitting. Completion-record
#'   read errors and conflicting identities retain the hard artifact-error class;
#'   the read-error handler preserves the provider's original class and cause.
#' @noRd
resume_update_result <- function(agent_info, info, combos, global, splits, components,
                                 approach = "bottoms_up", recipes = NULL, selected_ids = NULL,
                                 previous_hierarchy = NULL, allow_selection_recovery = FALSE,
                                 comparison_ids = character()) {
  saved <- read_update_result(info, combos, global, agent_info$forecast_horizon,
    approach, splits, recipes, selected_ids, previous_hierarchy, allow_selection_recovery,
    comparison_ids = comparison_ids)
  if (is.null(saved) || !all(components %in% saved$models$Model_ID)) return(FALSE)
  log <- saved$run_log %||% read_update_artifact(info, local_artifact_path(info, "logs", extension = "csv"))
  if (!is.data.frame(log) || !nrow(log)) return(FALSE)
  if (!is.numeric(log$weighted_mape) || length(log$weighted_mape) != 1L ||
      !is.finite(log$weighted_mape) || log$weighted_mape < 0) return(FALSE)
  parent <- agent_info$project_info
  parent$run_name <- agent_info$run_id
  missing <- character()
  for (combo in combos) {
    record <- tryCatch(
      read_selection_file(parent, "logs", "-agent_best_run", combo, optional = TRUE),
      error = function(error) {
        rlang::abort(paste0("Cannot read current completion metadata for series '", combo,
          "': ", conditionMessage(error)),
          class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
      }
    )
    if (!nrow(record)) {
      missing <- c(missing, combo)
    } else if (!validate_completed_run_metadata(record, agent_info$run_id) ||
        !identical(as.character(record$best_run_name), as.character(info$run_name))) {
      rlang::abort(paste0("Current completion metadata conflicts with the saved update for series: ", combo),
        class = "finnts_update_artifact_error")
    }
  }
  if (!length(missing)) return(TRUE)
  rows <- saved$forecasts[!update_comparison_rows(saved$forecasts, comparison_ids), , drop = FALSE]
  rows$Run_Type <- splits$Run_Type[match(rows$Train_Test_ID, splits$Train_Test_ID)]
  native <- native_forecast_rows(rows, log$date_type)
  selections <- if (global && !identical(approach, "bottoms_up")) {
    hierarchical_selection_result(info, log, NULL, rows, splits, combos)$selections
  } else stats::setNames(lapply(combos, function(combo) {
    selected_forecast_accuracy(native[native$Combo == combo, , drop = FALSE],
      read_series_history(info, combo, log), splits)
  }), combos)
  info$forecast_selection <- list(selections = selections, source_selections = NULL,
    rejected_combos = character())
  info$selection_combos <- combos
  if (!isTRUE(agent_selection_summary(info$forecast_selection)$acceptable)) return(FALSE)
  metrics <- calculate_fcst_metrics(info, rows, aggregate_wmape = log$weighted_mape)
  info$forecast_selection$selections <- selections[missing]
  info$selection_combos <- missing
  logged <- log_best_run(agent_info = agent_info, run_info = info, weighted_mape = metrics,
    combo = if (global) NULL else hash_data(combos[[1]]), check_best_run = FALSE)
  if (global && !identical(approach, "bottoms_up")) {
    validate_global_update_publication(logged, missing)
  }
  TRUE
}

#' Keep current best-run records whose fitted artifacts can be reused
#'
#' @param agent_info Current agent identity and storage settings.
#' @param metadata Current per-series best-run records, not predecessor records.
#' @return Valid records only. Shared global fits are read once per run; missing
#'   or damaged models/forecasts leave the group eligible for refitting. No artifacts are
#'   written and no fitted objects are retained in the returned work metadata.
#' @noRd
completed_update_runs <- function(agent_info, metadata) {
  if (!nrow(metadata)) return(metadata)
  if (!validate_completed_run_metadata(metadata, agent_info$run_id)) {
    stop("Invalid current best-run metadata; restore its series and run identity before updating.",
      call. = FALSE)
  }
  validate_global_iteration(metadata)
  groups <- split(seq_len(nrow(metadata)), paste(metadata$model_type, metadata$best_run_name,
    ifelse(metadata$model_type == "global", "all", metadata$combo), sep = "\r"))
  valid <- rep(FALSE, nrow(metadata))
  for (indices in groups) {
    record <- metadata[indices[1], , drop = FALSE]
    global <- identical(as.character(record$model_type), "global")
    info <- agent_info$project_info
    info$project_name <- paste0(info$project_name, "_", hash_data(if (global) "all" else record$combo))
    info$run_name <- record$best_run_name
    valid[indices] <- !is.null(read_update_result(info, as.character(metadata$combo[indices]),
      global, agent_info$forecast_horizon, record$forecast_approach %||% "bottoms_up",
      recipes = record[["recipes_to_run"]]))
  }
  metadata[valid, , drop = FALSE]
}

#' Initial Checks for Update Forecast
#'
#' Checks current recorded outputs before skipping completed series, then loads
#' the predecessor for unfinished series. Missing current metadata does not
#' trigger artifact reads. Invalid metadata or storage access remains an error.
#' Agent-log run IDs are parsed as text so numeric-looking hashes retain their
#' exact artifact identity; numeric versions still determine predecessor order.
#'
#' @param agent_info A list containing the agent information.
#'
#' @return A list with `prev_best_runs_tbl` (data frame of previous best runs),
#'   `current_run_combos` (character vector of current combo hashes), and
#'   `new_combos` (character vector of new combo hashes), or "no updates required".
#'   For pre-expanded grouped-hierarchy ID input, generated labels with reassigned
#'   surviving bottom members count as new nodes and use default-local routing.
#'   This reads each parent hierarchy once by exact path; invalid metadata or
#'   access failures remain errors. Standard-hierarchy updates stop when a
#'   parent letter now names a different group (see
#'   check_standard_hierarchy_parents()). Missing or incomplete Agent history errors
#'   name the searched run logs, version counts, missing outputs per version and
#'   the next step (restore history or start a new one with iterate_forecast()).
#' @noRd
# hierarchy_combo_variables keeps the original columns before outer ID expansion,
# so a parent with entirely replaced leaves can be checked against saved values.
initial_checks <- function(agent_info, hierarchy_combo_variables = NULL) {
  reject_agent_custom_update(agent_info)
  # get metadata
  project_info <- agent_info$project_info

  # formatting checks
  check_agent_info(agent_info = agent_info)

  if (!agent_info$overwrite) {
    stop("Error in agent_info(). Set overwrite = TRUE to update the agent with latest data and inputs.",
      call. = FALSE
    )
  }

  # check if forecast update already run for current agent version
  current_agent_run_tbl <- load_update_runs(agent_info)

  if (nrow(current_agent_run_tbl) > 0) {
    completed_runs_tbl <- completed_update_runs(agent_info, current_agent_run_tbl)
    finished_combos <- completed_runs_tbl %>%
      dplyr::rowwise() %>%
      dplyr::mutate(combo_hash = hash_data(combo)) %>%
      dplyr::pull(combo_hash) %>%
      unique()

    hash_combo_list <- get_total_combos(agent_info)

    unfinished_combos <- setdiff(hash_combo_list, finished_combos)

    if (length(unfinished_combos) == 0) {
      # stop workflow if no updates required
      return("no updates required")
    }
  } else {
    unfinished_combos <- NULL
  }

  # load all agent runs
  agent_runs_list <- list_files(
    project_info$storage_object,
    agent_run_ledger_glob(agent_info$project_info)
  )

  if (length(agent_runs_list) <= 1) {
    stop(format_agent_history_error(
      "Error in update_forecast(). No previous agent runs found.",
      agent_info$project_info
    ), call. = FALSE)
  }

  # load previous agent run results (excluding current run)
  prev_agent_run_tbl <- read_file(
    run_info = agent_info$project_info,
    file_list = agent_runs_list,
    return_type = "df",
    character_columns = "run_id"
  ) %>%
    dplyr::arrange(dplyr::desc(agent_version)) %>%
    dplyr::filter(agent_version < agent_info$agent_version)

  completed_runs <- find_completed_previous_agent_runs(
    agent_info = agent_info,
    previous_agent_runs = prev_agent_run_tbl,
    max_runs = 1L
  )

  # ensure a completed previous run was found
  if (length(completed_runs) == 0) {
    stop(format_agent_history_error(
      paste0(
        "Error in update_forecast(). No completed previous agent run found. ",
        "Please ensure at least one prior agent version finished successfully ",
        "before calling update_forecast()."
      ),
      agent_info$project_info,
      agent_predecessor_history(agent_info, prev_agent_run_tbl)
    ), call. = FALSE)
  }

  prev_agent_info <- completed_runs[[1]]$agent_info
  reject_agent_custom_update(prev_agent_info)
  prev_best_runs_tbl <- completed_runs[[1]]$best_runs_tbl
  prev_hierarchy_summary_tbl <- completed_runs[[1]]$hierarchy_summary_tbl

  # check if forecast approach has changed
  prev_approach <- unique(prev_agent_info$forecast_approach)
  current_approach <- unique(agent_info$forecast_approach)

  if (length(prev_approach) == 1 && length(current_approach) == 1 &&
    prev_approach != current_approach) {
    stop(
      "Error in update_forecast(). Current forecast approach is '",
      current_approach, "' but the previous agent run used '",
      prev_approach, "'. Please ensure 'allow_hierarchical_forecast' in ",
      "set_agent_info() produces the same forecast approach, or start a ",
      "new agent run with iterate_forecast().",
      call. = FALSE
    )
  }

  # get time series from previous agent run
  prev_run_combos <- get_total_combos(agent_info = prev_agent_info)

  # get number of time series from current agent run
  current_run_combos <- get_total_combos(agent_info = agent_info)

  # check if new time series have been added
  new_combos <- setdiff(current_run_combos, prev_run_combos)
  if (agent_info$forecast_approach != "bottoms_up" &&
      identical(project_info$combo_variables, "ID")) {
    previous_info <- prev_agent_info$project_info
    previous_info$run_name <- prev_agent_info$run_id
    current_info <- project_info
    current_info$run_name <- agent_info$run_id
    previous_hierarchy <- read_selection_hierarchy(previous_info)
    current_hierarchy <- read_selection_hierarchy(current_info)
    check_standard_hierarchy_parents(previous_hierarchy, current_hierarchy,
      prev_agent_info$agent_version, previous_info = previous_info,
      current_info = current_info, combo_variables = hierarchy_combo_variables)
    changed_nodes <- changed_update_hierarchy_sources(previous_hierarchy, current_hierarchy)
    new_combos <- union(new_combos,
      intersect(current_run_combos, vapply(changed_nodes, hash_data, character(1), USE.NAMES = FALSE)))
  }

  if (length(new_combos) > 0) {
    # allow a limited number of new series; cap at max(10, 20% of existing)
    new_combo_limit <- max(10L, ceiling(length(prev_run_combos) * 0.20))

    if (length(new_combos) > new_combo_limit) {
      resolved_names <- resolve_combo_hashes(agent_info, new_combos)
      stop(
        "Error in update_forecast(). ", length(new_combos),
        " new time series detected, which exceeds the limit of ",
        new_combo_limit, " (20% of ", length(prev_run_combos),
        " existing series, floor of 10). New series: ",
        paste(resolved_names, collapse = ", "),
        ". Please use iterate_forecast() instead, or reduce the number of new series.",
        call. = FALSE
      )
    }

    resolved_names <- resolve_combo_hashes(agent_info, new_combos)
    cli::cli_alert_info(
      "New time series detected: {paste(resolved_names, collapse = ', ')}. Creating simple forecasts using default local model inputs."
    )

    # exclude new combos from unfinished_combos so they don't enter update_local_models
    if (!is.null(unfinished_combos)) {
      unfinished_combos <- setdiff(unfinished_combos, new_combos)
    }
  }

  # keep only rows that can be updated from the current input data
  preserve_global_combos <- agent_info$forecast_approach != "bottoms_up"
  hierarchy_aggregate_combos <- character(0)
  hierarchy_columns <- c("Hierarchy_Combo", "Bottom_Combo", "Is_Bottom")
  if (preserve_global_combos &&
    is.data.frame(prev_hierarchy_summary_tbl) &&
    all(hierarchy_columns %in% names(prev_hierarchy_summary_tbl))) {
    is_bottom <- suppressWarnings(
      as.logical(as.character(prev_hierarchy_summary_tbl$Is_Bottom))
    )
    bottom_hashes <- vapply(
      as.character(prev_hierarchy_summary_tbl$Bottom_Combo),
      hash_data,
      character(1),
      USE.NAMES = FALSE
    )
    reusable_aggregate_rows <- !is.na(is_bottom) &
      !is_bottom &
      bottom_hashes %in% current_run_combos
    hierarchy_aggregate_combos <- unique(as.character(
      prev_hierarchy_summary_tbl$Hierarchy_Combo[reusable_aggregate_rows]
    ))
  }

  prev_best_runs_tbl <- prev_best_runs_tbl %>%
    dplyr::rowwise() %>%
    dplyr::mutate(combo_hash = hash_data(combo)) %>%
    dplyr::filter(
      !combo_hash %in% new_combos &
      (combo_hash %in% current_run_combos |
        (preserve_global_combos &
          model_type == "global" &
          combo %in% hierarchy_aggregate_combos))
    ) %>%
    dplyr::select(-combo_hash) %>%
    dplyr::ungroup()

  # filter previous best runs on combos that haven't been updated for this version
  if (!is.null(unfinished_combos)) {
    global_combos <- as.character(prev_best_runs_tbl$combo[prev_best_runs_tbl$model_type == "global"])
    global_hashes <- vapply(global_combos, hash_data, character(1), USE.NAMES = FALSE)
    if (any(global_hashes %in% unfinished_combos)) {
      protected_local <- as.character(completed_runs_tbl$combo[completed_runs_tbl$model_type == "local"])
      protected_hashes <- vapply(protected_local, hash_data, character(1), USE.NAMES = FALSE)
      unfinished_combos <- union(unfinished_combos, setdiff(global_hashes, protected_hashes))
    }
    prev_best_runs_tbl <- prev_best_runs_tbl %>%
      dplyr::rowwise() %>%
      dplyr::mutate(combo_hash = hash_data(combo)) %>%
      dplyr::filter(combo_hash %in% unfinished_combos) %>%
      dplyr::select(-combo_hash) %>%
      dplyr::ungroup()
  }

  if (nrow(prev_best_runs_tbl) == 0 && length(new_combos) == 0) {
    stop("Error in update_forecast(). No best runs found in previous agent run.",
      call. = FALSE
    )
  }

  # check global and local model run settings
  model_type_list <- prev_best_runs_tbl %>%
    dplyr::pull(model_type) %>%
    unique()

  if (nrow(prev_best_runs_tbl) > 0) {
    if ("local" %in% model_type_list & !agent_info$run_local_models) {
      stop("Error in update_forecast(). Previous agent run included local models, but current agent_info has run_local_models = FALSE. Please set run_local_models = TRUE to update local models.",
        call. = FALSE
      )
    }

    if ("global" %in% model_type_list & !agent_info$run_global_models) {
      stop("Error in update_forecast(). Previous agent run included global models, but current agent_info has run_global_models = FALSE. Please set run_global_models = TRUE to update global models.",
        call. = FALSE
      )
    }
  }

  # return unfinished previous best runs and any new combos
  return(list(
    prev_best_runs_tbl = prev_best_runs_tbl,
    current_run_combos = current_run_combos,
    new_combos = new_combos
  ))
}

#' Update Global Models
#'
#' Refits one global run for the requested series, retaining per-series selected
#' components or recovering inner hierarchical source choices from the fitted
#' pool. Fitting failures use the existing local fallback; current-artifact
#' access failures propagate and must not be reinterpreted as model failures.
#' Reassigned standard-hierarchy parent letters, including from Spark's isolated
#' R process, count as failed series; the result's `failure_reason` keeps their
#' explanation for the failure-limit error.
#' Active custom replay restores enrollment and propagates every failure without
#' default fallback; its pinned group retains one global child identity. Dispatch
#' carries only enrollment/replay references and restores both inside the worker.
#'
#' @param agent_info A list containing the agent information.
#' @param previous_best_run_tbl A data frame containing the previous best run information.
#' @param parallel_processing Logical indicating if parallel processing should be used.
#' @param inner_parallel Logical indicating if inner parallel processing should be used.
#' @param num_cores Numeric indicating the number of cores to use for parallel processing.
#' @param seed Numeric seed for reproducibility.
#'
#' @return A list with `status` (character) and `failed_combos` (character vector
#'   of combo hashes that failed during the global model update), plus
#'   `quality_rejected_combos`. A quality rejection is reported as such, never as
#'   a finished global update; publication requires a complete accepted group.
#'   A failed update may add `failure_reason`, the standard parent-change
#'   explanation, or NULL for other failures.
#' @noRd
update_global_models <- function(agent_info,
                                 previous_best_run_tbl,
                                 parallel_processing,
                                 inner_parallel,
                                 num_cores,
                                 seed) {
  agent_info <- load_agent_custom_update_state(agent_info)
  # get metadata
  project_info <- agent_info$project_info

  # check if global models are required to run
  previous_best_run_global_tbl <- previous_best_run_tbl %>%
    dplyr::filter(model_type == "global")

  if (nrow(previous_best_run_global_tbl) == 0) {
    cli::cli_alert_info("No global models to update, skipping...")
    return(list(status = "No global models to update, skipping...", failed_combos = character(0), quality_rejected_combos = character(0)))
  }

  validate_global_iteration(previous_best_run_global_tbl)
  agent_info_lean <- agent_custom_worker_info(agent_info)

  # start forecast update process
  global_error <- tryCatch(
    {
      update_result <- if (identical(parallel_processing, "spark") & identical(inner_parallel, TRUE)) {
        callr::r(
          function(agent_info, previous_best_run_global_tbl, parallel_processing, inner_parallel, num_cores, seed, libs) {
            .libPaths(libs)
            # make sure the child has no leftover backend
            try(doParallel::stopImplicitCluster(), silent = TRUE)
            foreach::registerDoSEQ()

            # ensure namespace is fully initialized
            ns <- loadNamespace("finnts", lib.loc = libs)
            attachNamespace(ns) # similar effect to library()

            # grab function from namespace
            fn <- getFromNamespace("update_forecast_combo", "finnts")

            # call function
            fn(
              agent_info = agent_info,
              prev_best_run_tbl = previous_best_run_global_tbl,
              parallel_processing = parallel_processing,
              num_cores = num_cores,
              inner_parallel = inner_parallel,
              seed = seed
            )
          },
          args = list(agent_info_lean, previous_best_run_global_tbl, parallel_processing, inner_parallel, num_cores, seed, .libPaths()),
          libpath = .libPaths(),
          stdout = "|", stderr = "|", show = TRUE, supervise = TRUE
        )
      } else {
        update_forecast_combo(
          agent_info = agent_info_lean,
          prev_best_run_tbl = previous_best_run_global_tbl,
          parallel_processing = parallel_processing,
          num_cores = num_cores,
          inner_parallel = inner_parallel,
          seed = seed
        )
      }
      update_result
    },
    error = function(e) {
      e
    }
  )

  # clean up any clusters
  try(doParallel::stopImplicitCluster(), silent = TRUE)
  try(foreach::registerDoSEQ(), silent = TRUE)

  if (inherits(global_error, "condition")) {
    artifact_error <- if (inherits(global_error, "finnts_update_artifact_error")) {
      global_error
    } else {
      global_error[["parent"]]
    }
    if (inherits(artifact_error, "finnts_update_artifact_error")) stop(artifact_error)
    # A standard parent change leaves no reusable global choice, so its series
    # count as failed updates: default fallback within the failure limit, and
    # the explanation is kept for the limit error. Spark's isolated R process
    # wraps the original condition as its parent.
    hierarchy_error <- if (inherits(global_error, "finnts_hierarchy_change_error")) {
      global_error
    } else {
      global_error[["parent"]]
    }
    failure_reason <- if (inherits(hierarchy_error, "finnts_hierarchy_change_error")) {
      hierarchy_error$explanation
    } else {
      NULL
    }
    if (!is.null(agent_info$custom_agent_contract) &&
      !inherits(global_error, c("finnts_update_model_error", "finnts_forecast_selection_rejected"))) stop(global_error)
    # extract individual combos that were covered by the global model
    failed_global_combos <- unique(previous_best_run_global_tbl$combo)
    failed_hashes <- vapply(failed_global_combos, hash_data, character(1), USE.NAMES = FALSE)
    failure_message <- failure_reason %||% conditionMessage(global_error)
    cli::cli_alert_warning(
      "Global model update failed ({length(failed_global_combos)} combo{?s} affected). Error: {failure_message}"
    )
    cli::cli_alert_info("Failed combos will be re-forecast using default local model inputs.")
    if (inherits(global_error, "finnts_forecast_selection_rejected")) {
      return(list(status = "Global forecast quality rejected", failed_combos = character(), quality_rejected_combos = failed_hashes))
    }
    return(list(status = "Global model update failed", failed_combos = failed_hashes,
      quality_rejected_combos = character(), failure_reason = failure_reason))
  }

  rejected <- if (is.list(global_error)) global_error$quality_rejected_combos %||% character() else character()
  if (length(rejected)) {
    cli::cli_alert_warning("Global update rejected {length(rejected)} series before forecast publication.")
  }
  return(list(status = if (length(rejected)) "Global forecast quality rejected" else "Finished Global Model Update",
    failed_combos = character(0), quality_rejected_combos = rejected))
}

#' Update Local Models
#'
#' Dispatches the driver's unfinished local combo names with the existing lean
#' agent context from [run_agent_local_updates()]. Each worker checks current
#' outputs before refitting: a series whose own current update run is already
#' recorded with reusable outputs (a Spark recompute or retry) returns before
#' its predecessor is read, and stale completion metadata cannot override the
#' work list. Storage failures propagate,
#' including required predecessor metadata failures with their original cause,
#' while ordinary fitting and quality failures keep their existing fallback.
#' Custom replay validates enrollment before reference-only dispatch, restores
#' enrollment and replay inside each worker, and propagates worker conditions.
#' No untrained custom objects, fitted objects, forecasts or Chat are dispatched.
#'
#' @param agent_info A list containing the agent information.
#' @param previous_best_run_tbl A data frame containing the previous best run information.
#' @param parallel_processing Logical indicating if parallel processing should be used.
#' @param inner_parallel Logical indicating if inner parallel processing should be used.
#' @param num_cores Numeric indicating the number of cores to use for parallel processing.
#' @param seed Numeric seed for reproducibility.
#'
#' @return A list with `status` (character) and `failed_combos` (character vector
#'   of combo hashes that failed during the local model update).
#' @noRd
update_local_models <- function(agent_info,
                                previous_best_run_tbl,
                                parallel_processing,
                                inner_parallel,
                                num_cores,
                                seed) {
  agent_info <- load_agent_custom_update_state(agent_info)
  # get metadata
  project_info <- agent_info$project_info

  # check if local models are required to run
  previous_best_run_local_tbl <- previous_best_run_tbl %>%
    dplyr::filter(model_type == "local")

  if (nrow(previous_best_run_local_tbl) == 0) {
    cli::cli_alert_info("No local models to update, skipping...")
    return(list(status = "No local models to update, skipping...", failed_combos = character(0), quality_rejected_combos = character()))
  }

  prev_run_id <- unique(previous_best_run_local_tbl$agent_run_id)[[1]]

  # final list to iterate through
  local_combo_list <- previous_best_run_local_tbl %>%
    dplyr::mutate(
      underscore_count = stringr::str_count(models_to_run, "---")
    ) %>%
    # prioritize combos with more models to run first
    dplyr::arrange(dplyr::desc(underscore_count)) %>%
    dplyr::pull(combo) %>%
    unique()

  # agent adjustments to prevent serialization issues
  agent_info_lean <- agent_custom_worker_info(agent_info)

  # series updated one after another in this process share one inner pool
  local_inner_pool(inner_parallel && is.null(parallel_processing))

  combo_results <- run_agent_local_updates(
    agent_info_lean = agent_info_lean,
    local_combo_list = local_combo_list,
    prev_run_id = prev_run_id,
    project_info = project_info,
    parallel_processing = parallel_processing,
    inner_parallel = inner_parallel,
    num_cores = num_cores,
    seed = seed
  )

  # separate successes from failures
  failed_combos <- character(0)
  quality_rejected_combos <- character()
  for (i in seq_along(combo_results)) {
    result <- combo_results[[i]]
    if (inherits(result, "finnts_update_artifact_error")) stop(result)
    if (!is.null(agent_info$custom_agent_contract) && inherits(result, "condition") &&
      !inherits(result, c("finnts_update_model_error", "finnts_forecast_selection_rejected"))) stop(result)
    if (inherits(result, "finnts_forecast_selection_rejected")) {
      quality_rejected_combos <- c(quality_rejected_combos, hash_data(local_combo_list[[i]]))
      next
    }
    if (is.list(result) && !inherits(result, "condition") && length(result$quality_rejected_combos)) {
      quality_rejected_combos <- c(quality_rejected_combos, result$quality_rejected_combos)
      next
    }
    if (inherits(result, "error") || inherits(result, "simpleError") || inherits(result, "condition")) {
      failed_combo <- local_combo_list[[i]]
      failed_hash <- hash_data(failed_combo)
      err_msg <- conditionMessage(result)
      cli::cli_alert_warning(
        "Local model update failed for combo '{failed_combo}'. Error: {err_msg}"
      )
      failed_combos <- c(failed_combos, failed_hash)
    }
  }

  if (length(failed_combos) > 0) {
    cli::cli_alert_info(
      "{length(failed_combos)} local combo{?s} failed and will be re-forecast using default local model inputs."
    )
  }

  return(list(status = "Finished Local Model Update", failed_combos = failed_combos,
    quality_rejected_combos = unique(quality_rejected_combos)))
}

#' Update local Agent series in parallel
#'
#' Dispatches one [agent_local_update_task()] per series through
#' [run_series_tasks()] from this small frame instead of
#' [update_local_models()]'s, because sparklyr's doSpark serializes the calling
#' frame into every Spark task, including every series' predecessor records.
#' On Spark and `local_machine` each series runs in its own process, so a
#' series that crashes is named and dispatched again; one that crashes on
#' every attempt comes back as a failed series.
#'
#' @param agent_info_lean Agent info without custom contracts, caches or LLM
#'   (see `agent_custom_worker_info()`).
#' @param local_combo_list Raw names of the series to update.
#' @param prev_run_id Agent run ID of the predecessor whose records are read.
#' @param project_info Project info for the pool.
#' @param parallel_processing `NULL`, `"local_machine"` or `"spark"`.
#' @param inner_parallel Whether each series runs its stages on an inner pool.
#' @param num_cores Cores for the pools, or `NULL` for the defaults.
#' @param seed Random seed of the run.
#'
#' @return One result per series, in order: a data frame naming the updated
#'   series hash, the update result when it was quality-rejected, or the
#'   series' error condition. Storage errors carry class
#'   `finnts_update_artifact_error`; repeated crashes carry class
#'   `finnts_series_crash`. A dispatch failure cancels the pool and stops.
#' @noRd
run_agent_local_updates <- function(agent_info_lean,
                                    local_combo_list,
                                    prev_run_id,
                                    project_info,
                                    parallel_processing,
                                    inner_parallel,
                                    num_cores,
                                    seed) {
  # evaluate every argument now: an unevaluated one would carry the caller's
  # frame into each Spark task
  force(agent_info_lean)
  force(local_combo_list)
  force(prev_run_id)
  force(project_info)
  force(parallel_processing)
  force(inner_parallel)
  force(num_cores)
  force(seed)

  context <- list(
    agent_info_lean = agent_info_lean,
    prev_run_id = prev_run_id,
    inner_parallel = inner_parallel,
    num_cores = num_cores,
    seed = seed,
    # each Spark task's share of its node for automatic inner pools (D13)
    task_cores = spark_inner_cores(num_cores, parallel_processing, inner_parallel)
  )

  run_series_tasks(
    items = local_combo_list,
    task = "agent_local_update_task",
    context = context,
    labels = local_combo_list,
    parallel_processing = parallel_processing,
    num_cores = num_cores,
    project_info = project_info,
    errorhandling = "pass"
  )
}

#' Update one local Agent series
#'
#' The task [run_agent_local_updates()] runs for each series. It first returns
#' when the series' own current update run is already recorded with reusable
#' outputs (a Spark recompute or retry, or a crashed series dispatched again;
#' see [current_update_complete()]), then reads its predecessor record and
#' refits.
#'
#' @param item Raw series name.
#' @param context Shared inputs from [run_agent_local_updates()]:
#'   `agent_info_lean`, `prev_run_id`, `inner_parallel`, `num_cores`, `seed`
#'   and `task_cores`.
#'
#' @return A data frame naming the updated series hash, or the update result
#'   when it was quality-rejected. Unreadable current or predecessor metadata
#'   raises `finnts_update_artifact_error`.
#' @noRd
agent_local_update_task <- function(item, context) {
  agent_info_lean <- context$agent_info_lean
  combo <- item

  # a re-run task returns when this series' current update run is already
  # recorded with reusable outputs
  update_complete <- tryCatch(
    current_update_complete(agent_info_lean, hash_data(combo),
      run_name = paste0("agent_", agent_info_lean$run_id, "_", hash_data(combo))),
    error = function(error) {
      rlang::abort(paste0("Cannot read current completion metadata for series '", combo,
        "': ", conditionMessage(error)),
        class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
    }
  )
  if (update_complete) {
    return(data.frame(Combo = hash_data(combo)))
  }

  # get the previous best run for combo
  prev_run <- tryCatch(
    read_exact_artifact(agent_info_lean$project_info,
      file_list = paste0(
        agent_info_lean$project_info$path, "/logs/",
        hash_data(agent_info_lean$project_info$project_name), "-",
        hash_data(context$prev_run_id), "-",
        hash_data(combo), "-agent_best_run.csv"
      ) %>% fs::path_tidy(),
      character_columns = c("combo", "agent_run_id", "best_run_name")),
    error = function(error) {
      rlang::abort(paste0("Cannot read predecessor metadata for series '", combo,
        "': ", conditionMessage(error)),
        class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
    }
  )

  # run update forecast for combo; its stages share one inner pool
  update_result <- with_inner_pool(update_forecast_combo(
    agent_info = agent_info_lean,
    prev_best_run_tbl = prev_run,
    parallel_processing = NULL,
    num_cores = context$num_cores,
    inner_parallel = context$inner_parallel,
    seed = context$seed
  ), active = context$inner_parallel, cores = context$task_cores)

  if (is.list(update_result) && length(update_result$quality_rejected_combos)) return(update_result)
  data.frame(Combo = hash_data(combo))
}

#' Whether a series' current Agent update or default forecast is complete
#'
#' Reads the series' best-run record of the current Agent run by exact path and
#' accepts it only when its saved models and forecasts can be reused (see
#' [completed_update_runs()]). A series whose update was quality-rejected
#' counts as complete only once its default replacement (run named with
#' `timestamp`) is recorded. With `run_name`, the record must also name that
#' run, so a record naming another run is left for the update to reject.
#'
#' @param agent_info Lean Agent info of the current run; its
#'   `quality_rejected_combos` lists quality-rejected series hashes.
#' @param combo_hash Hashed series name.
#' @param timestamp Run-name suffix of the default replacement forecast.
#' @param completion_info Agent info used to validate the recorded outputs.
#' @param run_name Run the record must name, or `NULL` to accept any run.
#'
#' @return `TRUE` when the current record and its outputs are complete;
#'   `FALSE` when the record is missing, names another run than `run_name`, or
#'   its outputs must be refitted. Storage and invalid-metadata errors propagate.
#' @noRd
current_update_complete <- function(agent_info, combo_hash, timestamp = "default",
                                    completion_info = agent_info, run_name = NULL) {
  quality_rejected <- combo_hash %in% agent_info$quality_rejected_combos
  metadata_reader <- if (quality_rejected) read_file else read_exact_artifact
  agent_best_run_tbl <- metadata_reader(agent_info$project_info,
    file_list = paste0(
      agent_info$project_info$path, "/logs/",
      hash_data(agent_info$project_info$project_name), "-",
      hash_data(agent_info$run_id), "-",
      combo_hash, "-agent_best_run.csv"
    ) %>% fs::path_tidy(), allow_missing = TRUE,
    character_columns = c("combo", "agent_run_id", "best_run_name")
  ) %||% tibble::tibble()

  best_run_name <- as.character(agent_best_run_tbl[["best_run_name"]])
  own_run <- is.null(run_name) || identical(best_run_name, run_name)
  accepted_default <- identical(best_run_name,
    paste0("agent_", agent_info$run_id, "_", combo_hash, "_", timestamp))
  nrow(agent_best_run_tbl) > 0 && own_run &&
    (!quality_rejected || accepted_default) &&
    nrow(completed_update_runs(completion_info, agent_best_run_tbl)) > 0
}

#' Check Update Failures
#'
#' Validates that the number of failed combos during the global and local model
#' update steps does not exceed the allowed threshold (20\% of existing combos,
#' with a floor of 10). If the threshold is exceeded, an error is raised. Otherwise,
#' the failed combos are returned so they can be re-forecast using default inputs.
#' Active custom replay instead raises an error for any failed or quality-rejected
#' series, preventing default recovery or implicit candidate search.
#'
#' @param agent_info A list containing the agent information.
#' @param previous_best_run_tbl A data frame of the previous best run results.
#' @param current_run_combos Character vector of combo hashes backed by current
#'   input artifacts.
#' @param global_failed_combos Character vector of combo hashes that failed
#'   during global model update.
#' @param local_failed_combos Character vector of combo hashes that failed
#'   during local model update.
#' @param global_quality_rejected Character vector of global combo hashes whose
#'   updated forecasts failed quality checks; they do not count toward the limit.
#' @param local_quality_rejected Character vector of local combo hashes whose
#'   updated forecasts failed quality checks; they do not count toward the limit.
#' @param global_failure_reason Optional explanation of why the global update
#'   failed, such as a standard-hierarchy parent change. It is appended to the
#'   limit error so the cause is visible; it never changes the limit.
#'
#' @return A character vector of all failed combo hashes that should be
#'   re-forecast using default local model inputs.
#' @noRd
check_update_failures <- function(agent_info,
                                  previous_best_run_tbl,
                                  current_run_combos,
                                  global_failed_combos,
                                  local_failed_combos,
                                  global_quality_rejected = character(),
                                  local_quality_rejected = character(),
                                  global_failure_reason = NULL) {
  failed_combos <- intersect(
    unique(c(global_failed_combos, local_failed_combos)),
    current_run_combos
  )

  quality_rejected <- intersect(unique(c(global_quality_rejected, local_quality_rejected)), current_run_combos)
  if (length(failed_combos) == 0 && length(quality_rejected) == 0) {
    return(character(0))
  }

  # count total existing combos from the previous best run
  total_combos <- length(unique(previous_best_run_tbl$combo))

  # hardcoded 20% failure limit with a floor of 10

  failure_limit <- max(10L, ceiling(total_combos * 0.20))

  if (length(failed_combos) > failure_limit) {
    resolved_names <- resolve_combo_hashes(agent_info, failed_combos)
    stop(
      "Error in update_forecast(). ",
      length(failed_combos), " time series failed to update, which exceeds ",
      "the limit of ", failure_limit, " (20% of ", total_combos,
      " existing series, floor of 10). Failed series: ",
      paste(resolved_names, collapse = ", "),
      ". Please use iterate_forecast() instead to retrain all models from scratch.",
      if (length(global_failure_reason) == 1L && !is.na(global_failure_reason) &&
        nzchar(global_failure_reason)) paste0("\n", global_failure_reason),
      call. = FALSE
    )
  }

  failed_combos <- unique(c(failed_combos, quality_rejected))
  resolved_names <- resolve_combo_hashes(agent_info, failed_combos)
  cli::cli_alert_info(
    "{length(failed_combos)} time series failed to update and will be re-forecast using default local model inputs: {paste(resolved_names, collapse = ', ')}"
  )

  return(failed_combos)
}

#' Analyze Results of Agent Run
#'
#' This function analyzes the results of the agent run by comparing the latest best runs with previous best runs.
#' Agent-log run IDs remain character while versions and accuracy retain numeric
#' types. Missing completed predecessors and storage/read failures remain errors;
#' missing-history errors include the same run-log diagnostics as initial_checks().
#' When every current custom-enrolled series is new, report the absent comparison
#' explicitly and return NA rather than fabricate an accuracy percentage. Ordinary
#' runs retain their absent-common-series error. No artifacts are written here.
#'
#' @param agent_info A list containing the agent information.
#'
#' @return The percentage of comparable series with poor performance, or
#'   NA_real_ for a custom-enrolled update with no retained series to compare.
#' @noRd
analyze_results <- function(agent_info) {
  # get metadata
  project_info <- agent_info$project_info

  # load all agent runs
  agent_runs_list <- list_files(
    project_info$storage_object,
    agent_run_ledger_glob(agent_info$project_info)
  )

  if (length(agent_runs_list) <= 1) {
    stop(format_agent_history_error(
      "Error in update_forecast(). No previous agent runs found.",
      agent_info$project_info
    ), call. = FALSE)
  }

  # load previous agent run results (excluding current run)
  prev_agent_run_tbl <- read_file(
    run_info = agent_info$project_info,
    file_list = agent_runs_list,
    return_type = "df",
    character_columns = "run_id"
  ) %>%
    dplyr::arrange(dplyr::desc(agent_version)) %>%
    dplyr::filter(agent_version < agent_info$agent_version)

  completed_runs <- find_completed_previous_agent_runs(
    agent_info = agent_info,
    previous_agent_runs = prev_agent_run_tbl,
    max_runs = 3L
  )

  # ensure at least one completed previous run was found
  if (length(completed_runs) == 0) {
    stop(format_agent_history_error(
      "Error in analyze_results(). No completed previous agent runs found to compare against.",
      agent_info$project_info,
      agent_predecessor_history(agent_info, prev_agent_run_tbl)
    ), call. = FALSE)
  }

  previous_best_run_tbl <- completed_runs %>%
    purrr::map("best_runs_tbl") %>%
    purrr::map(dplyr::select, combo, weighted_mape) %>%
    dplyr::bind_rows()

  # calc average weighted mape of previous best runs
  previous_best_run_tbl <- previous_best_run_tbl %>%
    dplyr::group_by(combo) %>%
    dplyr::summarise(weighted_mape = mean(weighted_mape, na.rm = TRUE)) %>%
    dplyr::ungroup()

  # get latest best run tbl
  latest_best_runs_tbl <- get_best_agent_run(agent_info = agent_info)

  # compare only combos present in both current and previous runs
  common_combos <- intersect(
    unique(latest_best_runs_tbl$combo),
    unique(previous_best_run_tbl$combo)
  )

  if (length(common_combos) == 0 && !is.null(agent_info$custom_agent_contract)) {
    cli::cli_alert_info("All current custom Agent series are new; there is no previous accuracy comparison.")
    return(NA_real_)
  }
  if (length(common_combos) == 0) {
    stop("Error in analyze_results(). No common combos found between current and previous agent runs.",
      call. = FALSE
    )
  }

  # join with previous best run tbl on common combos
  best_run_compare_tbl <- latest_best_runs_tbl %>%
    dplyr::filter(combo %in% common_combos) %>%
    dplyr::select(combo, weighted_mape) %>%
    dplyr::rename(latest_weighted_mape = weighted_mape) %>%
    dplyr::inner_join(
      previous_best_run_tbl %>%
        dplyr::filter(combo %in% common_combos) %>%
        dplyr::select(combo, weighted_mape) %>%
        dplyr::rename(previous_weighted_mape = weighted_mape),
      by = "combo"
    ) %>%
    dplyr::mutate(
      improvement_pct = ((previous_weighted_mape - latest_weighted_mape) / previous_weighted_mape) * 100
    ) %>%
    dplyr::mutate(performance_flag = ifelse(improvement_pct < -20, TRUE, FALSE))

  # calc percentage of time series that had poor performance
  poor_performance_pct <- best_run_compare_tbl %>%
    dplyr::filter(performance_flag == TRUE) %>%
    nrow() / nrow(best_run_compare_tbl) * 100

  return(poor_performance_pct)
}

#' Reconcile Agent Forecast
#'
#' This function reconciles the agent forecast based on the best model runs and prepares the final forecast table.
#' Settings and forecast rows both come from the saved `run_metadata`
#' snapshot, so the reconciled forecast uses the iteration `run_metadata`
#' names even if a live best-run record changed after it was saved.
#'
#' @param agent_info A list containing the agent information.
#' @param project_info A list containing the project information.
#'
#' @return Nothing
#' @noRd
reconcile_agent_forecast <- function(agent_info,
                                     project_info) {
  # formatting checks
  check_agent_info(agent_info = agent_info)

  # load best run settings
  run_inputs <- get_best_agent_run(
    agent_info = agent_info
  )

  if (TRUE %in% unique(run_inputs$negative_forecast)) {
    negative_forecast <- TRUE
  } else {
    negative_forecast <- FALSE
  }

  # load example train test info
  single_run <- run_inputs %>%
    dplyr::slice(1)

  if (single_run$model_type == "global") {
    single_combo <- "all"
  } else {
    single_combo <- single_run$combo
  }

  project_name <- paste0(
    agent_info$project_info$project_name,
    "_",
    hash_data(single_combo)
  )

  run_name <- single_run$best_run_name

  selected_run_info <- project_info
  selected_run_info$project_name <- project_name
  selected_run_info$run_name <- run_name
  train_test_file <- if (is.null(project_info$storage_object) &&
    project_info$data_output %in% c("csv", "parquet", "rds")) {
    local_artifact_files(
      local_artifact_path(selected_run_info, "prep_models", "-train_test_split"),
      allow_missing = TRUE
    )
  } else if (inherits(project_info$storage_object, c("blob_container", "ms_drive"))) {
    local_artifact_path(selected_run_info, "prep_models", "-train_test_split")
  } else list_files(
    project_info$storage_object,
    paste0(
      project_info$path, "/prep_models/*", hash_data(project_name), "-",
      hash_data(run_name), "-train_test_split.", project_info$data_output
    )
  )

  if (length(train_test_file) < 1) {
    stop("Error in reconcile_agent_forecast(). No train test split file found for the best run.",
      call. = FALSE
    )
  }

  model_train_test_tbl <- if (inherits(project_info$storage_object, c("blob_container", "ms_drive"))) {
    read_exact_artifact(project_info, file_list = train_test_file[1])
  } else read_file(
    run_info = project_info,
    file_list = train_test_file[1],
    return_type = "df",
    strict = is.null(project_info$storage_object)
  )

  # load hierarchical forecast from the same run_metadata snapshot
  hts_fcst_tbl <- load_agent_forecast(
    agent_info = agent_info,
    best_run_tbl = run_inputs
  )

  # reconcile the forecast
  project_info$run_name <- agent_info$run_id

  final_fcst_tbl <- hts_fcst_tbl %>%
    dplyr::filter(Best_Model == "Yes") %>%
    native_forecast_rows(project_info$date_type) %>%
    reconcile(
      run_info = project_info,
      forecast_approach = agent_info$forecast_approach,
      negative_forecast = negative_forecast
    ) %>%
    dplyr::select(-tidyselect::any_of("Run_Type")) %>%
    create_prediction_intervals(model_train_test_tbl) %>%
    convert_weekly_to_daily(project_info$date_type, project_info$weekly_to_daily) %>%
    dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
    dplyr::left_join(
      model_train_test_tbl %>%
        dplyr::select(Run_Type, Train_Test_ID),
      by = "Train_Test_ID"
    ) %>%
    dplyr::relocate(Run_Type, .before = Train_Test_ID) %>%
    dplyr::select(-Combo_ID, -Hyperparameter_ID) %>%
    dplyr::relocate(Combo) %>%
    dplyr::arrange(Combo, dplyr::desc(Best_Model), Model_ID, Train_Test_ID, Date) %>%
    tidyr::separate(
      col = Combo,
      into = project_info$combo_variables,
      remove = FALSE,
      sep = "--"
    ) %>%
    base::suppressWarnings()

  write_data(
    x = final_fcst_tbl,
    combo = "Best-Model",
    run_info = project_info,
    output_type = "data",
    folder = "forecasts",
    suffix = "-reconciled"
  )
}

#' Forecast New Combos
#'
#' Creates simple forecasts for new time series that were not present in
#' the previous agent run, and any existing time series that failed during
#' the global or local model update process. Uses a fixed default set of local
#' model inputs without LLM involvement. The default model list is maintained
#' separately from the first-iteration rules in iterate_forecast.
#'
#' @param agent_info A list containing the agent information.
#' @param new_combos Character vector of new combo hashes to forecast.
#' @param failed_combos Character vector of combo hashes that failed during
#'   the update process and need to be re-forecast with default inputs.
#' @param parallel_processing Parallel processing mode.
#' @param inner_parallel Logical indicating if inner parallel processing should be used.
#' @param num_cores Numeric indicating the number of cores to use.
#' @param seed Numeric seed for reproducibility.
#'
#' @return A character string indicating completion.
#' @details Already rejected defaults keep their one-attempt quality guard.
#'   Other recorded results must have readable model/forecast artifacts before
#'   skipping. An unusable accepted default is refitted by its existing submission
#'   path, even when the original update was quality-rejected. Complete accepted
#'   defaults are reused; quality-rejected original results cannot bypass their
#'   replacement. The deterministic default run name identifies an already
#'   published replacement; no separate acceptance field is needed. Recovery
#'   state is created inside the worker, never dispatched.
#'   Fresh defaults may explicitly accept a usable plausibility fallback.
#'   Worker fallback warnings are relayed to the coordinator, never saved.
#'   Custom runs check enrolled foundation-model availability once in the
#'   coordinator and pass it to workers for consistent submission revalidation.
#'   Non-custom runs retain the machine-wide foundation-model availability check.
#'   Series are dispatched from [run_agent_default_forecasts()].
#' @noRd
forecast_new_combos <- function(agent_info,
                                new_combos,
                                failed_combos = character(0),
                                parallel_processing,
                                inner_parallel,
                                num_cores,
                                seed) {
  agent_info <- load_agent_custom_state(agent_info)
  # merge new and failed combos
  all_combos <- unique(c(new_combos, failed_combos))

  if (length(all_combos) == 0) {
    cli::cli_alert_info("No new or failed time series to forecast, skipping...")
    return("No new or failed time series to forecast, skipping...")
  }

  n_new <- length(new_combos)
  n_failed <- length(failed_combos)

  if (n_new > 0 && n_failed > 0) {
    cli::cli_alert_info(
      "Forecasting {length(all_combos)} time series with default local model inputs ({n_new} new, {n_failed} failed update{?s})."
    )
  } else if (n_failed > 0) {
    cli::cli_alert_info(
      "Forecasting {n_failed} failed time series with default local model inputs."
    )
  } else {
    cli::cli_alert_info(
      "Forecasting {n_new} new time series with default local model inputs."
    )
  }

  # get metadata
  project_info <- agent_info$project_info

  # build fixed default local model inputs; see .github/agent-guides/adding-a-model.md
  if (is.null(agent_info$custom_agent_contract)) {
    fm_suffix <- get_foundation_model_suffix()
  } else {
    fm_suffix <- agent_custom_foundations(agent_info$custom_agent_contract)
    agent_info$custom_foundation_suffix <- fm_suffix
  }

  default_inputs <- list(
    models_to_run = strsplit(paste0("arima---ets---naive---snaive---tbats---stlm-arima---xgboost---glmnet", fm_suffix), "---")[[1]],
    external_regressors = "NULL",
    clean_missing_values = TRUE,
    clean_outliers = FALSE,
    negative_forecast = if (!is.null(agent_info$negative_forecast)) agent_info$negative_forecast else FALSE,
    forecast_approach = "bottoms_up",
    stationary = TRUE,
    feature_selection = FALSE,
    multistep_horizon = FALSE,
    seasonal_period = "NULL",
    recipes_to_run = "R1",
    lag_periods = "NULL",
    rolling_window_periods = "NULL"
  )
  if (!is.null(agent_info$custom_agent_contract)) {
    proposal <- default_inputs
    proposal$negative_forecast <- NULL
    proposal$models_to_run <- paste(proposal$models_to_run, collapse = "---")
    proposal$reasoning <- "Use default built-in inputs and every compatible enrolled custom model."
    default_inputs <- validate_agent_custom_proposal(proposal, agent_info$custom_agent_contract,
      "local", fm_suffix)
  }

  # agent adjustments to prevent serialization issues
  agent_info_lean <- agent_custom_worker_info(agent_info)
  agent_info_lean$default_reforecast <- TRUE

  # series forecast one after another in this process share one inner pool
  local_inner_pool(inner_parallel && is.null(parallel_processing))

  combo_tbl <- run_agent_default_forecasts(
    agent_info_lean = agent_info_lean,
    all_combos = all_combos,
    default_inputs = default_inputs,
    project_info = project_info,
    parallel_processing = parallel_processing,
    inner_parallel = inner_parallel,
    num_cores = num_cores,
    seed = seed
  )

  for (result in combo_tbl) {
    for (condition in result$warnings) warning(condition)
  }
  quality_failures <- Filter(function(result) is.list(result) &&
    inherits(result$quality_error, "finnts_forecast_selection_rejected"), combo_tbl)
  if (length(quality_failures)) stop(quality_failures[[1]]$quality_error)
  return("Finished Forecasting New Time Series")
}

#' Forecast new or failed Agent series with default inputs in parallel
#'
#' Dispatches one [agent_default_forecast_task()] per series through
#' [run_series_tasks()] from this small frame instead of
#' [forecast_new_combos()]'s, because sparklyr's doSpark serializes the calling
#' frame into every Spark task. On Spark and `local_machine` each series runs
#' in its own process, so a series that crashes is named and dispatched again.
#'
#' @param agent_info_lean Agent info without custom contracts, caches or LLM,
#'   with `default_reforecast = TRUE`.
#' @param all_combos Hashed names of the series to forecast.
#' @param default_inputs Default local run inputs to submit.
#' @param project_info Project info for the pool.
#' @param parallel_processing `NULL`, `"local_machine"` or `"spark"`.
#' @param inner_parallel Whether each series runs its stages on an inner pool.
#' @param num_cores Cores for the pools, or `NULL` for the defaults.
#' @param seed Random seed of the run.
#'
#' @return One result per series: the series hash with relayed `warnings`, or
#'   a `quality_error` for a rejected default forecast. Errors, and a series
#'   that crashes on every attempt (class `finnts_series_crash`), cancel the
#'   pool and stop.
#' @noRd
run_agent_default_forecasts <- function(agent_info_lean,
                                        all_combos,
                                        default_inputs,
                                        project_info,
                                        parallel_processing,
                                        inner_parallel,
                                        num_cores,
                                        seed) {
  # evaluate every argument now: an unevaluated one would carry the caller's
  # frame into each Spark task
  force(agent_info_lean)
  force(all_combos)
  force(default_inputs)
  force(project_info)
  force(parallel_processing)
  force(inner_parallel)
  force(num_cores)
  force(seed)

  context <- list(
    agent_info_lean = agent_info_lean,
    default_inputs = default_inputs,
    inner_parallel = inner_parallel,
    num_cores = num_cores,
    seed = seed,
    # each Spark task's share of its node for automatic inner pools (D13)
    task_cores = spark_inner_cores(num_cores, parallel_processing, inner_parallel),
    timestamp = "default"
  )

  run_series_tasks(
    items = all_combos,
    task = "agent_default_forecast_task",
    context = context,
    labels = all_combos,
    parallel_processing = parallel_processing,
    num_cores = num_cores,
    project_info = project_info,
    errorhandling = "stop"
  )
}

#' Forecast one new or failed Agent series with default inputs
#'
#' The task [run_agent_default_forecasts()] runs for each series. It skips a
#' series whose current default forecast is already complete (a restart, or a
#' crashed series dispatched again; see [current_update_complete()]),
#' otherwise submits the default inputs and logs the run.
#'
#' @param item Hashed series name.
#' @param context Shared inputs from [run_agent_default_forecasts()]:
#'   `agent_info_lean`, `default_inputs`, `inner_parallel`, `num_cores`,
#'   `seed`, `task_cores` and the run-name `timestamp`.
#'
#' @return `list(Combo, warnings)` for a logged or already complete series
#'   (a data frame naming the series when it was already complete), or
#'   `list(quality_error, warnings)` when the default forecast was rejected.
#' @noRd
agent_default_forecast_task <- function(item, context) {
  agent_info_lean <- context$agent_info_lean
  combo_hash <- item
  timestamp <- context$timestamp

  agent_info_lean$custom_enrollment_cache <- new.env(parent = emptyenv())
  worker_info <- load_agent_custom_update_state(agent_info_lean)
  # check if combo already ran (in case of restart)
  if (current_update_complete(agent_info_lean, combo_hash, timestamp, worker_info)) {
    return(data.frame(Combo = combo_hash))
  }

  # run forecast with default inputs; its stages share one inner pool
  submission <- capture_forecast_warnings(tryCatch(with_inner_pool(submit_fcst_run(
    agent_info = agent_info_lean,
    inputs = context$default_inputs,
    combo = combo_hash,
    timestamp = timestamp,
    parallel_processing = NULL,
    inner_parallel = context$inner_parallel,
    num_cores = context$num_cores,
    seed = context$seed
  ), active = context$inner_parallel, cores = context$task_cores), finnts_forecast_selection_rejected = function(error) error))
  run_info <- submission$value
  if (inherits(run_info, "finnts_forecast_selection_rejected")) {
    return(list(quality_error = run_info, warnings = submission$warnings))
  }

  # get forecast output and calculate metrics
  fcst_tbl <- get_fcst_output(run_info)
  weighted_mape <- calculate_fcst_metrics(run_info, fcst_tbl)
  if (!isTRUE(agent_selection_summary(run_info$forecast_selection, check_quality = TRUE,
    allow_plausibility_fallback = TRUE)$acceptable)) {
    return(list(quality_error = rlang::error_cnd(
      "finnts_forecast_selection_rejected",
      message = "The default replacement forecast failed the applicable quality checks.",
      combo = names(run_info$forecast_selection$selections)
    ), warnings = submission$warnings))
  }

  # log the best run
  log_best_run(
    agent_info = worker_info,
    run_info = run_info,
    weighted_mape = weighted_mape,
    check_best_run = FALSE,
    combo = combo_hash
  )

  list(Combo = combo_hash, warnings = submission$warnings)
}

# Read predecessor fits once, preserving the update artifact error class and
# underlying storage condition. Confirmed absence/recognized corruption returns
# NULL for the existing default-model recovery; provider errors always propagate.
read_previous_update_models <- function(run_info, combo) {
  tryCatch(
    read_update_artifact(run_info, local_artifact_path(run_info, "models", "-single_models",
      hash_data(combo), run_info$object_output)),
    error = function(e) {
      rlang::abort(paste0("Error in update_forecast(). No trained models found from previous run for combo: ",
        combo, ". ", conditionMessage(e)),
        class = unique(c("finnts_update_artifact_error", class(e))), parent = e)
    }
  )
}

# Recover the historical uniform policy only for wholly absent HTS source files.
# Require reconciled forecasts covering the requested global series (other
# series may have local winners) and consistent, usable saved global model/recipe
# identities, not merely requested models. Return the named mapping
# plus the loaded fits for caller reuse, and warn once about the lost per-node
# selection information. Invalid evidence is an artifact error, never a fallback
# to guessed models or earlier Agent versions. Read the shared saved calendar
# and splits once; every requested series must have unique, complete delivery
# keys, including all days of expanded weekly predictions.
read_legacy_global_selection <- function(run_info, run_log, hierarchy, combos) {
  settings <- c("models_to_run", "global_model_recipes")
  if (nrow(run_log) != 1L || !all(settings %in% names(run_log)) ||
      anyNA(run_log[, settings, drop = FALSE])) {
    rlang::abort("Legacy global update requires the saved model and global recipe settings.",
      class = "finnts_update_artifact_error")
  }
  reconciled <- tryCatch(
    read_selection_file(run_info, "forecasts", "-reconciled", "Best-Model"),
    error = function(error) {
      rlang::abort(paste0("Cannot read legacy global reconciled evidence: ", conditionMessage(error)),
        class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
    }
  )
  required <- c("Combo", "Model_ID", "Best_Model", "Date", "Train_Test_ID", "Forecast")
  if (!isTRUE(as.logical(run_log$run_global_models)) ||
      !all(required %in% names(reconciled)) || anyNA(reconciled[, required]) ||
      !is.numeric(reconciled$Forecast) || any(!is.finite(reconciled$Forecast)) ||
      any(reconciled$Model_ID != "Best-Model" | reconciled$Best_Model != "Yes") ||
      !length(combos) || !all(combos %in% reconciled$Combo) ||
      !all(reconciled$Combo %in% hierarchy$original_combos)) {
    rlang::abort("Legacy global update requires valid reconciled forecasts for every requested global series.",
      class = "finnts_update_artifact_error")
  }
  models <- read_previous_update_models(run_info, "All-Data")
  if (is.null(models)) {
    stop("Error in update_forecast(). No trained models found from previous run for combo: ",
      "All-Data. The saved model artifact is missing or unreadable.", call. = FALSE)
  }
  required <- c("Model_ID", "Model_Name", "Model_Type", "Recipe_ID", "Model_Fit")
  if (!is.data.frame(models) || !nrow(models) || !all(required %in% names(models))) {
    rlang::abort("Legacy global update requires usable saved model fits and component identities.",
      class = "finnts_update_artifact_error")
  }
  ids <- as.character(models$Model_ID)
  parts <- strsplit(ids, "--", fixed = TRUE)
  valid <- vapply(parts, function(part) {
    length(part) == 3L && !anyNA(part) && all(nzchar(part)) &&
      part[1] %in% list_global_models() && part[2] == "global" && part[3] %in% c("R1", "R2")
  }, logical(1))
  requested_models <- adjust_inputs(run_log$models_to_run)
  requested_recipes <- adjust_inputs(run_log$global_model_recipes)
  if (anyNA(ids) || anyDuplicated(ids) || !all(valid) ||
      !identical(ids, paste(models$Model_Name, models$Model_Type, models$Recipe_ID, sep = "--")) ||
      any(vapply(models$Model_Fit, is.null, logical(1))) ||
      (!"all" %in% requested_models && !all(models$Model_Name %in% requested_models)) ||
      (!"all" %in% requested_recipes && !all(models$Recipe_ID %in% requested_recipes))) {
    rlang::abort("Legacy global update has missing, ambiguous or inconsistent saved model fits.",
      class = "finnts_update_artifact_error")
  }
  coverage <- tryCatch(
    read_update_keys(run_info, hierarchy$hts_combos[[1]],
      recipes = paste(unique(models$Recipe_ID), collapse = "---")),
    error = function(error) {
      rlang::abort(paste0("Cannot read legacy global forecast coverage: ", conditionMessage(error)),
        class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
    }
  )
  horizon <- run_log$forecast_horizon
  if (length(horizon) != 1L || !is.numeric(horizon) || !is.finite(horizon) ||
      horizon < 1 || horizon != trunc(horizon) ||
      !all(vapply(combos, function(combo) {
        valid_update_forecasts(reconciled[reconciled$Combo == combo, , drop = FALSE],
          NULL, horizon, coverage$required, coverage$non_delivery_ids)
      }, logical(1)))) {
    rlang::abort("Legacy global update requires complete, unique reconciled forecast keys for every requested global series.",
      class = "finnts_update_artifact_error")
  }
  ids <- sort(ids)
  selected_id <- paste(ids, collapse = "_")
  warning("Legacy global update: source selections are absent for run ", run_info$run_name,
    ". Reusing ", if (length(ids) > 1L) "an equal-weight average of " else "",
    paste(ids, collapse = ", "), " for every source series.", call. = FALSE)
  list(selected_ids = stats::setNames(rep(selected_id, length(hierarchy$hts_combos)), hierarchy$hts_combos),
    components = stats::setNames(rep(list(ids), length(hierarchy$hts_combos)), hierarchy$hts_combos),
    models = models, hierarchy = hierarchy)
}

# Recover each predecessor source node's selected model or average components.
# HTS uses the predecessor hierarchy, not new/removed current input identities.
# Only wholly absent HTS source artifacts may use the explicit legacy policy;
# partial, ambiguous or malformed selections fail without changing winners.
# Storage/read failures preserve their cause and hard update-artifact class.
# Returns named selected_ids/components and predecessor hierarchy metadata, with
# loaded models on the legacy path. Source forecast winner flags are the
# authoritative saved choices; no separate run-log selection record is required.
read_global_update_selection <- function(run_info, run_log, combos) {
  hierarchical <- !identical(run_log$forecast_approach, "bottoms_up")
  forecasts <- tryCatch({
    hierarchy <- if (hierarchical) read_selection_hierarchy(run_info) else NULL
    source_combos <- if (hierarchical) hierarchy$hts_combos else combos
    if (!length(source_combos) || anyNA(source_combos) ||
        any(!nzchar(source_combos)) || anyDuplicated(source_combos)) {
      rlang::abort("Saved global source series are empty, missing or ambiguous.",
        class = "finnts_update_artifact_error")
    }
    read_candidate_forecasts(run_info, source_combos, run_log,
      reconciled = FALSE, allow_missing = hierarchical)
  }, error = function(error) {
    rlang::abort(paste0("Cannot recover saved global source selections: ", conditionMessage(error)),
      class = unique(c("finnts_update_artifact_error", class(error))), parent = error)
  })
  if (is.null(forecasts)) return(read_legacy_global_selection(run_info, run_log, hierarchy, combos))
  required <- c("Combo", "Model_ID", "Best_Model")
  if (!all(required %in% names(forecasts)) || anyNA(forecasts[, required, drop = FALSE]) ||
      any(!forecasts$Best_Model %in% c("Yes", "No"))) {
    rlang::abort("Saved global winner is missing or ambiguous. Restore the selected source forecasts before updating.",
      class = "finnts_update_artifact_error")
  }
  selected_ids <- stats::setNames(vapply(source_combos, function(combo) {
    rows <- forecasts[forecasts$Combo == combo, , drop = FALSE]
    winner <- if ("Best_Model" %in% names(rows)) {
      unique(as.character(rows$Model_ID[!is.na(rows$Best_Model) & rows$Best_Model == "Yes"]))
    } else character()
    if (length(winner) != 1 || anyNA(winner) || !nzchar(winner)) {
      rlang::abort(paste0("Saved global winner is missing or ambiguous for series: ", combo,
        ". Restore the selected source forecasts before updating."), class = "finnts_update_artifact_error")
    }
    winner
  }, character(1)), source_combos)
  components <- lapply(selected_ids, function(model_id) {
    model_ids <- strsplit(model_id, "_", fixed = TRUE)[[1]]
    parts <- strsplit(model_ids, "--", fixed = TRUE)
    valid <- vapply(parts, function(part) {
      length(part) == 3 && all(nzchar(part)) && part[2] == "global"
    }, logical(1))
    reconstructed <- vapply(parts, paste, character(1), collapse = "--")
    if (!all(valid) || !identical(reconstructed, model_ids) ||
        anyDuplicated(model_ids) || paste(model_ids, collapse = "_") != model_id) {
      rlang::abort(paste0("Saved global winner has invalid component identities: ", model_id),
        class = "finnts_update_artifact_error")
    }
    model_ids
  })
  for (combo in source_combos) {
    missing <- setdiff(components[[combo]], forecasts$Model_ID[forecasts$Combo == combo])
    if (length(missing)) {
      rlang::abort(paste0("Saved global source component forecasts are missing for series: ", combo,
        ". Restore the original component outputs before updating."), class = "finnts_update_artifact_error")
    }
  }
  list(selected_ids = selected_ids, components = components, hierarchy = hierarchy)
}

# Extend a validated uniform predecessor selection to new current HTS sources.
# Existing choices and predecessor topology remain unchanged; heterogeneous
# choices are not extrapolated. Return the selection with the same fitted pool
# and an informational message when extending it. No artifacts are read or
# written; ordinary component, quality and topology checks still gate publication.
extend_global_update_selection <- function(selection, hierarchy) {
  new_sources <- setdiff(hierarchy$hts_combos, names(selection$selected_ids))
  selected_id <- unique(unname(selection$selected_ids))
  if (!length(new_sources) || length(selected_id) != 1L) return(selection)
  selection$selected_ids <- c(selection$selected_ids,
    stats::setNames(rep(selected_id, length(new_sources)), new_sources))
  selection$components <- c(selection$components,
    stats::setNames(rep(selection$components[1], length(new_sources)), new_sources))
  cli::cli_alert_info(
    "Reusing the uniform saved global selection for {length(new_sources)} new hierarchy source node{?s}."
  )
  selection
}

# Update one local series or one coherent global group using predecessor fits.
# agent_info and prev_best_run_tbl supply current input and previous selections;
# parallel settings and seed retain the ordinary refit/retune behavior. Valid
# current outputs resume completion in memory; damaged results are overwritten
# through the existing writers after fitting. Preparation caching is unchanged.
# Returns status and quality-rejected combo hashes. Missing or recognized corrupt
# predecessor model files enter the existing default-model fallback. Legacy HTS
# predecessors without any source artifacts reuse their actual fitted pool,
# while every newly accepted update persists its per-node source selections.
# Uniform choices extend to new sources; heterogeneous additions and rejected
# choices use the refitted global pool's ordinary ranking before reconciliation.
# Hard component checks and source-identity guards remain mandatory. Source
# forecasts retain selected identities without additional run-log columns.
# Completion requires the logger to confirm every requested global series.
# An unselected average is overwritten with a schema-correct empty table so a
# refit cannot leave an older selected average behind after an interrupted run.
# Storage failures and inconsistent selected-fit identities remain hard errors;
# no additional artifact type is persisted or shipped.
# Custom replay validates pinned source ownership before child writes, carries
# exact approved aliases/versions into preparation and preserves saved component
# maps. Present incomplete outputs fail before preparation; valid outputs reuse
# the logging tail. Fixed custom results are reused when built-ins need retuning.
# Child preparation receives selected and always-run comparison custom envelopes,
# not other parent enrollment; built-in-only winners add C1 for those comparisons.
# Every enrolled custom model compatible with the child's mode is refit from its
# predecessor fit and published with Best_Model = "No" unless it is a winner
# component. Comparisons are never averaged, never gate acceptance and are left
# out of model-pool metrics; their failures and missing fits are hard errors.
update_forecast_combo <- function(agent_info,
                                  prev_best_run_tbl,
                                  parallel_processing,
                                  num_cores,
                                  inner_parallel,
                                  seed) {
  agent_info$custom_enrollment_cache <- new.env(parent = emptyenv())
  agent_info <- load_agent_custom_update_state(agent_info)
  custom_contract <- agent_info$custom_agent_contract
  if (!is.null(custom_contract)) agent_custom_update_child(agent_info, prev_best_run_tbl, seed)
  # get metadata
  project_info <- agent_info$project_info

  if (unique(prev_best_run_tbl$model_type) == "global") {
    combo <- "All-Data"
    combo_value <- "*"
  } else {
    combo <- prev_best_run_tbl$combo[1]
    combo_value <- hash_data(combo)
  }

  project_name <- paste0(
    agent_info$project_info$project_name,
    "_",
    ifelse(combo == "All-Data", hash_data("all"), combo_value)
  )

  combo_list <- unique(prev_best_run_tbl$combo)

  prev_best_wmape <- mean(prev_best_run_tbl$weighted_mape, na.rm = TRUE)

  cli::cli_alert_info("Updating Forecast for {combo}")

  # get run info of previous best run
  prev_run_info <- list(
    project_name = project_name,
    run_name = prev_best_run_tbl$best_run_name[1],
    storage_object = project_info$storage_object,
    path = project_info$path,
    data_output = project_info$data_output,
    object_output = project_info$object_output
  )

  prev_run_log_tbl <- get_run_info(
    project_name = project_name,
    run_name = prev_best_run_tbl$best_run_name[1],
    storage_object = project_info$storage_object,
    path = project_info$path
  )

  # validate all previous run log fields upfront
  prev_run_log_tbl <- validate_prev_run_log(prev_run_log_tbl)

  # get best model list from previous run
  selected_models <- NULL
  if (unique(prev_best_run_tbl$model_type) == "global") {
    selected_models <- read_global_update_selection(prev_run_info, prev_run_log_tbl, combo_list)
    model_id_list <- unique(unlist(selected_models$components, use.names = FALSE))
  } else {
    # get previous forecast for local model
    prev_fcst_tbl <- load_combo_forecast(
      combo = hash_data(combo),
      run_info = prev_run_info
    ) %>%
      dplyr::filter(Best_Model == "Yes")

    if (nrow(prev_fcst_tbl) == 0) {
      stop("Error in update_forecast(). No best model forecasts found from previous run for combo: ", combo,
        call. = FALSE
      )
    }

    model_id_list <- prev_fcst_tbl %>%
      dplyr::pull(Model_ID) %>%
      unique() %>%
      strsplit(split = "_") %>%
      unlist()
  }

  # Custom updates also refit every enrolled custom model compatible with this
  # child's mode so it is published beside the saved winner for comparison.
  # Global IDs that win elsewhere keep their winner role per series; local IDs
  # exclude this series' winner. Non-custom updates refit only saved winners.
  comparison_ids <- character()
  if (!is.null(custom_contract)) {
    comparison_ids <- agent_custom_comparison_ids(custom_contract, if (combo == "All-Data") "global" else "local")
    if (combo != "All-Data") comparison_ids <- setdiff(comparison_ids, model_id_list)
  }
  refit_ids <- unique(c(model_id_list, comparison_ids))

  prev_best_model_list <- refit_ids %>%
    stringr::str_replace("--.*$", "") %>%
    unique()

  # get best model recipes from previous run
  prev_best_recipes <- sub(".*--", "", refit_ids) %>%
    unique()

  # get trained models from previous run
  # read the trained models file and filter by model IDs
  trained_models_tbl <- if (!is.null(selected_models$models)) selected_models$models else {
    read_previous_update_models(prev_run_info, combo)
  }
  if (!is.null(trained_models_tbl)) {
    if (!is.data.frame(trained_models_tbl) || !"Model_ID" %in% names(trained_models_tbl)) {
      rlang::abort("Saved selected model fits are missing their component identities.",
        class = "finnts_update_artifact_error")
    }
    trained_models_tbl <- dplyr::filter(trained_models_tbl, Model_ID %in% refit_ids)
  }

  if (is.null(trained_models_tbl)) {
    stop("Error in update_forecast(). No trained models found from previous run for combo: ",
      combo, ". The saved model artifact is missing or unreadable.", call. = FALSE)
  }

  # verify models were found
  if (nrow(trained_models_tbl) == 0) {
    rlang::abort("Error in update_forecast(). No trained models matching the model IDs found in previous run.",
      class = "finnts_update_artifact_error")
  }
  if (length(model_id_list)) {
    missing_models <- setdiff(model_id_list, trained_models_tbl$Model_ID)
    if (length(missing_models) || anyDuplicated(trained_models_tbl$Model_ID)) {
      rlang::abort(paste0("Saved selected model fits are missing or ambiguous: ",
        paste(missing_models, collapse = ", "), ". Restore the original selected fits before updating."),
        class = "finnts_update_artifact_error")
    }
  }
  missing_comparisons <- setdiff(comparison_ids, trained_models_tbl$Model_ID)
  if (length(missing_comparisons)) {
    rlang::abort(paste0("The previous Agent run did not save fits for every enrolled custom model: ",
      paste(missing_comparisons, collapse = ", "), ". Start a new Agent version with iterate_forecast()."),
      class = "finnts_update_artifact_error")
  }

  if (!is.null(custom_contract)) {
    expected <- unique(unlist(lapply(agent_info$custom_agent_update$winners[combo_list], function(row) row$components), use.names = FALSE))
    if (!setequal(model_id_list, expected)) stop("Custom update selected component identities changed.", call. = FALSE)
    prev_best_model_list <- unique(as.character(trained_models_tbl$Model_Name))
  }

  # get external regressor info from previous run
  external_regressors <- adjust_inputs(prev_run_log_tbl$external_regressors)

  if (!is.null(external_regressors)) {
    # check that regressors from previous run are still present in the new run, if any are missing throw an error
    missing_xregs <- setdiff(external_regressors, agent_info$external_regressors)
    if (length(missing_xregs) > 0) {
      stop("Error in update_forecast(). The following external regressors are missing from the new run: ",
        paste(missing_xregs, collapse = ", "), ". Please add them back to the agent inputs.",
        call. = FALSE
      )
    }
  }

  # adjust parallel processing for combos
  if (!is.null(parallel_processing)) {
    if (combo != "All-Data" & parallel_processing == "spark") {
      # turn off parallel processing when running single combo
      parallel_processing <- NULL
      prep_parallel <- NULL
    } else if (combo == "All-Data" & parallel_processing == "spark") {
      # local parallel process instead of spark on global models
      parallel_processing <- NULL
      prep_parallel <- "local_machine"
    } else {
      prep_parallel <- parallel_processing
    }
  } else {
    prep_parallel <- parallel_processing
  }

  # get input data for new run
  if (combo == "All-Data") {
    input_files <- if (!is.null(custom_contract)) {
      vapply(names(agent_info$custom_agent_update$inputs), function(series_hash)
        local_artifact_path(agent_custom_parent_info(agent_info), "input_data", combo = series_hash), character(1))
    } else {
      list_files(
        project_info$storage_object,
        paste0(
          project_info$path, "/input_data/*", hash_data(project_info$project_name), "-",
          hash_data(agent_info$run_id), "-", combo_value, ".", project_info$data_output
        )
      )
    }
    input_data <- read_file(
      run_info = project_info,
      file_list = input_files,
      return_type = "df"
    ) %>%
      adjust_combo_column()
  } else {
    input_data <- read_file(
      run_info = project_info,
      file_list = paste0(
        project_info$path, "/input_data/", hash_data(project_info$project_name), "-",
        hash_data(agent_info$run_id), "-", combo_value, ".", project_info$data_output
      ) %>% fs::path_tidy(),
      return_type = "df"
    ) %>%
      adjust_combo_column()
  }

  # create unique run name
  run_name <- paste0(
    "agent_",
    agent_info$run_id, "_",
    ifelse(combo == "All-Data", hash_data("all"), combo_value),
    if (combo == "All-Data") paste0("_", hash_data(prev_best_run_tbl$best_run_name[1])) else ""
  )

  # create new run
  if (!is.null(custom_contract)) {
    child <- project_info
    child$project_name <- project_name
    child$run_name <- run_name
    prior <- read_selection_file(child, "logs", optional = TRUE)
    if (nrow(prior) && (!identical(prior$custom_agent_contract_id, agent_info$custom_agent_contract_id) ||
      !identical(prior$custom_agent_update_id, agent_info$custom_agent_update_id))) stop("Custom update child provenance changed.", call. = FALSE)
    outputs <- c(local_artifact_path(child, "models", "-single_models", hash_data(combo), "rds"),
      vapply(combo_list, function(series) local_artifact_path(child, "forecasts",
        if (combo == "All-Data") "-global_models" else "-single_models", hash_data(series)), character(1)),
      vapply(combo_list, function(series) local_artifact_path(child, "forecasts", "-average_models", hash_data(series)), character(1)))
    if (length(local_artifact_files(outputs, allow_missing = TRUE))) {
      audit_agent_custom_child(agent_info, child, vapply(combo_list, hash_data, character(1)))
    }
  }
  new_run_info <- set_run_info(
    project_name = project_name,
    run_name = run_name,
    storage_object = project_info$storage_object,
    path = project_info$path,
    data_output = project_info$data_output,
    object_output = project_info$object_output,
    add_unique_id = FALSE
  )

  if (combo != "All-Data") {
    # adjust to prevent unnecessary list_files() calls in spark
    new_run_info$combo <- combo_value
  }

  # clean and prepare data for training
  prep_data(
    run_info = new_run_info,
    input_data = input_data,
    combo_variables = project_info$combo_variables,
    target_variable = "Target",
    date_type = project_info$date_type,
    forecast_horizon = agent_info$forecast_horizon,
    external_regressors = external_regressors,
    hist_start_date = agent_info$hist_start_date,
    hist_end_date = agent_info$hist_end_date,
    combo_cleanup_date = agent_info$combo_cleanup_date,
    fiscal_year_start = project_info$fiscal_year_start,
    clean_missing_values = prev_run_log_tbl$clean_missing_values,
    clean_outliers = prev_run_log_tbl$clean_outliers,
    box_cox = prev_run_log_tbl$box_cox,
    stationary = prev_run_log_tbl$stationary,
    forecast_approach = prev_run_log_tbl$forecast_approach,
    parallel_processing = prep_parallel,
    num_cores = num_cores,
    fourier_periods = NULL,
    lag_periods = adjust_inputs(prev_run_log_tbl$lag_periods, convert_numeric = TRUE),
    rolling_window_periods = adjust_inputs(prev_run_log_tbl$rolling_window_periods, convert_numeric = TRUE),
    recipes_to_run = prev_best_recipes,
    multistep_horizon = prev_run_log_tbl$multistep_horizon
  )

  selection_cache <- new.env(parent = emptyenv())
  if (!is.null(selected_models$hierarchy)) {
    current_hierarchy <- read_selection_hierarchy(new_run_info, selection_cache)
    # Saved choices are matched by node name; stop before fitting when standard
    # parent letters now name different groups.
    check_standard_hierarchy_parents(selected_models$hierarchy, current_hierarchy,
      previous_info = prev_run_info, current_info = new_run_info,
      combo_variables = adjust_inputs(prev_run_log_tbl$combo_variables))
    selected_models <- extend_global_update_selection(selected_models, current_hierarchy)
  }

  if (isTRUE(prev_run_log_tbl$box_cox) || isTRUE(prev_run_log_tbl$stationary)) {
    combo_info_tbl <- read_file(new_run_info,
      file_list = paste0(
        new_run_info$path,
        "/prep_data/", hash_data(new_run_info$project_name), "-", hash_data(new_run_info$run_name),
        "-orig_combo_info.", new_run_info$data_output
      ) %>% fs::path_tidy(),
      return_type = "df",
      character_columns = c("Combo", "Combo_Hash")
    )

    if (combo != "All-Data") {
      combo_info_tbl <- combo_info_tbl %>%
        dplyr::filter(Combo == combo)
    }
  } else {
    combo_info_tbl <- tibble::tibble()
  }

  # prep models and train/test splits
  if (!is.null(custom_contract)) {
    child_log <- read_selection_file(new_run_info, "logs")
    child_log$custom_agent_contract_id <- agent_info$custom_agent_contract_id
    child_log$custom_agent_update_id <- agent_info$custom_agent_update_id
    write_data(child_log, NULL, new_run_info, "log", "logs")
  }
  prep_models(
    run_info = new_run_info,
    back_test_scenarios = agent_info$back_test_scenarios,
    back_test_spacing = agent_info$back_test_spacing,
    models_to_run = prev_best_model_list,
    models_not_to_run = NULL,
    run_ensemble_models = FALSE,
    pca = prev_run_log_tbl$pca,
    num_hyperparameters = as.numeric(prev_run_log_tbl$num_hyperparameters),
    seasonal_period = resolve_previous_seasonal_period(
      prev_run_log_tbl$seasonal_period,
      project_info$date_type
    ),
    seed = seed,
    custom_models = if (!is.null(custom_contract)) {
      selected_custom <- intersect(prev_best_model_list, names(custom_contract$envelopes))
      if (length(selected_custom)) custom_contract$envelopes[selected_custom] else NULL
    } else NULL
  )

  if (!is.null(custom_contract)) {
    new_run_info$custom_agent_run <- custom_run_load(new_run_info, read_selection_file(new_run_info, "logs"))
  }
  prepped_model_tbl <- get_prepped_models(new_run_info)

  model_train_test_tbl <- prepped_model_tbl %>%
    dplyr::filter(Type == "Train_Test_Splits") %>%
    dplyr::select(Data) %>%
    tidyr::unnest(Data)

  model_hyperparameter_tbl <- prepped_model_tbl %>%
    dplyr::filter(Type == "Model_Hyperparameters") %>%
    dplyr::select(Data) %>%
    tidyr::unnest(Data)

  rm(prepped_model_tbl)

  if (resume_update_result(agent_info, new_run_info, combo_list, combo == "All-Data",
    model_train_test_tbl, model_id_list, prev_run_log_tbl$forecast_approach,
    paste(prev_best_recipes, collapse = "---"), selected_models$selected_ids, selected_models$hierarchy,
    allow_selection_recovery = !is.null(selected_models$hierarchy), comparison_ids = comparison_ids)) {
    return(list(status = "done", quality_rejected_combos = character()))
  }

  # refit each model on previously selected hyperparameters
  cli::cli_progress_step("Refitting Models with Previously Selected Hyperparameters")

  final_model_tbl <- fit_models(
    run_info = new_run_info,
    combo = combo,
    combo_info_tbl = combo_info_tbl,
    trained_models_tbl = trained_models_tbl,
    model_train_test_tbl = model_train_test_tbl,
    model_hyperparameter_tbl = model_hyperparameter_tbl,
    prev_run_log_tbl = prev_run_log_tbl,
    forecast_horizon = agent_info$forecast_horizon,
    retune_hyperparameters = FALSE,
    num_cores = num_cores,
    inner_parallel = inner_parallel,
    seed = seed
  )

  # get forecast and calculate wmape
  final_fcst_tbl <- final_model_tbl %>%
    adjust_forecast(
      run_info = new_run_info,
      forecast_approach = prev_run_log_tbl$forecast_approach,
      negative_forecast = prev_run_log_tbl$negative_forecast,
      selected_models = selected_models,
      comparison_ids = comparison_ids
    )

  selection_log <- read_selection_file(new_run_info, "logs")
  selection_log$negative_forecast <- prev_run_log_tbl$negative_forecast
  # Hierarchical globals can recover per source from the refitted pool. Local
  # reuse retains its original strict acceptance and default-recovery boundary.
  assessment <- assess_update_forecasts(
    final_fcst_tbl, new_run_info, selection_log, model_train_test_tbl,
    expected_components = if (is.null(selected_models)) model_id_list else selected_models$components,
    cache = selection_cache, combos = combo_list, previous_hierarchy = selected_models$hierarchy,
    recover_global = !is.null(selected_models$hierarchy),
    max_model_average = if (isTRUE(prev_run_log_tbl$average_models)) prev_run_log_tbl$max_model_average else 1L,
    comparison_ids = comparison_ids
  )
  quality_rejected <- assessment$quality_rejected_combos
  final_fcst_tbl <- assessment$forecasts
  if (nrow(final_fcst_tbl) == 0) return(list(status = if (combo == "All-Data") {
    "Global forecast quality rejected"
  } else "Local forecast quality rejected", quality_rejected_combos = quality_rejected))

  final_wmape <- final_fcst_tbl %>%
    dplyr::filter(Combo %in% combo_list) %>%
    calc_wmape()

  # retune hyperparameters if +10% worse than previous best
  if (!is.na(final_wmape) && !is.na(prev_best_wmape) && final_wmape > (prev_best_wmape * 1.1) &&
    (is.null(custom_contract) || any(!trained_models_tbl$Model_Name %in% names(custom_contract$envelopes)))) {
    cli::cli_progress_step("Retuning Model Hyperparameters")

    if (!is.null(custom_contract)) new_run_info$custom_fixed_results <- final_model_tbl[
      final_model_tbl$Model_Name %in% names(custom_contract$envelopes), , drop = FALSE]
    rm(final_model_tbl)
    rm(final_fcst_tbl)
    rm(final_wmape)

    final_model_tbl <- fit_models(
      run_info = new_run_info,
      combo = combo,
      combo_info_tbl = combo_info_tbl,
      trained_models_tbl = trained_models_tbl,
      model_train_test_tbl = model_train_test_tbl,
      model_hyperparameter_tbl = model_hyperparameter_tbl,
      prev_run_log_tbl = prev_run_log_tbl,
      forecast_horizon = agent_info$forecast_horizon,
      retune_hyperparameters = TRUE,
      num_cores = num_cores,
      inner_parallel = inner_parallel,
      seed = seed
    )

    final_fcst_tbl <- final_model_tbl %>%
      adjust_forecast(
        run_info = new_run_info,
        forecast_approach = prev_run_log_tbl$forecast_approach,
        negative_forecast = prev_run_log_tbl$negative_forecast,
        selected_models = selected_models,
        comparison_ids = comparison_ids
      )

    # Retuning created a new path, so the first acceptance result cannot be reused.
    assessment <- assess_update_forecasts(
      final_fcst_tbl, new_run_info, selection_log, model_train_test_tbl,
      expected_components = if (is.null(selected_models)) model_id_list else selected_models$components,
      cache = selection_cache, combos = combo_list, previous_hierarchy = selected_models$hierarchy,
      recover_global = !is.null(selected_models$hierarchy),
      max_model_average = if (isTRUE(prev_run_log_tbl$average_models)) prev_run_log_tbl$max_model_average else 1L,
      comparison_ids = comparison_ids
    )
    quality_rejected <- unique(c(quality_rejected, assessment$quality_rejected_combos))
    final_fcst_tbl <- assessment$forecasts
    keep_hashes <- vapply(as.character(final_fcst_tbl$Combo), hash_data, character(1), USE.NAMES = FALSE)
    final_fcst_tbl <- final_fcst_tbl[!keep_hashes %in% quality_rejected, , drop = FALSE]
    if (nrow(final_fcst_tbl) == 0) return(list(status = if (combo == "All-Data") {
      "Global forecast quality rejected"
    } else "Local forecast quality rejected", quality_rejected_combos = quality_rejected))

    final_wmape <- final_fcst_tbl %>%
      dplyr::filter(Combo %in% combo_list) %>%
      calc_wmape()
  }

  # finalize results
  final_fcst_tbl <- final_fcst_tbl %>%
    create_prediction_intervals(model_train_test_tbl)

  final_model_tbl <- final_model_tbl %>%
    tidyr::unite(col = "Model_ID", c("Model_Name", "Model_Type", "Recipe_ID"), sep = "--", remove = FALSE) %>%
    dplyr::select(Combo_ID, Model_ID, Model_Name, Model_Type, Recipe_ID, Model_Fit)
  final_model_tbl <- custom_run_model_ids(final_model_tbl, new_run_info$custom_agent_run)

  # write final outputs
  cli::cli_progress_step("Logging Forecast Results")

  combo_id <- unique(final_model_tbl$Combo_ID)

  write_data(
    x = final_model_tbl,
    combo = combo_id,
    run_info = new_run_info,
    output_type = "object",
    folder = "models",
    suffix = "-single_models"
  )

  # filter to relevant combos for global models
  if (combo == "All-Data") {
    write_fcst_tbl <- final_fcst_tbl %>%
      dplyr::filter(Combo %in% combo_list)
  } else {
    write_fcst_tbl <- final_fcst_tbl
  }
  completed_fcst_tbl <- write_fcst_tbl %>%
    convert_weekly_to_daily(project_info$date_type, prev_run_log_tbl$weekly_to_daily)

  if (combo == "All-Data" & prev_run_log_tbl$forecast_approach != "bottoms_up") {
    for (source_combo in unique(assessment$source_forecasts$Combo)) {
      source_rows <- assessment$source_forecasts[assessment$source_forecasts$Combo == source_combo, , drop = FALSE] %>%
        create_prediction_intervals(model_train_test_tbl) %>%
        convert_weekly_to_daily(project_info$date_type, prev_run_log_tbl$weekly_to_daily)
      write_data(source_rows[source_rows$Recipe_ID != "simple_average", ], combo = source_combo,
        run_info = new_run_info, output_type = "data", folder = "forecasts", suffix = "-global_models")
      write_data(source_rows[source_rows$Recipe_ID == "simple_average", ], combo = source_combo,
        run_info = new_run_info, output_type = "data", folder = "forecasts", suffix = "-average_models")
    }
    write_data(
      x = completed_fcst_tbl,
      combo = "Best-Model",
      run_info = new_run_info,
      output_type = "data",
      folder = "forecasts",
      suffix = "-reconciled"
    )
  } else if (combo == "All-Data") {
    # bottoms_up global: write per-combo forecast files
    for (combo_name in unique(completed_fcst_tbl$Combo)) {
      combo_fcst <- completed_fcst_tbl %>%
        dplyr::filter(Combo == combo_name)

      write_data(
        x = combo_fcst %>%
          dplyr::filter(Recipe_ID != "simple_average"),
        combo = combo_name,
        run_info = new_run_info,
        output_type = "data",
        folder = "forecasts",
        suffix = "-global_models"
      )

      write_data(
        x = combo_fcst %>%
          dplyr::filter(Recipe_ID == "simple_average"),
        combo = combo_name,
        run_info = new_run_info,
        output_type = "data",
        folder = "forecasts",
        suffix = "-average_models"
      )
    }
  } else {
    # local models: write single models per combo
    write_data(
      x = completed_fcst_tbl %>%
        dplyr::filter(Recipe_ID != "simple_average"),
      combo = combo_id,
      run_info = new_run_info,
      output_type = "data",
      folder = "forecasts",
      suffix = "-single_models"
    )

    write_data(
      x = completed_fcst_tbl %>%
        dplyr::filter(Recipe_ID == "simple_average"),
      combo = combo_id,
      run_info = new_run_info,
      output_type = "data",
      folder = "forecasts",
      suffix = "-average_models"
    )
  }

  # log run
  log_wmape <- final_fcst_tbl %>%
    dplyr::mutate(Combo = "Placeholder") %>% # calc wmape for a single combo or all combos
    calc_wmape()

  new_log_tbl <- get_run_info(
    project_name = project_name,
    run_name = new_run_info$run_name,
    storage_object = project_info$storage_object,
    path = project_info$path
  ) %>%
    dplyr::mutate(
      run_global_models = ifelse(combo == "All-Data", TRUE, FALSE),
      run_local_models = ifelse(combo != "All-Data", TRUE, FALSE),
      global_model_recipes = prev_run_log_tbl$global_model_recipes,
      feature_selection = prev_run_log_tbl$feature_selection,
      seed = seed,
      negative_forecast = prev_run_log_tbl$negative_forecast,
      weekly_to_daily = prev_run_log_tbl$weekly_to_daily,
      inner_parallel = inner_parallel,
      average_models = prev_run_log_tbl$average_models | any(lengths(selected_models$components) > 1L),
      max_model_average = if (is.null(selected_models)) prev_run_log_tbl$max_model_average else {
        max(prev_run_log_tbl$max_model_average, lengths(selected_models$components), na.rm = TRUE)
      },
      weighted_mape = log_wmape
    )

  source_selected_ids <- NULL
  if (!is.null(assessment$source_selections)) {
    source_selected_ids <- vapply(assessment$source_selections, function(selection) selection$selected_id, character(1))
  }

  write_data(
    x = new_log_tbl,
    combo = NULL,
    run_info = new_run_info,
    output_type = "log",
    folder = "logs",
    suffix = NULL
  )

  # validate that all outputs can be loaded before logging best run
  accepted_selections <- assessment$selections[unique(final_fcst_tbl$Combo)]
  new_run_info$forecast_selection <- list(selections = accepted_selections,
    source_selections = assessment$source_selections, rejected_combos = character())
  new_run_info$selection_combos <- names(accepted_selections)
  saved_update <- NULL
  if (combo == "All-Data" && prev_run_log_tbl$forecast_approach != "bottoms_up") {
    saved_update <- read_update_result(new_run_info, combo_list, TRUE,
      agent_info$forecast_horizon, prev_run_log_tbl$forecast_approach,
      model_train_test_tbl, paste(prev_best_recipes, collapse = "---"), source_selected_ids)
    if (is.null(saved_update)) {
      rlang::abort("Cannot log an incomplete global update: restore the selected source forecasts and fitted models.",
        class = "finnts_update_artifact_error")
    }
  }
  validate_run_outputs(
    run_info = new_run_info,
    combo = if (combo == "All-Data") NULL else hash_data(combo),
    saved_update = saved_update
  )

  # Model-pool metrics describe the saved winner only, so comparisons are excluded.
  metric_fcst_tbl <- completed_fcst_tbl[!update_comparison_rows(completed_fcst_tbl, comparison_ids), , drop = FALSE] %>%
    dplyr::left_join(model_train_test_tbl[, c("Train_Test_ID", "Run_Type")], by = "Train_Test_ID")
  final_log_results <- log_best_run(
    agent_info = agent_info,
    run_info = new_run_info,
    weighted_mape = calculate_fcst_metrics(new_run_info, metric_fcst_tbl, aggregate_wmape = log_wmape),
    check_best_run = FALSE,
    combo = if (combo == "All-Data") {
      NULL
    } else {
      hash_data(combo)
    }
  )
  if (combo == "All-Data" && prev_run_log_tbl$forecast_approach != "bottoms_up") {
    validate_global_update_publication(final_log_results, combo_list)
  }

  cli::cli_progress_done("Update Forecast Complete for {combo}")

  return(list(status = "done", quality_rejected_combos = quality_rejected))
}

# Evaluate one fitting/resampling call after artifact and workflow validation.
# Only built-in, non-provider numerical execution may enter default recovery.
# Custom source, missing packages and typed artifact failures retain their cause.
update_model_execution <- function(expression, model, recoverable) {
  tryCatch(force(expression), error = function(error) {
    if (!recoverable || inherits(error, c("finnts_update_artifact_error", "packageNotFoundError"))) stop(error)
    rlang::abort(paste0("Model '", model, "' update execution failed: ", conditionMessage(error)),
      class = unique(c("finnts_update_model_error", class(error))), parent = error)
  })
}

#' Fit models based on previous run information and hyperparameters
#'
#' This function fits models based on the provided run information, combo, and previous run log. It handles model adjustments, feature selection, and hyperparameter tuning if necessary.
#' With `run_info$custom_agent_run`, approved custom specs and unprepped recipes
#' must match exactly. Missing predictors and incomplete fold predictions error;
#' no predictor substitution, parameter tuning or source regeneration occurs.
#' `custom_fixed_results` reuses the first custom fit during mixed built-in retuning.
#' Recoverable built-in execution errors retain a typed cause for default recovery;
#' custom source, provider, configuration and artifact errors remain hard.
#' A built-in model that fails on every back-test split raises tune's first error
#' note, untyped as before, instead of a missing `.pred` column error.
#' Retuning a built-in model without hyperparameters only checks, through
#' `check_untuned_validation()`, that it fits a validation split. Tuning and
#' back-test fits compute RMSE only and skip multistep xgboost's training-set
#' evaluation; the returned fits and forecasts are unchanged. Global models
#' tune one validation split per task (`tune_parallel_over()`), as in
#' `train_models()`. Multistep spec updates (new horizon, selected features)
#' keep only the values they name (`rebind_captured_frames()`), so refit and
#' tuned workflows do not carry this function's recipe data.
#'
#' @param run_info A list containing run information including project name, run name, storage object, path, data output, and object output.
#' @param combo A string indicating the combo type (e.g., "All-Data" or specific combo).
#' @param combo_info_tbl A data frame containing information about the combo, including any necessary adjustments for column types.
#' @param trained_models_tbl A data frame containing the trained models to be fitted.
#' @param model_train_test_tbl A data frame containing the train-test split information for the models.
#' @param model_hyperparameter_tbl A data frame containing the hyperparameters for the models.
#' @param prev_run_log_tbl A data frame containing the previous run log information, including multistep horizon and forecast horizon.
#' @param forecast_horizon An integer indicating the forecast horizon to be used for the models.
#' @param retune_hyperparameters A boolean indicating whether to retune hyperparameters if the initial fit does not meet performance criteria.
#' @param num_cores An integer indicating the number of cores to be used for parallel processing.
#' @param inner_parallel A boolean indicating whether to use inner parallel processing.
#' @param seed An integer seed for reproducibility.
#'
#' @return A data frame containing the fitted models with their respective model IDs, names, types, recipes, and fitted model objects.
#' @details Temporal custom workflows evaluate complete horizons using existing
#'   predictor rows, then discard unrequested predictions before scoring. Analysis
#'   rows, target isolation, selected components and exact source identity remain.
#'   Raw C1 custom data is never transformed, so stationary and Box-Cox reversal
#'   apply only to built-in recipes, matching train_models().
#'   A series' prepared recipes are read with the same text columns training
#'   uses ([prep_data_character_columns()]), so numeric-looking series names
#'   keep their identity and refits are saved under the names later steps read.
#'   Reconstructed historical-driver workflows retain their prediction dispatch
#'   in the returned fitted objects, including after serialization.
#' @noRd
fit_models <- function(run_info,
                       combo,
                       combo_info_tbl,
                       trained_models_tbl,
                       model_train_test_tbl,
                       model_hyperparameter_tbl,
                       prev_run_log_tbl,
                       forecast_horizon,
                       retune_hyperparameters,
                       num_cores,
                       inner_parallel,
                       seed = 123) {
  custom <- run_info$custom_agent_run
  # get recipe info
  if ("R1" %in% unique(trained_models_tbl$Recipe_ID)) {
    if (combo == "All-Data") {
      r1_tbl <- get_prepped_data(
        run_info = run_info,
        recipe = "R1"
      ) %>%
        adjust_combo_column()
    } else {
      r1_tbl <- read_file(
        run_info = run_info,
        file_list = paste0(
          run_info$path, "/prep_data/",
          hash_data(run_info$project_name), "-",
          hash_data(run_info$run_name), "-",
          hash_data(combo), "-R1.",
          run_info$data_output
        ) %>% fs::path_tidy(),
        return_type = "df",
        character_columns = prep_data_character_columns("R1")
      ) %>%
        adjust_combo_column()
    }
  }

  if ("R2" %in% unique(trained_models_tbl$Recipe_ID)) {
    r2_tbl <- read_file(
      run_info = run_info,
      file_list = paste0(
        run_info$path, "/prep_data/",
        hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name), "-",
        hash_data(combo), "-R2.",
        run_info$data_output
      ) %>% fs::path_tidy(),
      return_type = "df",
      character_columns = prep_data_character_columns("R2")
    ) %>%
      adjust_combo_column()
  }

  # custom winners refit on their raw C1 recipe
  if ("C1" %in% unique(trained_models_tbl$Recipe_ID)) {
    c1_tbl <- if (combo == "All-Data") {
      get_prepped_data(run_info = run_info, recipe = "C1")
    } else {
      read_file(
        run_info = run_info,
        file_list = local_artifact_path(run_info, "prep_data", "-C1", hash_data(combo)),
        return_type = "df",
        character_columns = prep_data_character_columns("C1", custom_run_character_columns(custom))
      )
    }
    c1_tbl <- adjust_combo_column(c1_tbl)
  }

  # train each model
  par_info <- par_start(
    run_info = run_info,
    parallel_processing = if (inner_parallel) {
      "local_machine"
    } else {
      NULL
    },
    num_cores = num_cores,
    task_length = inner_task_count(
      if (isTRUE(retune_hyperparameters)) model_hyperparameter_tbl else NULL,
      model_train_test_tbl,
      parallel_over = tune_parallel_over(combo)
    ),
    inner = TRUE
  )
  par_end_on_exit(par_info$cl)

  inner_cl <- par_info$cl
  inner_packages <- par_info$packages

  trained_models_tbl <- trained_models_tbl %>%
    dplyr::arrange(!(Model_Name %in% names(custom$pool$custom)))
  model_results <- foreach::foreach(
    model_run = trained_models_tbl %>%
      dplyr::group_split(dplyr::row_number(), .keep = FALSE),
    .errorhandling = "pass",
    .verbose = FALSE,
    .inorder = FALSE,
    .multicombine = TRUE,
    .noexport = NULL
  ) %do% {
    # get initial run info
    model <- model_run %>%
      dplyr::pull(Model_Name)

    data_prep_recipe <- model_run %>%
      dplyr::pull(Recipe_ID)

    prep_data <- switch(data_prep_recipe,
      "R1" = r1_tbl,
      "R2" = r2_tbl,
      "C1" = c1_tbl
    )

    workflow <- model_run$Model_Fit[[1]]
    is_custom <- !is.null(custom) && model %in% names(custom$pool$custom)
    recoverable <- !is_custom && !model %in% list_foundation_models()
    if (is_custom && retune_hyperparameters && !is.null(run_info$custom_fixed_results)) {
      fixed <- run_info$custom_fixed_results[run_info$custom_fixed_results$Model_Name == model, , drop = FALSE]
      if (nrow(fixed) != 1L) stop("Custom fixed replay results are missing or ambiguous.", call. = FALSE)
      return(fixed)
    }
    if (is_custom) {
      validate_agent_custom_update_workflows(model_run, custom, as.numeric(prev_run_log_tbl$forecast_horizon))
      predecessor_custom <- custom
      predecessor_custom$manifest$context$forecast_horizon <- as.numeric(prev_run_log_tbl$forecast_horizon)
      custom_run_membership(model_run, predecessor_custom,
        custom_run_candidates(predecessor_custom, combo != "All-Data", combo == "All-Data"))
      custom_run_predictors(custom$pool$custom[[model]], prep_data)
      cutoff <- max(model_train_test_tbl$Train_End)
      if (any(!is.finite(prep_data$Target[prep_data$Date <= cutoff]))) stop("Custom update requires finite historical targets.", call. = FALSE)
    }

    # convert trained workflow to empty workflow to prevent memory issues
    workflow_recipe <- workflows::extract_recipe(workflow, estimated = FALSE) # unprepped
    workflow_spec <- workflows::extract_spec_parsnip(workflow) # model spec
    if (is_custom) {
      # Authenticate the predecessor above, then construct the current workflow.
      # Never carry a fitted state or its old horizon into the new fit.
      workflow <- custom_model_workflow(custom$pool$custom[[model]], workflow_recipe,
        model_type = model_run$Model_Type[[1]], recipe_id = "C1",
        date_type = custom$manifest$context$date_type, forecast_horizon = as.numeric(forecast_horizon),
        target_scale = "original", allow_code = TRUE)
    } else {
      workflow <- workflows::workflow() %>%
        workflows::add_recipe(workflow_recipe) %>%
        workflows::add_model(workflow_spec)
    }

    # adjust models based on data
    if (nrow(prep_data) > 500 & model == "xgboost") {
      # update xgboost model to use 'hist' tree method to speed up training
      workflow <- workflows::update_model(
        workflow,
        workflows::extract_spec_parsnip(workflow) %>%
          parsnip::set_args(tree_method = "hist")
      )
    }

    if (combo == "All-Data" && !is_custom) {
      # adjust column types to match original data
      prep_data <- adjust_column_types(
        prep_data,
        workflows::extract_recipe(workflow, estimated = FALSE)
      )
    }

    # adjust workflow if forecast horizon changes for multistep model
    workflow_spec <- workflows::extract_spec_parsnip(workflow)
    is_multistep_spec <- any(grepl("_multistep", class(workflow_spec)))
    if (isTRUE(prev_run_log_tbl$multistep_horizon) & data_prep_recipe == "R1" & is_multistep_spec & !is.na(prev_run_log_tbl$forecast_horizon) & as.numeric(prev_run_log_tbl$forecast_horizon) != forecast_horizon) {
      # update() binds these arguments to this frame, whose parent holds the recipe data
      updated_model_spec <- workflow_spec %>%
        update(
          forecast_horizon = forecast_horizon,
          lag_periods = get_lag_periods(
            lag_periods = adjust_inputs(prev_run_log_tbl$lag_periods, convert_numeric = TRUE),
            date_type = prev_run_log_tbl$date_type,
            forecast_horizon = forecast_horizon,
            multistep_horizon = TRUE
          )
        ) %>%
        rebind_captured_frames()

      workflow <- workflows::update_model(workflow, updated_model_spec)
    }

    # handle missing features or updating features based on changes in forecast horizon
    workflow_cols <- workflow %>%
      workflows::extract_recipe(estimated = FALSE) %>%
      summary() %>%
      dplyr::pull(variable)

    if ("Target_Original" %in% colnames(prep_data)) {
      missing_cols <- setdiff(workflow_cols, colnames(prep_data %>% dplyr::select(-Target_Original)))
    } else {
      missing_cols <- setdiff(workflow_cols, colnames(prep_data))
    }

    if (length(missing_cols) > 0 ||
      (!is.na(prev_run_log_tbl$forecast_horizon) & as.numeric(prev_run_log_tbl$forecast_horizon) != forecast_horizon & model %in% list_multistep_models())) {
      if (is_custom) stop("Custom update cannot replace missing recipe predictors.", call. = FALSE)
      if (isTRUE(prev_run_log_tbl$feature_selection)) {
        fs_list <- prep_data %>%
          run_feature_selection(
            run_info = run_info,
            train_test_data = model_train_test_tbl,
            parallel_processing = if (inner_parallel) {
              "local_machine"
            } else {
              NULL
            },
            num_cores = num_cores,
            date_type = prev_run_log_tbl$date_type,
            fast = FALSE,
            forecast_horizon = forecast_horizon,
            external_regressors = adjust_inputs(prev_run_log_tbl$external_regressors),
            multistep_horizon = prev_run_log_tbl$multistep_horizon,
            lag_periods = adjust_inputs(prev_run_log_tbl$lag_periods, convert_numeric = TRUE)
          )

        updated_model_spec <- workflow %>%
          workflows::extract_spec_parsnip()
      } else {
        if ("Target_Original" %in% colnames(prep_data)) {
          fs_list <- prep_data %>%
            dplyr::select(-Target, -Target_Original) %>%
            colnames()
        } else {
          fs_list <- prep_data %>%
            dplyr::select(-Target) %>%
            colnames()
        }

        updated_model_spec <- workflow %>%
          workflows::extract_spec_parsnip()
      }

      is_multistep_spec <- any(grepl("_multistep", class(updated_model_spec)))
      if (isTRUE(prev_run_log_tbl$feature_selection) & is_multistep_spec) {
        # update() binds selected_features to this loop's frame, which holds prep_data
        updated_model_spec <- updated_model_spec %>%
          update(selected_features = fs_list) %>%
          rebind_captured_frames()
      } else if (is_multistep_spec) {
        updated_model_spec <- updated_model_spec %>%
          update(selected_features = NULL)
      }

      if (isTRUE(prev_run_log_tbl$multistep_horizon) & data_prep_recipe == "R1" & is_multistep_spec) {
        final_features_list <- unique(unlist(fs_list, use.names = FALSE))
        final_features_list <- (unique(c(final_features_list, "Date", "Date_index.num")))

        updated_recipe <- workflow %>%
          workflows::extract_recipe(estimated = FALSE) %>%
          recipes::update_role(tidyselect::any_of(final_features_list), new_role = "predictor") %>%
          recipes::update_role(-tidyselect::any_of(c(final_features_list, "Target")), new_role = "ignore") %>%
          base::suppressWarnings()

        workflow <- workflow %>%
          workflows::update_model(updated_model_spec) %>%
          workflows::update_recipe(updated_recipe)
      } else {
        if (isTRUE(prev_run_log_tbl$feature_selection) & isTRUE(prev_run_log_tbl$multistep_horizon)) {
          final_features_list <- fs_list[[paste0("model_lag_", as.numeric(prev_run_log_tbl$forecast_horizon))]]
          final_features_list <- (unique(c(final_features_list, "Date", "Date_index.num")))
        } else {
          final_features_list <- unique(c(unlist(fs_list, use.names = FALSE), "Date", "Date_index.num"))
        }

        updated_recipe <- workflow %>%
          workflows::extract_recipe(estimated = FALSE) %>%
          recipes::update_role(tidyselect::any_of(final_features_list), new_role = "predictor") %>%
          recipes::update_role(-tidyselect::any_of(c(final_features_list, "Target")), new_role = "ignore") %>%
          base::suppressWarnings()

        workflow <- workflow %>%
          workflows::update_recipe(updated_recipe)
      }

      # add missing columns as NA values to prep_data table, which will be ignored by the recipe
      for (col in missing_cols) {
        prep_data[[col]] <- NA_real_
      }
    }

    hyperparameters <- model_hyperparameter_tbl %>%
      dplyr::filter(
        Model == model,
        Recipe == data_prep_recipe
      ) %>%
      dplyr::select(Hyperparameter_Combo, Hyperparameters) %>%
      tidyr::unnest(Hyperparameters)

    # C1 data is never transformed, so custom rows skip stationary/Box-Cox undo steps
    transformed_recipe <- data_prep_recipe != "C1"

    if (transformed_recipe && isTRUE(prev_run_log_tbl$stationary) &
      (!(model %in% list_multivariate_models()) || model %in% list_foundation_models())) {
      # undifference the data for a univariate model or foundation model
      hist_end_date <- model_train_test_tbl %>%
        dplyr::slice(1) %>%
        dplyr::pull(Train_End)

      if (combo == "All-Data") {
        prep_data <- prep_data %>%
          dplyr::group_by(Combo) %>%
          dplyr::group_modify(function(.x, .y) {
            combo_diff_tbl <- combo_info_tbl %>%
              dplyr::filter(Combo == .y$Combo) %>%
              dplyr::slice(1)
            .x %>% undifference_recipe(combo_diff_tbl, hist_end_date)
          }) %>%
          dplyr::ungroup()
      } else {
        prep_data <- prep_data %>%
          undifference_recipe(
            combo_info_tbl,
            hist_end_date
          )
      }
    }

    # clamp negative Target values for models that require non-negative data
    prep_data <- clamp_negative_target(prep_data, model)

    # tune hyperparameters
    validation_splits <- model_train_test_tbl %>% dplyr::filter(Run_Type == "Validation")
    if (retune_hyperparameters && !is_custom && !has_tuning_parameters(workflow) && nrow(validation_splits) > 0) {
      set.seed(seed)

      update_model_execution(check_untuned_validation(
        discarded_fit_workflow(workflow), prep_data, validation_splits, model,
        c(inner_packages, "finnts")
      ), model, recoverable)

      hyperparameter_id <- 1
      finalized_workflow <- workflow
    } else if (retune_hyperparameters && !is_custom) {
      set.seed(seed)

      tune_results <- update_model_execution(tune::tune_grid(
        object = discarded_fit_workflow(workflow),
        resamples = create_splits(prep_data, validation_splits),
        grid = hyperparameters %>% dplyr::select(-Hyperparameter_Combo),
        metrics = model_tuning_metrics(),
        control = tune::control_grid(
          allow_par = inner_parallel,
          pkgs = c(inner_packages, "finnts"),
          parallel_over = tune_parallel_over(combo)
        )
      ), model, recoverable) %>%
        base::suppressMessages() %>%
        base::suppressWarnings()

      best_param <- update_model_execution(select_best_rmse(tune_results, model),
        model, recoverable)

      if (length(colnames(best_param)) == 1) {
        hyperparameter_id <- 1
      } else {
        hyperparameter_id <- hyperparameters %>%
          dplyr::inner_join(best_param) %>%
          dplyr::select(Hyperparameter_Combo) %>%
          dplyr::pull() %>%
          base::suppressMessages()
      }

      finalized_workflow <- tune::finalize_workflow(workflow, best_param)
    } else {
      hyperparameter_id <- 1
      finalized_workflow <- workflow
    }

    # fit model on entire input data
    set.seed(seed)

    wflow_fit <- update_model_execution(
      generics::fit(finalized_workflow, prep_data %>% tidyr::drop_na(Target)),
      model, recoverable) %>%
      base::suppressMessages()

    # refit on all train test splits
    set.seed(seed)

    refit_tbl <- if (is_custom) {
      custom_run_fit_resamples(finalized_workflow, prep_data,
        create_splits(prep_data, model_train_test_tbl),
        tune::control_resamples(allow_par = inner_parallel, save_pred = TRUE,
          pkgs = c(inner_packages, "finnts"), parallel_over = "everything")) %>%
        base::suppressMessages() %>% base::suppressWarnings()
    } else update_model_execution(tune::fit_resamples(
      object = discarded_fit_workflow(finalized_workflow),
      resamples = create_splits(prep_data, model_train_test_tbl),
      metrics = model_tuning_metrics(),
      control = tune::control_resamples(
        allow_par = inner_parallel,
        save_pred = TRUE,
        pkgs = c(inner_packages, "finnts"),
        parallel_over = "everything"
      )
    ), model, recoverable) %>%
      base::suppressMessages() %>%
      base::suppressWarnings() %>%
      # outside update_model_execution(), so a model that failed every split
      # keeps its untyped error flow; only the message names the cause
      collect_resample_predictions(model)

    if (is_custom) custom_run_check_predictions(refit_tbl, prep_data, create_splits(prep_data, model_train_test_tbl))

    # finalize forecast
    final_fcst <- refit_tbl %>%
      dplyr::rename(
        Forecast = .pred,
        Train_Test_ID = id
      ) %>%
      dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
      dplyr::left_join(
        prep_data %>%
          dplyr::mutate(.row = dplyr::row_number()) %>%
          dplyr::select(Combo, Date, .row),
        by = ".row"
      ) %>%
      dplyr::mutate(Hyperparameter_ID = hyperparameter_id) %>%
      dplyr::select(-.row, -.config) %>%
      dplyr::left_join(
        model_train_test_tbl %>%
          dplyr::select(Train_Test_ID, Run_Type),
        by = "Train_Test_ID"
      )

    # check for future forecast
    if (as.numeric(min(unique(final_fcst$Train_Test_ID))) != 1) {
      stop("model is missing future forecast")
    }

    # undo differencing transformation
    if (transformed_recipe && isTRUE(prev_run_log_tbl$stationary) & model %in% list_multivariate_models() & !(model %in% list_foundation_models())) {
      if (combo == "All-Data") {
        final_fcst <- undifference_global_forecast(final_fcst, prep_data, combo_info_tbl)
      } else {
        final_fcst <- final_fcst %>%
          undifference_forecast(
            prep_data,
            combo_info_tbl
          )
      }
    }

    # undo box-cox transformation
    if (transformed_recipe && isTRUE(prev_run_log_tbl$box_cox)) {
      if (combo == "All-Data") {
        final_fcst <- final_fcst %>%
          dplyr::group_by(Combo) %>%
          dplyr::group_split() %>%
          purrr::map(function(x) {
            combo <- unique(x$Combo)

            lambda <- combo_info_tbl %>%
              dplyr::filter(Combo == combo) %>%
              dplyr::select(Box_Cox_Lambda) %>%
              dplyr::pull(Box_Cox_Lambda)

            if (!is.na(lambda)) {
              final_fcst_return <- x %>%
                dplyr::mutate(
                  Forecast = timetk::box_cox_inv_vec(Forecast, lambda = lambda),
                  Target = timetk::box_cox_inv_vec(Target, lambda = lambda)
                )
              if ("Target_Original" %in% colnames(x)) {
                final_fcst_return <- final_fcst_return %>%
                  dplyr::mutate(
                    Target_Original = timetk::box_cox_inv_vec(Target_Original, lambda = lambda)
                  )
              }
            } else {
              final_fcst_return <- x
            }

            return(final_fcst_return)
          }) %>%
          dplyr::bind_rows()
      } else {
        lambda <- combo_info_tbl$Box_Cox_Lambda

        if (!is.na(lambda)) {
          final_fcst <- final_fcst %>%
            dplyr::mutate(
              Forecast = timetk::box_cox_inv_vec(Forecast, lambda = lambda),
              Target = timetk::box_cox_inv_vec(Target, lambda = lambda)
            )
        }
        if ("Target_Original" %in% colnames(final_fcst)) {
          final_fcst <- final_fcst %>%
            dplyr::mutate(
              Target_Original = timetk::box_cox_inv_vec(Target_Original, lambda = lambda)
            )
        }
      }
    }

    # negative forecast adjustment
    final_fcst <- final_fcst %>%
      negative_fcst_adj(prev_run_log_tbl$negative_forecast)

    # return the forecast
    combo_id <- ifelse(combo == "All-Data", "All-Data", unique(final_fcst$Combo))

    final_return_tbl <- tibble::tibble(
      Combo_ID = combo_id,
      Model_Name = model,
      Model_Type = ifelse(combo_id == "All-Data", "global", "local"),
      Recipe_ID = data_prep_recipe,
      Forecast_Tbl = list(final_fcst),
      Model_Fit = list(wflow_fit)
    )

    return(final_return_tbl)
  }

  par_end(inner_cl)
  try(doParallel::stopImplicitCluster(), silent = TRUE)
  foreach::registerDoSEQ()

  failures <- Filter(function(result) inherits(result, "condition"), model_results)
  if (length(failures)) stop(failures[[1]])
  model_tbl <- dplyr::bind_rows(model_results)

  # ensure at least one model ran successfully
  if (is.null(model_tbl)) {
    stop("All models failed to train")
  }

  return(model_tbl)
}

# Assemble one named equal-weight average from component rows on native keys.
# The caller screens component completeness before accepting the result; this
# helper only assembles rows, preserving the supplied component order in the ID.
# It performs no storage or selection and retains validation-scenario rows.
average_update_forecasts <- function(rows, components) {
  rows[rows$Model_ID %in% components, , drop = FALSE] %>%
    dplyr::group_by(Combo_ID, Combo, Run_Type, Train_Test_ID, Date) %>%
    dplyr::summarise(Forecast = mean(Forecast), Target = mean(Target, na.rm = TRUE), .groups = "drop") %>%
    dplyr::group_by(Combo, Train_Test_ID) %>%
    dplyr::arrange(Date, .by_group = TRUE) %>%
    dplyr::mutate(Horizon = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(Model_ID = paste(components, collapse = "_"), Model_Name = NA_character_,
      Model_Type = "local", Recipe_ID = "simple_average", Hyperparameter_ID = NA_real_, Best_Model = "Yes")
}

# Flag always-run custom comparison rows in update forecasts. A row is a
# comparison when its Model_ID is listed but is not a component of its series'
# delivered winner (that series' Best_Model == "Yes" ID split on "_"). Takes rows
# with Combo, Model_ID and Best_Model plus candidate IDs; returns a logical vector
# aligned with rows. Comparisons remain published but never gate acceptance or
# enter model-pool metrics. An empty ID set flags nothing. No I/O.
update_comparison_rows <- function(rows, comparison_ids) {
  if (!length(comparison_ids) || !nrow(rows)) return(rep(FALSE, nrow(rows)))
  selected <- unique(rows[!is.na(rows$Best_Model) & rows$Best_Model == "Yes", c("Combo", "Model_ID"), drop = FALSE])
  components <- strsplit(as.character(selected$Model_ID), "_", fixed = TRUE)
  winners <- paste(rep(as.character(selected$Combo), lengths(components)), unlist(components), sep = "\t")
  rows$Model_ID %in% comparison_ids & !paste(rows$Combo, rows$Model_ID, sep = "\t") %in% winners
}

#' Adjust Forecast After Model Fitting
#'
#' This function assembles fitted component and average forecasts before quality assessment and any hierarchical reconciliation.
#' A custom run carried in `run_info` restores full version IDs before grouping,
#' selected-component filtering or averaging; built-in IDs remain unchanged.
#'
#' @param model_tbl A tibble containing the model fitting results.
#' @param run_info A list containing run information such as project name, run name, etc.
#' @param forecast_approach The approach used for forecasting, either "standard_hierarchy" or "grouped_hierarchy".
#' @param negative_forecast Logical indicating if negative forecasts are allowed.
#' @param selected_models Optional saved per-source selected IDs and components.
#'   Hierarchical globals retain the full refitted pool, including new sources,
#'   for subsequent recovery. Bottom-up reuse keeps only its saved components.
#' @param comparison_ids Optional always-run custom model IDs published beside
#'   each saved winner with `Best_Model = "No"`; they are never averaged or
#'   selected. With `selected_models`, an ID that is one of a series' components
#'   remains a winner component there. Without it, every listed ID is a
#'   comparison, so callers exclude the saved winner's components.
#'
#' @return A tibble containing the adjusted forecast table.
#' @noRd
adjust_forecast <- function(model_tbl,
                            run_info,
                            forecast_approach,
                            negative_forecast,
                            selected_models = NULL,
                            comparison_ids = character()) {
  # extract out the forecast table
  forecast_tbl <- model_tbl %>%
    dplyr::select(-Model_Fit) %>%
    tidyr::unnest(Forecast_Tbl) %>%
    dplyr::arrange(Train_Test_ID) %>%
    tidyr::unite(col = "Model_ID", c("Model_Name", "Model_Type", "Recipe_ID"), sep = "--", remove = FALSE) %>%
    dplyr::group_by(Combo, Model_ID, Train_Test_ID) %>%
    dplyr::mutate(Horizon = dplyr::row_number()) %>%
    dplyr::ungroup()
  forecast_tbl <- custom_run_model_ids(forecast_tbl, run_info$custom_agent_run)

  if (!is.null(selected_models)) {
    hierarchical <- forecast_approach != "bottoms_up"
    combos <- if (hierarchical) unique(as.character(forecast_tbl$Combo)) else names(selected_models$selected_ids)
    return(dplyr::bind_rows(lapply(combos, function(combo) {
      components <- selected_models$components[[combo]]
      rows <- forecast_tbl[forecast_tbl$Combo == combo &
        (hierarchical | forecast_tbl$Model_ID %in% c(components, comparison_ids)), , drop = FALSE]
      if (!nrow(rows)) return(rows)
      rows$Best_Model <- ifelse(length(components) == 1L & rows$Model_ID %in% components, "Yes", "No")
      if (length(components) <= 1L) return(rows)
      average <- average_update_forecasts(rows, components)
      dplyr::bind_rows(rows, average)
    })))
  }

  # comparisons are published beside the winner but never averaged or selected
  comparison_rows <- forecast_tbl$Model_ID %in% comparison_ids
  comparison_tbl <- forecast_tbl[comparison_rows, , drop = FALSE]
  forecast_tbl <- forecast_tbl[!comparison_rows, , drop = FALSE]
  simple_average <- nrow(model_tbl) - length(unique(comparison_tbl$Model_ID)) > 1

  if (simple_average) {
    # average the forecasts
    avg_forecast_tbl <- forecast_tbl %>%
      dplyr::group_by(Combo_ID, Combo, Run_Type, Train_Test_ID, Date, Horizon) %>%
      dplyr::summarise(
        Forecast = mean(Forecast),
        Target = mean(Target, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Model_ID = paste(sort(unique(forecast_tbl$Model_ID)), collapse = "_"),
        Model_Name = NA,
        Model_Type = "local",
        Recipe_ID = "simple_average",
        Hyperparameter_ID = NA,
        Best_Model = "Yes"
      )

    final_fcst_tbl <- forecast_tbl %>%
      dplyr::mutate(Best_Model = "No") %>%
      dplyr::bind_rows(avg_forecast_tbl)
  } else {
    final_fcst_tbl <- forecast_tbl %>%
      dplyr::mutate(Best_Model = "Yes")
  }

  if (nrow(comparison_tbl)) {
    final_fcst_tbl <- dplyr::bind_rows(final_fcst_tbl, dplyr::mutate(comparison_tbl, Best_Model = "No"))
  }

  return(final_fcst_tbl)
}

#' reconcile the forecast
#'
#' This function reconciles the initial forecast table using hierarchical time series methods.
#'
#' @param initial_fcst The initial forecast table to reconcile.
#' @param run_info The run information list containing project and run details.
#' @param forecast_approach The approach used for forecasting, either "standard_hierarchy" or "grouped_hierarchy".
#' @param negative_forecast Logical indicating if negative forecasts are allowed.
#'
#' @return A reconciled forecast table. Reads the exact hierarchy and history
#'   artifacts without directory discovery; storage and solver errors propagate.
#' @noRd
reconcile <- function(initial_fcst,
                      run_info,
                      forecast_approach,
                      negative_forecast) {
  validate_reconciliation_predictions(initial_fcst)
  if (is.na(negative_forecast)) {
    warning("'negative_forecast' is NA in reconcile(), defaulting to FALSE")
    negative_forecast <- FALSE
  }

  hts_list <- read_selection_hierarchy(run_info)

  hist_tbl <- read_selection_file(run_info, "prep_data", "-hts_data") %>%
    dplyr::select(Combo, Date, Target)

  hts_nodes <- hts_list$nodes
  original_combo_list <- hts_list$original_combos
  hts_combo_list <- hts_list$hts_combos

  tryCatch(
    {
      # floor near-zero forecasts to prevent slow nonnegative reconciliation
      if (!negative_forecast) {
        initial_fcst <- initial_fcst %>%
          dplyr::mutate(
            Forecast = ifelse(Forecast > -0.001 & Forecast < 0.001, 0.001, Forecast)
          )
      }

      run_type_tbl <- initial_fcst %>%
        dplyr::select(Train_Test_ID, Run_Type) %>%
        dplyr::distinct()

      forecast_tbl <- initial_fcst %>%
        dplyr::select(Date, Train_Test_ID, Combo, Forecast) %>%
        dplyr::group_by(Date, Train_Test_ID, Combo) %>%
        dplyr::summarise(Forecast = mean(Forecast, na.rm = TRUE), .groups = "drop") %>%
        tidyr::pivot_wider(names_from = Combo, values_from = Forecast)

      forecast_tbl[is.na(forecast_tbl)] <- 0

      date_tbl <- forecast_tbl %>%
        dplyr::select(Date, Train_Test_ID)

      ts <- forecast_tbl %>%
        tibble::as_tibble() %>%
        dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
        stats::ts()

      residual_multiplier <- 10 # shrink extra large residuals to prevent recon issues

      residuals_tbl <- initial_fcst %>%
        dplyr::filter(Run_Type == "Back_Test") %>%
        dplyr::mutate(
          Forecast_Adj = ifelse((abs(Target) + 1) * residual_multiplier < abs(Forecast), (Target + 1) * residual_multiplier, Forecast), # prevent hts recon issues
          Residual = Target - Forecast_Adj
        ) %>%
        dplyr::mutate(Residual = ifelse(Residual == 0, 0.0001, Residual)) %>%
        dplyr::select(Combo, Date, Train_Test_ID, Residual) %>%
        dplyr::group_by(Combo, Date, Train_Test_ID) %>%
        dplyr::summarise(Residual = mean(Residual, na.rm = TRUE), .groups = "drop") %>%
        tidyr::pivot_wider(names_from = Combo, values_from = Residual) %>%
        tibble::as_tibble() %>%
        dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
        as.matrix()

      weights <- reconciliation_weights(residuals_tbl, negative_forecast)

      if (forecast_approach == "standard_hierarchy") {
        ts_combined <- data.frame(hts::combinef(ts,
          nodes = hts_nodes, weights = weights,
          keep = "bottom", nonnegative = !negative_forecast
        ))
        colnames(ts_combined) <- original_combo_list
      } else if (forecast_approach == "grouped_hierarchy") {
        ts_combined <- data.frame(hts::combinef(ts,
          groups = hts_nodes, weights = weights,
          keep = "bottom", nonnegative = !negative_forecast
        ))
        colnames(ts_combined) <- original_combo_list
      }
    },
    error = function(e) {
      stop(paste0("The 'Best-Model' was not able to be properly reconciled. Underlying error: ", conditionMessage(e)),
        call. = FALSE
      )
    }
  )

  # final transformations before writing to disk
  reconciled_tbl <- ts_combined %>%
    tibble::add_column(
      Train_Test_ID = date_tbl$Train_Test_ID,
      .before = 1
    ) %>%
    tibble::add_column(
      Date = date_tbl$Date,
      .before = 1
    ) %>%
    tidyr::pivot_longer(!c(Date, Train_Test_ID),
      names_to = "Combo",
      values_to = "Forecast"
    ) %>%
    dplyr::left_join(hist_tbl, by = c("Date", "Combo")) %>%
    dplyr::left_join(
      run_type_tbl,
      by = "Train_Test_ID"
    ) %>%
    dplyr::rename(Combo_ID = Combo) %>%
    dplyr::mutate(
      Model_ID = "Best-Model",
      Best_Model = ifelse(Model_ID == "Best-Model", "Yes", "No"),
      Combo = Combo_ID
    ) %>%
    dplyr::group_by(Combo_ID, Model_ID, Train_Test_ID) %>%
    dplyr::mutate(Horizon = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(Hyperparameter_ID = NA) %>%
    dplyr::select(Combo_ID, Model_ID, Run_Type, Train_Test_ID, Hyperparameter_ID, Best_Model, Combo, Horizon, Date, Target, Forecast) %>%
    tidyr::separate(
      col = Model_ID,
      into = c("Model_Name", "Model_Type", "Recipe_ID"),
      remove = FALSE,
      sep = "--"
    ) %>%
    suppressWarnings()

  return(reconciled_tbl)
}

#' Calculate weighted Mean Absolute Percentage Error (WMAPE)
#'
#' This function calculates the weighted Mean Absolute Percentage Error (WMAPE) for a given forecast table.
#'
#' @param forecast_tbl A data frame containing forecast results with columns for Run_Type, Best_Model, Combo, Forecast, and Target.
#'
#' @return A numeric value representing the weighted MAPE.
#' @noRd
calc_wmape <- function(forecast_tbl) {
  forecast_tbl %>%
    dplyr::filter(
      Run_Type == "Back_Test",
      Best_Model == "Yes"
    ) %>%
    dplyr::mutate(
      Target = ifelse(Target == 0, 0.1, Target)
    ) %>%
    dplyr::group_by(Combo) %>%
    dplyr::mutate(
      MAPE = round(abs((Forecast - Target) / abs(Target)), digits = 4),
      Total = sum(abs(Target), na.rm = TRUE),
      Weight = (MAPE * abs(Target)) / Total
    ) %>%
    dplyr::summarise(weighted_mape = sum(Weight, na.rm = TRUE)) %>%
    dplyr::ungroup() %>%
    dplyr::pull(weighted_mape) %>%
    mean(na.rm = TRUE)
}

#' Validate previous run log table
#'
#' Checks all fields of prev_run_log_tbl for NA values and applies sensible
#' defaults. Issues a single consolidated warning listing any defaulted fields.
#'
#' @param prev_run_log_tbl A single-row tibble from get_run_info() for the
#'   previous best run.
#'
#' @return The validated prev_run_log_tbl with NA fields replaced by defaults.
#' @noRd
validate_prev_run_log <- function(prev_run_log_tbl) {
  # boolean fields default to FALSE when NA
  boolean_fields <- c(
    "box_cox", "stationary", "negative_forecast",
    "clean_missing_values", "clean_outliers",
    "multistep_horizon", "feature_selection",
    "pca", "weekly_to_daily"
  )

  # character fields with safe defaults
  character_defaults <- list(
    forecast_approach = "bottoms_up"
  )

  # numeric fields with safe defaults
  numeric_defaults <- list(
    num_hyperparameters = 10
  )

  defaulted_fields <- character(0)

  # validate boolean fields
  for (field in boolean_fields) {
    if (field %in% colnames(prev_run_log_tbl) && is.na(prev_run_log_tbl[[field]])) {
      prev_run_log_tbl[[field]] <- FALSE
      defaulted_fields <- c(defaulted_fields, paste0(field, " = FALSE"))
    }
  }

  # validate character fields
  for (field in names(character_defaults)) {
    if (field %in% colnames(prev_run_log_tbl) && is.na(prev_run_log_tbl[[field]])) {
      prev_run_log_tbl[[field]] <- character_defaults[[field]]
      defaulted_fields <- c(defaulted_fields, paste0(field, " = '", character_defaults[[field]], "'"))
    }
  }

  # validate numeric fields
  for (field in names(numeric_defaults)) {
    if (field %in% colnames(prev_run_log_tbl) && is.na(prev_run_log_tbl[[field]])) {
      prev_run_log_tbl[[field]] <- numeric_defaults[[field]]
      defaulted_fields <- c(defaulted_fields, paste0(field, " = ", numeric_defaults[[field]]))
    }
  }

  if (length(defaulted_fields) > 0) {
    warning(
      "The following fields in the previous run log were NA and have been set to defaults: ",
      paste(defaulted_fields, collapse = ", "),
      call. = FALSE
    )
  }

  return(prev_run_log_tbl)
}

#' Resolve a seasonal period from a previous run
#'
#' Historical agent runs could record seasonal periods that current seasonal
#' engines cannot use. Preserve valid values and use cadence defaults when an
#' invalid historical value is replayed during a forecast update.
#'
#' @param value A serialized seasonal period from a previous run log.
#' @param date_type The project's date cadence.
#'
#' @return A validated numeric vector, or NULL to use cadence defaults.
#' @noRd
resolve_previous_seasonal_period <- function(value, date_type) {
  seasonal_period <- suppressWarnings(adjust_inputs(value, convert_numeric = TRUE))

  if (is.null(seasonal_period)) {
    return(NULL)
  }

  tryCatch(
    validate_seasonal_period(seasonal_period),
    error = function(error) {
      cadence <- switch(date_type,
        year = "yearly",
        quarter = "quarterly",
        month = "monthly",
        week = "weekly",
        day = "daily",
        paste0(date_type, " cadence")
      )
      warning(
        "The previous run used an invalid seasonal_period ('",
        paste(value, collapse = "---"), "'): ",
        conditionMessage(error), " Using ", cadence,
        " defaults for this update.",
        call. = FALSE
      )
      NULL
    }
  )
}

#' Adjust inputs for model fitting
#'
#' This function adjusts inputs for model fitting, converting character strings to numeric vectors if specified.
#'
#' @param x The input to adjust, can be a character string or numeric vector.
#' @param convert_numeric Logical, if TRUE converts character strings to numeric vectors.
#'
#' @return A list of adjusted inputs or NULL if input is NA.
#' @noRd
adjust_inputs <- function(x,
                          convert_numeric = FALSE) {
  if (is.na(x)) {
    NULL
  } else if (is.character(x)) {
    # split string by --- and return as list
    if (convert_numeric) {
      as.numeric(strsplit(x, "---")[[1]])
    } else {
      strsplit(x, "---")[[1]]
    }
  } else {
    if (convert_numeric) {
      as.numeric(x)
    } else {
      x
    }
  }
}

#' Load Combo Forecast
#'
#' This function loads the forecast data for a specified combo from the run information.
#' If the combo is "All-Data", it retrieves the standard forecast data. For other combos,
#' it reads the single models and average models forecast files and combines them.
#'
#' @param combo A string indicating the combo type (e.g., "All-Data" or specific combo).
#' @param run_info A list containing run information including project name, run name, storage
#' object, path, data output, and object output.
#'
#' @return A data frame containing the loaded forecast data for the specified combo.
#' @details CSV series and model identities retain their original text. Required
#'   individual forecasts and splits must be readable; the legacy optional average
#'   fallback remains unchanged, and zero-row average files are skipped before
#'   combining so their untyped columns cannot conflict. This loader never
#'   writes artifacts.
#' @noRd
load_combo_forecast <- function(combo, run_info) {
  # standard forecast loading for global models
  if (combo == "All-Data") {
    fcst_tbl <- get_forecast_data(run_info)
    return(fcst_tbl)
  }

  # read the single models forecast file
  single_models_fcst <- read_file(
    run_info = run_info,
    file_list = paste0(
      run_info$path, "/forecasts/",
      hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "-",
      combo, "-single_models.",
      run_info$data_output
    ) %>% fs::path_tidy(),
    return_type = "df",
    character_columns = c("Combo", "Combo_ID", "Model_ID")
  ) %>%
    adjust_combo_column()

  # read the average models forecast file
  avg_models_fcst <- tryCatch(
    {
      read_file(
        run_info = run_info,
        file_list = paste0(
          run_info$path, "/forecasts/",
          hash_data(run_info$project_name), "-",
          hash_data(run_info$run_name), "-",
          combo, "-average_models.",
          run_info$data_output
        ) %>% fs::path_tidy(),
        return_type = "df",
        character_columns = c("Combo", "Combo_ID", "Model_ID")
      ) %>%
        adjust_combo_column()
    },
    error = function(e) {
      tibble::tibble()
    }
  )

  # combine forecasts; skip header-only average files whose columns are untyped
  fcst_tbl <- dplyr::bind_rows(Filter(nrow, list(single_models_fcst, avg_models_fcst)))

  # check if forecast data exists
  if (nrow(fcst_tbl) == 0) {
    stop("No forecast data found for combo hash: ", combo)
  }

  # load train test info
  train_test_tbl <- read_file(
    run_info = run_info,
    file_list = paste0(
      run_info$path, "/prep_models/",
      hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "-",
      "train_test_split.",
      run_info$data_output
    ) %>% fs::path_tidy(),
    return_type = "df"
  )

  # join train test info
  fcst_tbl <- fcst_tbl %>%
    dplyr::left_join(
      train_test_tbl %>%
        dplyr::select(Train_Test_ID, Run_Type),
      by = "Train_Test_ID"
    )

  return(fcst_tbl)
}
