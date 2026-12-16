# Dev-only live evaluation of the finnts Agent. It runs the same Agent forecast searches on a
# baseline and a candidate version of the package with a real LLM and compares accuracy, search
# behavior, time and LLM spend. See README.md in this folder.
#
# This file is excluded from the package build (.Rbuildignore), is never sourced by tests,
# examples, vignettes or workflows, and refuses to run when CI or check variables are set.
# It never deletes files: every run writes to its own output folder, which you remove by hand.

# Run settings each iteration can change; compared to count how many settings an iteration changed.
agent_eval_setting_fields <- c(
  "models_to_run", "external_regressors", "clean_missing_values", "clean_outliers",
  "forecast_approach", "stationary", "feature_selection", "multistep_horizon", "seasonal_period",
  "recipes_to_run", "lag_periods", "rolling_window_periods"
)

# Published USD prices per million tokens (input, cached input, output) for models ellmer has no
# price for. Conservative regional rates; override with --input-usd-per-mtok and friends.
agent_eval_known_prices <- list(
  `gpt-6.1-sol` = c(input = 2.20, cached = 0.11, output = 11)
)

# Environment variables that hold provider credentials; self-test workers unset them all so a
# scripted run can never reach a paid endpoint.
agent_eval_credential_vars <- c(
  "AZURE_OPENAI_API_KEY", "AZURE_OPENAI_ENDPOINT", "OPENAI_API_KEY", "CHRONOS_API_URL",
  "CHRONOS_API_TOKEN", "TIMESFM_API_URL", "TIMESFM_API_TOKEN", "NIXTLA_API_KEY", "NIXTLA_BASE_URL"
)

# `x` unless it is NULL or NA, else `y`.
agent_eval_or <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x

# Stop unless this is a development machine. CI services, R CMD check and the CRAN test profile
# each set one of these variables, so the eval can never spend tokens there.
agent_eval_guard <- function() {
  markers <- c("CI", "GITHUB_ACTIONS", "TF_BUILD", "BUILD_BUILDID", "JENKINS_URL",
    "_R_CHECK_PACKAGE_NAME_", "R_TESTS")
  set <- markers[nzchar(Sys.getenv(markers))]
  if (length(set)) {
    stop("The Agent eval only runs on a development machine; ", paste(set, collapse = ", "),
      " is set.", call. = FALSE)
  }
  if (identical(tolower(Sys.getenv("NOT_CRAN")), "false")) {
    stop("The Agent eval never runs on the CRAN test profile (NOT_CRAN=false).", call. = FALSE)
  }
  invisible(TRUE)
}

# Parse `--name=value` arguments and bare `--flag` switches over the defaults (dashes in names
# become underscores). Unknown names are errors, so a typo can't silently change a paid run.
# NA means "use the size preset or mode default".
agent_eval_options <- function(args) {
  opts <- list(
    baseline = NA, candidate = "worktree", size = "standard", cases = NA, series = NA,
    max_iter = NA, repeats = NA, model = "gpt-6.1-sol", max_usd = "100", jobs = "1", cores = "4",
    goal = NA, out = NA, input_usd_per_mtok = NA, cached_usd_per_mtok = NA,
    output_usd_per_mtok = NA, est_input_tokens = "12000", est_output_tokens = "3000",
    wmape_tolerance = "0.005", case_file = NA, run = FALSE, self_test = FALSE, worker = NA
  )
  for (arg in args) {
    if (!startsWith(arg, "--")) stop("Unsupported argument: ", arg, call. = FALSE)
    parts <- strsplit(sub("^--", "", arg), "=", fixed = TRUE)[[1]]
    name <- gsub("-", "_", parts[[1]])
    if (!name %in% names(opts)) stop("Unsupported argument: ", arg, call. = FALSE)
    opts[[name]] <- if (length(parts) == 1) TRUE else paste(parts[-1], collapse = "=")
  }
  opts
}

# Cases, series per case, iterations and repeats for this run: the --size preset (or the
# self-test preset), with any explicit --cases, --series, --max-iter or --repeats on top.
agent_eval_settings <- function(opts) {
  presets <- list(
    smoke = list(cases = "monthly", series = 2, max_iter = 2, repeats = 1),
    standard = list(cases = c("monthly", "quarterly", "weekly_xreg"), series = 4, max_iter = 5, repeats = 2),
    full = list(cases = c("monthly", "quarterly", "weekly_xreg"), series = 4, max_iter = 8, repeats = 3)
  )
  base <- if (isTRUE(opts$self_test)) {
    list(cases = "selftest", series = 2, max_iter = 2, repeats = 1)
  } else {
    presets[[opts$size]]
  }
  if (is.null(base)) stop("--size must be smoke, standard or full.", call. = FALSE)
  cases <- trimws(strsplit(agent_eval_or(opts$cases, paste(base$cases, collapse = ",")), ",")[[1]])
  list(
    cases = cases[nzchar(cases)],
    series = as.integer(agent_eval_or(opts$series, base$series)),
    max_iter = as.integer(agent_eval_or(opts$max_iter, base$max_iter)),
    repeats = as.integer(agent_eval_or(opts$repeats, base$repeats)),
    goal = as.numeric(agent_eval_or(opts$goal, if (isTRUE(opts$self_test)) 1e-4 else 0.03)),
    cores = as.integer(opts$cores),
    jobs = as.integer(opts$jobs)
  )
}

# A built-in case on public timetk data (or a synthetic self-test panel), with up to `series`
# series. Returns the inputs of one Agent project, or NULL for an unknown name.
agent_eval_builtin_case <- function(name, series) {
  pick <- function(ids) ids[seq_len(min(series, length(ids)))]
  switch(name,
    monthly = {
      x <- timetk::m4_monthly
      x <- x[as.character(x$id) %in% pick(c("M1", "M2", "M750", "M1000")) & x$date >= as.Date("2008-07-01"), ]
      list(
        data = data.frame(id = as.character(x$id), Date = x$date, value = x$value),
        combo_variables = "id", target_variable = "value", date_type = "month", forecast_horizon = 12
      )
    },
    quarterly = {
      x <- timetk::m4_quarterly
      x <- x[as.character(x$id) %in% pick(c("Q10", "Q50", "Q120", "Q359")), ]
      list(
        data = data.frame(id = as.character(x$id), Date = x$date, value = x$value),
        combo_variables = "id", target_variable = "value", date_type = "quarter", forecast_horizon = 4
      )
    },
    weekly_xreg = {
      # the last 8 weeks are the forecast period, with known regressor values and no target
      x <- timetk::walmart_sales_weekly
      x <- x[as.character(x$id) %in% pick(c("1_1", "1_3", "1_8", "1_13", "1_38", "1_93", "1_95")), ]
      dates <- sort(unique(x$Date))
      hist_end <- dates[length(dates) - 8]
      data <- data.frame(id = as.character(x$id), Date = x$Date, value = x$Weekly_Sales,
        Temperature = x$Temperature, Fuel_Price = x$Fuel_Price, CPI = x$CPI, Unemployment = x$Unemployment)
      data$value[data$Date > hist_end] <- NA
      list(
        data = data, combo_variables = "id", target_variable = "value", date_type = "week",
        forecast_horizon = 8, external_regressors = c("Temperature", "Fuel_Price", "CPI", "Unemployment"),
        hist_end_date = hist_end, weekly_to_daily = FALSE
      )
    },
    selftest = {
      ids <- pick(c("A", "B", "C"))
      data <- do.call(rbind, lapply(seq_along(ids), function(k) {
        index <- seq_len(36)
        data.frame(id = ids[[k]], Date = seq(as.Date("2018-01-01"), by = "month", length.out = 36),
          value = 100 * k + 2 * index + 12 * sin(2 * pi * index / 12) + (index %% 5) * 3)
      }))
      list(data = data, combo_variables = "id", target_variable = "value", date_type = "month", forecast_horizon = 3)
    },
    NULL
  )
}

# The named cases, from a --case-file first (it must define `agent_eval_cases(series)` returning a
# named list of cases shaped like agent_eval_builtin_case()), then the built-in ones. Stops on an
# unknown name or a case missing a required field.
agent_eval_load_cases <- function(names, series, case_file = NA) {
  extra <- list()
  if (!is.na(case_file)) {
    env <- new.env()
    sys.source(case_file, envir = env)
    if (!is.function(env$agent_eval_cases)) stop(case_file, " must define agent_eval_cases(series).", call. = FALSE)
    extra <- env$agent_eval_cases(series)
  }
  required <- c("data", "combo_variables", "target_variable", "date_type", "forecast_horizon")
  cases <- lapply(names, function(name) {
    case <- agent_eval_or(extra[[name]], agent_eval_builtin_case(name, series))
    if (is.null(case)) stop("Unknown eval case: ", name, call. = FALSE)
    missing <- setdiff(required, names(case))
    if (length(missing)) stop("Eval case ", name, " lacks ", paste(missing, collapse = ", "), call. = FALSE)
    case$series_names <- unique(do.call(paste, c(unname(case$data[case$combo_variables]), sep = "--")))
    case
  })
  stats::setNames(cases, names)
}

# Run git in the checkout and return its output lines; stops with git's message on failure.
agent_eval_git <- function(root, ...) {
  out <- suppressWarnings(system2("git", c("-C", shQuote(root), ...), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    stop("git ", paste(c(...), collapse = " "), " failed: ", paste(out, collapse = " "), call. = FALSE)
  }
  out
}

# Identity of one arm before installing: the commit and, for "worktree", whether the package's
# files have uncommitted or new files (they are installed too).
agent_eval_resolve_arm <- function(root, ref) {
  if (identical(ref, "worktree")) {
    list(ref = ref, sha = agent_eval_git(root, "rev-parse", "HEAD"),
      dirty = length(agent_eval_git(root, "status", "--porcelain", "--",
        "DESCRIPTION", "NAMESPACE", "R", "man", "inst", "data")) > 0)
  } else {
    list(ref = ref, sha = agent_eval_git(root, "rev-list", "-n", "1", ref), dirty = FALSE)
  }
}

# Install one arm into its own library: the checkout itself for "worktree", otherwise the
# commit's files from `git archive`. Build output goes to `log`. Returns the arm with its library
# and installed version.
agent_eval_install_arm <- function(root, arm, lib, log) {
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  src <- root
  if (!identical(arm$ref, "worktree")) {
    tar <- tempfile(fileext = ".tar")
    agent_eval_git(root, "archive", "--format=tar", "-o", shQuote(tar), arm$sha)
    src <- tempfile("finnts-src-")
    utils::untar(tar, exdir = src)
  }
  status <- system2(file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-multiarch", "--no-test-load",
      paste0("--library=", shQuote(lib)), shQuote(src)),
    stdout = log, stderr = log)
  if (!identical(as.integer(status), 0L)) stop("Installing ", arm$ref, " failed; see ", log, call. = FALSE)
  arm$lib <- lib
  arm$version <- utils::packageDescription("finnts", lib.loc = lib)$Version
  arm
}

# Price per million tokens for the run's model: explicit flags override the built-in table.
# Returns NULL when no input or output price is known.
agent_eval_price <- function(opts) {
  price <- agent_eval_or(agent_eval_known_prices[[opts$model]], c(input = NA, cached = NA, output = NA))
  for (field in c("input", "cached", "output")) {
    flag <- opts[[paste0(field, "_usd_per_mtok")]]
    if (!is.na(flag)) price[[field]] <- as.numeric(flag)
  }
  if (is.na(price[["cached"]])) price[["cached"]] <- price[["input"]]
  if (anyNA(price[c("input", "output")])) NULL else price
}

# USD for a token table (rows with input, cached_input and output counts). Input is priced as
# uncached even if it includes cached tokens, so the figure errs high.
agent_eval_usd <- function(tokens, price) {
  if (is.null(tokens) || !nrow(tokens)) return(0)
  sum(tokens$input * price[["input"]] + tokens$cached_input * price[["cached"]] +
    tokens$output * price[["output"]]) / 1e6
}

# One row per job: every repeat runs every case on both arms. Arm order alternates by repeat so
# warm-up and drift don't always favor the same arm; with --jobs=2 a pair runs side by side.
agent_eval_jobs <- function(settings) {
  rows <- list()
  for (rep in seq_len(settings$repeats)) {
    for (case in settings$cases) {
      arms <- if (rep %% 2 == 1) c("baseline", "candidate") else c("candidate", "baseline")
      for (arm in arms) {
        rows[[length(rows) + 1]] <- data.frame(job_id = sprintf("r%d-%s-%s", rep, case, arm),
          rep = rep, case = case, arm = arm)
      }
    }
  }
  do.call(rbind, rows)
}

# Expected LLM calls (one reasoning call per local iteration of each series, plus global
# iterations when there are several series), tokens and USD for the whole plan.
agent_eval_estimate <- function(jobs, cases, settings, price, opts) {
  calls <- vapply(jobs$case, function(case) {
    n <- length(cases[[case]]$series_names)
    n * settings$max_iter + if (n > 1) settings$max_iter else 0
  }, numeric(1))
  input <- sum(calls) * as.numeric(opts$est_input_tokens)
  output <- sum(calls) * as.numeric(opts$est_output_tokens)
  usd <- if (is.null(price)) NA_real_ else (input * price[["input"]] + output * price[["output"]]) / 1e6
  list(calls = sum(calls), input = input, output = output, usd = usd)
}

# Offline proposal JSON for the self-test stand-in; `...` overrides settings (as text).
agent_eval_proposal <- function(...) {
  as.character(jsonlite::toJSON(utils::modifyList(list(
    models_to_run = "meanf", external_regressors = "NULL", clean_missing_values = "FALSE",
    clean_outliers = "FALSE", forecast_approach = "bottoms_up", stationary = "FALSE",
    feature_selection = "FALSE", multistep_horizon = "FALSE", seasonal_period = "NULL",
    recipes_to_run = "R1", lag_periods = "NULL", rolling_window_periods = "NULL",
    reasoning = "Scripted self-test proposal."
  ), list(...)), auto_unbox = TRUE))
}

# Scripted stand-in for an ellmer Chat used by --self-test, so the harness can be checked without
# credentials or spend. Each clone answers its k-th prompt with the k-th proposal (then repeats
# the last); sessions whose system prompt is the global one get global-model proposals. The
# second proposal changes lags, so a reusing candidate copies its unchanged models.
agent_eval_stub_llm <- function() {
  home <- new.env(parent = baseenv())
  home$local_props <- c(agent_eval_proposal(models_to_run = "meanf---snaive---glmnet"),
    agent_eval_proposal(models_to_run = "meanf---snaive---glmnet", lag_periods = "3---6"))
  home$global_props <- c(agent_eval_proposal(models_to_run = "xgboost"),
    agent_eval_proposal(models_to_run = "xgboost", lag_periods = "3---6"))
  home$factory <- function() {
    s <- new.env(parent = emptyenv())
    class(s) <- "Chat"
    s$calls <- 0L
    s$turns <- list()
    s$system <- ""
    s$clone <- function(deep = FALSE) factory()
    s$set_system_prompt <- function(prompt) {
      s$system <- paste(prompt, collapse = "\n")
      s
    }
    s$set_turns <- function(turns) {
      s$turns <- turns
      s
    }
    s$get_turns <- function(...) s$turns
    s$chat <- function(prompt, ...) {
      s$calls <- s$calls + 1L
      props <- if (grepl("Allowed forecast_approach values", s$system, fixed = TRUE)) global_props else local_props
      props[[min(s$calls, length(props))]]
    }
    s
  }
  environment(home$factory) <- home
  home$factory()
}

# The live Agent LLM: Azure OpenAI when AZURE_OPENAI_ENDPOINT is set, else OpenAI.
agent_eval_llm <- function(model) {
  if (nzchar(Sys.getenv("AZURE_OPENAI_ENDPOINT"))) {
    ellmer::chat_azure_openai(model = model, echo = "none")
  } else if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
    ellmer::chat_openai(model = model, echo = "none")
  } else {
    stop("Set AZURE_OPENAI_ENDPOINT and AZURE_OPENAI_API_KEY, or OPENAI_API_KEY.", call. = FALSE)
  }
}

# Token use of every LLM call in this R process so far, one row per provider and model.
agent_eval_tokens <- function() {
  usage <- if (requireNamespace("ellmer", quietly = TRUE)) {
    tryCatch(suppressMessages(ellmer::token_usage()), error = function(e) NULL)
  }
  if (!is.data.frame(usage) || !nrow(usage)) {
    return(data.frame(provider = character(), model = character(), input = numeric(),
      output = numeric(), cached_input = numeric()))
  }
  col <- function(name) if (name %in% names(usage)) as.numeric(usage[[name]]) else rep(0, nrow(usage))
  data.frame(provider = as.character(usage$provider), model = as.character(usage$model),
    input = col("input"), output = col("output"), cached_input = col("cached_input"))
}

# Each recorded iterate iteration of this Agent run, read from its child run logs: scope (local or
# global), series name, 0-based iteration, the settings in agent_eval_setting_fields and the
# logged accuracy. `series_names` maps series hashes to names. NULL when none were recorded.
agent_eval_iterations <- function(project_dir, run_id, series_names, global_hash) {
  files <- list.files(file.path(project_dir, "logs"), pattern = "^[0-9a-f]{16}-[0-9a-f]{16}\\.csv$",
    full.names = TRUE)
  pattern <- paste0("^agent_", run_id, "_([0-9a-f]+)_[0-9]{8}T[0-9]{6}Z_([0-9]+)$")
  keep <- c(agent_eval_setting_fields, "weighted_mape", "model_avg_wmape", "selection_status")
  rows <- lapply(files, function(file) {
    x <- tryCatch(utils::read.csv(file, colClasses = "character", check.names = FALSE), error = function(e) NULL)
    if (!is.data.frame(x) || nrow(x) != 1 || !"run_name" %in% names(x) || !grepl(pattern, x$run_name)) {
      return(NULL)
    }
    parts <- regmatches(x$run_name, regexec(pattern, x$run_name))[[1]]
    for (field in setdiff(keep, names(x))) x[[field]] <- NA_character_
    global <- identical(parts[[2]], global_hash)
    data.frame(scope = if (global) "global" else "local",
      series = if (global) "All" else agent_eval_or(unname(series_names[parts[[2]]]), parts[[2]]),
      iteration = as.integer(parts[[3]]), x[keep], check.names = FALSE, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  out[order(out$scope, out$series, out$iteration), , drop = FALSE]
}

# Per series: the Agent's final best WMAPE, winning model type and run, and the 0-based iteration
# that won. NA when the run saved no final metadata for the series.
agent_eval_series <- function(best, series_names) {
  if (!is.data.frame(best) || !nrow(best) || !"combo" %in% names(best)) best <- data.frame(combo = character())
  rows <- best[match(series_names, as.character(best$combo)), , drop = FALSE]
  col <- function(name) if (name %in% names(rows)) as.character(rows[[name]]) else rep(NA_character_, length(series_names))
  data.frame(series = series_names, best_wmape = suppressWarnings(as.numeric(col("weighted_mape"))),
    model_type = col("model_type"), best_run_name = col("best_run_name"),
    best_iteration = suppressWarnings(as.integer(sub("^.*_", "", col("best_run_name")))))
}

# Run one job in this process (started by the orchestrator with --worker=<spec>): load the arm's
# finnts, check that a child R process loads the same copy, run the Agent search on the case and
# save the outcome, iterations and token use to the spec's result path.
agent_eval_worker <- function(spec_path) {
  spec <- readRDS(spec_path)
  .libPaths(c(spec$lib, .libPaths()))
  # inner PSOCK pools start fresh R processes, which read R_LIBS at startup
  Sys.setenv(R_LIBS = paste(c(spec$lib, Sys.getenv("R_LIBS")[nzchar(Sys.getenv("R_LIBS"))]),
    collapse = .Platform$path.sep))
  if (length(spec$unset_env)) Sys.unsetenv(spec$unset_env)
  options(cli.width = 10000, width = 200, warn = 1, cli.num_colors = 1)
  suppressPackageStartupMessages(library(finnts, lib.loc = spec$lib))
  same_lib <- function(path) identical(normalizePath(path, winslash = "/"), normalizePath(spec$lib, winslash = "/"))
  if (!same_lib(dirname(getNamespaceInfo("finnts", "path")))) stop("finnts did not load from ", spec$lib, call. = FALSE)
  cl <- parallel::makeCluster(1)
  child_lib <- parallel::clusterEvalQ(cl, dirname(find.package("finnts")))[[1]]
  parallel::stopCluster(cl)
  if (!same_lib(child_lib)) stop("Child R processes load finnts from ", child_lib, ", not ", spec$lib, call. = FALSE)

  case <- readRDS(spec$case_path)
  dir.create(spec$project_dir, recursive = TRUE, showWarnings = FALSE)
  project <- finnts::set_project_info(project_name = "agent_eval", path = spec$project_dir,
    combo_variables = case$combo_variables, target_variable = case$target_variable,
    date_type = case$date_type, weekly_to_daily = agent_eval_or(case$weekly_to_daily, TRUE))
  llm <- if (isTRUE(spec$self_test)) agent_eval_stub_llm() else agent_eval_llm(spec$model)
  agent <- finnts::set_agent_info(project_info = project, llm = llm, input_data = case$data,
    forecast_horizon = as.numeric(case$forecast_horizon), external_regressors = case$external_regressors,
    hist_end_date = case$hist_end_date)
  started <- Sys.time()
  # finnts input checks accept doubles only, not integers.
  error <- tryCatch({
    finnts::iterate_forecast(agent, max_iter = as.numeric(spec$max_iter), weighted_mape_goal = as.numeric(spec$goal),
      parallel_processing = NULL, inner_parallel = spec$cores > 1, num_cores = as.numeric(spec$cores), seed = 123)
    NULL
  }, error = function(e) conditionMessage(e))
  wall <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  best <- tryCatch(as.data.frame(finnts::get_best_agent_run(agent)), error = function(e) NULL)
  hash <- getFromNamespace("hash_data", "finnts")
  names_by_hash <- stats::setNames(case$series_names, vapply(case$series_names, hash, character(1)))
  saveRDS(list(
    status = if (is.null(error)) "ok" else "error", error = error, wall_secs = wall,
    version = as.character(utils::packageVersion("finnts", lib.loc = spec$lib)),
    series = agent_eval_series(best, case$series_names),
    iterations = agent_eval_iterations(spec$project_dir, agent$run_id, names_by_hash, hash("all")),
    tokens = agent_eval_tokens()
  ), spec$result_path)
  if (!is.null(error)) message("AGENT_EVAL_JOB_FAILED: ", error)
  invisible(NULL)
}

# Counts of Agent events in one job's console log: proposals rejected as invalid, duplicate
# proposals, searches stopped after repeated invalid proposals, LLM aborts, goals reached, and
# model fits copied from earlier iterations (shown only by versions with model reuse).
agent_eval_log_counts <- function(log) {
  lines <- if (file.exists(log)) readLines(log, warn = FALSE, encoding = "UTF-8") else character()
  count <- function(pattern) sum(grepl(pattern, lines, perl = TRUE))
  reuse <- regmatches(lines, regexec("Reusing ([0-9]+) of ([0-9]+) models from earlier iterations", lines))
  reuse <- reuse[lengths(reuse) == 3]
  list(
    invalid_proposals = count("^! Invalid proposed"),
    duplicate_proposals = count("already been used in a previous run"),
    exhausted_searches = count("Agent cannot propose new valid inputs"),
    llm_aborts = count("LLM has aborted the run"),
    goals_reached = count("Weighted MAPE goal of .* achieved"),
    reused_fits = sum(vapply(reuse, function(m) as.numeric(m[[2]]), numeric(1)))
  )
}

# For each iteration after a series' first: the fewest settings it changed compared with any
# earlier iteration of that series (a revert to an earlier run plus one change counts as one).
agent_eval_setting_changes <- function(iterations) {
  if (is.null(iterations) || !nrow(iterations)) return(numeric())
  norm <- function(v) {
    v <- trimws(as.character(v))
    v[is.na(v) | !nzchar(v)] <- "NULL"
    v
  }
  settings <- as.data.frame(lapply(iterations[agent_eval_setting_fields], norm), stringsAsFactors = FALSE)
  groups <- split(seq_len(nrow(iterations)), paste(iterations$scope, iterations$series))
  unlist(lapply(groups, function(idx) {
    idx <- idx[order(iterations$iteration[idx])]
    if (length(idx) < 2) return(numeric())
    vapply(2:length(idx), function(k) {
      min(vapply(idx[seq_len(k - 1)], function(j) sum(unlist(settings[idx[k], ]) != unlist(settings[j, ])), numeric(1)))
    }, numeric(1))
  }), use.names = FALSE)
}

# Read one finished job: its result file (written by the worker) and console log. Returns the job
# row and its series and iteration rows. A job without a readable result file is "crashed"; its
# token use is lost, so its USD is `crash_usd` (the job's planned spend) and `usd_estimated` is TRUE.
agent_eval_read_job <- function(job, out, price, crash_usd = 0) {
  result_path <- file.path(out, "jobs", paste0(job$job_id, ".rds"))
  log <- file.path(out, "logs", paste0(job$job_id, ".log"))
  res <- if (file.exists(result_path)) {
    tryCatch(readRDS(result_path), error = function(e) {
      list(error = paste("result unreadable; see log:", conditionMessage(e)))
    })
  }
  counts <- agent_eval_log_counts(log)
  iterations <- res$iterations
  changes <- agent_eval_setting_changes(iterations)
  tokens <- res$tokens
  row <- data.frame(job, status = agent_eval_or(res$status, "crashed"),
    error = substr(agent_eval_or(res$error, if (is.null(res)) "no result; see log" else ""), 1, 300),
    minutes = agent_eval_or(res$wall_secs, NA_real_) / 60,
    local_iterations = if (is.null(iterations)) 0L else sum(iterations$scope == "local"),
    global_iterations = if (is.null(iterations)) 0L else sum(iterations$scope == "global"),
    input_tokens = if (is.null(tokens)) 0 else sum(tokens$input),
    cached_tokens = if (is.null(tokens)) 0 else sum(tokens$cached_input),
    output_tokens = if (is.null(tokens)) 0 else sum(tokens$output),
    usd = if (is.null(tokens)) crash_usd else agent_eval_usd(tokens, price),
    usd_estimated = is.null(tokens), as.data.frame(counts),
    changed_iterations = length(changes), multi_change_iterations = sum(changes > 1))
  with_job <- function(x) {
    if (is.null(x) || !nrow(x)) return(NULL)
    cbind(job[rep(1L, nrow(x)), c("job_id", "rep", "case", "arm")], x, row.names = NULL)
  }
  list(job = row, series = with_job(res$series), iterations = with_job(iterations))
}

# Start one job's worker as a background R process with its console output in the job log.
agent_eval_start_job <- function(job, ctx) {
  spec <- list(lib = ctx$arms[[job$arm]]$lib, case_path = file.path(ctx$out, "cases", paste0(job$case, ".rds")),
    project_dir = file.path(ctx$out, "projects", job$job_id),
    result_path = file.path(ctx$out, "jobs", paste0(job$job_id, ".rds")),
    model = ctx$opts$model, max_iter = ctx$settings$max_iter, goal = ctx$settings$goal,
    cores = ctx$settings$cores, self_test = ctx$self_test,
    unset_env = if (ctx$self_test) agent_eval_credential_vars else character())
  spec_path <- file.path(ctx$out, "jobs", paste0(job$job_id, "-spec.rds"))
  saveRDS(spec, spec_path)
  processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("--no-save", "--no-restore", ctx$script, paste0("--worker=", spec_path)),
    stdout = file.path(ctx$out, "logs", paste0(job$job_id, ".log")), stderr = "2>&1")
}

# Run every job, `jobs` at a time, printing progress, elapsed time and an ETA after each one.
# Stops starting new jobs once tracked spend reaches the cap; running jobs still finish.
# Returns the finished jobs' rows.
agent_eval_run_jobs <- function(plan, ctx) {
  pending <- seq_len(nrow(plan))
  running <- list()
  finished <- list()
  spent <- 0
  stopped <- FALSE
  started_at <- Sys.time()
  repeat {
    for (id in names(running)) {
      if (running[[id]]$is_alive()) next
      job <- plan[plan$job_id == id, , drop = FALSE]
      # a crashed live job's tokens are lost; count its planned spend so the cap still holds
      crash_usd <- if (ctx$self_test) 0 else
        agent_eval_or(agent_eval_estimate(job, ctx$cases, ctx$settings, ctx$price, ctx$opts)$usd, 0)
      finished[[id]] <- agent_eval_read_job(job, ctx$out, ctx$price, crash_usd)
      running[[id]] <- NULL
      row <- finished[[id]]$job
      spent <- spent + row$usd
      done <- length(finished)
      elapsed <- as.numeric(difftime(Sys.time(), started_at, units = "mins"))
      eta <- elapsed / done * (nrow(plan) - done)
      cat(sprintf("[%s] %d/%d jobs (%.0f%%) | %s: %s in %.1f min | spent $%.2f of $%.0f | elapsed %.0f min, ETA %.0f min\n",
        format(Sys.time(), "%H:%M"), done, nrow(plan), 100 * done / nrow(plan), id, row$status,
        row$minutes, spent, ctx$max_usd, elapsed, eta))
    }
    if (!stopped && !ctx$self_test && spent >= ctx$max_usd && length(pending)) {
      stopped <- TRUE
      cat(sprintf("Spend reached the $%.0f cap; not starting the %d remaining jobs.\n", ctx$max_usd, length(pending)))
    }
    while (!stopped && length(pending) && length(running) < ctx$settings$jobs) {
      job <- plan[pending[[1]], , drop = FALSE]
      pending <- pending[-1]
      running[[job$job_id]] <- agent_eval_start_job(job, ctx)
    }
    if (!length(running) && (stopped || !length(pending))) break
    Sys.sleep(5)
  }
  list(
    jobs = do.call(rbind, lapply(finished, `[[`, "job")),
    series = do.call(rbind, lapply(finished, `[[`, "series")),
    iterations = do.call(rbind, lapply(finished, `[[`, "iterations")),
    stopped_by_budget = stopped
  )
}

# Compare best WMAPE per series: average each arm over repeats, pair series run on both arms and
# summarize candidate minus baseline (negative is better) with a bootstrap 90% interval.
agent_eval_accuracy <- function(series) {
  ok <- series[!is.na(series$best_wmape), , drop = FALSE]
  if (!nrow(ok)) return(NULL)
  avg <- stats::aggregate(best_wmape ~ arm + case + series, ok, mean)
  wide <- merge(avg[avg$arm == "baseline", c("case", "series", "best_wmape")],
    avg[avg$arm == "candidate", c("case", "series", "best_wmape")],
    by = c("case", "series"), suffixes = c("_baseline", "_candidate"))
  if (!nrow(wide)) return(NULL)
  wide$diff <- wide$best_wmape_candidate - wide$best_wmape_baseline
  set.seed(20261204)
  boot <- replicate(2000, mean(sample(wide$diff, replace = TRUE)))
  list(pairs = wide, mean_diff = mean(wide$diff), ci = stats::quantile(boot, c(0.05, 0.95), names = FALSE))
}

# Overall verdict and its reasons. FAIL: the candidate has more failed jobs, or its mean paired
# WMAPE is worse than the baseline's by more than the tolerance. WARN: the 90% interval reaches
# past the tolerance. INCONCLUSIVE: no series finished on both arms.
agent_eval_verdict <- function(jobs, accuracy, tolerance) {
  failed <- function(arm) sum(jobs$arm == arm & jobs$status != "ok")
  reasons <- character()
  verdict <- "PASS"
  if (failed("candidate") > failed("baseline")) {
    verdict <- "FAIL"
    reasons <- c(reasons, sprintf("candidate failed %d jobs, baseline %d", failed("candidate"), failed("baseline")))
  }
  if (is.null(accuracy)) {
    return(list(verdict = if (verdict == "FAIL") "FAIL" else "INCONCLUSIVE",
      reasons = c(reasons, "no series finished on both arms")))
  }
  if (accuracy$mean_diff > tolerance) {
    verdict <- "FAIL"
    reasons <- c(reasons, sprintf("candidate mean best WMAPE is %.4f worse (tolerance %.4f)", accuracy$mean_diff, tolerance))
  } else if (accuracy$ci[[2]] > tolerance && verdict == "PASS") {
    verdict <- "WARN"
    reasons <- c(reasons, sprintf("90%% interval upper bound %.4f exceeds the tolerance %.4f; add repeats or series", accuracy$ci[[2]], tolerance))
  }
  if (!length(reasons)) reasons <- sprintf("no extra failures and mean WMAPE difference %.4f within tolerance %.4f", accuracy$mean_diff, tolerance)
  list(verdict = verdict, reasons = reasons)
}

# Markdown report of the run: arms, settings, spend, verdict, accuracy per case and series,
# search behavior, time and every job.
agent_eval_report <- function(ctx, results, accuracy, verdict, estimate) {
  jobs <- results$jobs
  f <- function(x, digits = 4) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = digits))
  arm_line <- function(arm) {
    a <- ctx$arms[[arm]]
    sprintf("- %s: `%s` at %s (finnts %s)%s", arm, a$ref, substr(a$sha, 1, 8), a$version,
      if (isTRUE(a$dirty)) " plus uncommitted changes" else "")
  }
  same <- identical(ctx$arms$baseline$sha, ctx$arms$candidate$sha) && !isTRUE(ctx$arms$candidate$dirty)
  per_arm <- function(fun) vapply(c("baseline", "candidate"), function(arm) fun(jobs[jobs$arm == arm, , drop = FALSE]), character(1))
  series_per_job <- function(x) sum(vapply(x$case, function(case) length(ctx$cases[[case]]$series_names), numeric(1)))
  behavior <- rbind(
    `Jobs ok / failed` = per_arm(function(x) sprintf("%d / %d", sum(x$status == "ok"), sum(x$status != "ok"))),
    `Local iterations per series` = per_arm(function(x) f(sum(x$local_iterations) / max(1, series_per_job(x)), 2)),
    `Global iterations per job` = per_arm(function(x) f(mean(x$global_iterations), 2)),
    `Invalid proposals per job` = per_arm(function(x) f(mean(x$invalid_proposals), 2)),
    `Duplicate proposals per job` = per_arm(function(x) f(mean(x$duplicate_proposals), 2)),
    `Searches stopped after invalid proposals` = per_arm(function(x) as.character(sum(x$exhausted_searches))),
    `LLM aborts` = per_arm(function(x) as.character(sum(x$llm_aborts))),
    `Goals reached` = per_arm(function(x) as.character(sum(x$goals_reached))),
    `Iterations changing 2+ settings` = per_arm(function(x) sprintf("%d of %d", sum(x$multi_change_iterations), sum(x$changed_iterations))),
    `Model fits copied from earlier iterations` = per_arm(function(x) as.character(sum(x$reused_fits))),
    `Median job minutes` = per_arm(function(x) f(stats::median(x$minutes, na.rm = TRUE), 1)),
    `LLM tokens in / cached / out` = per_arm(function(x) sprintf("%s / %s / %s",
      format(sum(x$input_tokens), big.mark = ",", scientific = FALSE),
      format(sum(x$cached_tokens), big.mark = ",", scientific = FALSE),
      format(sum(x$output_tokens), big.mark = ",", scientific = FALSE))),
    `Estimated USD` = per_arm(function(x) f(sum(x$usd), 2))
  )
  lines <- c(
    "# finnts Agent eval", "",
    sprintf("Run %s. Output: `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), ctx$out), "",
    arm_line("baseline"), arm_line("candidate"),
    if (same) "- Both arms are the same code: this is an A/A run that measures LLM noise." else NULL,
    sprintf("- Cases: %s; up to %d series each; max_iter %d; %d repeats; WMAPE goal %s; %d cores per job",
      paste(ctx$settings$cases, collapse = ", "), ctx$settings$series, ctx$settings$max_iter,
      ctx$settings$repeats, ctx$settings$goal, ctx$settings$cores),
    if (ctx$self_test) "- LLM: scripted self-test stand-in (no provider calls)" else
      sprintf("- LLM: %s; prices per million tokens: input $%s, cached $%s, output $%s; estimate before the run $%s",
        ctx$opts$model, ctx$price[["input"]], ctx$price[["cached"]], ctx$price[["output"]], f(estimate$usd, 2)),
    sprintf("- Spend: $%s tracked%s%s", f(sum(jobs$usd), 2),
      if (any(jobs$usd_estimated & jobs$usd > 0)) {
        sprintf(", including $%s estimated for crashed jobs", f(sum(jobs$usd[jobs$usd_estimated]), 2))
      } else "",
      if (results$stopped_by_budget) "; stopped early at the budget cap" else ""),
    "", sprintf("## Verdict: %s", verdict$verdict), "", paste0("- ", verdict$reasons), "",
    "## Accuracy: best WMAPE per series, averaged over repeats (lower is better)", ""
  )
  if (is.null(accuracy)) {
    lines <- c(lines, "No series finished on both arms.", "")
  } else {
    p <- accuracy$pairs
    lines <- c(lines,
      sprintf("- Mean: baseline %s, candidate %s; mean difference (candidate - baseline) %s, 90%% interval [%s, %s]",
        f(mean(p$best_wmape_baseline)), f(mean(p$best_wmape_candidate)), f(accuracy$mean_diff),
        f(accuracy$ci[[1]]), f(accuracy$ci[[2]])),
      sprintf("- Series better / worse / tied (within 0.0001): %d / %d / %d of %d",
        sum(p$diff < -1e-4), sum(p$diff > 1e-4), sum(abs(p$diff) <= 1e-4), nrow(p)), "",
      "| Case | Series | Baseline | Candidate | Difference |", "| --- | --- | --- | --- | --- |",
      sprintf("| %s | %s | %s | %s | %s |", p$case, p$series, f(p$best_wmape_baseline), f(p$best_wmape_candidate), f(p$diff)), "")
  }
  c(lines, "## Search behavior, time and spend", "", "| Measure | Baseline | Candidate |", "| --- | --- | --- |",
    sprintf("| %s | %s | %s |", rownames(behavior), behavior[, "baseline"], behavior[, "candidate"]), "",
    "## Jobs", "", "| Job | Status | Minutes | Local / global iterations | USD | Error |", "| --- | --- | --- | --- | --- | --- |",
    sprintf("| %s | %s | %s | %d / %d | %s | %s |", jobs$job_id, jobs$status, f(jobs$minutes, 1),
      jobs$local_iterations, jobs$global_iterations, f(jobs$usd, 2), gsub("[|\r\n]", " ", jobs$error)), "")
}

# Orchestrate one eval (or run a worker when --worker is given). Prints the plan and an estimate;
# a live run starts only with --run and within the spend cap. Stops before planning output when
# the output folder already contains files. Installs both arms, runs the jobs,
# writes jobs.csv, series.csv, iterations.csv and report.md to the output folder and returns
# 1 when the verdict is FAIL, 2 when it is INCONCLUSIVE, else 0.
agent_eval_main <- function(args, script) {
  agent_eval_guard()
  opts <- agent_eval_options(args)
  if (!is.na(opts$worker)) {
    agent_eval_worker(opts$worker)
    return(0L)
  }
  self_test <- isTRUE(opts$self_test)
  opts$baseline <- agent_eval_or(opts$baseline, if (self_test) "HEAD" else "origin/main")
  root <- normalizePath(file.path(dirname(script), "..", ".."), winslash = "/", mustWork = TRUE)
  settings <- agent_eval_settings(opts)
  if (!requireNamespace("processx", quietly = TRUE)) stop("The Agent eval needs the processx package.", call. = FALSE)
  cases <- agent_eval_load_cases(settings$cases, settings$series, opts$case_file)
  price <- if (self_test) c(input = 0, cached = 0, output = 0) else agent_eval_price(opts)
  plan <- agent_eval_jobs(settings)
  estimate <- agent_eval_estimate(plan, cases, settings, price, opts)
  arms <- list(baseline = agent_eval_resolve_arm(root, opts$baseline),
    candidate = agent_eval_resolve_arm(root, opts$candidate))
  out <- agent_eval_or(opts$out, file.path(tools::R_user_dir("finnts", "cache"), "agent-eval",
    format(Sys.time(), "%Y%m%d-%H%M%S")))
  # job folders and result files have fixed names, so an earlier eval's files in
  # the same folder would be resumed or read as this eval's results
  if (length(list.files(out, all.files = TRUE, no.. = TRUE))) {
    stop("--out must be a new or empty folder; ", out, " already contains files.", call. = FALSE)
  }
  max_usd <- as.numeric(opts$max_usd)

  cat("finnts Agent eval plan\n")
  for (arm in names(arms)) {
    cat(sprintf("  %-9s %s at %s%s\n", arm, arms[[arm]]$ref, substr(arms[[arm]]$sha, 1, 8),
      if (isTRUE(arms[[arm]]$dirty)) " plus uncommitted changes" else ""))
  }
  cat(sprintf("  cases     %s\n", paste(sprintf("%s (%d series)", names(cases),
    vapply(cases, function(case) length(case$series_names), integer(1))), collapse = ", ")))
  cat(sprintf("  search    max_iter %d, %d repeats, goal %s; %d jobs, %d at a time, %d cores each\n",
    settings$max_iter, settings$repeats, settings$goal, nrow(plan), settings$jobs, settings$cores))
  if (self_test) {
    cat("  LLM       scripted stand-in; provider credentials are unset in workers\n")
  } else {
    tokens <- function(x) format(x, big.mark = ",", scientific = FALSE)
    cat(sprintf("  LLM       %s; about %d calls, %s input and %s output tokens, est. $%s (cap $%.0f)\n",
      opts$model, estimate$calls, tokens(estimate$input), tokens(estimate$output),
      if (is.na(estimate$usd)) "unknown" else formatC(estimate$usd, format = "f", digits = 2), max_usd))
  }
  cat(sprintf("  output    %s\n", out))
  if (!self_test && !isTRUE(opts$run)) {
    cat("Dry run only. Add --run to start; a live run spends LLM tokens.\n")
    return(0L)
  }
  if (!self_test) {
    if (is.null(price)) {
      stop("No price is known for ", opts$model, "; pass --input-usd-per-mtok and --output-usd-per-mtok.", call. = FALSE)
    }
    if (estimate$usd > max_usd) {
      stop(sprintf("The estimate ($%.2f) exceeds the $%.0f cap; use a smaller size or raise --max-usd.", estimate$usd, max_usd), call. = FALSE)
    }
    renviron <- path.expand("~/.Renviron")
    if (!nzchar(Sys.getenv("AZURE_OPENAI_ENDPOINT")) && !nzchar(Sys.getenv("OPENAI_API_KEY")) && file.exists(renviron)) {
      readRenviron(renviron)
    }
    if (!nzchar(Sys.getenv("AZURE_OPENAI_API_KEY")) && !nzchar(Sys.getenv("OPENAI_API_KEY"))) {
      stop("Set AZURE_OPENAI_ENDPOINT and AZURE_OPENAI_API_KEY, or OPENAI_API_KEY, before a live run.", call. = FALSE)
    }
  }

  for (folder in c("libs", "cases", "jobs", "logs", "projects")) {
    dir.create(file.path(out, folder), recursive = TRUE, showWarnings = FALSE)
  }
  for (name in names(cases)) saveRDS(cases[[name]], file.path(out, "cases", paste0(name, ".rds")))
  for (arm in names(arms)) {
    cat(sprintf("Installing %s (%s)...\n", arm, arms[[arm]]$ref))
    arms[[arm]] <- agent_eval_install_arm(root, arms[[arm]], file.path(out, "libs", arm),
      file.path(out, "logs", paste0("install-", arm, ".log")))
  }
  ctx <- list(out = out, script = script, opts = opts, settings = settings, cases = cases,
    arms = arms, price = price, self_test = self_test, max_usd = max_usd)
  results <- agent_eval_run_jobs(plan, ctx)
  if (is.null(results$jobs)) stop("No job finished.", call. = FALSE)
  accuracy <- if (is.null(results$series)) NULL else agent_eval_accuracy(results$series)
  verdict <- agent_eval_verdict(results$jobs, accuracy, as.numeric(opts$wmape_tolerance))
  utils::write.csv(results$jobs, file.path(out, "jobs.csv"), row.names = FALSE)
  if (!is.null(results$series)) utils::write.csv(results$series, file.path(out, "series.csv"), row.names = FALSE)
  if (!is.null(results$iterations)) utils::write.csv(results$iterations, file.path(out, "iterations.csv"), row.names = FALSE)
  report <- agent_eval_report(ctx, results, accuracy, verdict, estimate)
  writeLines(report, file.path(out, "report.md"), useBytes = TRUE)
  cat("\n", paste(report, collapse = "\n"), "\n", sep = "")
  if (identical(verdict$verdict, "FAIL")) 1L else if (identical(verdict$verdict, "INCONCLUSIVE")) 2L else 0L
}
