# finnts 0.8.0

## Dependency Changes

- finnts no longer depends on `hts`, which fails CRAN checks, or `feasts`; hierarchy code is now built in.
  - Series names, saved hierarchy files and prepared data are unchanged, so existing projects keep working.
  - Reconciled forecasts match `hts`, except for the `hts` defects fixed below.
  - Differencing uses the same KPSS test and decisions as before.

## Improvements

- `create_custom_model()` creates reusable local/global forecasting models from business rules, validated against worked examples.
  - Approval is manual in interactive sessions or automatic.
- Custom models train on a new `C1` recipe selected through `recipes_to_run`, alone or beside built-in models.
  - Built-ins retain stationary, Box-Cox, outlier cleaning, multistep, feature selection, simple averages, ensembles, Spark and inner parallelism.
  - Agent iterations and updates always run compatible custom models and show them beside the best model.
- Added `chat_copilot()` as an optional GitHub Copilot CLI alternative to ellmer for Agent workflows and `create_custom_model()`.
  - Defaults to automatic model selection, with isolated conversations and tool-disabled requests.
  - Custom-model authoring checks Copilot's JSON responses locally against the requested types and needs S7.
  - Copilot saves CLI-local session state under R's temporary directory.
  - Authentication errors list GitHub CLI install, sign-in, and retry steps with a link to the setup guide.
- Added `detect_hierarchy()` for explicit, read-only standard/grouped selection using nesting checks.
  - Optionally cleans inactive series compatibly with preprocessing.
  - Agent detection shares this structural analysis; explicit `prep_data()` choices are unchanged.
  - Missing combo values form an `"NA"` label, as in `prep_data()` combo names, instead of raising an error.
  - A column with both missing values and the literal text `"NA"` raises an error instead of merging them.
- Improved model selection balances accuracy and plausibility, preserves supported growth and seasonality, and rejects invalid predictions.
- Added the local `naive` model, repeating the last observed value, to default standard runs and every Agent iteration.
- `update_forecast()` now includes `naive` and `snaive` in default models for new or failed series.
- Added `validate_prepared_input()` to check input data against Finn's preparation rules without starting a run or writing files.
  - Reports every failed rule using the messages `prep_data()` would raise, instead of stopping at the first.
  - Also checks that `date_type` matches the date spacing.
  - For hierarchies, also checks every series and external regressor can be prepared, with `prep_data()` errors.
  - Describes how preparation treats the data: future rows, padded gaps, missing values, removed series, total rows and short histories.
- `inner_parallel = TRUE` again tunes and refits models in parallel with tune 2.x, reusing the existing worker pool.
  - Local worker pools stop and the caller's `future` plan is restored when each step finishes, fails or is cancelled.
  - When series run one after another, worker processes now start once and are reused instead of restarting per series.
  - Pools are sized to the available work and respect `num_cores` and container CPU limits.
  - On Spark, each series starts one pool, shared by its feature selection, training and Agent iterations.
  - On Spark, each series' inner workers share its executor node's cores; see the parallel processing vignette.
- Simple model averages are computed up to 50 times faster, with identical results.
- `prep_data()` on Spark no longer preps partial series to infer its output columns, skipping one Spark job.
- On mounted Spark storage, several Agent steps use up to 16 driver workers instead of one series at a time.
  - These are best-run logging, global-model finalization and final local forecast reads.
  - In a 1,000-series Synapse test these steps took 1-5 ms per series instead of 56-352 ms.
  - Saved files are unchanged.
- Small CSV files are read and written with fewer `vroom` threads, which is faster on many-core machines; files are unchanged.
  - Setting the `VROOM_THREADS` environment variable keeps `vroom`'s own thread choice.
- Each Agent series, and the global search, lists its run logs once at the start instead of after every iteration.
  - Later iterations read their own run logs by exact path, so reasoning sees the same history, including rejected iterations.
  - Blob and OneDrive storage keep listing on every iteration.
- `iterate_forecast()` now gets series names from input file names and saved EDA results instead of reading every input file.
  - Only input files whose series EDA doesn't name are read. Series names that look numeric, such as `"001"`, stay text.
- A restarted `iterate_forecast()` finishes a global iteration that was cut off after training, instead of training it again.
  - The iteration keeps its run name and counts toward `max_iter`.
  - It writes the run-log values and best-run records it would have written had it not been cut off.
  - It is resumed only with the same `seed` and only if its settings are still valid.
  - Otherwise, or if finishing it fails, a new iteration starts as before.
  - Agent runs with custom models start a new iteration, as before.
- Model training and `update_forecast()` refits are faster, with identical forecasts and saved models.
  - Models without hyperparameters, such as `snaive` and `arima`, are checked on validation splits one at a time.
  - They stop at the first split that fits, instead of being fitted on all of them.
  - Multistep xgboost tuning and back-test fits skip xgboost's per-round training-set evaluation.
  - Multistep xgboost no longer warns when `min_n` exceeds the training rows.
  - Tuning and back-tests compute only RMSE; `yardstick`, already installed with tune, is now a direct dependency.
  - Stationary forecasts are undifferenced with vector operations, and global models split their forecasts by series once.
- Agent iterations read less after each forecast run, with the same results.
  - A local iteration no longer lists the `forecasts` folder for condensed files, which a one-series run never has.
  - A global iteration reads its forecasts for all series once instead of twice.
- `summarize_models()` reads each global run's model file and summarizes its models once, not once per series that run won.
  - For those series, chronos2 permutation importance is now one shared draw per global run, not one per series.
  - All other summary values are unchanged.
- On Spark, the EDA, best-model selection and model summary stages run several series per task instead of one.
  - This saves the 10 to 14 s each new task spends loading packages.
  - Tasks are capped at four per Spark slot (`spark.executor.cores` per executor times the executor count).
  - Without `spark.executor.cores`, as on Databricks, each series keeps its own task. Outputs are unchanged.
- Drops the `plyr` and `gtools` dependencies; average model IDs and combined CSV reads are unchanged.
- Automatic MARS tuning skips exhaustive pruning, which can exceed 15 minutes per fit; MARS grids and forecasts change once.
  - Saved runs keep their chosen pruning when `update_forecast()` refits without retuning.
- Global model tuning sends each worker only its own validation split instead of all of them.
  - In an 8,205-series Synapse test, training peaked at 40 instead of 72 GB and took 56 instead of 62 minutes.
  - Forecasts were identical in that test.
  - In rare near-ties, global xgboost can pick different hyperparameters, because a split's later candidates now continue its random draws.
- Hierarchical reconciliation on a local machine sends each worker only its own model's forecasts, not every model's.
  - Large hierarchies reconciled with many local workers could run out of memory. Reconciled forecasts are unchanged.
- `prep_data()` on a local machine sends each worker only its own series' input rows instead of the whole input.
  - In an 8,205-series test each of 14 workers received a 63 MB copy of the input. Prepared data is unchanged.
- Hierarchical `final_models()` checks reconciled forecasts series by series without rescanning the whole table for each series. Results are unchanged.
  - On mounted Spark storage it reads series' prepared histories on up to 16 driver workers, not one at a time.
  - If those workers cannot start or fail, it reads the histories one at a time as before.
- Model workflows and trained models no longer carry hidden copies of the data and workflows that built them.
  - Each saved workflow previously held one series' data for every recipe and every other workflow (17 MB in a test).
  - Saved `prep_models` workflow files and trained model files are smaller, and tuning tasks send less data. Training forecasts are unchanged.
  - Multistep models with feature selection, and `update_forecast()` refits that change the forecast horizon, no longer carry the training data.
  - Existing runs keep their saved files until they are rerun.

## Bug Fixes

- Nonnegative reconciliation keeps its weights when only one bottom series stays above zero in a period.
  - `hts` used unweighted values there, which gave less accurate reconciled forecasts.
- Grouped hierarchies whose combo columns are all numeric now reconcile instead of failing or mixing up group forecasts.
- Standard hierarchies with a single combo column now reconcile instead of failing.
- Reconciliation is more numerically accurate when reconciliation weights differ by many orders of magnitude.
- Multistep `svm-poly` now tunes its polynomial degree as a whole number from 1 to 3, as the regular `svm-poly` does.
  - Fractional degrees could make it return non-finite forecasts, so the model failed with "model is missing future forecast".
  - Earlier saved fits and grids refit with the degree truncated to a whole number, as kernlab trained them.
  - Forecasts of multistep `svm-poly` runs, including `update_forecast()` refits of earlier fits, can change.
- Hyperparameter tuning now picks among candidates with a finite RMSE on the most validation splits, then lowest average RMSE.
  - A candidate that failed on most splits could previously win on a few easy ones and then fail its refit.
  - Tuned models whose candidates all scored on every split choose the same hyperparameters as before.
- Training failures now name their cause.
  - "model is missing future forecast" adds the error of the future-forecast split.
  - "All models failed to train" lists each model's error in `train_models()`.
  - If every ensemble model fails for a series, `ensemble_models()` adds that list to its incomplete-series note.
- Agent iterations reject `stlm-arima` and `stlm-ets` seasonal periods too long for the training data, and ask for new ones.
  - Each period must be less than half of the periods models train on in the most recent validation split.
  - `tbats` is not limited; it drops periods it can't fit and still forecasts.
  - `stlm-arima` or `stlm-ets` proposed alone with default seasonal periods are rejected when a default breaks the limit.
  - For example, monthly 12 needs at least 25 training periods. Lists with other models keep the defaults.
  - A new version's first iteration no longer replays earlier runs whose seasonal periods break the limit.
  - The reasoning prompt states the limit; longer periods previously failed `stlm-arima` and `stlm-ets` on every retry.
- Listing a run's files in a shared output folder no longer loads every file name in the folder into R.
  - `get_forecast_data()` aborted R ("recursive gc invocation") on a folder of about 650,000 files from earlier runs.
  - Run-specific listings now keep only the run's matching files; the files found are unchanged.
  - A folder that cannot be read still raises an error instead of looking empty.
- `update_forecast()` refits multistep models trained with feature selection on the model's own per-lag features.
  - A saved multistep model previously pointed at the training loop's shared feature list.
  - A refit then used the features of whichever model trained last for that series, often an R2 model's single horizon.
  - For runs trained with this version, `update_forecast()` forecasts can differ from earlier versions on the same data.
  - Runs trained by earlier versions refit as before.
- Global models trained with `inner_parallel = TRUE` no longer run out of memory with `future` 1.76.0 to 1.82.0.
  - Those versions made each tuning task send its worker extra copies of its data, several GB for large global models.
  - Worker pools now turn this off; forecasts are unchanged.
  - finnts now requires `future` 1.67.0 or later; earlier versions send similar copies.
- `prep_data()` no longer stops with "need at least two non-NA values to interpolate" when cleaning sparse series.
  - This happened when `clean_outliers` and `clean_missing_values` were both `TRUE` and a series had fewer than two observed values.
  - That series keeps its uncleaned target in `Target_Original`, as other columns with too few values already did.
  - Other series are unchanged.
- Agent run metadata, from `get_best_agent_run()` and the saved `run_metadata`, now keeps every series' settings as written.
  - Previously a setting used by few series, such as `lag_periods = "1---2"`, could be saved as `NA` or `TRUE`.
  - This happened because column types were guessed from a sample of series.
  - Runs without such values save identical files.
- Final Agent forecasts and hierarchical reconciliation now use each series' iteration recorded in the saved `run_metadata`.
  - Previously a best-run record changed after the metadata was saved could make the forecast come from a different iteration.
  - These steps no longer list the project's logs folder.
- On Spark, each Agent series task now receives only the settings it needs.
  - Previously every task also carried the global search's results, EDA and best-run tables.
  - On large runs this could reach gigabytes and fail with a `writeBin ... ignoring SIGPIPE` error.
- When Spark re-runs a finished Agent series task, such as after losing cached results, it now stops without repeating work.
  - Previously a series could run more than `max_iter` iterations.
  - Previously an update series repeated its reads and preparation checks before reusing its saved update.
  - A series whose best model is a global model missing the accuracy goal still counts its saved iterations, as before.
- On Spark and `local_machine`, an Agent series whose R process crashes no longer stops `iterate_forecast()` or `update_forecast()` at once.
  - Examples are a segfault in a model's compiled code, or the operating system ending the process for lack of memory.
  - Each series runs in its own process.
  - A crash is reported with the series, its iteration and step, and the reason.
  - The series then runs again after its completed iterations, up to 4 attempts.
  - After 4 crashes the run stops with that message.
  - Refits with previous settings instead fall back to default inputs like other failed series; custom-model runs stop.
  - On `local_machine`, Agent series each start a fresh R process (a few seconds) instead of reusing a worker pool.
  - Sequential runs and saved files are unchanged.
- Models failing on every validation or back-test split now report the underlying error, not a missing `.pred` column.
- Grouped hierarchical forecasts now reconcile when a combo variable has missing (blank) values.
  - Missing values form the `"NA"` group already used in combo and hierarchy names, so series names and hashes are unchanged.
  - A combo column with both missing values and literal `"NA"` text now errors instead of merging them.
  - Previously reconciliation failed with `'i' and 'j' must not contain NA` after every model had trained.
  - Runs that already saved a hierarchy with missing labels need a new run or `overwrite = TRUE`.
- Combo values that are blank after trimming whitespace are now treated as missing values instead of stopping preparation.
  - Like other missing values, they form the `"NA"` label in series and hierarchy names, such as `North--NA` or `Site_NA`.
  - Empty cells now give the same result whichever file reader produced them.
  - `validate_prepared_input()` rule `R6` passes and names the affected columns; `detect_hierarchy()` accepts blanks too.
  - Numeric combo columns, targets and external regressors are unchanged, and existing series names do not change.
- A combo column mixing missing or blank values with the literal text `"NA"` now has a clear outcome.
  - Bottoms-up forecasts warn and keep combining them into one series, as before.
  - Standard hierarchies now stop with the error grouped hierarchies already raise, naming the column.
  - Previously some standard-hierarchy inputs failed later with an unclear `hts` error.
  - The duplicate-row error now also explains that blank, missing and `"NA"` values share one label.
- Hierarchy-level external regressors now reach bottom series whose names start with a digit, such as numeric cost centers.
  - Previously these series silently received missing regressor values.
  - Series names are unchanged.
- Hierarchical preparation now stops with a clear error when two series map to the same name after name cleanup.
  - For example, combo values differing only by `.` versus `_`. Such series were previously merged silently.
- Hierarchical reconciliation accepts finite zero and underflowing residual MSE.
  - A numerical floor keeps inverse-MSE weights finite, including discontinued series with zero backtest targets.
  - Existing nonnegative confidence bounds and errors for nonfinite MSE are preserved.
- `get_agent_forecast()` reads the exact required final artifact and errors when it is missing.
  - Missing CSV forecasts no longer return an empty table; storage and read failures propagate.
- Agent finalization preserves numeric-looking run identities and leading-zero series names when rewriting completion metadata.
- Agent forecast updates now detect when an existing standard-hierarchy parent name (`A`, `B`, `AA`, ...) refers to a different group.
  - Standard-hierarchy parents are named by position, so such updates could reuse another group's history or model choice.
  - Standard-hierarchy Agent versions stop with an error that lists the changed groups.
  - In bottoms-up Agent versions, series from a standard-hierarchy global model count as failed updates.
  - Within the failure limit (20% of series, at least 10) they get default forecasts.
  - Above the limit, the update stops with the same explanation.
  - Adding groups that sort after existing ones, or adding and removing series within a group, still updates normally.
  - Grouped hierarchies are unchanged.
  - Replacing every bottom series within an unchanged parent also works; saved input values tell it apart from a reassignment.
  - Added or removed series that reorder the hierarchy levels are also detected from those saved input values.
  - The error then shows each changed group's original column values.
  - Keep the same parent groups, or start a new history with `iterate_forecast()`.
- Agent forecast updates without a completed earlier Agent version now explain what is missing.
  - The error lists the run logs searched, versions found and what each incomplete version lacks.
  - It suggests restoring the Agent history or starting a new one with `iterate_forecast()`.
  - Request-ID update setups stop before writing a new version; retrying the same request still resumes an interrupted update.
  - Setup and update checks share completion rules: every required final output, including any hierarchy summary, must have rows.
- Agent run logs are always read as CSV with text `run_id` and `request_id`.
  - Projects saving parquet outputs now find their Agent history, and numeric-looking request IDs resume the right run.
  - Recording a request ID changes only that run's own log, adding no other columns.
  - Custom-update marker writes also preserve exact request IDs, including leading zeros and values beyond numeric precision.
  - Already-corrupted identifiers are not migrated.
- finnts imports `%||%` from rlang, so code using it no longer fails on R versions before 4.4.
- Croston now preserves historical actuals in backtests and downstream CSV outputs and model averages.
  - Negative targets are still clamped to zero for Croston training only.
- Hierarchical external-regressor mapping requires one observed value per source grain/date instead of distinct-count reduction.
  - Validated composite grains are used when single columns are insufficient.
  - Additive level drivers are summed once per source entity within each node's actual membership.
  - Conflicting bottom values and ambiguous source grains fail explicitly.
  - Standard intermediate nodes no longer inherit grand-total driver values.
  - Newly prepared regressor values may change; existing saved runs are not migrated.
- New Agent versions with multiple combo columns but only one retained series use bottoms-up forecasting.
  - This avoids invalid hierarchical construction; EDA and iteration prompts reflect the input scope.
  - Existing-version resumes preserve the saved forecast approach and uploaded inputs.
  - Resumes still reject changed logged settings.
  - New versions use current detection; updates across outer-approach changes still require fresh iteration.
-   Default forecasts retry locally after three Spark execution failures, matching local-model updates without bypassing forecast-quality checks.
-   Fixed chained hierarchical forecast updates, including older runs without saved source forecasts.
  -   Preserves saved model selections; older runs reuse saved models,   averaging when needed.
    -   Handles interrupted updates and changes to hierarchy membership.
-   Forecast updates verify saved models and forecasts, refit damaged results, and recover interrupted logging without rewriting valid outputs.
  -   Shared global updates preserve valid local winners; preparation, artifact formats, and worker payloads are unchanged.
  -   Restart checks do not prevent concurrent attempts from overwriting files.
-   Fixed future actuals becoming `0` with `clean_outliers = TRUE`; they remain `NA`, while backtests retain original actuals.
-   Nonnegative hierarchical reconciliation caps inverse-error weight ratios at `1e15`, reducing slowdowns from near-perfect fits without adding timeouts.
  -   Extreme-weight forecasts may change; valid weights and negative-allowed reconciliation remain unchanged. Invalid residual variances produce actionable errors.
-   Local and ADLS-mounted workflows read known artifacts by exact path and reuse necessary listings, reducing repeated storage discovery.
  -   Condensed forecast getters preserve batch precedence; storage failures propagate, while optional missing files and valid empty CSVs remain supported.
  -   Legacy reads, remote downloads, and Spark data-frame routing remain unchanged.
-   `update_forecast()` excludes removed series before update routing, avoiding missing-artifact errors; new series retain default local forecasts.
-   Global Agent iterations compare only hierarchy approaches supported by their input scope and consolidated EDA.
  -   Pre-expanded hierarchy `ID` inputs use `bottoms_up` internally, followed by one outer reconciliation.
  -   Bottom-level inputs may compare `bottoms_up` against their detected standard or grouped hierarchy after bottom-level reconciliation.
-   `iterate_forecast()` skips completed global optimization and resumes unfinished local series; incomplete metadata or higher iteration targets retain retries.
-   Forecast updates choose the newest completed predecessor with nonempty required final outputs, skipping canceled or incomplete versions.
  -   Required outputs include run metadata, forecasts, model summaries, and EDA; hierarchical runs also require hierarchy summaries.
  -   Predecessor metadata validates reuse fields only; other final outputs are not checked for schema, combo, or model identity.
  -   Storage and read failures remain hard errors during predecessor selection.
-   Agent duplicate detection treats `NULL` defaults, equivalent explicit values, and reordered multipart settings as identical, avoiding redundant iterations.
-   Trimmed character combo boundaries before validation and hashing, aligning artifacts across workflows; normalization collisions fail early.
-   Agent EDA summaries report absent outlier dates and omit non-finite regressor-lag correlations, keeping infinite values out of LLM context.
-   Missing intermediate forecasts now explain incomplete or inconsistent runs and recommend restarting or regenerating the missing step.
-   Validated custom `seasonal_period` values reach `stlm-arima`, `stlm-ets`, and `tbats`; default `NULL` remains logged as `NA`.
-   Agent seasonal-period proposals require values above one; exhausted correction retries preserve and finalize the best forecast.
  -   Yearly defaults use two- and three-year periods; earlier-version replay presents default-backed settings as literal `NULL`.
  -   Invalid legacy seasonal periods warn once with their original value, then use cadence defaults during replay and forecast updates.
-   Agent reasoning validates all proposed settings, using typed correction retries and graceful exhaustion.
  -   Retries reuse history; completed iterations refresh it once. Current-version runs control iteration limits, accuracy signals, duplicates, and change budgets.
  -   Earlier versions remain replay context; external-regressor exploration has no separate cap beyond the overall iteration limit.
  -   Canonical lag, rolling-window, and seasonal-period settings prevent reordered, default, or previously tested configurations consuming additional changes.
  -   Finalization and verification avoid repeated listings; best-run listing failures propagate as storage errors.
-   Multistep models no longer silently lose back-test refits on inner-parallel workers that had not loaded finnts.
-   Fixed a bug in leave-one-feature-out (LOFO) feature selection; it now works for monthly, quarterly and yearly local models.
  -   Selected features, forecasts and runtimes change for these feature-selection runs; existing saved runs are unchanged.
  -   LOFO is the slowest selection step; `inner_parallel = TRUE` runs it in parallel.
  -   LOFO now respects `num_cores` and shares the inner worker pool.
-   Simple model averages are no longer silently dropped when an inner-parallel worker fails, which could change the selected model.
  -   Failed averages are recomputed in the main process with a warning.
-   Replaced deprecated `dials::grid_latin_hypercube()` and timetk rolling-window calls that relied on deprecated `purrr::cross_df()`.
  -   Prepared features and ensemble grids are unchanged, except with `num_hyperparameters = 1`, where ensembles pick their setting like individual models.
    -   Results remain reproducible for a given seed.
-   Fixed `prep_data()` on Spark failing at its final step when `stationary` or `box_cox` is on.
  -   The default `stationary = TRUE` was affected; Agent workflows were not.
-   Spark step reconnects now reuse the original connection method, such as `"synapse"` or `"databricks"`, and app name.
-   C1 source fingerprints from Spark-table input now match local input, so prep no longer reports false source changes.
  -   Standard C1 runs first prepped from a Spark table before this fix need a new run.
-   `get_forecast_data()` and `final_models()` no longer fail on Parquet runs with model averages; saved files are unchanged.
-   Parquet outputs no longer fail on Windows when `final_models()` rewrites forecasts it just read.
-   On Synapse and Databricks mounts, outputs Spark tasks just wrote are re-read briefly when missing or out of date.
  -   Avoids intermittent "missing a best model" and "No trained models found" Agent retries.
  -   Model summaries wait for each series' chosen model instead of failing on an old forecast copy.
-   Multistep glmnet, xgboost, cubist, mars and svm models now train when finnts is loaded but not attached.
  -   Previously they were silently dropped, for example in `finnts::` calls or background jobs.
-   Inner parallel pools now start on a free port, so concurrent Spark tasks no longer fail on port clashes.

## Breaking Changes

-   Requires R 4.3 and tune 2.0.1 or later; minimum dials, parsnip, recipes, rsample and workflows versions also rise.
  -   Current CRAN releases of required packages no longer install on older R; for example, modeltime's xgboost import needs R 4.3.
  -   Adds `future`, `future.apply` and `parallelly` imports; all were already installed through existing dependencies.
  -   Forecasts may shift once when upgrading from tune 1.x, because tune 2.x seeds resampling differently.
  -   Upgrade Spark cluster libraries to these versions before installing this finnts version.
-   Custom models may declare `future`, `future.apply` and `parallelly`, but no longer `plyr`, `gtools`, `hts` or `feasts`; re-register any that did.

# finnts 0.7.0

## Improvements

- New AI Agent Capabilities
  - `iterate_forecast()` can use LLM's to find the optimal combination of data and inputs to create the most accurate forecast. 
  - `update_forecast()` can take previously trained models from `iterate_forecast()` to create forecasts on new data fast.  
  - `ask_agent()` can be used to ask questions about the forecast, data, or models to get insights.
  - Helper functions `set_project_info()` and `set_agent_info` to assist in iterating and updating forecasts. 
  - New functions to retrieve information from agent runs:
    - Added `get_agent_forecast()` to retrieve the final forecast output from an agent run.
    - Added `get_best_agent_run()` to retrieve the run metadata information from an agent run. 
    - Added `get_summarized_models()` to retrieve model summary information from an agent run.
    - Added `get_eda_data()` to retrieve the exploratory data analysis results from an agent run.

- New Chronos2 Model Integration
  - Added Chronos2, in addition to the existing model, to support zero-shot forecasting
  - It supports both historical and future external regressors
  - It can be used as a global model
  - Added a Chronos controller, which will support other Chronos variant API POST requests as well
  - Added two new package dependencies: `jsonlite` and `httr`
  - Integrated Chronos2 into the finn agent workflow
  - Added `chronos-bolt-base`: uses the Chronos2 API without external regressors, with `model_type = "chronos-bolt-base"`.
  - Added lightweight `chronos-bolt-tiny`: shares the Chronos API without external regressors, with `model_type = "chronos-bolt-tiny"`.

- New TimesFM Integration
  - Added TimesFM as a new foundation model for zero-shot time series forecasting
  - TimesFM is a local-only model (not global) that does not support external regressors
  - Uses its own API endpoint, configured via `TIMESFM_API_URL` and `TIMESFM_API_TOKEN` environment variables
  - Supports daily, weekly, monthly, quarterly, and yearly frequency data

- New TimeGPT Integration
  - Added TimeGPT in addition to existing model to support zero shot forecasting
  - Added support for both historical and future external regressors
  - Added timegpt-long-horizon model
  - Added finetuning for depth and layers
  - Enabled TimeGPT as a global model
  - Added support for padding time series that don't meet minimum data requirements
  - Integrated TimeGPT into the finn agent workflow
  - Optional `nixtlar` enables TimeGPT on R 4.1+; core FinnTS remains available on R 4.0.

- Updated Train Model function
  - Added debug arg to trace error while training over various models
  - Fixed differencing restoration for combo data in global models.
    
- `prep_data()` removes outliers from training data while retaining them in time-series cross-validation testing splits.

- Adaptive daily ARIMA to reduce runtime
  - Users continue to select `"arima"`; daily workflows now use the bounded `arima_fast` engine while non-daily workflows retain classic `auto_arima` behavior.
  - Daily ARIMA validates nonseasonal, weekly-difference, 364/365-day-difference, and Fourier-with-ARIMA-errors strategies on an internal holdout, then refits the simplest competitive strategy.
  - Outer backtests retain original targets when outlier cleaning is enabled.
  - Daily candidate searches use nonseasonal frequency-one ARIMA fits and never construct the expensive period-365 seasonal state-space model.
  - Failed daily ARIMA candidates use another validated strategy or deterministic drift, without timeouts or process termination.
  - Agent summaries report ARIMA engine, strategy, transformed/effective orders, Fourier/seasonal settings, validation WMAPE, candidate scores, and fallback status.
  - Declared `forecast` in `Imports`, reusing the mature ARIMA implementation already required transitively by `modeltime`.
  - This adds no runtime service, credentials, or network surface and preserves the existing open-source dependency chain.

- Updated optional variable importance to `vip` 0.5.0 from its maintainer's r-universe; `vip` remains in `Suggests`.
  - Declared `ranger` in `Suggests`; Boruta feature selection explicitly uses its ranger adapter after Boruta 10.0 changed defaults.
  - FinnTS works without feature-selection packages; requesting unavailable feature selection fails with installation guidance.
  - Without `vip`, model summaries retain everything except variable importance.

## Bug Fixes

-   Avoided MARS tuning failures by excluding CV pruning from automatic grids; explicit multistep CV pruning uses bounded folds.
-   Fixed non-ASCII combo hashing across readers, preventing mismatched input, EDA, forecast paths and `subscript out of bounds` errors.
-   Excluded models with incomplete backtest folds from best-model ranking while retaining complete candidates.
-   Fixed `null_converter()` crash in agent workflow when input is `NA`.
-   Added exponential-backoff retries, up to three, for transient Chronos and TimesFM failures: HTTP 429, 5xx, and connection errors.
-   Fixed hierarchical forecast reconciliation failure caused by floating-point Target discrepancies across models.
-   Improved error messages during hierarchical reconciliation to include the underlying error for easier debugging.
-   Fixed aggregation error when running hierarchical forecasts with standard hierarchy approach.
-   Fixed hierarchical issues when a combo variable contains a single unique value.
-   Fixed issue when reconciling standard hierarchical forecasts.
-   Fixed weighted mape calculation when target variable has negative values.
-   Support for latest xgboost 3x version.
-   Fixed model summary for global models by considering average models too.
-   Fixed global-model failures when future external-regressor values exist for only some series.
-   Fixed issue around NA handling with external regressors. 
-   Fixed issue when reconciling hierarchical forecasts that are very close to zero.
-   Fixed issue when checking if best models have been selected before. 
-   Fixed multistep Cubist, GLMnet, MARS, polynomial SVM, and radial SVM failures caused by non-unique fiscal date-index joins expanding assessment rows.
-   Multistep prediction preserves one row per assessment and rejects missing, duplicate, padded, truncated, recycled, or non-finite outputs.
-   Removed XGBoost multistep prediction padding and truncation that previously masked row-alignment defects.
-   Custom multistep `lag_periods` propagate through feature engineering, selection, training, and updates; uncovered horizons are appended as final lag boundaries.

## Breaking Changes

- `experiment_name` within `set_run_info()` has been changed to `project_name` to comply with new AI agent capabilities. 
- Migrated from `qs` to maintained, CRAN-ready [`qs2`](https://CRAN.R-project.org/package=qs2) for fast serialization and improved compression.
  - Existing `.qs` artifacts are incompatible with `qs2` and must be regenerated.

# finnts 0.6.0

## Improvements

-   Shortened global model list to just xgboost
-   Faster xgboost model training for larger datasets 
-   Faster feature selection for global model training
-   Added `seasonal_period` within `prep_models()` for more control over multiple seasonal periods in models like tbats

## Bug Fixes

-   Error in formatting of training data for global models
-   Error when using multiple external regressors with future values
-   Remove `target_log_transformation` within `prep_data()`, since `box_cox` has now replaced it for automated power transformations
-   Error when running hierarchical forecasts with weekly data

# finnts 0.5.0

## Improvements

-   Added support for hierarchical forecasting with external regressors
-   Allow global models for hierarchical forecasts
-   Multistep horizon forecasts for R1 recipe, listed as `multistep_horizon` within `prep_data()` 
-   Always save the most accurate model average, even when unselected, improving scalability for larger datasets.
-   Automatically condense large forecasts (+3k time series) into smaller amount of files to make it easier to read forecast outputs
-   Improved weighted MAPE calculation across all time series
-   Changed default for box_cox argument in `prep_data()` to FALSE
-   Support for spark version 3.4 in Azure Synapse/Fabric

## Bug Fixes

-   Error in run_type column join in final forecast output
-   Error in running feature selection

## Breaking Changes

-   Minimum R version now set to R 4.0 to comply with package dependency minimum version for tune

# finnts 0.4.0

## Improvements

-   Tidymodels speed up
-   Added `arimax` for ARIMA forecasting with engineered features and supplied external regressors.
-   Automated feature selection, refer to feature selection vignette for more details
-   Error handling in hierarchical forecast reconciliation
-   Box-cox and differencing transformations
-   Added new function, `list_models()`, that lists available models in the package 

## Bug Fixes

-   Best model selection
-   Hierarchical forecast reconciliation

# finnts 0.3.0

## Improvements

-   Added Spark data-frame input support for forecasting millions of time series across a cluster.
-   Updated train/validation/test process for multivariate ML models.
-   Added independently callable forecasting components for finer workflow control and production pipelines.
    -   `prep_data()`
    -   `prep_models()`
    -   `train_models()`
    -   `ensemble_models()`
    -   `final_models()`
-   Automated intermediate and final artifact reads and writes improve MLOps, scalability, and restart recovery.
    -   Temporary location on local machine, which will then get deleted after R session is closed.
  -   Local or mounted Azure Data Lake Storage paths persist intermediate and final results in Spark.
  -   Azure Blob Storage supports non-Spark data-lake runs; SharePoint/OneDrive stores results within M365.
-   Added `get_trained_models()`, `get_run_info()`, and `get_prepped_data()` to retrieve fitted models, run metadata, and feature-engineered data.

## Deprecated

-   `run_model_parallel` has been replaced with `inner_parallel` within `forecast_time_series()`
-   Data being returned as a list when running `forecast_time_series()`. Instead please use `get_forecast_data()` to retrieve Finn forecast outputs.

## Breaking Changes

-   No longer support for Azure Batch parallel processing, please use spark instead
-   Parallel Spark processing now requires an Azure Data Lake Storage mount supplied through `set_run_info()`; see the vignettes.

# finnts 0.2.4

## Dependency Fixes

-   Fixed dependency issue with timetk. 

# finnts 0.2.3

## Dependency Fixes

-   Removed package dependency modeltime.gluonts and its deep learning models because the package is no longer on CRAN.

# finnts 0.2.2

## Bug Fixes

-   Fixed hierarchical forecast reconciliation issues for certain forecasts that have high residuals. 
-   Compliant with latest dplyr v1.1.0

# finnts 0.2.1

## Bug Fixes

-   Fixed feature engineering issue around NaN/Inf values when computing log values of negative external regressor values.
-   Fixed issue of ensuring random seed is set correctly in parallel processing.

# finnts 0.2.0

## Improvements

-   Added spark support to run Finn in parallel on Azure Databricks or Azure Synapse.
-   Added error handling for model averages so forecasting can continue despite memory failures with large model sets.
-   Extended Azure Batch task timeout from one day to one week for long-running forecasts.

## Deprecated

-   Deprecated `azure_batch` in `forecast_time_series()` following Azure Batch R package deprecation; use Spark instead.

# finnts 0.1.1

## Default Function Behavior

-   `forecast_time_series()` defaults to R1 when `run_global_models` is TRUE or NULL and `recipes_to_run` is NULL.
  -   This avoids R2 memory issues with large global-model datasets in Azure Batch.

## Bug Fixes

-   Fixed error when converting infinite values to NA values after model forecasts are created.
-   Changed the cubist model to reference the new cubist model definition in parsnip package.
-   Fixed hierarchical aggregation by replacing missing hierarchy values with zero.

# finnts 0.1.0

-   Initial CRAN Release
