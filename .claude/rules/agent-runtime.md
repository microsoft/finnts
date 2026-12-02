---
paths:
  - "R/agent_*.R"
  - "R/final_models.R"
  - "R/forecast_selection.R"
  - "R/run_info.R"
  - "R/input_checks.R"
  - "R/prep_data.R"
  - "R/prep_models.R"
  - "R/read_write_data.R"
  - "tests/testthat/helper-forecast-selection.R"
  - "tests/testthat/test-agent*.R"
  - "tests/testthat/test-final-models-restart.R"
  - "tests/testthat/test-forecast-selection*.R"
  - "tests/testthat/test-reconciled-forecast-selection.R"
  - "tests/testthat/test-finalize_run.R"
  - "tests/testthat/test-combo-normalization.R"
  - "tests/testthat/test-prep_models.R"
---

# Agent Runtime Rules

- Treat `agent_info$llm` as an immutable ellmer Chat or `chat_copilot()` template. Create a fresh, empty-history session for every LLM-capable graph: EDA, forecast update, each time-series combo, and Q&A.
- For parallel forecasts, let `foreach` serialize the template and create each session inside its series workflow after dispatch. Ellmer sessions use public `Chat$clone(deep = TRUE)` with ellmer 0.4.0 or later in the main process and workers; do not call internal ellmer constructors or mutate provider credential fields. Copilot sessions recreate serializable configuration and require the CLI, optional processx, and worker-local authentication instead of ellmer. A session may persist within one series but must never be shared across series.
- Keep Copilot transport tool-disabled and independent of repository instructions, hooks, IDE connections, provider overrides, and previous CLI sessions. Replay history in memory through stdin and isolate CLI-local state under R's temporary directory. Credentials must not enter templates, response errors, or logs. Transport failures remain hard errors, not graceful proposal exhaustion.
- Compare duplicate runs by effective settings, not raw text. Resolve `NULL` defaults and canonicalize order-insensitive multipart models, regressors, recipes, lags, rolling windows, and seasonal periods while preserving raw run-log values.
- Supply custom `seasonal_period` values through `prep_models()` only. Accept one to three unique finite numeric values greater than 1, pass them to `stlm-arima`, `stlm-ets`, and `tbats`, and log a default `NULL` as `NA`, not as resolved periods. Every cadence default must exceed 1; yearly defaults are `c(2, 3)`.
- Validate `reason_inputs()` seasonal-period proposals before submission. Invalid recommendations use the typed LLM retry path; after retries are exhausted, gracefully abort optimization and preserve the existing best forecast. A legacy invalid period replay warns once and falls back to cadence defaults without weakening validation or silently dropping values.
- Validate every LLM-controlled run setting before submission. Expected proposal and search-exhaustion failures use typed conditions, retry from the same in-memory run-history snapshot, and may gracefully finalize only after retries are exhausted. Provider, storage, data, artifact, training, and unexpected failures remain hard errors.
- Resolve global `forecast_approach` choices once from the outer Agent scope and consolidated hierarchy EDA before starting reasoning. Bottom-level Agent input may compare `bottoms_up` with only the exact detected standard or grouped hierarchy after bottom-level reconciliation. Input pre-expanded to hierarchy-level `ID` series must use `bottoms_up` for every inner global and local iteration, followed by one outer reconciliation. Keep retries storage-free and local proposals `bottoms_up`.
- Keep current-version optimization history separate from earlier-version replay context. Only current-version rows control run counts, best metrics, duplicate checks, and change budgets. Do not impose a separate cap on external-regressor configurations; their exploration is bounded by the workflow's overall `max_iter`. Canonicalize order-insensitive lag, rolling-window, and seasonal-period configurations before counting their budgets; defaults and previously tested configurations remain allowed after the new-configuration budget is exhausted. Reload both history views exactly once after each successfully logged iteration.
- On same-run `iterate_forecast()` restarts, load existing best-run completion metadata before global routing. Any global or local row finalized at the requested iteration target proves the global phase already returned; skip repeated global optimization and reuse that metadata for per-combo local routing. Incomplete, unusable, or lower-target metadata retains global run-count recovery. Do not add a separate phase-checkpoint artifact.
- Keep `execute_node()` storage-free. `finalize_run()` owns exhausted-reasoning artifact decisions. Local workflows use one exact best-run file read without wildcard listing. The single global workflow may list best-run files once, preserve global results when present, continue to enabled local models when no global result exists, and otherwise fail.
- Propagate every best-run blob-listing provider error, including post-write verification errors. Never reinterpret listing failures as no files, and do not add per-retry or per-worker wildcard listings to large ADLS folders.
- Use `normalize_combo_values()` before validation, `Combo` construction, hierarchy processing, or artifact writes in both `set_agent_info()` and `prep_data()`. Trim character boundaries only; preserve internal spaces, missing values, and numeric identifiers. Values left blank by trimming become missing values and share the `"NA"` label. Fail before writing when normalization creates a duplicate combo/date. Do not trim generic `hash_data()` inputs.
- Never send `Inf`, `-Inf`, or `NaN` in EDA summaries to an LLM. Represent absent outlier dates explicitly and omit unavailable regressor-lag rankings while preserving raw EDA artifacts.

## Existing Project And Version Compatibility

- Trace every behavior change through setup, repeated request IDs, same-version restarts, new-version `iterate_forecast()`, `update_forecast()`, and update-to-iteration fallback. Distinguish package-version upgrades from Agent forecast-version transitions and compare updates against the actual completed predecessor selected by the workflow.
- Assess compatibility of saved settings, combo and hierarchy-node identities, membership, prepared inputs, cached EDA, history, selected models, and reconciliation. Cover unchanged, added, removed, and cleanup-reduced populations, approach transitions, incomplete predecessors, and partially completed current runs. Preserving cached EDA alone is insufficient when setup recomputes settings before checking saved metadata.
- Preserve the saved execution contract of existing runs. Do not silently reclassify, rewrite, or reinterpret their artifacts or reuse predecessor fits across incompatible approaches. Identify whether a transition is supported, requires an explicitly approved migration, or must fail with actionable guidance to start fresh iteration; preserve existing compatibility guards.
- Keep prompt templates, dynamically inserted EDA context, allowed forecast approaches, and executable validation consistent with changed behavior. Test generated prompt content as well as routing; an LLM instruction is not a substitute for a runtime guard. Distinguish bottom-level input from pre-expanded hierarchy-level `ID` input.
- Add focused regression tests for affected resume and version-transition paths, including local/global winner reuse and supported storage and worker modes where relevant. Report the compatibility matrix, intentional behavior changes, and unvalidated paths before claiming backward compatibility. Follow the persisted-data approval gate in `AGENTS.md` for any changed saved values or outputs.

## Iteration Model Reuse

- A local iteration copies a (model, recipe) from an earlier recorded iterate iteration of the same Agent run ID, version and series when their effective-input keys match (`R/agent_model_reuse.R`). The new child run must hold the same forecasts and fit a full rerun would write; selection then runs over the full requested pool as usual. Never reuse across versions, from forecast update children (`is_agent_iterate_run()`), for global iterations, default re-forecasts, or weekly projects that convert forecasts to daily.
- Custom Agent runs reuse built-in models by the same keys and custom models on the raw `C1` recipe. A custom key keeps the shared settings except `clean_outliers`, `stationary` and `box_cox`, which never reach `C1`, and adds the logged `custom_agent_contract_id` and `c1_source_id`. `clean_missing_values` stays in it because `C1` imputes gaps. Copies keep the saved versioned custom `Model_ID`, so custom audits see the outputs a full rerun writes.
- Keys compare logged values exactly, in logged order. Execution order matters (multistep lags, predictor columns), so do not reuse the order-insensitive duplicate-proposal normalization for reuse. A model joins a dependency class only after checking which prepared columns its recipe consumes; unknown models are never reused. Values whose CSV type guessing is ambiguous, such as numeric-looking regressor names, cannot form a key.
- Read source forecasts and fits by exact path, with no listing, and reuse a model only when its saved forecasts cover every expected split and date once with finite scored forecasts. A missing source retrains; storage, authentication and parsing errors propagate. Keep the reuse plan in memory and out of finalization, whose Spark tasks serialize their caller's frame.
- Reuse must not change logged settings, metrics, history, duplicate checks, change budgets, `max_iter` counting or goal stopping. Protect equivalence with tests that compare a reusing iteration's saved outputs and run log with a full rerun's.

## Iteration Selection Policy

- Average model accuracy is a critical search-direction signal, not redundant logging. The best individual model can stay unchanged while an input or setting change improves other models that may become the winners after further iterations.
- For example, ARIMA may remain the most accurate model after adding an external regressor (`xreg`), while the regressor improves MAPE across the multivariate models. Preserve that evidence when choosing the iteration context for continued optimization; do not discard the change solely because ARIMA did not improve. This is a useful signal, not a guarantee of future accuracy.
- Preserve the original near-best iteration-ranking rule: start from the earliest minimum-WMAPE iteration, then consider later eligible iterations within 10% relative of that WMAPE and prefer a strictly lower `model_avg_wmape`. Do not replace this with strict minimum-WMAPE-only ranking. Keep the existing current-version eligibility and distinct best-forecast persistence safeguards.
- `model_avg_wmape` is the mean of the individual model candidates' WMAPEs, not the WMAPE of an averaged forecast. Preserve the existing local/global meanings of `model_avg_wmape`, `model_median_wmape`, and `model_std_wmape`. Do not replace genuine model-pool statistics with copies of the winning model's WMAPE or a fabricated zero spread.
- Future-plausibility checks select models within each iteration. Avoiding repeated future-quality assessments across iterations must not remove these existing backtest-accuracy signals. Reuse available predictions and recorded metrics without introducing repeated artifact discovery or rereading past forecasts to reassess their future quality. Copying an unchanged model's saved training outputs into a new iteration (see Iteration Model Reuse) is not such a reassessment.
- All globally selected series must reference one winning global iteration so forecast updates reuse one global run. Promote global winners as one run-level decision, not per-series improvements across iterations. Preserve superior local winners and allow different model IDs or component subsets within that one global iteration. Reject mixed saved global iteration metadata before publication or update, including after interrupted writes; never silently split it into several global updates.
- Changes to this heuristic, its tolerance, metric meanings, rounding, or run-level versus per-series publishing rules require separate explicit user approval. Tests and documentation must protect the intended policy, not silently redefine it to match a refactor.
