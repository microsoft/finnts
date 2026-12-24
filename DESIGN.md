# Engineering & Design Principles

This document summarizes the architectural invariants that keep `finnts` reliable, CRAN-clean, scalable, and safe across local, parallel, and distributed Spark runtimes. See `.github/agent-guides/architecture-map.md` for detailed module ownership and selection workflows.

## 1. Layered Workflow Architecture

- **Deterministic core pipeline:** Separate project/run setup (`set_run_info()`), data preparation (`prep_data()`, `validate_prepared_input()`), model specification (`prep_models()`), backtesting and training (`train_models()`), ensembling (`ensemble_models()`), and final selection/reconciliation (`final_models()`, `forecast_time_series()`).
- **Agent orchestration layer:** `set_project_info()`, `set_agent_info()`, `iterate_forecast()`, `update_forecast()`, and `ask_agent()` coordinate EDA, bounded LLM reasoning, duplicate-run canonicalization, and saved-winner promotion on top of the core pipeline without duplicating core training logic.
- **Single current implementation:** Keep one current implementation of model adapters and custom-model helpers rather than carrying parallel legacy code paths.

## 2. Backward Compatibility & Artifact I/O

- **End-to-end version tracing:** Assess every behavior change across initial setup, same-version restarts, new-version `iterate_forecast()`, `update_forecast()`, and update-to-iteration fallbacks.
- **Persisted schema discipline:** Treat saved logs, forecasts, metadata, and serialized fits as a compatibility contract. Changes to persisted columns or values require explicit approval and compatibility assessment.
- **Deterministic artifact reads:** Prefer direct reads of known deterministic artifact paths over repeated wildcard directory listings, and route post-stage reads on distributed/FUSE mounts through bounded settlement reads (`read_settled()`). Never probe paths that parallel workers will create later in the same session.

## 3. PSOCK, Parallel & Distributed Execution Safety

- **Respect core budgets:** Size worker pools through `parallelly::availableCores(omit = 1)` and per-task core shares on Spark so nested pools never oversubscribe container or executor CPUs.
- **Immutable LLM templates across workers:** Treat `agent_info$llm` as an immutable template (`ellmer` Chat or `chat_copilot()`). Clone or recreate an isolated, empty-history session inside each series workflow after dispatch; never share mutable sessions across series or workers.
- **Installed-namespace verification:** Because `pkgload::load_all()` exposes internal symbols differently from an installed package namespace, verify PSOCK and worker behavior against an installed package build whenever worker code changes.

## 4. Optional Dependency Boundaries

- Keep optional engines and feature-selection packages (`vip`, `Boruta`, `corrr`, `ranger`, `nixtlar`, `ellmer`, `processx`, `sparklyr`, `arrow`, `AzureStor`) in `Suggests`.
- Core `finnts` must install, load, and pass CRAN checks when suggested packages are absent. When an optional feature is requested without its dependency, fail early with actionable installation guidance while leaving unaffected models and summaries working.

## 5. Custom-Model Safety Boundaries

- **Passive, content-addressed definitions:** Validate custom-model definitions as passive data with a recomputed SHA-256 `version_id` before any code is parsed or executed.
- **Declared-package boundary and static review:** Restrict custom-model package declarations to base/recommended R and FinnTS-declared packages, and run conservative static code checks rejecting filesystem, network, shell, `eval`, and dynamic namespace operations.
- **Explicit execution consent:** Require version-bound `allow_code = TRUE` authorization before executing custom model code, and document clearly that execution runs as trusted R in-process without an OS sandbox or hard timeout. See [SECURITY.md](SECURITY.md) for details.

## 6. Deterministic Testing & CRAN Cleanliness

- Keep the CRAN profile deterministic and network-free, preserve all `skip_on_cran()` markers, and enforce suite and per-file runtime budgets.
- Every new or modified function—including internal helpers—must be documented, and package metadata must remain `R CMD check`-clean with zero errors, warnings, or notes.
