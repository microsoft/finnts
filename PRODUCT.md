# Product Principles

`finnts` (the Microsoft Finance Time Series Forecasting Framework) provides low-code, automated time-series preprocessing, modeling, reconciliation, and forecasting for financial analysts and forecasting practitioners.

## 1. Built for Finance Practitioners

- **Business-cadence native:** Support daily, weekly, monthly, quarterly, and yearly financial series across single-series, multi-series, and hierarchical portfolios, with or without external regressors.
- **Explainability without statistics jargon:** Outputs, model summaries (`get_summarized_models()`), exploratory summaries (`get_eda_data()`), and Agent Q&A (`ask_agent()`) should translate model selection, key drivers, seasonality, and accuracy metrics (such as weighted MAPE) into clear business explanations rather than opaque statistical jargon.
- **Practical defaults, explicit overrides:** Workflows should produce strong, reproducible forecasts with minimal configuration while letting experienced users adjust models, recipes, validation windows, and custom rules intentionally.

## 2. Zero-Breaking-Change Public API Promise

- **Stable exported signatures:** Keep exported function names, argument defaults, return column schemas, and saved project artifacts backward-compatible across development and release versions.
- **Explicit approval for breaking changes:** Never introduce a breaking API or persisted-artifact change silently. Approved breaking changes must be documented in `NEWS.md` with clear migration guidance.
- **Forecasting decision integrity:** Preserve established model-selection and Agent iteration-selection policies—including the near-best average-model accuracy signal that guides Agent search—unless explicitly changed with maintainer approval.

## 3. Deliberate Dependency Discipline

- **Lean core package:** Prefer base R and packages already declared in `DESCRIPTION`. Never add, remove, or move dependencies across `Depends`, `Imports`, `LinkingTo`, or `Suggests` without explicit maintainer approval and clear necessity.
- **Optional integrations stay optional:** Specialized engines, LLM transports, cloud storage connectors, and feature-selection packages remain in `Suggests` so core `finnts` installs, loads, and passes CRAN checks without them.

## 4. Non-Goals

- High-frequency or low-latency algorithmic trading.
- General-purpose charting or BI dashboarding unrelated to forecast evaluation.
- General statistical modeling outside time-series forecasting workflows.
