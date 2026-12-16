# Agent eval (development only)

`run-agent-eval.R` checks that a change to the finnts Agent still searches and forecasts well. It runs the same Agent forecast searches with a real LLM on two versions of the package, a **baseline** and a **candidate**, then compares them:

- **Accuracy:** each series' final best WMAPE, paired between the two versions, with a 90% interval for the difference.
- **Search behavior:** iterations per series and the iteration that won; proposals rejected as invalid, duplicates and aborts; whether the WMAPE goal was reached; how often an iteration changed more than one setting.
- **Speed:** minutes per job and model fits copied from earlier iterations. Minutes are comparable only when nothing else is loading the machine; for speed claims, benchmark under controlled conditions instead.
- **Spend:** LLM tokens and estimated USD.

Use it before merging changes to Agent prompts, reasoning, proposal validation or iteration selection. Offline tests can't show how a live LLM responds to those changes.

## It never runs in CI or CRAN checks

- It is not under `tests/`, so testthat never finds it, and `.Rbuildignore` excludes it from the built package, so `R CMD check` and CRAN never see it. No workflow calls it.
- It refuses to start when `CI`, `GITHUB_ACTIONS`, `TF_BUILD`, `BUILD_BUILDID`, `JENKINS_URL`, `_R_CHECK_PACKAGE_NAME_` or `R_TESTS` is set, or when `NOT_CRAN=false`.
- A live run starts only with `--run`. Without it the script prints the plan and a cost estimate and exits.
- It stops starting new jobs once tracked spend reaches `--max-usd` (default $100). Jobs already running still finish. It refuses to start when the estimate is above the cap. A crashed job's token use is lost, so its estimated cost counts instead.

Never source or call it from tests, examples, vignettes or workflows.

## Requirements

- An LLM: `AZURE_OPENAI_ENDPOINT` and `AZURE_OPENAI_API_KEY`, or `OPENAI_API_KEY`, in the environment or `~/.Renviron`. `--model` names the deployment or model (default `gpt-6.1-sol`).
- Optional foundation models, as in production: `CHRONOS_API_URL`/`CHRONOS_API_TOKEN`, `TIMESFM_API_URL`/`TIMESFM_API_TOKEN` and `NIXTLA_API_KEY`. Their calls are billed separately and aren't counted in the estimate.
- `git` on `PATH`, the processx package, and the package's own dependencies.

Run it from the repository root with `Rscript`, which reads `~/.Renviron`:

```sh
# Check the harness offline: scripted LLM, no credentials, no spend (about 10 minutes)
Rscript tools/agent-eval/run-agent-eval.R --self-test

# Plan and estimate only
Rscript tools/agent-eval/run-agent-eval.R

# This branch (with uncommitted changes) against main
Rscript tools/agent-eval/run-agent-eval.R --run

# Uncommitted prompt edits against the last commit; quick check first
Rscript tools/agent-eval/run-agent-eval.R --baseline=HEAD --size=smoke --run
```

`--baseline` and `--candidate` take a git ref, or `worktree` for the current checkout including uncommitted changes. The defaults are `origin/main` and `worktree`; `git fetch` first if `origin/main` should be current. Each version is installed into its own library in the output folder, and each job runs in a fresh R process.

## Options

| Option | Default | Meaning |
| --- | --- | --- |
| `--run` | off | Start a live run (otherwise plan only) |
| `--self-test` | off | Scripted offline run on synthetic data; baseline `HEAD` unless given |
| `--baseline`, `--candidate` | `origin/main`, `worktree` | Versions to compare |
| `--size` | `standard` | `smoke` (1 case, 2 series, 2 iterations, 1 repeat), `standard` (3 cases, 4 series, 5 iterations, 2 repeats) or `full` (8 iterations, 3 repeats) |
| `--cases`, `--series`, `--max-iter`, `--repeats` | from `--size` | Override the size preset; cases are comma-separated |
| `--case-file` | none | R file defining `agent_eval_cases(series)`, which returns a named list of extra cases |
| `--model` | `gpt-6.1-sol` | LLM deployment or model |
| `--max-usd` | `100` | Spend cap |
| `--input-usd-per-mtok`, `--cached-usd-per-mtok`, `--output-usd-per-mtok` | built-in for known models | Prices per million tokens; required for other models |
| `--est-input-tokens`, `--est-output-tokens` | `12000`, `3000` | Tokens assumed per LLM call for the estimate |
| `--goal` | `0.03` | `weighted_mape_goal` passed to `iterate_forecast()` |
| `--cores` | `4` | Cores per job for model training (`inner_parallel`) |
| `--jobs` | `1` | Jobs run at once; `2` runs each baseline/candidate pair side by side |
| `--wmape-tolerance` | `0.005` | Largest acceptable worsening of the mean best WMAPE |
| `--out` | R user cache, `agent-eval/<timestamp>` | Output folder; must be new or empty |

## Cases

Built-in cases use public timetk data, so they run anywhere:

- `monthly`: four M4 monthly series, 84 months, 12-month horizon.
- `quarterly`: four M4 quarterly series, 4-quarter horizon.
- `weekly_xreg`: Walmart weekly sales with temperature, fuel price, CPI and unemployment as external regressors, 8-week horizon. Weekly-to-daily conversion is off.

To evaluate on your own data, write a case file that builds the cases from data you keep outside the repository. Each case is a list with `data`, `combo_variables`, `target_variable`, `date_type` and `forecast_horizon`, and optionally `external_regressors`, `hist_end_date` and `weekly_to_daily`. Don't commit private data or a case file that points at it.

## Reading the results

The output folder holds `report.md`, `jobs.csv`, `series.csv`, `iterations.csv`, a console log per job and each job's Agent project. The script never deletes files; remove old output folders yourself.

The verdict:

- **FAIL**: the candidate failed more jobs, or its mean best WMAPE is worse than the baseline's by more than `--wmape-tolerance`. The script then exits with status 1.
- **WARN**: the 90% interval of the difference reaches past the tolerance.
- **INCONCLUSIVE**: no series finished on both versions. The script exits with status 2; check the job logs.
- **PASS**: none of the above.

The LLM doesn't answer the same way twice, so results vary between runs. To see how much, run both arms on the same code (`--baseline=HEAD --candidate=HEAD`) once. Add repeats or series when an interval is too wide to decide.

Cubist models with neighbors aren't reproducible within one R process, so cubist results can differ between arms even when nothing relevant changed.
