---
name: verify
description: "Use when running fast (<2 min) local verification of FinnTS changes with targeted parallel tests, roxygen documentation, agent-adapter sync, and quick R CMD check without vignettes or manuals."
argument-hint: "Optional test filter pattern or changed area (e.g., prep_data|combo-normalization)"
user-invocable: true
disable-model-invocation: false
---

# Fast FinnTS Verification (`/verify`)

Use this skill for a fast (`<2 min`) local verification loop before finishing edits or preparing a pull request. It builds on [finnts-validation](../finnts-validation/SKILL.md) and [.github/agent-guides/validation-matrix.md](../../../.github/agent-guides/validation-matrix.md) while keeping validation targeted and fast.

## Fast Verification Checklist (`<2 min`)

Run only the steps relevant to your changed files:

### 1. Targeted parallel unit tests (`R/` or `tests/` changed)

Select the narrowest testthat filter from `.github/agent-guides/validation-matrix.md` and run it in parallel:

- **macOS / Linux:**
  ```bash
  TESTTHAT_PARALLEL=true TESTTHAT_CPUS=8 R -q -e 'devtools::test(filter = "<pattern>")'
  ```
- **Windows (PowerShell):**
  ```powershell
  ./tools/run-r.ps1 -Expression 'withr::with_envvar(c(TESTTHAT_PARALLEL = "true", TESTTHAT_CPUS = "8"), devtools::test(filter = "<pattern>"))'
  ```
  If `<pattern>` contains `|`, run the expression via a temporary `.R` file with `./tools/run-r.ps1 -File <script.R>` so `cmd`/`R.exe` does not split on `|`.
- **Deterministic offline / CRAN-profile check** (skip live provider calls): add `NOT_CRAN = "false"` (and set `R_ENVIRON_USER` to an empty file when parallel workers should ignore local `~/.Renviron` provider keys).

### 2. Roxygen documentation (`R/` roxygen or exports changed)

```bash
R -q -e 'devtools::document()'
```
(On Windows: `./tools/run-r.ps1 -Expression 'devtools::document()'`). Inspect generated `NAMESPACE` and `man/*.Rd` diffs; never hand-edit them.

### 3. Agent adapter sync & guidance validation (`.claude/`, `AGENTS.md`, or `.Rbuildignore` changed)

```bash
Rscript tools/generate-agent-adapters.R
Rscript tools/validate-agent-guidance.R
```
(On Windows without `Rscript` on `PATH`: `./tools/run-r.ps1 -File tools/generate-agent-adapters.R` and `./tools/run-r.ps1 -File tools/validate-agent-guidance.R`).

### 4. Repository hook tests (`.github/hooks/` changed)

```bash
python3 -m unittest discover -s .github/hooks/scripts -p "test_*.py" -v
```
(On Windows: `python -m unittest discover -s .github/hooks/scripts -p "test_*.py" -v`).

### 5. Fast packaging check (`.Rbuildignore`, `DESCRIPTION`, `NAMESPACE`, `man/`, or metadata changed)

Verify build and `.Rbuildignore` cleanliness without rebuilding vignettes, manuals, or re-running the full test suite:

```bash
R CMD build --no-build-vignettes --no-manual .
R CMD check --no-manual --no-vignettes --ignore-vignettes --no-tests --no-examples finnts_*.tar.gz
```

When an offline package check *including* tests is explicitly requested, run:

```bash
NOT_CRAN=false R CMD check --no-manual --no-vignettes --ignore-vignettes finnts_*.tar.gz
```

Clean up temporary `finnts_*.tar.gz` and `finnts.Rcheck/` build artifacts afterward.

## When to Defer Full Validation

Reserve the full `R CMD check` (`devtools::check()`, ~1 hour with vignettes, manuals, and full/live matrices) for CI or an explicit release-qualification request.

## Reporting

Report exact commands run, pass/fail/skip counts, and checks deferred. For targeted runs, follow [AGENTS.md](../../../AGENTS.md#validation-scope):

> Targeted tests passed; full validation not run by request.
