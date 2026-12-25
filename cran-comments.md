## Submission notes

This release removes finnts' dependencies on `hts` and `feasts`.

* `hts` fails to install on current CRAN check flavors (it no longer compiles
  against RcppEigen 0.5) and is due to be fixed by 2027-01-09. finnts now
  builds hierarchies and reconciles forecasts itself, with tests that compare
  the results with recorded `hts` output.
* `feasts` reaches `vecvec`, which has a CRAN deadline of 2026-12-21. finnts
  now runs the KPSS stationarity test itself, with the same decisions.
* finnts 0.7.0's Windows test and vignette errors came from the defunct
  `purrr::cross_df()` inside `timetk::tk_augment_slidify()`. finnts no longer
  calls that function, and its tests skip the comparison when purrr no longer
  provides it.

## R CMD check results
There were no ERRORs or WARNINGs.

There was 1 NOTE:

* checking CRAN incoming feasibility ... NOTE
  Suggests or Enhances not in mainstream repositories:
    vip
  Availability using Additional_repositories specification:
    vip   yes   https://bgreenwell.r-universe.dev

  `vip` is an optional feature-selection dependency available from the
  maintainer's CRAN-like r-universe repository declared in DESCRIPTION. Its
  optional use and the checks performed without it are described below.

The check also reports, as INFO, that Imports includes 39 non-default
packages. This package consolidates many forecasting models so they run
automatically, so it needs these packages. This release drops `hts` and
`feasts` and adds the recommended package `Matrix`.

## Optional suggested package

`vip (>= 0.5.0)` is listed in `Suggests` and is available from its maintainer's
CRAN-like r-universe repository. The repository is declared in DESCRIPTION as:

```
Additional_repositories: https://bgreenwell.r-universe.dev
```

All `vip` usage is conditional. The package installs, loads, and passes its
CRAN-style test profile without `vip`. Feature selection reports actionable
installation guidance only when requested, while model summaries retain all
non-importance sections. A dedicated CI job verifies this no-`vip` path with
`_R_CHECK_FORCE_SUGGESTS_=false` while also excluding the other optional
feature-selection packages (`Boruta`, `corrr`, and `ranger`).

`vip` requires R 4.1 or newer. FinnTS itself requires R 4.3 or newer because
current CRAN releases of its dependencies do; for example, `modeltime` imports
`xgboost`, which requires R 4.3.

`ranger` is also declared directly in `Suggests` because FinnTS invokes its
parsnip engine during optional feature selection and uses Boruta's ranger
importance adapter. Boruta 10.0 moved `ranger` from a strong dependency to
`Suggests` and changed its default provider to `fru`; relying on that default
both changed established behavior and produced cross-platform failures on the
package's prepared feature data. Pinning an older Boruta release was rejected
because it would prevent normal dependency updates. `ranger` is a mature CRAN
package under GPL-3 and remains optional, so this declaration adds no new
dependency to FinnTS installation or its core workflows.

## Downstream dependencies
There are currently no downstream dependencies for this package
