# pathlab (working name)

An R Shiny app for PLS-SEM and related methods, built to match SmartPLS 4's analyses and options with its own interface. This repository is at **step 1 of 4: foundations and validation**.

## What works now

- **Model spec** (`pl_spec`, `pl_construct`, `pl_path`): one JSON-serialisable format for the editor, project files and all engines. Checks for duplicate indicators, unknown constructs, cycles and missing columns.
- **Settings** (`pl_settings`): SmartPLS 4 defaults: path weighting, 3000 max iterations, stop criterion 1e-7, mean replacement, a missing-value code such as -99. Also factorial and centroid schemes, casewise deletion, and consistent PLS.
- **Three engines behind one call** (`pl_estimate(spec, data, settings, engine)`): `native` (own implementation of the PLS algorithm), `seminr` and `cSEM`. All return the same result tables.
- **Assessment**: outer weights and loadings, cross-loadings, paths, R2 and adjusted R2, f2, inner and outer VIF, total effects, alpha, rhoA, rhoC, AVE, HTMT, Fornell-Larcker.
- **Validation**: `pl_validate_reference()` checks 45 published values from Hair et al. (2021), *Partial Least Squares Structural Equation Modeling (PLS-SEM) Using R*, chapters 4 to 6 (open access). All 45 match in all three engines. See `validation_report.md`.

## Quick start

```r
library(pathlab)
data("corp_rep_data", package = "seminr")
m <- pl_reference_models()$extended
fit <- pl_estimate(m, corp_rep_data, pl_settings(missing_value = -99))
fit
fit$reliability
pl_compare(m, corp_rep_data, pl_settings(missing_value = -99))$max_abs_diff
```

Run the tests with `Rscript tests/testthat.R` from the `tests` folder after installing the package (`R CMD INSTALL pathlab`).

## Layout

| Path | What it holds |
| --- | --- |
| `R/spec.R` | Model spec, validation, JSON |
| `R/settings.R` | Algorithm settings and data preparation |
| `R/engine_native.R`, `R/engine_seminr.R`, `R/engine_csem.R` | Engine adapters |
| `R/estimate.R` | `pl_estimate`, shared assessment tables, `pl_compare` |
| `R/reference.R` | Reference models and the published-results check |
| `inst/validation/` | Published values (CSV) and the report script |
| `inst/app/` | Shiny app (placeholder until step 2) |
| `tests/testthat/` | 26 tests: spec, engine agreement, published results |

## Requirements

R 4.2 or later; seminr 2.6.0, seminrExtras, cSEM 0.7.1, lavaan, jsonlite, testthat, shiny, bslib.

## Next: step 2

Data import and data view, model builder, bootstrapping, full PLS report with Excel and HTML export, moderation, mediation and higher-order constructs.
