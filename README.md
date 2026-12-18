# PLS Studio

PLS Studio is an open-source R package and Shiny app for PLS-SEM and related methods (CB-SEM, GSCA, NCA, PROCESS and more), built to match SmartPLS 4's analyses and options with its own interface. Every analysis is also a tested R function, checked against published values and established R packages. The R package is called `plsstudio`.

## Citing PLS Studio

If you use PLS Studio in your research, please cite it. The app's **Cite** button and `citation("plsstudio")` in R give the reference and BibTeX, and GitHub's **Cite this repository** button reads [CITATION.cff](CITATION.cff). Each release is archived on Zenodo with a DOI; please cite the version you used. A software paper is in preparation in [paper/](paper/). Earlier development versions were called "pathlab" and "Latentia"; project files saved by them still open.

## What works now

- **Model spec** (`pl_spec`, `pl_construct`, `pl_path`): one JSON-serialisable format for the editor, project files and all engines. Checks for duplicate indicators, unknown constructs, cycles and missing columns.
- **Settings** (`pl_settings`): SmartPLS 4 defaults: path weighting, 3000 max iterations, stop criterion 1e-7, mean replacement, a missing-value code such as -99. Also factorial and centroid schemes, casewise deletion, and consistent PLS.
- **Three engines behind one call** (`pl_estimate(spec, data, settings, engine)`): `native` (own implementation of the PLS algorithm), `seminr` and `cSEM`. All return the same result tables.
- **Assessment**: outer weights and loadings, cross-loadings, paths, R2 and adjusted R2, f2, inner and outer VIF, total effects, alpha, rhoA, rhoC, AVE, HTMT, Fornell-Larcker.
- **Mediation**: specific indirect effects (every path through one or more mediators) and total indirect effects, bootstrapped.
- **Moderation** (`pl_interaction`): interaction terms built with the two-stage approach (default, as in SmartPLS 4), product indicators (standardized, mean-centered or unstandardized products) or orthogonalizing; simple slopes and a simple slope plot. Coefficients are reported on the scale of the product term, as in SEMinR and Hair et al. (2021). Product-indicator and orthogonal results match SEMinR in all three engines.
- **Higher-order constructs** (`pl_hoc`): reflective or formative, estimated with the disjoint two-stage, embedded two-stage or repeated indicators approach. Lower-order measurement results are reported from stage 1.
- **Bootstrapping** (`pl_bootstrap`): fixed seed, percentile or BCa intervals, t and p values for paths, total effects, weights, loadings, R2 and HTMT, parallel workers. For models without interaction terms or higher-order constructs, each resample is estimated from its indicator correlation matrix: 5,000 resamples of the extended corporate reputation model take about 12 s on one core (4.5 s on four), down from about 3 minutes, with the same results to 1e-13. `options(plsstudio.boot_fast = FALSE)` turns this off.
- **Model fit and diagnostics** (`model_fit` in every PLS result, `pl_fit_bootstrap`, `pl_diagnostics`): SRMR, d_ULS, d_G, chi-square and NFI for the saturated and the estimated model, and rms_theta, with mode A blocks as common factors and mode B blocks as composites (SmartPLS's mixed fit). These equal cSEM's `assess()` (d_G in natural logarithms; cSEM uses base 10). A Bollen-Stine bootstrap gives HI95 and HI99 for SRMR, d_ULS and d_G, close to cSEM's `testOMF`. Data diagnostics: skewness, excess kurtosis and Shapiro-Wilk per indicator, Mardia's multivariate skewness and kurtosis (as `psych::mardia`) and Mahalanobis outliers. CB-SEM adds admissibility checks (convergence, Heywood cases, standardised loadings above 1, positive definite matrices) and the largest standardised residual correlations from lavaan.
- **PLSpredict and CVPAT** (`pl_predict`): repeated k-fold cross-validation (default 10 folds x 10 repetitions) with the earliest or direct antecedents approach. Reports Q2predict, RMSE, MAE and MAPE for PLS-SEM and the linear model benchmark per indicator, Q2predict, RMSE and MAE per construct, and CVPAT (Liengaard et al. 2021) against the indicator average and linear model benchmarks. Predictions and losses match SEMinR's `predict_pls` and seminrExtras' `assess_cvpat` exactly on the same folds. Models with interaction terms (two-stage, product indicator or orthogonal) are supported: for each fold the interaction scores of the holdout cases are built from the training cases only (stage-1 weights, means and SDs, or the training orthogonalising regressions), and the interaction path is applied to the standardised interaction score. With that scaling switched to SEMinR's (`options(plsstudio.predict_seminr_scaling = TRUE)`, for checking only), product-indicator and orthogonal results equal SEMinR's on the same folds. Two differences from SEMinR are deliberate: SEMinR multiplies the raw-product interaction coefficient by the standardised score, which shrinks the interaction effect, and for two-stage terms it uses the interaction column computed from the full sample for holdout cases.
- **IPMA** (`pl_ipma`, `pl_plot_ipma`): importance-performance map for a target construct, at construct and indicator level. Indicators are rescaled to 0-100 (observed or given scale ranges), construct scores use rescaled outer weights, and importance is the unstandardised total effect. Direct-only or all predecessors.
- **Multigroup analysis** (`pl_mga`, `pl_micom`): estimates the model in each group of a grouping variable and compares every pair of groups on paths, total and indirect effects, outer weights and loadings, and R2, with PLS-MGA (Henseler), the parametric test, the Welch-Satterthwaite test and the permutation test. MICOM steps 2 and 3 run on the same permutations. Group estimates match SEMinR's `estimate_pls_mga` exactly, and MICOM step 3 matches cSEM's `testMICOM`.
- **Latent class segmentation** (`pl_fimix`, `pl_pos`): FIMIX-PLS for a range of segment numbers with lnL, AIC, AIC3, AIC4, BIC, CAIC, HQ, MDL5, EN, NFI and NEC, segment sizes, coefficients and R2; PLS-POS with segment-specific model estimates and segment membership. Both reproduce seminrExtras' `assess_fimix` and `assess_pos` exactly from the same seed.
- **Confirmatory tetrad analysis** (`pl_cta`): CTA-PLS on the p(p-3)/2 non-redundant vanishing tetrads of each construct with four or more indicators, bootstrap SDs and Bonferroni-adjusted bias-corrected intervals. Tetrad values and bootstrap SDs match seminrExtras' `assess_cta` exactly from the same seed.
- **Endogeneity with Gaussian copulas** (`pl_copula`): Park and Gupta copula terms for every combination of predictors of each endogenous construct, bootstrap inference, and Shapiro-Wilk and Cramer-von Mises normality checks of the predictors.
- **Necessary condition analysis** (`pl_nca`, `pl_plot_nca`): NCA of the target's predecessors on rescaled 0-100 (IPMA), unstandardized or standardized construct scores; CE-FDH and CR-FDH ceilings, effect sizes d with Dul's benchmarks, ceiling accuracy, bottleneck tables (percentage of range, actual values or percentiles), empirical or theoretical scope, and the NCA permutation test. Ceilings and bottlenecks come from the NCA package; the permutation test is computed natively (about 10 times faster) and reproduces the NCA package's permutation draws and p-values exactly.
- **Power and sample size** (`pl_power`): F-test power of each structural equation and of each predictor's f2 (as in G*Power, checked against `pwr`), minimum N for small, medium and large effects, and the inverse square root method (Kock and Hadaya, 2018).
- **CB-SEM and CFA** (`pl_cbsem`): the same model estimated as a common factor model with lavaan (structural model or confirmatory factor analysis); ML, MLM, MLMVS, MLMV, MLR, GLS, ULS, DWLS and WLS estimators, casewise deletion, FIML or mean replacement, optional mean structure and bootstrap standard errors. Reports unstandardised and standardised estimates, R2, total effects, fit measures (chi-square and scaled versions, CFI, TLI, robust indices, RMSEA with interval, SRMR, GFI, AGFI, NFI, AIC, BIC), Cronbach's alpha, composite reliability, AVE, Fornell-Larcker, latent correlations and modification indices. Reproduces lavaan's Holzinger-Swineford CFA (chi-square 85.306, df 24). Two-way latent interactions (moderation) use product indicators: double-mean-centred (Lin et al. 2010) or residual-centred (Little et al. 2006), from all or matched indicator pairs, with correlated residuals for products that share an indicator, and simple slopes at the moderator's mean and +/- 1 SD. On simulated data all four variants recover the true main and interaction effects. Specific indirect effects (every directed path of two or more steps), total indirect and total effects are lavaan defined parameters, so they get bootstrap SEs and percentile CIs when "Bootstrap standard errors and indirect effects" is ticked (delta-method SEs otherwise), unstandardised and standardised. Multigroup CB-SEM ("Multigroup analysis and measurement invariance" on the CB-SEM card, also for CFA): configural, metric, scalar and strict invariance, each compared with the step before by a chi-square difference test (scaled for robust estimators via `lavTestLRT`) and by the change in CFI and RMSEA (Cheung and Rensvold's -0.01 and Chen's 0.015); then every structural path estimated per group with the loadings held equal and compared between each pair of groups with a Wald test. Missing values and product indicators are handled within each group (see `docs/cbsem-invariance.png`). For PLS-SEM, measurement invariance of composites is MICOM on the MGA card. Error variances are reported as the table "CB-SEM: error variances (E, e)": a measurement error E for every indicator (theta; standardised = 1 - the indicator's R2; single-item constructs have E fixed at 0), a disturbance e for every endogenous construct (zeta; standardised = 1 - R2), and the variance of each exogenous construct. In CB-SEM-only runs the diagram draws E and e as small circles with their standardised variances (see `docs/cbsem-error-terms.png`). CB-SEM can also run on its own: under Calculate, Run, choose **Analysis: CB-SEM / CFA** and only the CB-SEM, Diagnostics and Run settings are shown; the run skips PLS-SEM, has its own bootstrap settings, and its reports and diagram show the CB-SEM estimates (see `docs/cbsem-only.png`). In PLS-SEM mode, "Also run covariance-based SEM alongside PLS-SEM" still gives both side by side.
- **GSCA** (`pl_gsca`): generalized structured component analysis (Hwang and Takane) by alternating least squares, with loadings in the criterion for mode A constructs and none for mode B; weights, loadings, paths, R2, total effects, reliability, and the FIT, AFIT, FIT_M, FIT_S, GFI and SRMR fit indices (as in the gesca package), with bootstrap SEs and percentile intervals. Matches cSEM's GSCA to 1e-8 on reflective models; with formative constructs it reaches a lower least squares criterion than cSEM's implementation (checked from random starts).
- **Regression** (`pl_regression`, `pl_logistic`): OLS of each endogenous construct (construct = mean of its indicators, or its PLS score; unstandardized, mean-centered or standardized) with classic, HC0, HC3 or HC4 standard errors, standardized coefficients, ANOVA, R2 and adjusted R2, VIF, condition indices, Durbin-Watson and Breusch-Pagan tests, predictions and residuals; logistic regression of a binary construct with -2LL, AIC, BIC, Cox-Snell, Nagelkerke and McFadden R2, odds ratios, confusion matrix, accuracy, sensitivity, specificity, precision, AUC and a cutoff table. Checked against `lm`, `sandwich`, `lmtest`, `car`, `glm` and `pROC`.
- **Path analysis and PROCESS** (`pl_process`): OLS path analysis of the drawn model with interaction terms as products, which covers Hayes' PROCESS models (1, 4, 6, 7, 8, 14, 15, 58 and others): direct, indirect and conditional (in)direct effects at the 16th/50th/84th percentiles or mean +/- 1 SD of each moderator, the index of moderated mediation, and percentile bootstrap intervals.
- **PCA** (`pl_pca`): principal component analysis of the model's indicators or any numeric columns. Components are retained by eigenvalue above 1, parallel analysis (seeded, mean and 95% or 99% quantile) or a fixed number. Rotations are varimax, quartimax, equamax, promax and oblimin. Output covers eigenvalues and explained variance, unrotated and rotated loadings, communalities, component correlations, KMO and Bartlett's test, component scores and a scree plot. Loadings, rotations and scores equal `psych::principal`.
- **Projects** (`pl_project`, `pl_save_project`, `pl_read_project`): one `.plproj` file holds the data, its missing-value code and any number of models with their drawings. It's a zip of plain files (`project.json`, `data.csv`, `models/*.json`). Two sample projects ship with the app: corporate reputation (Hair et al., four models) and the ECSI mobile phone model (Tenenhaus et al.), from `pl_sample_project()`.
- **Side-by-side reports** (`pl_compare_tables`): any two runs (other models, settings, estimators or data) compared section by section. Rows are matched by construct, indicator or path. Each number is shown for both runs with the difference, and rows found in only one run are kept. In Results, pick a past run under *Compare side by side with*. You can show only the rows that differ and export the comparison to Excel.
- **Themes and keyboard access**: there are three themes, Light, Dark and Colour-blind safe (Okabe-Ito colours for the app, the diagram's default construct colours and the plots), picked in the navigation bar. The browser remembers the choice. In R, `pl_set_theme()` sets it for diagrams and plots. Keyboard shortcuts:
  - Alt+1 to Alt+4 switch tabs, and Ctrl+Enter calculates.
  - In the model editor, Ctrl+Z and Ctrl+Y undo and redo, P draws paths, N adds a note, F fits the view, and arrow keys move the selected constructs (Shift moves them further).
  - ? lists the shortcuts.

  Focus outlines are always visible.
- **Background calculations** (`pl_job_start`, `pl_job_poll`, `pl_job_cancel`, `pl_job_wait`, `pl_run_job`): estimation and bootstrapping run in a separate R process, so the app stays usable. Several runs can go at once, each with progress and a Cancel button, and any finished run can be opened in Results.
- **Reports** (`pl_report_tables`, `pl_export_excel`, `pl_export_html`) and a path diagram (`pl_diagram`).
- **Validation**: `pl_validate_reference()` checks 49 published values from Hair et al. (2021), *Partial Least Squares Structural Equation Modeling (PLS-SEM) Using R*, chapters 4 to 8 (open access). All 49 match in all three engines. See `validation_report.md`.

## The app

```r
plsstudio::run_app()
```

Four tabs: **Data** (projects: save, open and sample projects; CSV, Excel, SPSS or Stata import, missing-value code, indicator statistics), **Model** (a drag-and-drop canvas editor plus a form-based builder, a moderation panel, a higher-order panel, save and open models as JSON, example models), **Calculate** (algorithm and bootstrap settings, background runs with progress, cancel and a list of past runs) and **Results** (20 report sections, path diagram with estimates, Excel and HTML export).


**Model editor.** Drag indicators from the list onto the canvas to create a construct (named from the indicators' common prefix), or onto a construct to add them. **Draw paths** then click a source and a target construct; cycles are refused. Drag a construct and its indicators move with it; positions are saved in the model JSON. Select items and press Delete to remove them, double-click a construct to rename it, change its mode or edit its indicators. **Undo**, **Redo**, **Auto layout** and **Fit** are in the toolbar. **Add note** puts a text note on the canvas (double-click to edit, drag to move). The edit dialog also sets a construct's colour from a colour-blind-safe palette, and can colour all its indicators (same as the construct or another colour); double-click an indicator to colour it on its own. Positions, colours and notes are saved in the model JSON and never change the estimates. **SVG** and **PNG** export the diagram, both in the editor and in Results (with estimates); `pl_diagram_svg()` does the SVG export from R. The sidebar forms still work for everything, and higher-order constructs and interaction terms are added there.

![Model editor](docs/editor.png)
![SVG export with colours and a note](docs/diagram-svg.png)
![ECSI sample project](docs/project-ecsi.png)
![Side-by-side report](docs/compare.png)
![Colour-blind safe theme](docs/theme-colorblind.png)
![Dark theme](docs/theme-dark.png)
![Model builder](docs/model-builder.png)
![Bootstrap results](docs/results-bootstrap.png)
![Simple slopes](docs/simple-slopes.png)
![Higher-order construct](docs/higher-order.png)
![Background calculations](docs/calculations.png)
![Interaction term methods](docs/interaction-methods.png)
![CVPAT](docs/cvpat.png)
![IPMA](docs/ipma.png)
![MGA](docs/mga.png)
![MICOM](docs/micom.png)
![FIMIX](docs/fimix.png)

![CTA](docs/cta.png)

![NCA](docs/nca.png)

![CFA](docs/cfa.png)

![GSCA](docs/gsca.png)

![PROCESS](docs/process.png)
![PCA scree plot](docs/pca.png)

## Quick start in R

```r
library(plsstudio)
data("corp_rep_data", package = "seminr")
m <- pl_reference_models()$extended
fit <- pl_estimate(m, corp_rep_data, pl_settings(missing_value = -99))
fit
fit$reliability
pl_compare(m, corp_rep_data, pl_settings(missing_value = -99))$max_abs_diff
```

Run the tests with `Rscript tests/testthat.R` from the `tests` folder after installing the package (`R CMD INSTALL plsstudio`).

## Layout

| Path | What it holds |
| --- | --- |
| `R/spec.R` | Model spec, validation, JSON |
| `R/settings.R` | Algorithm settings and data preparation |
| `R/engine_native.R`, `R/engine_seminr.R`, `R/engine_csem.R` | Engine adapters |
| `R/estimate.R` | `pl_estimate`, shared assessment tables, `pl_compare` |
| `R/reference.R` | Reference models and the published-results check |
| `inst/validation/` | Published values (CSV) and the report script |
| `R/app_*.R`, `R/run_app.R` | Shiny modules: data, model, calculate, results |
| `R/jobs.R` | Background calculations (callr) |
| `R/predict.R` | PLSpredict and CVPAT |
| `R/ipma.R` | Importance-performance map analysis |
| `R/mga.R`, `R/micom.R` | Multigroup analysis and MICOM |
| `R/segmentation.R` | FIMIX-PLS and PLS-POS |
| `R/cta.R` | Confirmatory tetrad analysis |
| `R/copula.R` | Gaussian copula endogeneity test |
| `R/nca.R` | Necessary condition analysis |
| `R/power.R` | Power analysis and minimum sample size |
| `R/cbsem.R` | CB-SEM and CFA (lavaan) |
| `R/gsca.R` | Generalized structured component analysis |
| `R/regression.R` | Linear and logistic regression, path analysis and PROCESS |
| `R/theme.R` | Light, dark and colour-blind themes |
| `R/compare.R` | Side-by-side report comparison |
| `R/project.R` | Project files and sample projects |
| `R/pca.R` | Principal component analysis with parallel analysis and rotations |
| `R/bootstrap.R`, `R/boot_fast.R`, `R/report.R`, `R/diagram.R`, `R/data.R` | Bootstrapping, report tables and exports, diagram, data import |
| `tests/testthat/` | 100+ tests: spec, engines, published results, bootstrap, mediation, moderation, higher-order constructs, reports, app flow |

## Windows installer

`PLSStudio-<version>-setup.exe` installs PLS Studio on Windows with its own copy of R and every package it uses, so nothing else needs to be installed. It installs for the current user without administrator rights (an administrator can choose to install for everyone), adds Start menu and desktop shortcuts, and has an uninstaller. The shortcut opens a small console window and the app in the default web browser; closing the console window stops the app. Other R installations on the PC are not touched or used.

The installer is built on GitHub Actions by `.github/workflows/windows-installer.yml` (files in `installer/`): it downloads the current R for Windows, installs PLS Studio and its packages into it, packs it with Inno Setup, installs the result silently and runs `installer/smoke-test.R` (the published reference values, a background bootstrap job and a CB-SEM run). To build one, open the repository's **Actions** tab, choose **Windows installer**, then **Run workflow**; the `.exe` is under **Artifacts** on the finished run. Pushing a tag such as `v0.1.0` also attaches the installer to that GitHub release.

## PROCESS tab (Hayes models by number)

The **PROCESS** tab runs Hayes' conditional process models by number on observed variables: data columns, or the mean of a construct's indicators ("COMP (mean)"). Pick the model, then X, Y, the mediators, the moderators (W, Z, and V, Q for the retired models) and covariates (`pl_process_model()`; `pl_process_models()` lists the models).

- **Models 1 to 76 and 80 to 92.** Each model is built from Hayes' equation template, so every model in PROCESS 4/5 up to 76 is there (1-22, 28, 29, 58-73, 75, 76), plus the ones Hayes retired: 23-27 and 30-57 (third and fourth moderators V and Q) and **model 74** (X moderates M -> Y; indirect effects are conditional on X, the direct effect on M). Up to 10 parallel mediators; model 6 takes 2 to 6 serial mediators.
- **Models 80 to 92** (mediators in parallel and in series). 80: parallel mediators M1 ... Mk-1 all feeding a final mediator Mk (3 to 6 mediators); 81: M1 feeding parallel mediators M2 ... Mk (3 to 6); 82: two chains M1 -> M3 and M2 -> M4; 83-92: two serial mediators with W on X -> M1 (83), X -> M1 and X -> M2 (84), plus X -> Y (85), X -> M1 and X -> Y (86), M2 -> Y (87), M1 -> Y and M2 -> Y (88), plus X -> Y (89), M2 -> Y and X -> Y (90), M1 -> M2 (91) or every path (92). Enter the mediators in the order the model numbers them; the preview shows which is which. Every route from X to Y through the mediators is reported as a (conditional) indirect effect, with the index of moderated mediation where W enters the route linearly.
- **Multicategorical X or W** with indicator, sequential, Helmert or effect coding (PROCESS `mcx`/`mcw` 1-4), up to 10 categories: coding table, relative (conditional) direct, indirect and total effects per code, omnibus tests, tests of equality of conditional means with the estimated conditional means, joint interaction tests, conditional effects at every category of W, and indices of moderated mediation per code.
- For each equation: coefficients with classic or HC0-HC4 standard errors; R, R2, MSE and F; R2-change and F tests of the highest-order interactions (jointly as BOTH when a predictor has two); tests of the conditional two-way interaction at values of the third variable.
- Conditional effects at the 16th/50th/84th percentiles, mean and +/- 1 SD, or values you enter (a dichotomous moderator at its two values), and the Johnson-Neyman region with its table.
- Direct, indirect, total indirect and total effects; pairwise contrasts of specific indirect effects and of conditional indirect effects; completely (or partially) standardised effects; index of moderated mediation, partial indices, the index of moderated moderated mediation and conditional indices. Percentile or bias-corrected bootstrap intervals; 90/95/99% confidence.
- **Model preview**: picking a model draws its conceptual diagram (with the variables you have chosen) and lists the equations it estimates, before you run anything (`pl_process_preview()`, `pl_process_equations()`).
- **Assumption checks** for every equation: Shapiro-Wilk and Jarque-Bera (normal residuals), Breusch-Pagan/Koenker (constant variance, with a pointer to HC3/HC4), Ramsey RESET (linearity), Durbin-Watson (independence), VIFs, Cook's distance and studentized deleted residuals with the five most influential cases (rows of your data), and a residual diagnostics plot per equation. Checked against lmtest, car and stats.
- **Plots** (`pl_process_plot_types()`, `pl_process_plot()`), each downloadable as PNG or SVG: conceptual diagram with the coefficients, interaction plots (categories of X on the axis), Johnson-Neyman plots with the confidence band and the significant region shaded, conditional indirect effects across a moderator with a bootstrap band, and bootstrap distributions of the indirect effects and indices.

Checked against the PROCESS for R 5.0 output for all 42 published models and 22 multicategorical runs (data and output from pyprocessmacro's test suite, MIT licence): coefficients, HC3 standard errors, R2, F, interaction tests, conditional, direct and total effects, equality tests, conditional means and the indirect effects and indices match to 6 decimals; bootstrap SEs agree within resampling error. Also checked against `lm()` and the model-based PROCESS analysis on the Calculate tab. Models 80-92 have no published PROCESS reference output to compare with, so their equations are checked against `lm()` and their indirect effects and indices against products of `lm()` coefficients; their definitions follow Hayes' templates as written out equation by equation in the Mplus code at figureitout.org.uk. Not covered: a dichotomous Y (logistic).

![PROCESS plots](docs/process-plots.png)

## Requirements

R 4.2 or later; seminr 2.6.0, seminrExtras, cSEM 0.7.1, lavaan, jsonlite, testthat, shiny, bslib.

## Next

Step 4 is under way: the drag-and-drop model editor, diagram styling, notes and SVG/PNG export are in. So are project files, sample projects, side-by-side reports, themes, keyboard access, fast bootstrapping and PLSpredict for moderation models. A usability test with SmartPLS users remains.
