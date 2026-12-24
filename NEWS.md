# jaspMetaAnalysis Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
>
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md).
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspMetaAnalysis (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Changed`, `## Fixed`, etc.).
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspMetaAnalysis/issues/19))`).
> * **Format Categories:**
>   * **Added:** New analyses, features, options, or output.
>   * **Changed:** Updates to existing analyses, defaults, dependencies, or output.
>   * **Fixed:** Bug fixes in analyses, plots, tables, help, or QML layouts.
>   * **Deprecated / Removed:** Outdated analyses, options, or legacy code.

---
# jaspMetaAnalysis (development version)

## Added
* Bayesian meta-regressions accept interaction terms. Custom moderator prior distributions are specified in one list per hypothesis; a factor's contrast is set at its main effect and its interactions follow it.

## Changed
* The Bayesian meta-analysis, robust Bayesian meta-analysis, and Bayesian binomial meta-analysis use RoBMA 5.0.0 and BayesTools 0.5.0 (`BMA()`, `RoBMA()`, and `BMA.glmm()`), which require JAGS 5. Adaptation and burn-in are counted at the thinning interval like the samples, so with thinning above 1 they run that many times more iterations.
* The Bayesian binomial meta-analysis uses a single base-rate prior distribution (RoBMA's default Beta(1, 1) on the midpoint of the two group probabilities); saved baseline prior distributions are replaced.
* The robust Bayesian meta-analysis no longer offers risk differences and general effect sizes (use the Bayesian meta-analysis), and medicine-informed prior distributions are not offered for Fisher's z. Saved analyses with risk differences or general effect sizes cannot be updated.
* The Bayesian meta-analyses report the weight function and PET-PEESE estimates and the meta-regression coefficients in the layout of the frequentist analyses: separate "Weight Function Summary" and "PET-PEESE Summary" sections, one p-value interval column, factor levels in parentheses, and the error message of a failed model.

## Fixed
* Preserved numeric estimates and intervals in the classical meta-analysis pooled estimates table.
* Reported integer degrees of freedom in network meta-analysis treatment-effect tables for multi-arm studies.
* The convergence targets of the Bayesian meta-analyses exclude their lower limits (e.g., an R-hat target of 1, which cannot be reached), and the forms of the Bayesian and Bayesian binomial meta-analysis no longer refer to settings they do not have.

# jaspMetaAnalysis 0.99.1
## Fixes
* Test heterogeneity contrasts one row at a time to work around metafor #110.
* Pooled-effect prediction intervals of location-scale models without effect size moderators use τ², the confidence level, and the t/Knapp-Hartung critical value.
* Update readme and references

# jaspMetaAnalysis 0.99.0
## Added
* Added Classical Network Meta-Analysis (netmeta): contrast- and arm-based input, network plot, league table, treatment ranking, inconsistency assessment, comparison-adjusted funnel plot, network meta-regression, subgroup analysis, rare-event methods, and component network meta-analysis.

## Changed
* Rewrote PET-PEESE using `metafor`, including optional multilevel/multivariate models. Legacy analyses are converted; incompatible settings may reset on refresh.
* Rewrote WAAP-WLS using `metafor` in the PET-PEESE style (moderators, subgroups, clustering, no-selection indicator, optional multilevel/multivariate models), with an adjustable power criterion evaluated at the pooled or moderator-specific predicted effects, and exports of the estimated power and WAAP inclusion. Legacy analyses are converted; incompatible settings may reset on refresh.
* Selection Models, PET-PEESE, and WAAP-WLS forest plots can show unadjusted fixed and random effects estimates.
* Unrestricted weighted least squares reports the multiplicative heterogeneity (γ and √γ).

## Fixed
* Clustered meta-analyses no longer offer z-tests; saved analyses are switched to t-tests.
* Multilevel/multivariate meta-analysis fixes (profile plots, random effects confidence intervals, weighted estimation, models with multiple heterogeneity levels).
* Precomputed variance-covariance matrices, construct correlation matrices, and random effects distance/correlation matrices in semicolon-separated files (decimal commas) are read correctly.
* Saving the computed variance-covariance matrix reports an error when the file cannot be written.
* Failed models are reported without the internal function call; models with too few estimates say so.
* Forest plot predicted effects are unavailable when the study information is aggregated.

# jaspMetaAnalysis 0.98.0
## Changed
* Rewrote selection models using `metafor::selmodel`, replacing `weightr`. Legacy analyses are converted; incompatible settings may reset on refresh.
* Minor updated fixes and refactor

# jaspMetaAnalysis 0.97.5
## Fixed
* Fixed updater failures when legacy diagnostic export settings are migrated to the current split export options.
* Added missing migrations for standard-error output, forest plot sizing, and Mantel-Haenszel/Peto event inputs.

# jaspMetaAnalysis 0.97.4
## Fixed
* Restored GLMM diagnostics and exports, exposing variance inflation factors, raw residuals, and predicted values.
* Added study-level variability and random-effects correlation estimates for unconditional models with random study effects.
* Added optional prefixes for columns exported by classical meta-analyses, requiring them for additional analyses while preserving the original prefixless export.
* Added clear errors when casewise diagnostics cannot be computed, without terminating analyses unless their export is requested.

# jaspMetaAnalysis 0.97.3
## Fixed
* Predictor type casts not being preserved in estimated marginal means and prediction plots.

# jaspMetaAnalysis 0.97.2
## Fixed
* Meta-analytic SEM failing to load because JASP wipes OpenMx `mxOptions` before `metaSEM` `.onLoad`.
* Model convergence table crashing on failed fits (`modelFitTable` not found).
* SEM-based meta-analysis forcing `std.lv = TRUE` in `lavaan2RAM()` and passing definition-variable columns as `obs.variables`.

# jaspMetaAnalysis 0.97.1
## Changed
* Reorganized the R backend into smaller, purpose-specific files and consolidated duplicated helpers without changing analysis behavior or output.

# jaspMetaAnalysis 0.97.0
## Fixed
* Forest plot heterogeneity disabling for multilevel/multivariate meta-analysis

# jaspMetaAnalysis 0.96.6
## Fixed
* Diagnostics handling for location-scale models

# jaspMetaAnalysis 0.95.5

## Added
* Added Classical Generalized (GLMM) Meta-Analysis.
* Added Effect Size Aggregation for clustered/dependent effect sizes.
* Added Forest Plot analysis.
* Added Risk of Bias Plot analysis for RoB 2, ROBINS-I, and QUADAS-2.
* Added dataset exports for model-derived fit information in classical analyses, including diagnostics, residuals, predicted values, true-effect estimates, random effects, and weights.

## Changed
* Improved forest plots with transformed axis labels, manual ticks, axis limits, reference lines, weights, metadata panels, and subgroup/aggregation displays.
* Improved forest plot handling of estimates and intervals outside the plotting range.
* Updated dependencies and test coverage for new analyses and plots.

## Fixed
* Fixed footnote handling in classical meta-analysis moderator-test tables.
* Improved/fixed transformation notes for nonlinear estimates and marginal means.
* Fixed small help/output typos.
