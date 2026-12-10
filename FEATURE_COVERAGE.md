# Function Coverage

## metafor (5.0-1)

| Function | Analysis |
| --- | --- |
| `metafor::rma()` | Classical Meta-Analysis; PET-PEESE; WAAP-WLS; Funnel Plot. Equal-, fixed-, and random-effects meta-analysis; mixed-effects meta-regression; location-scale models for heterogeneity; subgroup-specific model fitting; multiple heterogeneity estimators; z, t, and Knapp-Hartung coefficient tests; prediction intervals; conditional estimates; estimated marginal means; fitted model code display; H1 funnel parameter estimation; PET, PEESE, and conditional PET-PEESE meta-regressions with unrestricted weighted least squares (multiplicative dispersion) or additive heterogeneity, moderators, subgroups, no-selection indicator, adjusted estimates at a zero standard error, and unadjusted fixed/random effects comparisons; WLS and WAAP meta-analyses with a power criterion evaluated at the pooled or moderator-specific predicted effects, moderators, subgroups, and no-selection indicator. |
| `metafor::rma.mv()` | Classical Meta-Analysis (Multilevel/Multivariate); PET-PEESE; WAAP-WLS. Multilevel and multivariate meta-analysis for dependent effect sizes; multilevel/multivariate PET, PEESE, and conditional PET-PEESE meta-regressions; multilevel/multivariate WLS and WAAP meta-analyses; moderator models; random-effect/model components; nested, crossed, structured, autoregressive, spatial, and known-correlation structures; sparse-matrix and optimizer controls; subgroup-specific model fitting; prediction intervals; conditional estimates; estimated marginal means; fitted model code display. |
| `metafor::rma.glmm()` | Generalized Meta-Analysis. GLMM meta-analysis from event counts or person-time data; log odds ratio, log risk ratio, risk difference, and log incidence rate ratio models; unconditional fixed-study-effects, unconditional random-study-effects, conditional approximate-likelihood, and conditional exact-likelihood model types where available; equal-effects and random-effects estimation; moderator models; fitted model code display. |
| `metafor::rma.mh()` | Mantel-Haenszel / Peto. Mantel-Haenszel meta-analysis for frequency and event-rate outcomes; log odds ratio, log risk ratio, risk difference, log incidence rate ratio, and incidence rate difference measures; continuity-correction options; subgroup-specific model fitting; forest plot summaries. |
| `metafor::rma.peto()` | Mantel-Haenszel / Peto. Peto odds-ratio meta-analysis for binary outcomes; continuity-correction options; subgroup-specific model fitting; forest plot summaries. |
| `metafor::escalc()` | Effect Size Computation; Effect Size Aggregation; model and plot preparation. User-facing effect-size computation across independent-groups, association, single-group, repeated-measures, reliability, partial-correlation, model-fit, heterozygosity, and reported-effect-size designs; standardized effect sizes, ratios, correlations, binary outcomes, incidence-rate outcomes, and variance computation. |
| `metafor::aggregate.escalc()` | Effect Size Aggregation. Aggregation of multiple effect sizes within a cluster; inverse-variance weighting; optional cluster-size output; user-defined output column names. |
| `metafor::vcalc()` | Classical Meta-Analysis (Multilevel/Multivariate); Effect Size Aggregation. Variance-covariance matrix construction for dependent effect sizes; cluster-based dependence; subgrouped dependence; construct/type variables; within-study correlations; contrast groups; weights for contrast-based dependence. |
| `metafor::robust()` | Classical Meta-Analysis; Classical Meta-Analysis (Multilevel/Multivariate); PET-PEESE; WAAP-WLS. Cluster-robust coefficient tests and confidence intervals when a clustering variable is supplied. |
| `metafor::permutest()` | Classical Meta-Analysis; Classical Meta-Analysis (Multilevel/Multivariate). Permutation tests for effect-size moderation and heterogeneity moderation; omnibus and term-level tests. |
| `metafor::anova.rma()` | Classical Network Meta-Analysis. Wald test of the slope coefficients (`btt`) of network meta-regression fits (the `rma.mv` model returned by `netmeta::netmetareg()`), called through `stats::anova()`; the moderation test of the network meta-regression. |
| `metafor::selmodel()` | Selection Models. Publication-bias selection models with 3PSM/4PSM presets and custom step, continuous, and truncation weight functions; moderator and subgroup models; one- or two-sided selection; precision dependence; ordinal weight constraints; multiple candidate models with fit statistics and AIC/AICc/BIC weights. |
| `metafor::trimfill()` | Funnel Plot. Trim-and-fill publication-bias adjustment; missing-study estimates; adjusted funnel plot; trim-and-fill parameter table. |
| `metafor::regtest()` | Funnel Plot. Funnel-plot asymmetry tests through meta-regression and weighted-regression/Egger-style tests. |
| `metafor::ranktest()` | Funnel Plot. Rank-correlation/Begg-style funnel-plot asymmetry test. |
| `metafor::fsn()` | Funnel Plot. Fail-safe N calculations, including Rosenthal, Orwin, Rosenberg, and general methods. |
| `metafor::profile.rma.mv()` | Classical Meta-Analysis (Multilevel/Multivariate); PET-PEESE; WAAP-WLS. Profile-likelihood diagnostics for heterogeneity components. |
| `metafor::baujat()` | Classical Meta-Analysis diagnostics. Baujat/influence diagnostic plot for contribution to heterogeneity and fitted effect. |
| `metafor::vif()` | Classical Meta-Analysis diagnostics. Variance inflation factor diagnostics for moderator terms in effect-size and heterogeneity models. |
| `metafor::transf.*()` family | Classical Meta-Analysis outputs; Forest Plot; Funnel Plot; Effect Size Computation. User-facing effect-size scale transformations for estimates, intervals, plots, and computed effect sizes, including Fisher-z/correlation, log-odds/proportion, standardized mean difference/log-odds, reliability, R-squared, and common-language style transformations. |

Major `metafor` functions not implemented yet:

- `metafor::rcalc()` for variance-covariance matrices of overlapping correlations.
- `metafor::hc()` for Henmi-Copas adjustment.
- `metafor::tes()` for test of excess significance.
- `metafor::cumul()` for cumulative meta-analysis.
- `metafor::leave1out()` for leave-one-out diagnostics as a distinct analysis/table.
- `metafor::ranef()` / `metafor::blup()` for study-level random-effects predictions.
- `metafor::labbe()` for L'Abbe plots.
- `metafor::radial()` for radial/Galbraith plots.
- `metafor::gosh()` for GOSH diagnostics.
- `metafor::qqnorm()` for normal QQ diagnostics.

## RoBMA (3.6.1)

| Function | Analysis |
| --- | --- |
| `RoBMA::RoBMA()` / `RoBMA::RoBMA.reg()` | Robust Bayesian Meta-Analysis. Robust Bayesian meta-analysis and meta-regression; model averaging over effect, heterogeneity, moderation, and publication-bias components; RoBMA-PSMA, RoBMA-PP, original RoBMA, custom, or no publication-bias adjustment; subgroup and multilevel analyses; forest/bubble plots and MCMC diagnostics. |
| `RoBMA::NoBMA()` / `RoBMA::NoBMA.reg()` | Bayesian Meta-Analysis. Bayesian normal meta-analysis and meta-regression without publication-bias adjustment; model averaging over effect, heterogeneity, and moderation; subgroup and multilevel analyses; estimated marginal means, plots, and diagnostics. |
| `RoBMA::BiBMA()` / `RoBMA::BiBMA.reg()` | Bayesian Binomial Meta-Analysis. Binomial Bayesian meta-analysis/meta-regression from successes and sample sizes; log-odds-ratio model; effect, heterogeneity, moderation, and baseline priors; subgroup and multilevel analyses; plots and diagnostics. |
| `RoBMA::set_default_priors()` / `RoBMA::prior_informed()` / `RoBMA::set_default_binomial_priors()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. Default, medicine/Cochrane, binomial baseline, null, and scaled prior distributions for effect, heterogeneity, moderators, and publication bias. |
| `RoBMA::prior()` / `RoBMA::prior_factor()` / `RoBMA::prior_none()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. Custom continuous, factor, spike/null, baseline, and empty prior specifications exposed through custom-prior UI. |
| `RoBMA::prior_weightfunction()` / `RoBMA::prior_PET()` / `RoBMA::prior_PEESE()` | Robust Bayesian Meta-Analysis. Custom publication-bias model components for selection/weight functions, PET, and PEESE. |
| `RoBMA::set_autofit_control()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. Autofit controls for R-hat, ESS, MCMC error, maximum fitting time, and sample extension. |
| `RoBMA::marginal_summary()` / `RoBMA::marginal_plot()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. Estimated marginal means summaries and plots for meta-regression. |
| `RoBMA::pooled_effect()` / `RoBMA::adjusted_effect()` / `RoBMA::summary_heterogeneity()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. Pooled/adjusted effects, heterogeneity summaries, credible intervals, and prediction intervals. |
| `RoBMA::diagnostics()` / `RoBMA::check_RoBMA()` | Bayesian Meta-Analysis; Bayesian Binomial Meta-Analysis; Robust Bayesian Meta-Analysis. MCMC diagnostic plots and model-fit warnings. |

Major `RoBMA` functions/features not implemented yet:

- Native `RoBMA::forest()` and `RoBMA::funnel()` plotting methods.
- `RoBMA::plot_models()` model composition/probability plots.
- `RoBMA::predict()` and `RoBMA::true_effects()` for prediction and study-level true-effect summaries.
- `RoBMA::residuals()` residual diagnostics.
- `RoBMA::extract_posterior()` for direct posterior-sample extraction/export.
- `RoBMA::as_zcurve()` and `plot()` / `summary()` methods for z-curve diagnostics.
- `RoBMA::interpret()` automatic textual model interpretation.
- `RoBMA::check_setup()` / `RoBMA::check_setup.reg()` / `RoBMA::check_setup.BiBMA()` model-ensemble setup previews.
- `RoBMA::update()` methods for refitting/updating fitted RoBMA, NoBMA, or BiBMA objects.

## pema (0.1.5)

| Function | Analysis |
| --- | --- |
| `pema::brma()` | Penalized Meta-Analysis. Bayesian regularized meta-regression with lasso/horseshoe priors; covariates, factors, interaction terms, optional clustering, predictor scaling, MCMC controls, coefficient and heterogeneity tables. |
| `pema::I2()` | Penalized Meta-Analysis. Optional I2 heterogeneity table, including clustered within/between components when available. |
| `pema::as.stan()` | Penalized Meta-Analysis. Extracts Stan fit for selected posterior plots and MCMC diagnostics: trace, scatter, histogram, density, and autocorrelation. |

Major `pema` functions/features not implemented yet:

- `pema::plot_sensitivity()` for BRMA posterior sensitivity plots.
- `pema::sample_prior()` / `pema::shiny_prior()` for prior sampling/exploration.
- `pema::maxap()` for maximum-a-posteriori summaries.
- `pema::simulate_smd()` for simulated meta-analytic datasets.
- Multiple-imputation/list-data workflows supported by `pema::brma()` are not exposed in the QML.

## metamisc (0.4.0)

| Function | Analysis |
| --- | --- |
| `metamisc::valmeta()` | Classical Prediction Model Performance; Bayesian Prediction Model Performance. Meta-analysis of prediction model performance for C statistic and O/E ratio; accepts estimates, SEs/CIs, event counts, expected events, participant counts, study labels, classical estimators/link models, and Bayesian priors/MCMC settings. |
| `metamisc::plot.valmeta()` | Classical Prediction Model Performance; Bayesian Prediction Model Performance. Forest plot via `plot()` dispatch, with optional labels and estimates. |
| `metamisc::fat()` | Classical Prediction Model Performance; Bayesian Prediction Model Performance. Funnel-plot asymmetry tests: Egger unweighted, Egger multiplicative overdispersion, Macaskill, Macaskill pooled, Peters, and Debray FIV. |
| `metamisc::dplot()` | Bayesian Prediction Model Performance. Prior/posterior distribution plot. |
| `metamisc::rmplot()` | Bayesian Prediction Model Performance. Running-means MCMC diagnostic plot. |
| `metamisc::acplot()` | Bayesian Prediction Model Performance. Autocorrelation MCMC diagnostic plot. |
| `metamisc::gelmanplot()` | Bayesian Prediction Model Performance. Gelman-Rubin diagnostic plot. |

Major `metamisc` functions/features not implemented yet:

- `metamisc::uvmeta()` for univariate meta-analysis of summary data.
- `metamisc::riley()` and related `predict()` / `vcov()` / plot / summary methods for bivariate random-effects meta-analysis.
- `metamisc::metapred()` / `metamisc::stackedglm()` prediction-model development from clustered/IPD data.
- Standalone `metamisc::ccalc()` and `metamisc::oecalc()` calculation workflows are not exposed; related calls are commented out.
- Debray FAV funnel-asymmetry backend is commented out despite a QML option.

## metaSEM (1.5.4)

| Function | Analysis |
| --- | --- |
| `metaSEM::lavaan2RAM()` | Meta-Analytic SEM; SEM-Based Meta-Analysis. Converts lavaan-style model syntax to RAM models for user-specified SEM/MASEM models. |
| `metaSEM::sem()` | SEM-Based Meta-Analysis. Fits SEM models to the active dataset; exposes model summaries, fit measures, comparisons, and path diagrams. |
| `metaSEM::Cor2DataFrame()` | Meta-Analytic SEM. Converts study correlation/covariance matrices, sample sizes, optional means, and moderators into one-stage MASEM input. |
| `metaSEM::osmasem2()` | Meta-Analytic SEM. One-stage MASEM for correlation/covariance or covariance-with-means input; diagonal, symmetric, zero, and full random-effect structures; model summaries, fit/convergence tables, comparisons, and path diagrams. |
| `metaSEM::tssem1()` | Meta-Analytic SEM. First-stage TSSEM pooling for the optional pooled correlation/covariance matrix output. |

Major `metaSEM` functions not implemented yet:

- `metaSEM::tssem2()` / `metaSEM::wls()` for second-stage TSSEM model fitting as a distinct workflow.
- `metaSEM::meta()` / `metaSEM::reml()` for package-native univariate/multivariate ML/REML meta-analysis.
- `metaSEM::meta3L()` / `metaSEM::reml3L()` / `metaSEM::meta3LFIML()` for three-level SEM-based meta-analysis.
- `metaSEM::osmasem()` legacy/advanced OSMASEM interface, plus `metaSEM::osmasemR2()` / `metaSEM::osmasemSRMR()` outputs.
- `metaSEM::bootuniR1()` / `metaSEM::bootuniR2()` bootstrap univariate-r MASEM.
- `metaSEM::pattern.na()` / `metaSEM::pattern.n()` matrix missingness and accumulated sample-size diagnostics.

## robvis (0.3.0)

| Function | Analysis |
| --- | --- |
| `robvis::rob_summary()` | Risk of Bias Plot. Summary weighted barplots for RoB 2, ROBINS-I, and QUADAS-2 judgments; optional overall judgment, study weights, and color scheme. |
| `robvis::rob_traffic_light()` | Risk of Bias Plot. Per-study traffic-light matrix for RoB 2, ROBINS-I, and QUADAS-2 judgments; color scheme and point-size controls. |

Major `robvis` functions/features not implemented yet:

- `robvis::rob_forest()` for appending risk-of-bias traffic-light plots to forest plots.
- `robvis::rob_append_weights()` for deriving weights directly from `metafor` model objects; current UI requires a weights column.
- Dynamic `robvis::rob_tools()` template listing; current UI hard-codes RoB 2, ROBINS-I, and QUADAS-2.

## netmeta (3.7-0)

| Function | Analysis |
| --- | --- |
| `netmeta::netmeta()` | Classical Network Meta-Analysis. Graph-theoretical inverse-variance analysis of contrasts or arm-based data via `meta::pairwise()`. Equal- and random-effects models with DerSimonian–Laird, REML, ML, or a fixed τ² for random effects. Supports multi-arm consistency checks, subgroup fits and comparison-specific Cochran Q tests, z or t inference (t uses Q degrees of freedom), confidence and prediction intervals, and τ, τ², I², and Q statistics. Outputs include reference-based and all-pairs estimates, effect-size transformations, forest plots, and fitted R code. League tables show network estimates below the diagonal and direct estimates above. |
| `netmeta::netmetabin()` | Classical Network Meta-Analysis. Log odds ratios for rare binary events from arm-level counts. Common-effect Mantel–Haenszel and non-central hypergeometric models, plus penalized logistic regression with common effects or dispersion-based random effects. Includes P-scores, league tables, forest and network plots, direct evidence, pairwise analyses, funnel plots, and study impact. SIDDE is available for Mantel–Haenszel and non-central hypergeometric models. Penalized logistic regression requires at least three treatments and uses normal intervals for random-effects direct estimates. Mantel–Haenszel and non-central hypergeometric exclusions can disconnect the network or change the reference treatment. |
| `netmeta::netconnection()` | Classical Network Meta-Analysis. Checks network connectivity and identifies subnetworks. Disconnected networks require inverse-variance component network meta-analysis. |
| `netmeta::netrank()` | Classical Network Meta-Analysis. P-scores for either direction of benefit, with ranking tables and ordering of league tables and forest plots. P-scores require all treatment contrasts to be estimable. Tables and plots use treatment order when ranking is unavailable. |
| `netmeta::rankogram()` | Classical Network Meta-Analysis. Resampling-based SUCRA, probability of being best, mean and median rank, and rankograms with optional cumulative plots, simulation count, and seed. Requires at least three treatments and inverse-variance pooling. |
| `netmeta::decomp.design()` | Classical Network Meta-Analysis. Q decomposition into within-design heterogeneity and between-design inconsistency, including the random-effects design-by-treatment interaction model. Requires at least three treatments and inverse-variance pooling. |
| `netmeta::netsplit()` | Classical Network Meta-Analysis. Back-calculation and SIDDE node splitting with direct, indirect, and network estimates, tests of direct–indirect differences, comparison filters, and forest plots. Count-based node splitting is limited to SIDDE for Mantel–Haenszel and non-central hypergeometric models, with direct evidence proportions unavailable. |
| `netmeta::netheat()` | Classical Network Meta-Analysis. Net heat plot of design-level inconsistency for inverse-variance fits. |
| `netmeta::netmeasures()` | Classical Network Meta-Analysis. Direct evidence proportion, mean path length, and minimal parallelism. Path length and parallelism require inverse-variance fits, and parallelism requires at least three treatments. Non-central hypergeometric proportions use Mantel–Haenszel direct variances and can fall below 1 for direct-only comparisons. |
| `netmeta::netcontrib()` | Classical Network Meta-Analysis. Contribution matrices for inverse-variance fits using shortest paths, random walks, or a pseudoinverse. |
| `netmeta::netimpact()` | Classical Network Meta-Analysis. Impact of each study on the network estimates. |
| `netmeta::netpairwise()` | Classical Network Meta-Analysis. Meta-analyses of direct comparisons. Tests and intervals use the normal distribution, including when the network uses t inference. |
| `netmeta::netgraph()` | Classical Network Meta-Analysis. Circular, minimum-crossing circular, and stress-majorization layouts. Edge widths can reflect study count or precision, and node sizes can reflect study count or sample size. Both can be fixed. Supports study-count labels and multi-arm highlighting. Two-treatment and disconnected component networks use a circular layout. Disconnected component networks use study counts for edge widths when precision is selected. |
| `meta::funnel()` (the `funnel.netmeta()` method of `netmeta`) | Classical Network Meta-Analysis. Comparison-adjusted funnel plots centered on the pooled direct estimates, with pseudo confidence intervals and reference-first or custom treatment order. |
| `netmeta::netmetareg()` | Classical Network Meta-Analysis. Inverse-variance network meta-regression with a continuous or two-level predictor, common or independent slopes, moderation tests, residual heterogeneity, and subgroup fits. Uses retained comparisons. Multi-arm comparisons are treated as independent for contrast-based, general arm-level, log ratio of means, and incidence-rate inputs. |
| `netmeta::netcomb()` / `netmeta::discomb()` | Classical Network Meta-Analysis. Additive component models for connected or disconnected networks. Supports components from treatment names or binary arm-level indicators, an inactive treatment, and component interactions. Outputs include treatment and component effects, heterogeneity, league tables, rankings, and forest and network plots. Includes a test of the additive model. Standard and difference tests require a connected network. Unidentified treatment contrasts are reported as missing. |

Major `netmeta` functions/features not implemented yet:

- `netmeta::netposet()` / `netmeta::hasse()` / `netmeta::vikor()` for ranking of treatments across several outcomes (partial order, Hasse diagrams, VIKOR).
- `netmeta::netbind()` for combining several network meta-analyses (for example, of several outcomes).
- `netmeta::netleague()` with two outcomes (league table of two network meta-analyses).
- `netmeta::netpath()` for the path-based inconsistency method.
- `netmeta::netcomparison()` / `netmeta::netcomplex()` for arbitrary complex interventions in component network meta-analysis.
- Three-dimensional network graphs (`netmeta::netgraph()` with `dim = "3d"`).
- Network meta-regression under the unrelated mean effects model (inconsistency meta-regression with `consistency = FALSE`).
- Contributions by the `cccp` solver (`netmeta::netcontrib()`, requires an additional package).
- Radial plots of netmeta objects (`radial()` method) and `netmeta::nettable()` summary tables.

## meta (8.5-0)

| Function | Analysis |
| --- | --- |
| `meta::pairwise()` | Classical Network Meta-Analysis. Transformation of arm-based data into pairwise contrasts for binary (log odds ratio, log risk ratio, risk difference, arcsine square root difference), continuous (mean difference, standardized mean difference as Cohen's d without the small-sample correction, log ratio of means), incidence rate (log incidence rate ratio, rate difference, square root rate difference), and general arm-level effect size data; continuity correction value, application rule, and treatment of studies without cases or events (the option to drop them applies to the odds ratio and the risk ratio, as `allstudies` of `meta`; the group is disabled for the count-based pooling methods, which do not use it); the log ratio of means requires positive means. |
| `meta::metagen()` | Classical Network Meta-Analysis. Meta-analysis of the comparison-adjusted effects (DerSimonian-Laird) for the funnel plot asymmetry tests; also used inside `netmeta::netpairwise()`. |
| `meta::metabias()` | Classical Network Meta-Analysis. Egger, Begg and Mazumdar, and Thompson and Sharp funnel plot asymmetry tests on the comparison-adjusted effects (a test that fails, e.g., because all comparisons have the same precision, shows its error in a note; the note on at least 10 comparisons is for tests that return no statistic). |

Major `meta` functions/features not implemented yet:

- Pairwise meta-analysis functions such as `meta::metabin()`, `meta::metacont()`, `meta::metainc()`, `meta::metamean()`, `meta::metaprop()`, `meta::metacor()`, and `meta::metareg()` (pairwise meta-analyses are available in other analyses through `metafor`).
- `meta::forest()` and `meta::funnel()` plots of pairwise meta-analyses (the network forest and funnel plots are drawn by the module).
- Other `meta::metabias()` asymmetry tests (for example, Harbord, Peters, Macaskill, Deeks, Pustejovsky-Rodgers, arcsine, and Schwarzer) and `meta::trimfill()`.
