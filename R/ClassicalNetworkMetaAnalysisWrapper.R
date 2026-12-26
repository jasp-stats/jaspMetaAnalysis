#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' Classical Network Meta-Analysis (beta)
#'
#' Classical network meta-analysis compares multiple treatments simultaneously by combining direct and indirect evidence from studies comparing different sets of treatments. It uses the frequentist graph-theoretical approach implemented in the netmeta package and supports contrast-based data (one row per treatment comparison) and arm-based data (one row per study arm) for binary, continuous, and incidence rate outcomes and for arm-level effect sizes with standard errors. The analysis provides common-effect and random-effects network estimates, heterogeneity and inconsistency assessments, treatment rankings, league tables, network and forest plots, small-study effects assessment, network meta-regression, subgroup analysis, rare-event pooling methods, component network meta-analysis, and the netmeta R code.
#'
#' @param advancedAdd, Value added to the frequencies for the continuity correction.
#' @param advancedDropStudiesWithNoCasesOrEvents, Specify whether studies with zero events (or non-events) in all arms are dropped from the analysis. This applies to the inverse variance analysis of the odds ratio and the risk ratio (the other measures keep these studies). The group is disabled for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression methods, which do not use it: the Mantel-Haenszel and non-central hypergeometric methods always exclude the studies without events (and the designs with zero cells), and penalized logistic regression keeps all studies.
#' \itemize{
#'   \item \code{"yes"}: Drop studies without cases/events in all arms.
#'   \item \code{"no"}: Keep studies without cases/events in all arms.
#' }
#' @param advancedMultiArmTolerance, Tolerance for the consistency check of the treatment effects of multi-arm studies specified by all of their pairwise comparisons (contrast-based data); only the consistency of the effect sizes is checked.
#' @param advancedTo, Select to which studies the continuity correction is applied.
#' \itemize{
#'   \item \code{"all"}: Add the value to all studies.
#'   \item \code{"onlyZero"} (default) : Add the value to studies with a zero frequency.
#'   \item \code{"ifAnyZero"}: Add the value to all studies if any study has a zero frequency.
#'   \item \code{"none"}: Do not apply a continuity correction.
#' }
#' @param armEffectSizeMeasure, Measure of the 'Arm Effect Size'. The treatment effects are the differences of the arm effect sizes, and the measure defines their effect size measure (e.g., the differences of arm means are mean differences). The measure labels the netmeta model; the estimates do not depend on it.
#' \itemize{
#'   \item \code{"MN"}: Mean of the arm; the treatment effects are mean differences.
#'   \item \code{"MNLN"}: Log mean of the arm; the treatment effects are log ratios of means.
#'   \item \code{"PR"}: Proportion of the arm; the treatment effects are risk differences.
#'   \item \code{"PLN"}: Log proportion of the arm; the treatment effects are log risk ratios.
#'   \item \code{"PLO"}: Logit proportion (log odds) of the arm; the treatment effects are log odds ratios.
#'   \item \code{"IR"}: Incidence rate of the arm; the treatment effects are incidence rate differences.
#'   \item \code{"IRLN"}: Log incidence rate of the arm; the treatment effects are log incidence rate ratios.
#'   \item \code{"general"} (default) : General arm effect size that does not correspond to any of the measures above.
#' }
#' @param beneficialEffect, Direction of the treatment effects that indicates a benefit of the treatment. It determines the treatment ranking (P-score, SUCRA, probability of being best, mean and median rank, and rankogram) and the order by ranking of the league table and the forest plot. For ratio measures (e.g., odds ratios), negative effects are log ratios below zero (ratios below one).
#' \itemize{
#'   \item \code{"negative"} (default) : Treatment effects below zero are beneficial (e.g., fewer adverse events or lower symptom scores).
#'   \item \code{"positive"}: Treatment effects above zero are beneficial (e.g., more recoveries or higher quality of life).
#' }
#' @param componentEffects, Include a table with the estimated effects of the components (relative to the inactive treatment if one is specified). Available for the component model.
#'    Defaults to \code{TRUE}.
#' @param componentForestPlot, Include a forest plot of the component effects. Available for the component model.
#'    Defaults to \code{FALSE}.
#' @param componentInactiveTreatment, Treatment without active components (e.g., placebo), available if the components are defined by splitting the treatment names. Its effect is fixed to zero and it is not treated as a component. The list shows the treatments whose names do not contain the separator.
#' @param componentInteractions, Treatment combinations whose effect may differ from the sum of the effects of their components (synergy or antagonism): an interaction between the components of each checked combination is added to the additive model. The list shows the treatments whose names contain the separator. With indicators, an interaction is specified by an additional indicator variable (1 for the treatments that contain all of its components).
#' @param componentSeparator, Character separating the components in the treatment names (a single character).
#' @param componentSpecification, Specify how the components of the treatments are defined.
#' \itemize{
#'   \item \code{"splitNames"} (default) : The components are the parts of the treatment names split at the separator (e.g., 'A+B' consists of the components 'A' and 'B').
#' }
#' @param componentVariables, Variables containing 0/1 indicators of the components that form each treatment. The indicators must be constant within each treatment. An interaction between components is an additional indicator variable that is 1 for the treatments that contain all of its components. Available for arm-based data when the component model defines the components by indicator variables.
#' @param confidenceIntervals, Include confidence intervals in the tabular output.
#'    Defaults to \code{TRUE}.
#' @param contributionMatrix, Include a matrix with the contribution of each direct comparison to each network estimate. Not available for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{FALSE}.
#' @param contributionMatrixMethod, Method used to compute the contributions of the direct comparisons.
#' \itemize{
#'   \item \code{"shortestPath"} (default) : Iterative algorithm that decomposes the flow of evidence in the network into streams, each of them following a shortest path (Papakonstantinou et al., 2018).
#'   \item \code{"randomWalk"}: Analytical random walk approach that decomposes the flow of evidence in the network (Davies et al., 2022).
#'   \item \code{"pseudoinverse"}: Contributions derived from an L2 solution based on a Moore-Penrose pseudoinverse (Rücker et al., 2024).
#' }
#' @param dataFormat, Specify whether the data contain one row per treatment comparison (contrast-based) or one row per study arm (arm-based).
#' \itemize{
#'   \item \code{"contrastBased"}: Each row contains a treatment effect (with its standard error) of 'Treatment 1' versus 'Treatment 2'. A multi-arm study must be specified by all of its pairwise comparisons (three rows for a three-arm study, six rows for a four-arm study).
#'   \item \code{"armBased"}: Each row contains the data of one treatment arm of a study. The treatment effects are computed from the arm-level data.
#' }
#' @param designDecomposition, Include the decomposition of the Cochran's Q statistic (common-effect model) into the within-design heterogeneity (per design) and the between-design inconsistency after detaching single designs. The test of the full design-by-treatment interaction model of the random-effects model is shown in the table of the network meta-analytic tests. Not available for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{FALSE}.
#' @param directEvidenceProportion, Include a table with the proportion of direct evidence contributing to each network estimate, the mean path length, and the minimal parallelism (the last two describe the indirect evidence; König et al., 2013). The mean path length and the minimal parallelism are not available for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods. The minimal parallelism is not defined for a network of two treatments.
#'    Defaults to \code{FALSE}.
#' @param directIndirectEvidence, Include a table comparing the direct and indirect evidence for each treatment comparison (node-splitting) with a z-test of the disagreement between the direct and the indirect evidence. The difference is the direct minus the indirect estimate (under the exponential transformation, the ratio of the direct to the indirect estimate). For the Mantel-Haenszel and non-central hypergeometric pooling methods only SIDDE is available, which is slow (the computation takes several minutes); not available for penalized logistic regression. The test of the difference uses normal-theory (z) inference.
#'    Defaults to \code{FALSE}.
#' @param directIndirectEvidenceForestPlot, Visualize the direct, indirect, and network estimates of each comparison in a forest plot.
#'    Defaults to \code{FALSE}.
#' @param directIndirectEvidenceMethod, Method used to split the direct and indirect evidence. Not available for the Mantel-Haenszel and non-central hypergeometric pooling methods, which always use SIDDE (slow: several minutes).
#' \itemize{
#'   \item \code{"backCalculation"} (default) : Back-calculation method: the indirect evidence is derived from the network and direct estimates.
#'   \item \code{"sidde"}: Separate indirect from direct design evidence (SIDDE). Slow: the computation can take several minutes.
#' }
#' @param directIndirectEvidenceShow, Select the comparisons included in the table.
#' \itemize{
#'   \item \code{"all"} (default) : Show all comparisons.
#'   \item \code{"both"}: Show only comparisons with both direct and indirect evidence.
#'   \item \code{"withDirect"}: Show only comparisons with direct evidence.
#' }
#' @param effectSize, Variable containing the observed treatment effect of 'Treatment 1' versus 'Treatment 2', on the scale used to fit the model (e.g., log odds ratios for odds ratios).
#' @param effectSizeArm, Variable containing the effect size of the study arm, on the scale of the 'Arm effect size measure' (e.g., the mean or the log incidence rate of the arm).
#' @param effectSizeMeasure, Effect size measure of the treatment effects: supplied as the 'Effect Size' (contrast-based data) or computed from the arm-level data (arm-based binary, continuous, and incidence rate data). The measure labels the netmeta model; the estimates of contrast-based data do not depend on it.
#' \itemize{
#'   \item \code{"MD"}: Mean difference on the original outcome scale
#'   \item \code{"ROM"}: Log ratio of means
#'   \item \code{"IRR"}: Log incidence rate ratio
#'   \item \code{"SMD"}: Standardized mean difference such as Cohen's d or Hedges' g
#'   \item \code{"ZCOR"}: Fisher's z transformation of correlation coefficients
#'   \item \code{"OR"}: Log odds ratio
#'   \item \code{"RR"}: Log risk ratio
#'   \item \code{"HR"}: Log hazard ratio
#'   \item \code{"RD"}: Risk difference
#'   \item \code{"general"} (default) : General effect size that does not correspond to any of the measures above.
#' }
#' @param effectSizeStandardError, Variable containing the standard errors corresponding to the effect sizes.
#' @param effectSizeStandardErrorArm, Variable containing the standard errors of the arm-level effect sizes.
#' @param eventsArm, Variable containing the number of events in the study arm.
#' @param fitMeasures, Include fit statistics for the model, such as AIC and BIC.
#'    Defaults to \code{FALSE}.
#' @param fixParametersTau2, Fix the value of 𝜏² (the common between-study variance) instead of estimating it. Only available for random-effects models.
#'    Defaults to \code{FALSE}.
#' @param fixParametersTau2Value, Value of 𝜏² (the common between-study variance) used in the model.
#' @param fixedEffectTest, Method for testing the treatment effects and computing their confidence intervals: 'z' uses the standard normal approximation, 't' uses the t-distribution with the degrees of freedom of the overall Q statistic (for the confidence intervals, the p-values, and the P-scores). The t-distribution is available for the random-effects model of the standard model only.
#' @param forestPlot, Include a forest plot of the network treatment effects.
#'    Defaults to \code{FALSE}.
#' @param forestPlotAuxiliaryAddVerticalLine, Add a solid vertical line in the forest plot.
#'    Defaults to \code{FALSE}.
#' @param forestPlotAuxiliaryAddVerticalLine2, Add a dotted vertical line in the forest plot.
#'    Defaults to \code{FALSE}.
#' @param forestPlotAuxiliaryDigits, Number of digits printed for the effect size and confidence intervals summary text.
#' @param forestPlotAuxiliaryEffectLabel, Change the x-axis label of the forest plot.
#' @param forestPlotAuxiliaryPlotColor, Change color of the plotted objects.
#' @param forestPlotAuxiliarySetXAxisLimit, Change the default x-axis limits.
#'    Defaults to \code{FALSE}.
#' @param forestPlotAuxiliarySetXAxisTicks, Specify x-axis ticks manually as comma-separated numbers or fractions.
#'    Defaults to \code{FALSE}.
#' @param forestPlotAuxiliaryXAxisTransformLabelsOnly, Apply the selected effect size transformation only to the x-axis labels.
#'    Defaults to \code{TRUE}.
#' @param forestPlotComparisons, Select the comparisons shown in the forest plot.
#' \itemize{
#'   \item \code{"versusReference"}: Show the effect of each treatment versus the reference treatment.
#'   \item \code{"allPairwise"}: Show the effects of all pairs of treatments, grouped by treatment (each treatment versus all other treatments).
#' }
#' @param forestPlotConditionalEstimates, Display the conditional effect, heterogeneity, and estimated marginal means estimates.
#'    Defaults to \code{FALSE}.
#' @param forestPlotEstimatesAndConfidenceIntervals, Include effect size estimates and confidence intervals summary text in the right panel.
#'    Defaults to \code{TRUE}.
#' @param forestPlotOrder, Order of the treatments in the forest plot.
#' \itemize{
#'   \item \code{"treatmentOrder"} (default) : Order of the treatments in the network.
#'   \item \code{"effectSize"}: Order by the estimated effect size.
#'   \item \code{"ranking"}: Order by the P-score ranking of the treatments (the best treatment first, according to the 'Beneficial effect' setting below the data format).
#' }
#' @param forestPlotPredictionIntervals, Include the prediction intervals of the network treatment effects in the forest plots (random-effects model of the inverse variance pooling).
#'    Defaults to \code{TRUE}.
#' @param forestPlotSubgroupFullDatasetEstimatedMarginalMeans, Include the full dataset estimated marginal means in the forest plot if subgroups are specified.
#'    Defaults to \code{TRUE}.
#' @param forestPlotSubgroupFullDatasetModelInformation, Include the full dataset model information in the forest plot if subgroups are specified.
#'    Defaults to \code{TRUE}.
#' @param forestPlotSubgroupPanelsWithinSubgroup, Group the output panels within their subgroup membership.
#'    Defaults to \code{FALSE}.
#' @param forestPlotSubgroupShowTitles, Show the subgroup heading labels in the forest plot.
#'    Defaults to \code{TRUE}.
#' @param forestPlotTestsInRightPanel, Move test results text to the right panel.
#'    Defaults to \code{FALSE}.
#' @param funnelPlot, Include a comparison-adjusted funnel plot. The treatment effects of the individual comparisons are centered at the pooled direct estimate of the comparison and plotted against their standard errors; asymmetry around zero suggests small-study effects.
#'    Defaults to \code{FALSE}.
#' @param funnelPlotAsymmetryTestsRankCorrelation, Include the rank correlation test of funnel plot asymmetry (Begg and Mazumdar).
#'    Defaults to \code{FALSE}.
#' @param funnelPlotAsymmetryTestsThompsonSharp, Include the regression test of funnel plot asymmetry (Thompson and Sharp).
#'    Defaults to \code{FALSE}.
#' @param funnelPlotAsymmetryTestsWeightedRegression, Include the regression test of funnel plot asymmetry (Egger).
#'    Defaults to \code{FALSE}.
#' @param funnelPlotPseudoConfidenceIntervals, Include the 90%, 95%, and 99% pseudo confidence regions around zero in the funnel plot (shaded as in the Funnel Plot analysis).
#'    Defaults to \code{TRUE}.
#' @param funnelPlotTreatmentOrder, Order of the treatments determining the direction of each comparison in the funnel plot and the asymmetry tests.
#' \itemize{
#'   \item \code{"referenceFirst"}: The reference treatment comes first, followed by the other treatments in the network order.
#'   \item \code{"custom"}: Specify the order of the treatments by moving them to 'Treatment Order' (shown below the options of the section).
#' }
#' @param funnelPlotTreatmentOrderCustom, Order of the treatments for the funnel plot and the asymmetry tests: each comparison is oriented by the treatment listed first (e.g., from the oldest to the newest treatment, so that all comparisons are 'older versus newer'). Treatments that are not listed follow in the order of the network.
#' @param heterogeneityGamma, Include γ, the multiplicative heterogeneity of the unrestricted weighted least squares model, i.e., the factor by which the sampling variances are multiplied.
#'    Defaults to \code{TRUE}.
#' @param heterogeneityH2, Include H², an index indicating the ratio of total variability to sampling variability.
#'    Defaults to \code{FALSE}.
#' @param heterogeneityI2, Include I², the percentage of total variation across studies due to heterogeneity within designs and inconsistency between designs (it is based on the total Q statistic of the network, or, for the component model, on the Q statistic of the additive model), with its confidence interval.
#'    Defaults to \code{TRUE}.
#' @param heterogeneitySqrtGamma, Include √γ, the square root of the multiplicative heterogeneity of the unrestricted weighted least squares model.
#'    Defaults to \code{TRUE}.
#' @param heterogeneityTau, Include 𝜏, the square root of the estimated between-study variance.
#'    Defaults to \code{TRUE}.
#' @param heterogeneityTau2, Include 𝜏², the estimated between-study variance.
#'    Defaults to \code{TRUE}.
#' @param includeFullDatasetInSubgroupAnalysis, Include the full dataset output in the subgroup analysis. This option is only available when the subgroup analysis is selected.
#'    Defaults to \code{FALSE}.
#' @param inputSummary, Include a table summarizing the analysed network: the numbers of studies, pairwise comparisons, treatments, designs, and multi-arm studies, and, for arm-based data, the number of observations or the person-time.
#'    Defaults to \code{FALSE}.
#' @param leagueTable, Include a league table with the network estimates (lower triangle, column versus row treatment) and the direct estimates (upper triangle, row versus column treatment).
#'    Defaults to \code{FALSE}.
#' @param leagueTableConfidenceIntervals, Show confidence intervals next to the estimates in the league table.
#'    Defaults to \code{TRUE}.
#' @param leagueTableDecimals, Number of decimal places shown for estimates and confidence limits in the league table.
#' @param leagueTableDirectEstimates, Show the direct (pairwise) estimates in the upper triangle. Otherwise, the upper triangle shows the network estimates. Not available for the component model, which shows its estimates in both triangles.
#'    Defaults to \code{TRUE}.
#' @param leagueTableOrder, Order of the treatments in the league table.
#' \itemize{
#'   \item \code{"treatmentOrder"} (default) : Order of the treatments in the network.
#'   \item \code{"ranking"}: Order by the P-score ranking of the treatments (the best treatment first, according to the 'Beneficial effect' setting below the data format).
#' }
#' @param meanArm, Variable containing the mean outcome in the study arm.
#' @param metaregressionAssumption, Assumption about the effect of the predictor on the treatment effects (versus the reference treatment) in the network meta-regression, available when a predictor is included. 'Independent' estimates a separate slope for each treatment, 'Common' a single slope shared by all treatments. The slopes are not transformed; their standard errors are shown under an effect size transformation only if 'Standard errors' is checked.
#' \itemize{
#'   \item \code{"independent"} (default) : Separate slope for each treatment versus the reference treatment.
#'   \item \code{"common"}: Common slope for all treatments versus the reference treatment.
#' }
#' @param metaregressionCoefficientCorrelationMatrix, Include the correlation matrix of the regression coefficients.
#'    Defaults to \code{FALSE}.
#' @param metaregressionCoefficientEstimates, Include estimates of the regression coefficients in the meta-regression model.
#'    Defaults to \code{TRUE}.
#' @param metaregressionTermTests, Include tests for each term in the meta-regression model. The null hypothesis states that the effect size at all levels of the categorical variable are equal or that there is no linear association between the effect size and the continuous variable).
#'    Defaults to \code{TRUE}.
#' @param method, Select the model for the between-study heterogeneity. 'Equal Effects' fits the common-effect network meta-analysis; the other methods fit the random-effects network meta-analysis with a common between-study variance estimated by the selected estimator. The restricted ML and maximum likelihood estimates of the between-study variance can depend on the choice of the reference treatment for contrast-based data with multi-arm studies. The component model estimates the between-study variance by the method of moments (DerSimonian-Laird). For penalized logistic regression, 'Random Effects (dispersion)' models the heterogeneity by a dispersion factor (no estimator is used), and for the Mantel-Haenszel and non-central hypergeometric methods only 'Equal Effects' is available.
#' @param netHeatPlot, Include a net heat plot visualizing the inconsistency between designs and its drivers. Available for networks with more than two designs and degrees of freedom for the between-design inconsistency. Not available for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{FALSE}.
#' @param networkModel, Model of the treatment effects. The standard model estimates a separate effect for each treatment. The component model (additive component network meta-analysis) estimates the effects of the components that form the treatments (e.g., the parts of combination therapies) and models each treatment effect as the sum of the effects of its components.
#' \itemize{
#'   \item \code{"standard"}: Standard network meta-analysis: a separate effect for each treatment. The Q statistics of the network meta-analytic tests (total, within designs, and between designs) are based on the common-effect model, also for random-effects analyses; the design-by-treatment interaction model is a random-effects model.
#'   \item \code{"component"}: Additive component network meta-analysis: each treatment effect is the sum of the effects of its components (plus the checked interactions). The Q statistics of the additive (component) model and the standard model are based on the common-effect model; their difference tests whether the standard model, which does not restrict the treatment effects to the sums of the effects of their components, fits better than the additive model. The component model can also analyze disconnected networks whose subnetworks share components. It uses a moment estimator of the between-study variance and normal-theory inference; the inconsistency, small-study effects, and evidence structure analyses, the network meta-regression, the rank probabilities, and the prediction intervals are not available. Not available for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods (selecting one of them switches the model to Standard).
#' }
#' @param networkPlot, Include a plot of the treatment network. Treatments are shown as nodes, and the direct comparisons as edges.
#'    Defaults to \code{TRUE}.
#' @param networkPlotEdgeWidth, Quantity determining the width of the edges.
#' \itemize{
#'   \item \code{"numberOfStudies"} (default) : Edges are wider for comparisons with more studies.
#'   \item \code{"inverseStandardError"}: Edges are wider for more precise direct estimates (inverse standard error). The component model of a disconnected network has no direct estimates: the edge widths show the number of studies then.
#'   \item \code{"equal"}: All edges have the same width.
#' }
#' @param networkPlotLayout, Arrangement of the treatments in the network plot. The network plot of the component model of a disconnected network and the network plot of a network of two treatments always use the circle layout.
#' \itemize{
#'   \item \code{"circle"} (default) : Treatments arranged on a circle in the order of the network.
#'   \item \code{"optimal"}: Treatments arranged on a circle in an order that reduces the crossing of the edges.
#'   \item \code{"stress"}: Layout in which the distances between the treatments reflect the network structure.
#' }
#' @param networkPlotMultiArmStudies, Highlight the treatments of multi-arm studies by colored areas.
#'    Defaults to \code{FALSE}.
#' @param networkPlotNodeSize, Quantity determining the size of the nodes. The sample size is available for arm-based binary and continuous data.
#' \itemize{
#'   \item \code{"equal"} (default) : All nodes have the same size.
#'   \item \code{"numberOfStudies"}: Nodes are larger for treatments evaluated in more studies.
#' }
#' @param networkPlotNumberOfStudies, Show the number of studies of each comparison on the edges.
#'    Defaults to \code{FALSE}.
#' @param networkPlotSizeEdges, Relative width of the edges (direct comparisons).
#' @param networkPlotSizeNodes, Relative size of the nodes (treatments).
#' @param networkPlotSizeText, Relative size of the treatment labels and the numbers of studies.
#' @param outcomeType, Type of the arm-level outcome data.
#' \itemize{
#'   \item \code{"binary"}: Number of events and sample size per arm.
#'   \item \code{"continuous"}: Mean, standard deviation, and sample size per arm.
#'   \item \code{"incidenceRate"}: Number of events and person-time at risk per arm.
#'   \item \code{"effectSizeAndStandardError"} (default) : Effect size and its standard error per arm (e.g., the mean of the arm and its standard error); the treatment effects are the differences of the arm effect sizes.
#' }
#' @param pairwiseMetaAnalyses, Include a table with the separate pairwise meta-analyses of the directly compared treatments (the studies that directly compare the two treatments, separately for each comparison). The between-study variance of each comparison is estimated by the method selected for the network meta-analysis; a comparison with a single study has no between-study variance.
#'    Defaults to \code{FALSE}.
#' @param personTimeArm, Variable containing the person-time at risk in the study arm.
#' @param petPeeseCoefficientEstimates, Include the estimate of the bias coefficient: the standard error (PET) or the sampling variance (PEESE) coefficient of the reported model.
#'    Defaults to \code{TRUE}.
#' @param petPeeseRegressionPlot, Visualize the fitted relationship between the effect sizes and their standard errors. The fitted line (PET) or curve (PEESE) at a standard error of zero corresponds to the adjusted estimate.
#'    Defaults to \code{FALSE}.
#' @param poolingMethod, Method used to pool the binary data. The inverse variance method pools the log odds ratios. The Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression methods (suitable for sparse data) work with the event counts directly. Available for log odds ratios of arm-based binary data. The Mantel-Haenszel and non-central hypergeometric methods provide only common-effect (equal effects) results. Penalized logistic regression models random effects by a dispersion factor instead of a between-study variance. These methods require the arm-level event counts and provide no heterogeneity statistics and prediction intervals. Penalized logistic regression can take a while to fit (about 15 seconds per model).
#' \itemize{
#'   \item \code{"inverseVariance"} (default) : Inverse variance method applied to the pairwise log odds ratios.
#'   \item \code{"mantelHaenszel"}: Mantel-Haenszel method (common-effect only).
#'   \item \code{"nonCentralHypergeometric"}: Method based on the non-central hypergeometric distribution (common-effect only).
#'   \item \code{"penalizedLogisticRegression"}: Penalized logistic regression (slow: about 15 seconds per model).
#' }
#' @param predictionIntervals, Include prediction intervals in the tabular output, based on the t-distribution with the degrees of freedom of the overall Q statistic. Only available for random-effects models of the standard model (not for the component model and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods).
#'    Defaults to \code{TRUE}.
#' @param predictors, Study-level variable to include as a predictor (moderator) in the network meta-regression. The predictor must be constant within each study and can be continuous or have two levels. Continuous predictors are not centered; centering (e.g., years since 2000) can help the meta-regression converge. The moderation test is the Wald test of the slope coefficients of the predictor; the residual heterogeneity test is the test of the heterogeneity not explained by the treatment effects and the predictor. The network meta-regression is available for the standard model only (the input is hidden for the component model and the variable is returned to the available variables), and not for the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#' @param randomEffectsConfidenceIntervals, Include confidence intervals for the Random Effects / Model Components.
#'    Defaults to \code{FALSE}.
#' @param randomEffectsTestInclusion, Test the inclusion of the individual Random Effects / Model Components. The test compares the complete model (i.e., including all components) with a model without one of the specified Random Effects / Model Structure components at a time.
#'    Defaults to \code{FALSE}.
#' @param rankingMeanRank, Include the mean rank of each treatment. Computed from resampled treatment effects (the number of simulations is set in the 'Advanced' section). Not available for the component model, a network of two treatments, and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{TRUE}.
#' @param rankingMedianRank, Include the median rank of each treatment. Computed from resampled treatment effects (the number of simulations is set in the 'Advanced' section). Not available for the component model, a network of two treatments, and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{TRUE}.
#' @param rankingNumberOfSimulations, Number of simulations used to resample the treatment effects for the SUCRA, probability of being best, mean and median rank, and the rankogram (reproducible with the 'Set seed' option).
#' @param rankingPScore, Include the P-score of each treatment, the mean extent of certainty that the treatment is better than the other treatments (analytic, no simulation).
#'    Defaults to \code{TRUE}.
#' @param rankingProbabilityOfBeingBest, Include the probability that each treatment is the best treatment. Computed from resampled treatment effects (the number of simulations is set in the 'Advanced' section). Not available for the component model, a network of two treatments, and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{TRUE}.
#' @param rankingSucra, Include the surface under the cumulative ranking curve (SUCRA) of each treatment. Computed from resampled treatment effects (the number of simulations is set in the 'Advanced' section). Not available for the component model, a network of two treatments, and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{TRUE}.
#' @param rankingTable, Include a table ranking the treatments.
#'    Defaults to \code{FALSE}.
#' @param rankogram, Visualize the probabilities of each treatment taking each rank, computed from resampled treatment effects (the number of simulations is set in the 'Advanced' section). Not available for the component model, a network of two treatments, and the Mantel-Haenszel, non-central hypergeometric, and penalized logistic regression pooling methods.
#'    Defaults to \code{FALSE}.
#' @param rankogramCumulative, Show the cumulative rank probabilities instead of the rank probabilities.
#'    Defaults to \code{FALSE}.
#' @param referenceTreatment, Select a treatment to see comparisons against it, including treatment effects, forest plots, and study impact. This choice also sets the reference for network meta-regression and for ordering the forest plot by effect size or the funnel plot and its tests by reference treatment. The network summary, network plot, and all-pairwise comparisons are available before a reference is selected. If the selected treatment is absent from an analysed network (e.g., in a subgroup), the first treatment in that network is used. A disconnected component model uses the inactive treatment if available.
#' @param sampleSizeArm, Variable containing the number of participants in the study arm.
#' @param showNetmetaRCode, Display the R code that fits the model(s) of the analysis with the meta and netmeta packages (the code reproduces the fitted models, not the tables and plots of the selected outputs).
#'    Defaults to \code{FALSE}.
#' @param standardDeviationArm, Variable containing the standard deviation of the outcome in the study arm.
#' @param standardErrors, Include standard errors in the tabular output. Only available when no effect size transformation is applied (the standard errors of the network meta-regression slopes, which are not transformed, are shown under a transformation only if this option is checked).
#'    Defaults to \code{TRUE}.
#' @param studyId, Variable identifying the study. All rows (contrast-based data) or arms (arm-based data) with the same value belong to the same study; studies with more than two arms are handled as multi-arm studies.
#' @param studyImpact, Include a matrix with the impact of each study on each network estimate, the reduction in precision of the network estimate if the study is removed. The columns follow the comparisons of the treatment effects table (versus the reference treatment, or all pairwise comparisons if selected there). The computation refits the network once per study and is slow: it can take several minutes, in particular for the Mantel-Haenszel and non-central hypergeometric pooling methods.
#'    Defaults to \code{FALSE}.
#' @param subgroup, Study-level variable indicating subgroup stratification. For each subgroup, an independent network meta-analysis is fitted to the corresponding data set subset, and the network estimates of the subgroups are compared by a test for subgroup differences: for each comparison estimated in at least two subgroups, Cochran's Q test of the difference between the network estimates of the subgroups, with inverse-variance weights. The subgroup must be constant within each study.
#' @param transformEffectSize, Select a transformation to apply to the treatment effect estimates in the output. This transformation applies to the estimates and intervals of the treatment effects, league table, direct and indirect evidence, network meta-regression, component effects, the forest plots, and the axis of the funnel plot. The heterogeneity statistics, the rankings, the tests, and the slopes of the network meta-regression are not transformed. The exponential transformation turns the differences between the direct and indirect estimates into ratios.
#' @param treatment, Variable containing the treatment received in the study arm.
#' @param treatment1, Variable containing the first treatment of the comparison. The effect size is the effect of this treatment versus 'Treatment 2'.
#' @param treatment2, Variable containing the second treatment of the comparison (the comparator).
#' @param treatmentEffects, Include a table with the estimated relative treatment effects.
#'    Defaults to \code{TRUE}.
#' @param treatmentEffectsComparisons, Select the comparisons shown in the treatment effects table.
#' \itemize{
#'   \item \code{"versusReference"}: Show the effect of each treatment versus the reference treatment.
#'   \item \code{"allPairwise"}: Show the effects of all pairs of treatments.
#' }
#' @param weightFunctionCoefficientEstimates, Include weight function estimates in the output.
#'    Defaults to \code{TRUE}.
#' @param weightFunctionPValueFrequencyTable, Estimate counts within the specified p-value intervals.
#'    Defaults to \code{FALSE}.
#' @param weightFunctionPlot, Visualize the relative probability of study being published across the range of p-values.
#'    Defaults to \code{FALSE}.
#' @param weightFunctionPlotRescaleXAxis, Space p-value thresholds equally along the x-axis.
#'    Defaults to \code{TRUE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
ClassicalNetworkMetaAnalysis <- function(
          data = NULL,
          version = "1",
          advancedAdd = 0.5,
          advancedDropStudiesWithNoCasesOrEvents = "yes",
          advancedMultiArmTolerance = 0.001,
          advancedTo = "onlyZero",
          armEffectSizeMeasure = "general",
          beneficialEffect = "negative",
          componentEffects = TRUE,
          componentForestPlot = FALSE,
          componentInactiveTreatment = "",
          componentInteractions = list(),
          componentSeparator = "+",
          componentSpecification = "splitNames",
          componentVariables = list(types = list(), value = list()),
          confidenceIntervals = TRUE,
          confidenceIntervalsLevel = 0.95,
          contributionMatrix = FALSE,
          contributionMatrixMethod = "shortestPath",
          dataFormat = "contrastBased",
          designDecomposition = FALSE,
          directEvidenceProportion = FALSE,
          directIndirectEvidence = FALSE,
          directIndirectEvidenceForestPlot = FALSE,
          directIndirectEvidenceMethod = "backCalculation",
          directIndirectEvidenceShow = "all",
          effectSize = list(types = list(), value = ""),
          effectSizeArm = list(types = list(), value = ""),
          effectSizeMeasure = "general",
          effectSizeStandardError = list(types = list(), value = ""),
          effectSizeStandardErrorArm = list(types = list(), value = ""),
          eventsArm = list(types = list(), value = ""),
          fitMeasures = FALSE,
          fixParametersTau2 = FALSE,
          fixParametersTau2Value = 1,
          fixedEffectTest = "z",
          forestPlot = FALSE,
          forestPlotAlignLeftPanel = "right",
          forestPlotAuxiliaryAddVerticalLine = FALSE,
          forestPlotAuxiliaryAddVerticalLine2 = FALSE,
          forestPlotAuxiliaryAddVerticalLineValue = 0,
          forestPlotAuxiliaryAddVerticalLineValue2 = 0,
          forestPlotAuxiliaryDigits = 2,
          forestPlotAuxiliaryEffectLabel = "Effect Size",
          forestPlotAuxiliaryPlotColor = "black",
          forestPlotAuxiliarySetXAxisLimit = FALSE,
          forestPlotAuxiliarySetXAxisLimitLower = -1,
          forestPlotAuxiliarySetXAxisLimitUpper = 1,
          forestPlotAuxiliarySetXAxisTicks = FALSE,
          forestPlotAuxiliarySetXAxisTicksValues = "-1, -0.5, 0, 0.5, 1",
          forestPlotAuxiliaryTestsInformation = "statisticAndPValue",
          forestPlotAuxiliaryXAxisTransformLabelsOnly = TRUE,
          forestPlotComparisons = "versusReference",
          forestPlotConditionalEstimates = FALSE,
          forestPlotEstimatesAndConfidenceIntervals = TRUE,
          forestPlotMappingColor = list(types = "unknown", value = ""),
          forestPlotMappingShape = list(types = "unknown", value = ""),
          forestPlotOrder = "treatmentOrder",
          forestPlotPredictionIntervals = TRUE,
          forestPlotSizeAxisLabels = 1,
          forestPlotSizeEstimates = 1,
          forestPlotSizeLeftPanel = 1,
          forestPlotSizePlotArea = 1,
          forestPlotSizeRightPanel = 1,
          forestPlotSizeRow = 1,
          forestPlotSizeText = 1,
          forestPlotSubgroupFullDatasetEstimatedMarginalMeans = TRUE,
          forestPlotSubgroupFullDatasetModelInformation = TRUE,
          forestPlotSubgroupPanelsWithinSubgroup = FALSE,
          forestPlotSubgroupShowTitles = TRUE,
          forestPlotTestsInRightPanel = FALSE,
          funnelPlot = FALSE,
          funnelPlotAsymmetryTestsRankCorrelation = FALSE,
          funnelPlotAsymmetryTestsThompsonSharp = FALSE,
          funnelPlotAsymmetryTestsWeightedRegression = FALSE,
          funnelPlotPseudoConfidenceIntervals = TRUE,
          funnelPlotTreatmentOrder = "referenceFirst",
          funnelPlotTreatmentOrderCustom = list(types = list(), value = list()),
          heterogeneityGamma = TRUE,
          heterogeneityH2 = FALSE,
          heterogeneityI2 = TRUE,
          heterogeneitySqrtGamma = TRUE,
          heterogeneityTau = TRUE,
          heterogeneityTau2 = TRUE,
          includeFullDatasetInSubgroupAnalysis = FALSE,
          inputSummary = FALSE,
          leagueTable = FALSE,
          leagueTableConfidenceIntervals = TRUE,
          leagueTableDecimals = 2,
          leagueTableDirectEstimates = TRUE,
          leagueTableOrder = "treatmentOrder",
          meanArm = list(types = list(), value = ""),
          metaregressionAssumption = "independent",
          metaregressionCoefficientCorrelationMatrix = FALSE,
          metaregressionCoefficientEstimates = TRUE,
          metaregressionTermTests = TRUE,
          method = "derSimonianLaird",
          netHeatPlot = FALSE,
          networkModel = "standard",
          networkPlot = TRUE,
          networkPlotEdgeWidth = "numberOfStudies",
          networkPlotLayout = "circle",
          networkPlotMultiArmStudies = FALSE,
          networkPlotNodeSize = "equal",
          networkPlotNumberOfStudies = FALSE,
          networkPlotSizeEdges = 1,
          networkPlotSizeNodes = 1,
          networkPlotSizeText = 1,
          outcomeType = "effectSizeAndStandardError",
          pairwiseMetaAnalyses = FALSE,
          personTimeArm = list(types = list(), value = ""),
          petPeeseCoefficientEstimates = TRUE,
          petPeeseRegressionPlot = FALSE,
          plotHeight = 320,
          plotWidth = 480,
          poolingMethod = "inverseVariance",
          predictionIntervals = TRUE,
          predictors = list(types = list(), value = ""),
          randomEffectsConfidenceIntervals = FALSE,
          randomEffectsTestInclusion = FALSE,
          rankingMeanRank = TRUE,
          rankingMedianRank = TRUE,
          rankingNumberOfSimulations = 1000,
          rankingPScore = TRUE,
          rankingProbabilityOfBeingBest = TRUE,
          rankingSucra = TRUE,
          rankingTable = FALSE,
          rankogram = FALSE,
          rankogramCumulative = FALSE,
          referenceTreatment = "",
          sampleSizeArm = list(types = list(), value = ""),
          seed = 1,
          setSeed = FALSE,
          showNetmetaRCode = FALSE,
          standardDeviationArm = list(types = list(), value = ""),
          standardErrors = TRUE,
          studyId = list(types = list(), value = ""),
          studyImpact = FALSE,
          subgroup = list(types = list(), value = ""),
          transformEffectSize = "none",
          treatment = list(types = list(), value = ""),
          treatment1 = list(types = list(), value = ""),
          treatment2 = list(types = list(), value = ""),
          treatmentEffects = TRUE,
          treatmentEffectsComparisons = "versusReference",
          weightFunctionCoefficientEstimates = TRUE,
          weightFunctionPValueFrequencyTable = FALSE,
          weightFunctionPlot = FALSE,
          weightFunctionPlotRescaleXAxis = TRUE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to ClassicalNetworkMetaAnalysis must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("ClassicalNetworkMetaAnalysis has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("advancedTo", "armEffectSizeMeasure", "beneficialEffect", "componentInactiveTreatment", "componentInteractions", "componentSpecification", "componentVariables", "contributionMatrixMethod", "directIndirectEvidenceMethod", "directIndirectEvidenceShow", "effectSize", "effectSizeArm", "effectSizeMeasure", "effectSizeStandardError", "effectSizeStandardErrorArm", "eventsArm", "fixedEffectTest", "forestPlotAlignLeftPanel", "forestPlotAuxiliaryPlotColor", "forestPlotAuxiliaryTestsInformation", "forestPlotMappingColor", "forestPlotMappingShape", "forestPlotOrder", "funnelPlotTreatmentOrderCustom", "leagueTableOrder", "meanArm", "metaregressionAssumption", "method", "networkPlotEdgeWidth", "networkPlotLayout", "networkPlotNodeSize", "outcomeType", "personTimeArm", "poolingMethod", "predictors", "referenceTreatment", "sampleSizeArm", "standardDeviationArm", "studyId", "subgroup", "transformEffectSize", "treatment", "treatment1", "treatment2")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspMetaAnalysis", "ClassicalNetworkMetaAnalysis", "ClassicalNetworkMetaAnalysis.qml", options, version, TRUE))
}