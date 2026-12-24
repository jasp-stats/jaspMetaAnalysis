# Robust Bayesian meta-analysis shared helpers.
#
# Containers, predicates, names, inclusion summaries, formatting, and warnings.

# Containers ----

.robmaExtractModelSummaryContainer           <- function(jaspResults) {

  if (!is.null(jaspResults[["modelSummaryContainer"]]))
    return(jaspResults[["modelSummaryContainer"]])

  # create the output container
  modelSummaryContainer <- createJaspContainer(gettext("Model Summary"))
  modelSummaryContainer$dependOn(.robmaDependencies)
  modelSummaryContainer$position <- 2
  jaspResults[["modelSummaryContainer"]] <- modelSummaryContainer

  return(modelSummaryContainer)
}

.robmaExtractMetaregressionContainer         <- function(jaspResults) {

  if (!is.null(jaspResults[["metaregressionContainer"]]))
    return(jaspResults[["metaregressionContainer"]])

  # create the output container
  metaregressionContainer <- createJaspContainer(gettext("Meta-Regression Summary"))
  metaregressionContainer$dependOn(c(.robmaDependencies))
  metaregressionContainer$position <- 3
  jaspResults[["metaregressionContainer"]] <- metaregressionContainer

  return(metaregressionContainer)
}

.robmaExtractWeightFunctionContainer         <- function(jaspResults) {

  if (!is.null(jaspResults[["weightFunctionSummary"]]))
    return(jaspResults[["weightFunctionSummary"]])

  # create the output container
  container <- createJaspContainer(gettext("Weight Function Summary"))
  container$dependOn(c(.robmaDependencies, "includeFullDatasetInSubgroupAnalysis"))
  container$position <- 4
  jaspResults[["weightFunctionSummary"]] <- container

  return(container)
}

.robmaExtractPetPeeseContainer               <- function(jaspResults) {

  if (!is.null(jaspResults[["petPeeseSummary"]]))
    return(jaspResults[["petPeeseSummary"]])

  # create the output container
  container <- createJaspContainer(gettext("PET-PEESE Summary"))
  container$dependOn(c(.robmaDependencies, "includeFullDatasetInSubgroupAnalysis"))
  container$position <- 5
  jaspResults[["petPeeseSummary"]] <- container

  return(container)
}

.robmaExtractEstimatedMarginalMeansContainer <- function(jaspResults) {

  if (!is.null(jaspResults[["estimatedMarginalMeansContainer"]]))
    return(jaspResults[["estimatedMarginalMeansContainer"]])

  # create the output container
  estimatedMarginalMeansContainer <- createJaspContainer(gettext("Estimated Marginal Means Summary"))
  estimatedMarginalMeansContainer$dependOn(c(.robmaDependencies, "confidenceIntervals", "confidenceIntervalsLevel", "includeFullDatasetInSubgroupAnalysis", "conditionalEstimates"))
  estimatedMarginalMeansContainer$position <- 6
  jaspResults[["estimatedMarginalMeansContainer"]] <- estimatedMarginalMeansContainer

  return(estimatedMarginalMeansContainer)
}

.robmaExtractPriorAndPosteriorPlotContainer  <- function(jaspResults) {

  if (!is.null(jaspResults[["priorAndPosteriorPlotContainer"]]))
    return(jaspResults[["priorAndPosteriorPlotContainer"]])

  # create the output container
  priorAndPosteriorPlotContainer <- createJaspContainer(gettext("Prior and Posterior Plots"))
  priorAndPosteriorPlotContainer$dependOn(c(.robmaDependencies, "includeFullDatasetInSubgroupAnalysis", "priorAndPosteriorPlotType", "priorAndPosteriorPlotIncludePriorDistribution"))
  priorAndPosteriorPlotContainer$position <- 7
  jaspResults[["priorAndPosteriorPlotContainer"]] <- priorAndPosteriorPlotContainer

  return(priorAndPosteriorPlotContainer)
}

.robmaExtractDiagnosticsContainer            <- function(jaspResults) {

  if (!is.null(jaspResults[["diagnosticsContainer"]]))
    return(jaspResults[["diagnosticsContainer"]])

  # create the output container
  diagnosticsContainer <- createJaspContainer(gettext("Diagnostics"))
  diagnosticsContainer$dependOn(c(.robmaDependencies, "includeFullDatasetInSubgroupAnalysis"))
  diagnosticsContainer$position <- 10
  jaspResults[["diagnosticsContainer"]] <- diagnosticsContainer

  return(diagnosticsContainer)
}

.robmaExtractDiagnosticsSubContainer         <- function(diagnosticsContainer, parameter, title, position, dependencies) {

  if (!is.null(diagnosticsContainer[[parameter]]))
    return(diagnosticsContainer[[parameter]])

  # create the output container
  diagnosticsSubContainer <- createJaspContainer(title)
  if (length(dependencies) > 0)
    diagnosticsSubContainer$dependOn(dependencies)
  diagnosticsSubContainer$position <- position
  diagnosticsContainer[[parameter]] <- diagnosticsSubContainer

  return(diagnosticsSubContainer)
}

# Model predicates ----
# (determined from the GUI settings so that they are available before the model is fitted)

.robmaHasPublicationBias               <- function(options) {
  return(options[["analysis"]] == "RoBMA" && options[["publicationBiasAdjustment"]] != "none")
}

.robmaHasBiasPriorType                 <- function(options, type) {

  if (!.robmaHasPublicationBias(options))
    return(FALSE)

  if (options[["publicationBiasAdjustment"]] != "custom")
    return(switch(
      type,
      "weightfunction" = options[["publicationBiasAdjustment"]] %in% c("PSMA", "original"),
      "pet"            = options[["publicationBiasAdjustment"]] %in% c("PSMA", "PP"),
      "peese"          = options[["publicationBiasAdjustment"]] %in% c("PSMA", "PP")
    ))

  optionsName  <- switch(
    type,
    "weightfunction" = "priorsBiasSelectionModels",
    "pet"            = "priorsBiasPet",
    "peese"          = "priorsBiasPeese"
  )
  optionsPriors <- c(
    options[[optionsName]],
    if (options[["bayesianModelAveragingPublicationBias"]]) options[[paste0(optionsName, "Null")]]
  )

  return(any(sapply(optionsPriors, "[[", "type") != "none"))
}

.robmaHasWeightfunction                <- function(options) {
  return(.robmaHasBiasPriorType(options, "weightfunction"))
}

.robmaHasPetPeese                      <- function(options) {
  return(.robmaHasBiasPriorType(options, "pet") || .robmaHasBiasPriorType(options, "peese"))
}

.robmaHasPet                           <- function(options) {
  return(.robmaHasBiasPriorType(options, "pet"))
}

.robmaHasPeese                         <- function(options) {
  return(.robmaHasBiasPriorType(options, "peese"))
}

.robmaHasHeterogeneity                 <- function(options) {

  # default and informed prior distributions always include a heterogeneity component
  if (!.robmaIsCustomPriors(options))
    return(TRUE)

  # custom heterogeneity is present unless all alternative prior distributions are a spike at zero
  for (optionsPrior in options[["priorsHeterogeneity"]]) {
    if (optionsPrior[["type"]] == "none")
      next
    if (optionsPrior[["type"]] == "spike" && .robmaEvalOptionsToPriors(optionsPrior)[["x0"]] == 0)
      next
    return(TRUE)
  }

  return(FALSE)
}

.robmaIsMetaregressionCentered         <- function(options) {

  if (!.maIsMetaregression(options))
    return(FALSE)

  # the default and informed prior distributions use mean difference contrasts
  if (!.robmaIsCustomPriors(options))
    return(TRUE)

  # custom treatment and independent contrasts of the fitted (not omitted) moderator priors do not center the intercept
  return(!any(unlist(.robmaFactorContrasts(options)) %in% c("treatment", "independent")))
}

.robmaGetEstimatedMarginalMeansOptions <- function(options){

  return(options[c(
    "estimatedMarginalMeansEffectSizeTestAgainst0",
    "estimatedMarginalMeansEffectSizeAddAdjustedEstimate",

    "conditionalEstimates",
    "bayesFactorType",
    "confidenceIntervals",
    "confidenceIntervalsLevel",
    "transformEffectSize"
  )])
}

# Summaries ----

.robmaInclusionSummary                 <- function(fit, options, table) {
  return(summary(
    fit,
    logBF = options[["bayesFactorType"]] == "LogBF10",
    BF01  = options[["bayesFactorType"]] == "BF01"
  )[[table]])
}

.robmaFitWarnings                      <- function(fit) {
  # convergence warnings of the MCMC fit
  return(fit[["fit"]][["warnings"]])
}

.robmaAddSummaryWarnings               <- function(jaspTable, fit, options, getWarnings) {

  # RoBMA attaches notes to its summary tables (e.g., the precision of inclusion Bayes factors
  # or the reason for an unavailable Bayes factor), the notes are forwarded as footnotes
  for (i in seq_along(fit)[!sapply(fit, jaspBase::isTryError)]) {
    for (warning in unique(getWarnings(fit[[i]]))) {
      jaspTable$addFootnote(if (options[["subgroup"]] != "") gettextf("Subgroup '%1$s': %2$s", attr(fit[[i]], "subgroup"), warning) else warning)
    }
  }

  return()
}

# Names ----

.robmaComponentNames                   <- function(component, options) {
  return(switch(
    tolower(component),
    "effectsize"       = ,
    "effect"           = if (.maIsMetaregression(options) && .robmaIsMetaregressionCentered(options)) gettext("Adjusted effect") else if (.maIsMetaregression(options)) gettext("Effect intercept") else gettext("Pooled effect"),
    "heterogeneity"    = gettext("Heterogeneity"),
    "bias"             = ,
    "publication bias" = gettext("Publication bias"),
    "baseline"         = gettext("Base rate"),
    component
  ))
}

.robmaVariableNames                    <- function(varNames, options) {
  return(unname(sapply(varNames, function(varName) {
    if (varName %in% c("intrcpt", "intercept", "mu"))
      return(if (.maIsMetaregression(options)) gettext("Intercept") else varName)
    # weights keep their p-value interval, e.g., 'omega[0.025,0.05]'
    if (grepl("^omega\\[[0-9.]+,[0-9.]+\\]$", varName))
      return(varName)
    # interaction terms are separated by ':', the factor levels follow in brackets, e.g., 'x:group[dif: 1]'
    term  <- sub("\\[.*$", "", varName)
    level <- sub("^\\[(.*)\\]$", " (\\1)", substring(varName, nchar(term) + 1))
    return(paste0(gsub(":", jaspBase::interactionSymbol, term, fixed = TRUE), level))
  })))
}

# Bayes factors ----

.robmaAddBfColumn                      <- function(tempTable, options) {

  titleBF <- switch(
    options[["bayesFactorType"]],
    "BF10"    = gettext("Inclusion BF"),
    "BF01"    = gettext("Exclusion BF"),
    "LogBF10" = gettext("log(Inclusion BF)")
  )

  tempTable$addColumnInfo(name = "bf", title = titleBF, type = "number")

  return()
}

.robmaHasLargeBayesFactor              <- function(bf, options) {

  # converts the displayed Bayes factors to the log scale
  logBf <- switch(
    options[["bayesFactorType"]],
    "BF10"    = log(bf),
    "BF01"    = -log(bf),
    "LogBF10" = bf
  )

  return(any(abs(logBf) > log(100), na.rm = TRUE))
}

.robmaPrintBf                          <- function(bf) {

  bf <- sapply(bf, function(x) {
    if (is.na(x)) {
      return("NA")
    } else if (is.infinite(x) && x > 0) {
      return("\U221E")
    } else if (is.infinite(x) && x < 0) {
      return("-\U221E")
    } else if (abs(x) < 1) {
      return(sprintf("%1$.3f", x))
    } else if (abs(x) < 10) {
      return(sprintf("%1$.2f", x))
    } else if (abs(x) < 100) {
      return(sprintf("%1$.1f", x))
    } else if (abs(x) < 1e5) {
      return(sprintf("%1$.0f", x))
    } else {
      return(sprintf("%1$.3g", x))
    }
  })
  return(bf)
}

.robmaPrintBfTest                      <- function(out, options) {

  bfText <- switch(
    options[["bayesFactorType"]],
    "BF10"    = "BF\U2081\U2080",
    "BF01"    = "BF\U2080\U2081",
    "LogBF10" = "logBF\U2081\U2080"
  )

  # e.g., tests of terms without an alternative hypothesis
  if (is.null(out[["bf"]]) || is.na(out[["bf"]][1]))
    return(gettextf("%1$s not available", bfText))

  # Bayes factors of components whose posterior samples stayed in one hypothesis are bounds
  bound <- if (!is.null(out[["bfBound"]]) && !is.na(out[["bfBound"]][1]) && out[["bfBound"]][1] != "") out[["bfBound"]][1] else "="

  return(sprintf("%1$s %2$s %3$s", bfText, bound, .robmaPrintBf(out[["bf"]])))
}

.robmaDropHelperColumns                <- function(rows) {
  # columns used only for building footnotes are not part of the table output
  if (is.null(rows))
    return(rows)
  return(rows[, !colnames(rows) %in% c("bfBound", "predictionIntervalFromSamples"), drop = FALSE])
}

.robmaBfBound                          <- function(bf) {
  # the bound operators ('>' or '<') of the RoBMA inclusion Bayes factors, already inverted for BF01
  bound <- attr(bf, "bound_operator")
  if (is.null(bound))
    return(rep("", length(bf)))
  return(ifelse(is.na(bound), "", bound))
}

.robmaAddBfBoundFootnotes              <- function(jaspTable, rows, labelColumn, options) {

  if (is.null(rows) || is.null(rows[["bfBound"]]) || !any(rows[["bfBound"]] != "", na.rm = TRUE))
    return()

  bounded <- rows[!is.na(rows[["bfBound"]]) & rows[["bfBound"]] != "", , drop = FALSE]
  labels  <- if (is.null(labelColumn)) rep("", nrow(bounded)) else paste0(bounded[[labelColumn]], ": ")
  if (options[["subgroup"]] != "" && !is.null(bounded[["subgroup"]]))
    labels <- paste0(gettextf("Subgroup '%1$s'", bounded[["subgroup"]]), ", ", labels)

  tests <- vapply(seq_len(nrow(bounded)), function(i) .robmaPrintBfTest(bounded[i, , drop = FALSE], options), character(1))
  jaspTable$addFootnote(gettextf(
    "The posterior samples did not visit both hypotheses, the Bayes factor is only bounded by the number of posterior samples (%1$s).",
    paste0(labels, tests, collapse = "; ")
  ))

  return()
}

.robmaPrintTest                        <- function(fit, options, component, includeName = TRUE) {

  out <- .robmaRowTests(fit, options)
  out <- out[out$test == .robmaComponentNames(component, options),, drop = FALSE]

  # components without model averaging have no test
  if (nrow(out) == 0)
    return("")

  if (includeName) {
    return(sprintf("%1$s: %2$s", out[["test"]], .robmaPrintBfTest(out, options)))
  } else {
    return(.robmaPrintBfTest(out, options))
  }
}

.robmaPrintPooledEstimate              <- function(fit, options, digits, parameter, conditional) {

  heterogeneity <- try(.robmaComputeHeterogeneity(fit, options, conditional), silent = TRUE)

  label <- switch(
    parameter,
    "tau"  = "\U1D70F",
    "tau2" = "\U1D70F\U00B2",
    "I2"   = "I\U00B2",
    "H2"   = "H\U00B2"
  )

  if (jaspBase::isTryError(heterogeneity))
    return(gettextf("%1$s: not available", label))
  if (!parameter %in% rownames(heterogeneity))
    return(gettextf("%1$s: available only for the model-averaged estimates", label))

  return(sprintf(paste0(
    "%1$s  = ",
    "%2$.", digits, "f",
    " [",
    "%3$.", digits, "f",
    ", ",
    "%4$.", digits, "f",
    "]"
  ), label, heterogeneity[parameter, "mean"], heterogeneity[parameter, "lCi"], heterogeneity[parameter, "uCi"]))
}

.robmaLargeBayesFactorWarning          <- function() {
  return(gettext("Large Bayes factors, i.e., BF > 100 or BF < 1/100, might be computationally unstable (a small change in posterior inclusion probability corresponds to a very large change in the Bayes factor). Consider increasing the number of chains and posterior samples to obtain more stable estimates."))
}
