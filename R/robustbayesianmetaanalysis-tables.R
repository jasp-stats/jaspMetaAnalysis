# Robust Bayesian meta-analysis tables.
#
# Builds specification, test, estimate, coefficient, and publication-bias tables.

# Model specification ----

.robmaModelSpecificationTables                    <- function(jaspResults, dataset, options) {

  # the dependencies could be set for specific tables
  # but this is very simple computation so it's not worth doing
  if (!is.null(jaspResults[["modelSpecification"]]))
    return()

  modelSpecification <- createJaspContainer(title = gettext("Model Specification"))
  modelSpecification$dependOn(c(.robmaDependencies, "shortenPriorName", "showModelSpecification"))
  modelSpecification$position <- 1
  jaspResults[["modelSpecification"]] <- modelSpecification

  componentsTable <- .robmaModelSpecificationComponentsTable(options)
  priorsTable     <- .robmaModelSpecificationPriorsTable(options, null = FALSE)
  priorsNullTable <- .robmaModelSpecificationPriorsTable(options, null = TRUE)
  modelSpecification[["overallSummary"]]      <- componentsTable
  modelSpecification[["componentPriors"]]     <- priorsTable
  modelSpecification[["componentPriorsNull"]] <- priorsNullTable
  if (.maIsMetaregression(options)) {
    moderatorsTable <- .robmaModelSpecificationModeratorsTable(options)
    modelSpecification[["moderators"]] <- moderatorsTable
  }

  if (!.maReady(options))
    return()

  # RoBMA resolves the specified prior distributions (the full dataset determines the default prior scaling)
  priors <- .robmaResolvePriors(dataset, options)
  if (jaspBase::isTryError(priors)) {
    componentsTable$setError(.maTryCleanErrorMessages(priors))
    return()
  }
  priors <- .robmaPriorMixtures(priors, options)

  # component overview
  componentsTable$setData(do.call(rbind, lapply(names(priors[["components"]]), function(component) {
    prior <- priors[["components"]][[component]]
    data.frame(
      component = .robmaComponentNames(component, options),
      models    = sprintf("%1$i/%2$i", sum(.robmaPriorIsAlternative(prior)), length(prior)),
      priorProb = sum(attr(prior, "prior_weights")[.robmaPriorIsAlternative(prior)]) / sum(attr(prior, "prior_weights"))
    )
  })))

  # alternative and null prior distributions
  for (null in c(FALSE, TRUE)) {
    componentPriors <- lapply(priors[["components"]], function(prior) {
      .robmaPrintPriors(prior[.robmaPriorIsAlternative(prior) != null], options)
    })
    if (!null && !is.null(priors[["baseline"]]))
      componentPriors[["baseline"]] <- .robmaPrintPriors(list(priors[["baseline"]]), options)

    componentPriors <- componentPriors[lengths(componentPriors) > 0]
    if (length(componentPriors) == 0)
      next

    tempTable <- if (null) priorsNullTable else priorsTable
    for (component in names(componentPriors))
      tempTable$addColumnInfo(name = component, title = .robmaComponentNames(component, options), type = "string")

    # fill empty spots
    componentPriors <- lapply(componentPriors, function(x) c(x, rep("", max(lengths(componentPriors)) - length(x))))
    tempTable$setData(do.call(cbind.data.frame, componentPriors))
  }

  # moderators
  if (.maIsMetaregression(options)) {
    moderatorsTable$setData(do.call(rbind, lapply(names(priors[["moderators"]]), function(term) {
      prior <- priors[["moderators"]][[term]]
      data.frame(
        term        = .maVariableNames(term, options[["predictors"]]),
        alternative = paste(.robmaPrintPriors(prior[.robmaPriorIsAlternative(prior)], options),  collapse = ", "),
        null        = paste(.robmaPrintPriors(prior[!.robmaPriorIsAlternative(prior)], options), collapse = ", ")
      )
    })))
  }

  return()
}

.robmaModelSpecificationComponentsTable           <- function(options) {

  tempTable <- createJaspTable(title = gettext("Model Components"))
  tempTable$position <- 1

  tempTable$addColumnInfo(name = "component", title = "",                type = "string")
  tempTable$addColumnInfo(name = "models",    title = gettext("Models"), type = "string")
  tempTable$addColumnInfo(name = "priorProb", title = gettext("P(M)"),   type = "number")

  return(tempTable)
}

.robmaModelSpecificationPriorsTable               <- function(options, null) {

  tempTable <- createJaspTable(title = gettextf("Prior Distributions %1$s", if (null) gettext("(Null)") else gettext("(Alternative)")))
  tempTable$position <- if (null) 3 else 2

  return(tempTable)
}

.robmaModelSpecificationModeratorsTable           <- function(options) {

  tempTable <- createJaspTable(title = gettext("Prior Distributions Moderators"))
  tempTable$position <- 4

  tempTable$addColumnInfo(name = "term",        title = "",                     type = "string")
  tempTable$addColumnInfo(name = "alternative", title = gettext("Alternative"), type = "string")
  tempTable$addColumnInfo(name = "null",        title = gettext("Null"),        type = "string")

  return(tempTable)
}

.robmaPriorMixtures                               <- function(priors, options) {

  # the effect prior is the intercept prior in meta-regression models
  components <- list(
    effect        = if (.maIsMetaregression(options)) priors[["mods"]][["intercept"]] else priors[["outcome"]][["mu"]],
    heterogeneity = priors[["outcome"]][["tau"]],
    bias          = priors[["outcome"]][["bias"]]
  )

  return(list(
    components = components[!sapply(components, is.null)],
    moderators = priors[["mods"]][names(priors[["mods"]]) != "intercept"],
    baseline   = priors[["outcome"]][["pi"]]
  ))
}

.robmaPriorIsAlternative                          <- function(prior) {
  return(attr(prior, "components") == "alternative")
}

.robmaPrintPriors                                 <- function(priors, options) {
  return(vapply(priors, .robmaPrintPrior, character(1), shortName = options[["shortenPriorName"]], USE.NAMES = FALSE))
}

.robmaPrintPrior                                  <- function(prior, shortName) {

  # metaBMA also registers print.prior; resolve the BayesTools method explicitly.
  printer <- utils::getS3method("print", "prior", envir = asNamespace("BayesTools"))
  printer(prior, short_name = shortName, silent = TRUE)
}

# Results tables ----

.robmaOverallTestsTable                           <- function(jaspResults, options) {

  modelSummaryContainer <- .robmaExtractModelSummaryContainer(jaspResults)

  if (!is.null(modelSummaryContainer[["testsTable"]]))
    return()

  fit <- .maExtractFit(jaspResults, options)

  ### create overview table
  testsTable <- createJaspTable(gettext("Meta-Analytic Tests"))
  testsTable$position <- 1
  testsTable$dependOn(c("includeFullDatasetInSubgroupAnalysis", "bayesFactorType"))
  modelSummaryContainer[["testsTable"]] <- testsTable

  testsTable$addColumnInfo(name = "test",  type = "string",  title = "")
  .maAddSubgroupColumn(testsTable, options)
  testsTable$addColumnInfo(name = "priorProb", title = gettext("P(M)"),      type = "number")
  testsTable$addColumnInfo(name = "postProb",  title = gettext("P(M|data)"), type = "number")
  .robmaAddBfColumn(testsTable, options)

  # display waiting message on no fit
  if (is.null(fit)) {
    if (options[["analysis"]] == "RoBMA")
      testsTable$addFootnote(gettext("The analysis will estimate a complex meta-analytic model ensemble using MCMC and might require a prolonged time to complete."), symbol = "⚠")
    return()
  }

  # stop with error if only single fit requested and failed
  if (length(fit) == 1 && jaspBase::isTryError(fit[[1]])) {
    testsTable$setError(.maTryCleanErrorMessages(fit[[1]]))
    return()
  }

  tests <- .maSafeRbind(lapply(fit, .robmaRowTests, options = options))

  # add errors messages for failed fits
  for (i in seq_along(fit)[sapply(fit, jaspBase::isTryError)]) {
    testsTable$addFootnote(
      gettextf("The model for subgroup '%1$s' failed with the following error: %2$s",
               attr(fit[[i]], "subgroup"),
               .maTryCleanErrorMessages(fit[[i]])),
      symbol = gettext("Error:")
    )
  }

  # add convergence warnings for successful fits
  for (i in seq_along(fit)[!sapply(fit, jaspBase::isTryError)]) {
    for (warning in .robmaFitWarnings(fit[[i]])) {
      if (options[["subgroup"]] != "") {
        testsTable$addFootnote(symbol = gettext("Warning:"), gettextf(
          "The model fit for subgroup '%1$s' resulted in the following warning: %2$s",
          attr(fit[[i]], "subgroup"),
          warning
        ))
      } else {
        testsTable$addFootnote(symbol = gettext("Warning:"), gettextf(
          "The model fit resulted in the following warning: %1$s",
          warning
        ))
      }
    }
  }

  # add notes
  if (.robmaHasLargeBayesFactor(tests[["bf"]], options))
    testsTable$addFootnote(.robmaLargeBayesFactorWarning())
  .robmaAddSummaryWarnings(testsTable, fit, options, function(fit) attr(.robmaInclusionSummary(fit, options, "inclusion_components"), "warnings"))
  .robmaAddBfBoundFootnotes(testsTable, tests, "test", options)

  # clean rows
  tests <- .maSafeOrderAndSimplify(tests, "test", options)

  # add the rows to the table
  testsTable$setData(.robmaDropHelperColumns(tests))

  return()
}

.robmaPooledEstimatesTable                        <- function(jaspResults, options, conditional = FALSE) {

  modelSummaryContainer <- .robmaExtractModelSummaryContainer(jaspResults)

  # get table settings
  if (conditional) {
    tableName     <- "pooledEstimatesConditionalTable"
    tableTitle    <- gettext("Conditional Meta-Analytic Estimates")
    tablePosition <- 3
  } else {
    tableName     <- "pooledEstimatesTable"
    tableTitle    <- gettext("Meta-Analytic Estimates")
    tablePosition <- 2
  }

  if (!is.null(modelSummaryContainer[[tableName]]))
    return()

  fit <- .maExtractFit(jaspResults, options)

  # pooled estimates
  pooledEstimatesTable          <- createJaspTable(tableTitle)
  pooledEstimatesTable$position <- tablePosition
  pooledEstimatesTable$dependOn(c("heterogeneityTau", "heterogeneityTau2", "heterogeneityI2", "heterogeneityH2",
                                  "confidenceIntervals", "confidenceIntervalsLevel", "predictionIntervals", "transformEffectSize",
                                  "includeFullDatasetInSubgroupAnalysis", if (conditional) "conditionalEstimates"))
  modelSummaryContainer[[tableName]] <- pooledEstimatesTable

  pooledEstimatesTable$addColumnInfo(name = "par",  type = "string", title = "")
  .maAddSubgroupColumn(pooledEstimatesTable, options)
  pooledEstimatesTable$addColumnInfo(name = "mean",    type = "number", title = gettext("Mean"))
  pooledEstimatesTable$addColumnInfo(name = "median",  type = "number", title = gettext("Median"))
  .maAddCiColumn(pooledEstimatesTable, options)
  .maAddPiColumn(pooledEstimatesTable, options)

  # skip on error
  if (length(fit) == 0 || (length(fit) == 1 && jaspBase::isTryError(fit[[1]])))
    return()

  # rows that RoBMA cannot compute are reported in footnotes (the attributes do not survive combining the subgroups)
  estimates   <- lapply(fit, .robmaRowPooledEstimates, options = options, conditional = conditional)
  unavailable <- unlist(lapply(seq_along(fit), function(i) {
    notes <- attr(estimates[[i]], "unavailable")
    if (length(notes) > 0 && options[["subgroup"]] != "")
      notes <- gettextf("Subgroup '%1$s': %2$s", attr(fit[[i]], "subgroup"), notes)
    return(notes)
  }))
  estimates   <- .maSafeRbind(estimates)
  if ("par" %in% colnames(estimates))
    estimates <- estimates[!is.na(estimates[["par"]]), , drop = FALSE]
  for (note in unique(unavailable))
    pooledEstimatesTable$addFootnote(note)

  # add messages
  pooledEstimatesMessages <- .maPooledEstimatesMessages(fit, options, FALSE)
  for (i in seq_along(pooledEstimatesMessages))
    pooledEstimatesTable$addFootnote(pooledEstimatesMessages[i])

  if (.maIsMetaregression(options) && options[["predictionIntervals"]])
    pooledEstimatesTable$addFootnote(gettext("The prediction interval is available only for the pooled effect, which averages the predictions across the observed moderator levels."))
  if (options[["predictionIntervals"]] && isTRUE(any(estimates[["predictionIntervalFromSamples"]])))
    pooledEstimatesTable$addFootnote(gettext("The prediction interval of the pooled effect is summarized from the posterior predictive samples because its exact quantiles could not be computed."))

  if (conditional) {
    pooledEstimatesTable$addFootnote(gettext("Conditional estimates are based on models assuming the presence of a given component."))
    if (options[["heterogeneityI2"]] || options[["heterogeneityH2"]])
      pooledEstimatesTable$addFootnote(gettext("I\U00B2 and H\U00B2 are available only for the model-averaged estimates."))
  }

  # merge and clean estimates
  estimates <- .maSafeOrderAndSimplify(estimates, "par", options)

  pooledEstimatesTable$setData(.robmaDropHelperColumns(estimates))
  pooledEstimatesTable$showSpecifiedColumnsOnly <- TRUE

  return()
}

.robmaTermsTable                                  <- function(jaspResults, options) {

  metaregressionContainer <- .robmaExtractMetaregressionContainer(jaspResults)

  if (!is.null(metaregressionContainer[["termsTable"]]))
    return()

  fit <- .maExtractFit(jaspResults, options)

  termsTable <- createJaspTable(gettext("Effect Size Meta-Regression Terms Tests"))
  termsTable$position <- 1
  termsTable$dependOn(c("metaregressionTermTests", "includeFullDatasetInSubgroupAnalysis", "bayesFactorType"))
  metaregressionContainer[["termsTable"]] <- termsTable

  termsTable$addColumnInfo(name = "term",  type = "string",  title = "")
  .maAddSubgroupColumn(termsTable, options)
  termsTable$addColumnInfo(name = "priorProb", title = gettext("P(M)"),      type = "number")
  termsTable$addColumnInfo(name = "postProb",  title = gettext("P(M|data)"), type = "number")
  .robmaAddBfColumn(termsTable, options)

  # skip on error
  if (length(fit) == 0 || (length(fit) == 1 && jaspBase::isTryError(fit[[1]])))
    return()

  # term tests rows
  termTests <- .maSafeRbind(lapply(fit, .robmaRowTermTests, options = options))

  # add notes
  if (.robmaHasLargeBayesFactor(termTests[["bf"]], options))
    termsTable$addFootnote(.robmaLargeBayesFactorWarning())
  .robmaAddSummaryWarnings(termsTable, fit, options, function(fit) attr(.robmaInclusionSummary(fit, options, "inclusion_mods"), "warnings"))
  .robmaAddBfBoundFootnotes(termsTable, termTests, "term", options)

  termTests <- .maSafeOrderAndSimplify(termTests, "term", options)
  termsTable$setData(.robmaDropHelperColumns(termTests))
  termsTable$showSpecifiedColumnsOnly <- TRUE

  return()
}

.robmaCoefficientEstimatesTable                   <- function(jaspResults, options, standardized = FALSE, conditional = FALSE) {

  metaregressionContainer <- .robmaExtractMetaregressionContainer(jaspResults)

  # get table settings
  if (standardized && conditional) {
    tableName     <- "coefficientsStandardizedConditional"
    tableTitle    <- gettext("Conditional Standardized Effect Size Meta-Regression Coefficients")
    tablePosition <- 5
  } else if (standardized && !conditional) {
    tableName     <- "coefficientsStandardized"
    tableTitle    <- gettext("Standardized Effect Size Meta-Regression Coefficients")
    tablePosition <- 4
  } else if (!standardized && conditional) {
    tableName     <- "coefficientsConditional"
    tableTitle    <- gettext("Conditional Effect Size Meta-Regression Coefficients")
    tablePosition <- 3
  } else if (!standardized && !conditional) {
    tableName     <- "coefficients"
    tableTitle    <- gettext("Effect Size Meta-Regression Coefficients")
    tablePosition <- 2
  }

  if (!is.null(metaregressionContainer[[tableName]]))
    return()

  fit <- .maExtractFit(jaspResults, options)

  coefficientsTable <- createJaspTable(tableTitle)
  coefficientsTable$position <- tablePosition
  coefficientsTable$dependOn(c("confidenceIntervals", "confidenceIntervalsLevel", "includeFullDatasetInSubgroupAnalysis",
                               if (conditional) "conditionalEstimates",
                               if (standardized) "metaregressionStandardizedCoefficientEstimates" else "metaregressionCoefficientEstimates"))
  metaregressionContainer[[tableName]] <- coefficientsTable

  coefficientsTable$addColumnInfo(name = "name", type = "string", title = "")
  .maAddSubgroupColumn(coefficientsTable, options)
  coefficientsTable$addColumnInfo(name = "mean",    type = "number", title = gettext("Mean"))
  coefficientsTable$addColumnInfo(name = "median",  type = "number", title = gettext("Median"))
  .maAddCiColumn(coefficientsTable, options)

  # skip on error
  if (length(fit) == 0 || (length(fit) == 1 && jaspBase::isTryError(fit[[1]])))
    return()

  estimates <- .maSafeRbind(lapply(fit, .robmaRowSummaryEstimates, options = options, table = "estimates_mods", standardized = standardized, conditional = conditional))
  if (!is.null(estimates))
    estimates[["name"]] <- .robmaVariableNames(estimates[["par"]], options)
  estimates <- .maSafeOrderAndSimplify(estimates, "name", options)

  # add messages
  if (conditional)
    coefficientsTable$addFootnote(gettext("Conditional estimates are based on models assuming the presence of a given component."))

  coefficientsTable$setData(estimates)
  coefficientsTable$showSpecifiedColumnsOnly <- TRUE

  return()
}

.robmaPublicationBiasTables                       <- function(jaspResults, options) {

  for (conditional in c(FALSE, if (options[["conditionalEstimates"]]) TRUE)) {
    if (options[["publicationBiasAdjustmentWeightfunctionEstimates"]] && .robmaHasWeightfunction(options))
      .robmaWeightFunctionTable(jaspResults, options, conditional)

    if (options[["publicationBiasAdjustmentPetPeeseEstimates"]] && .robmaHasPetPeese(options))
      .robmaPetPeeseTable(jaspResults, options, conditional)
  }
}

.robmaWeightFunctionTable                         <- function(jaspResults, options, conditional = FALSE) {

  container <- .robmaExtractWeightFunctionContainer(jaspResults)
  tableName <- if (conditional) "selectionParametersConditional" else "selectionParameters"

  if (!is.null(container[[tableName]]))
    return()

  table <- createJaspTable(if (conditional) gettext("Conditional Weight Function Estimates") else gettext("Weight Function Estimates"))
  table$position <- if (conditional) 2 else 1
  table$dependOn(c("publicationBiasAdjustmentWeightfunctionEstimates", "confidenceIntervals", "confidenceIntervalsLevel",
                   "includeFullDatasetInSubgroupAnalysis", if (conditional) "conditionalEstimates"))
  container[[tableName]] <- table

  table$addColumnInfo(name = "par", type = "string", title = gettext("<em>p</em>-Values Interval"))
  fits <- .robmaFillBiasTable(table, jaspResults, options, conditional, .robmaRowWeightFunctionEstimates)

  if (is.null(fits))
    return()

  table$addFootnote(gettext("The p-value intervals of the weights correspond to one-sided p-values."))
  for (fit in Filter(Negate(jaspBase::isTryError), fits)) {
    direction <- switch(attr(fit[["data"]], "effect_direction"), positive = gettext("positive"), negative = gettext("negative"))
    .smAddSubgroupFootnotes(table, gettextf("Expected effect direction: %1$s.", direction), fit, options)
  }

  return()
}

.robmaPetPeeseTable                               <- function(jaspResults, options, conditional = FALSE) {

  container <- .robmaExtractPetPeeseContainer(jaspResults)
  tableName <- if (conditional) "coefficientEstimatesConditional" else "coefficientEstimates"

  if (!is.null(container[[tableName]]))
    return()

  table <- createJaspTable(if (conditional) gettext("Conditional Bias Coefficient Estimates") else gettext("Bias Coefficient Estimates"))
  table$position <- if (conditional) 2 else 1
  table$dependOn(c("publicationBiasAdjustmentPetPeeseEstimates", "confidenceIntervals", "confidenceIntervalsLevel",
                   "includeFullDatasetInSubgroupAnalysis", "transformEffectSize", if (conditional) "conditionalEstimates"))
  container[[tableName]] <- table

  table$addColumnInfo(name = "par", type = "string", title = "")
  fits <- .robmaFillBiasTable(table, jaspResults, options, conditional, .robmaRowPetPeeseEstimates)

  if (!is.null(fits) && options[["transformEffectSize"]] != "none")
    table$addFootnote(gettext("The coefficients are not transformed."))

  return()
}

# adds the estimates to a publication bias table; returns the fits, or NULL if there is nothing to report
.robmaFillBiasTable                               <- function(table, jaspResults, options, conditional, rowFunction) {

  table$showSpecifiedColumnsOnly <- TRUE
  .maAddSubgroupColumn(table, options)
  table$addColumnInfo(name = "mean",   type = "number", title = gettext("Mean"))
  table$addColumnInfo(name = "median", type = "number", title = gettext("Median"))
  .maAddCiColumn(table, options)

  fits <- .maExtractFit(jaspResults, options)

  if (length(fits) == 0)
    return(NULL)

  if (length(fits) == 1 && jaspBase::isTryError(fits[[1]])) {
    table$setError(.maTryCleanErrorMessages(fits[[1]]))
    return(NULL)
  }

  estimates <- .maSafeRbind(lapply(fits, rowFunction, options = options, conditional = conditional))
  table$setData(.maSafeOrderAndSimplify(estimates, "par", options))

  if (conditional)
    table$addFootnote(gettext("Conditional estimates are based on models assuming the presence of a given component."))

  return(fits)
}

# Row builders ----

.robmaRowTests                               <- function(fit, options) {

  # handle missing subfits
  if (jaspBase::isTryError(fit)) {
    return(data.frame(
      subgroup = attr(fit, "subgroup")
    ))
  }

  fitSummary <- .robmaInclusionSummary(fit, options, "inclusion_components")

  row <- data.frame(
    subgroup  = attr(fit, "subgroup"),
    test      = sapply(rownames(fitSummary), .robmaComponentNames, options = options),
    priorProb = fitSummary[["prior_prob"]],
    postProb  = fitSummary[["post_prob"]],
    bf        = as.numeric(fitSummary[["inclusion_BF"]]),
    bfBound   = .robmaBfBound(fitSummary[["inclusion_BF"]])
  )

  return(row)
}

.robmaRowPooledEstimates                     <- function(fit, options, conditional) {

  # handle missing subfits
  if (jaspBase::isTryError(fit)) {
    return(data.frame(
      subgroup = attr(fit, "subgroup")
    ))
  }

  # construct the rows
  # (a summary that RoBMA cannot compute, e.g., a conditional estimate of a component without an alternative hypothesis,
  # is omitted with a footnote while the remaining rows are kept)
  tempRows    <- list()
  unavailable <- NULL

  pooledEffect <- try(.robmaComputePooledEffect(fit, options, conditional), silent = TRUE)
  if (jaspBase::isTryError(pooledEffect)) {
    unavailable <- c(unavailable, gettextf("The pooled effect is not available: %1$s", .maTryCleanErrorMessages(pooledEffect)))
  } else {
    tempRows[["effectSize"]] <- data.frame(pooledEffect)
    tempRows[["effectSize"]][["predictionIntervalFromSamples"]] <- isTRUE(attr(pooledEffect, "predictionIntervalFromSamples"))
  }

  # add the meta-regression intercept as it matches the meta-analytic test
  if (.maIsMetaregression(options)) {
    interceptEffect <- try(.robmaComputeInterceptEffect(fit, options, conditional), silent = TRUE)
    if (jaspBase::isTryError(interceptEffect))
      unavailable <- c(unavailable, gettextf("The %1$s is not available: %2$s", tolower(.robmaComponentNames("effect", options)), .maTryCleanErrorMessages(interceptEffect)))
    else
      tempRows[["interceptEffectSize"]] <- data.frame(interceptEffect)
  }

  # heterogeneity summary
  heterogeneityRows <- list(
    "heterogeneityTau"  = if (options[["heterogeneityTau"]])                                          c("tau",  "\U1D70F"),
    "heterogeneityRho"  = if (options[["heterogeneityTau"]] && options[["studyLevelMultilevel"]] != "") c("rho",  "\U03C1"),
    "heterogeneityTau2" = if (options[["heterogeneityTau2"]])                                         c("tau2", "\U1D70F\U00B2"),
    "heterogeneityI2"   = if (options[["heterogeneityI2"]])                                           c("I2",   "I\U00B2"),
    "heterogeneityH2"   = if (options[["heterogeneityH2"]])                                           c("H2",   "H\U00B2")
  )
  heterogeneityRows <- heterogeneityRows[lengths(heterogeneityRows) > 0]
  heterogeneity     <- if (length(heterogeneityRows) > 0) try(.robmaComputeHeterogeneity(fit, options, conditional), silent = TRUE)
  if (jaspBase::isTryError(heterogeneity)) {
    unavailable   <- c(unavailable, gettextf("The heterogeneity estimates are not available: %1$s", .maTryCleanErrorMessages(heterogeneity)))
    heterogeneity <- NULL
  }
  for (rowName in names(heterogeneityRows)) {
    parameter <- heterogeneityRows[[rowName]][1]
    if (!parameter %in% rownames(heterogeneity))
      next
    tempRows[[rowName]] <- data.frame(
      par    = heterogeneityRows[[rowName]][2],
      mean   = heterogeneity[parameter, "mean"],
      median = heterogeneity[parameter, "median"],
      lCi    = heterogeneity[parameter, "lCi"],
      uCi    = heterogeneity[parameter, "uCi"]
    )
  }

  if (length(tempRows) == 0)
    tempRows[["empty"]] <- data.frame(par = NA)

  tempRows <- .maSafeRbind(tempRows)
  tempRows$subgroup <- attr(fit, "subgroup")
  attr(tempRows, "unavailable") <- unavailable

  return(tempRows)
}

.robmaRowTermTests                           <- function(fit, options) {

  # handle missing subfits
  if (jaspBase::isTryError(fit)) {
    return(NULL)
  }

  fitSummary <- .robmaInclusionSummary(fit, options, "inclusion_mods")

  if (length(fitSummary) == 0 || nrow(fitSummary) == 0) {
    return(NULL)
  }

  row <- data.frame(
    subgroup  = attr(fit, "subgroup"),
    term      = .maVariableNames(rownames(fitSummary), variables = options[["predictors"]]),
    priorProb = fitSummary[["prior_prob"]],
    postProb  = fitSummary[["post_prob"]],
    bf        = as.numeric(fitSummary[["inclusion_BF"]]),
    bfBound   = .robmaBfBound(fitSummary[["inclusion_BF"]])
  )

  return(row)
}

.robmaRowSummaryEstimates                    <- function(fit, options, table, standardized = FALSE, conditional = FALSE) {

  # handle missing subfits
  if (jaspBase::isTryError(fit)) {
    return(NULL)
  }

  fitSummary <- summary(
    fit,
    probs                     = c(.robmaProbs(options)[1], .5, .robmaProbs(options)[2]),
    standardized_coefficients = standardized,
    conditional               = conditional
  )[[if (conditional) paste0(table, "_conditional") else table]]

  if (length(fitSummary) == 0 || nrow(fitSummary) == 0) {
    return(NULL)
  }

  estimates <- data.frame(
    par      = rownames(fitSummary),
    mean     = fitSummary[["Mean"]],
    median   = fitSummary[[4]],
    lCi      = fitSummary[[3]],
    uCi      = fitSummary[[5]],
    subgroup = attr(fit, "subgroup")
  )

  return(estimates)
}

.robmaRowWeightFunctionEstimates             <- function(fit, options, conditional) {

  estimates <- .robmaRowSummaryEstimates(fit, options, table = "estimates_bias", conditional = conditional)
  estimates <- estimates[grepl("^omega\\[", estimates[["par"]]), , drop = FALSE]

  if (is.null(estimates) || nrow(estimates) == 0)
    return(NULL)

  # the weights are named by their p-value intervals, e.g., 'omega[0.025,0.05]'
  steps              <- as.numeric(sub("^omega\\[.*,(.*)\\]$", "\\1", estimates[["par"]]))
  estimates[["par"]] <- .smPValueIntervalLabels(steps)

  return(estimates)
}

.robmaRowPetPeeseEstimates                   <- function(fit, options, conditional) {

  estimates <- .robmaRowSummaryEstimates(fit, options, table = "estimates_bias", conditional = conditional)

  return(estimates[estimates[["par"]] %in% c("PET", "PEESE"), , drop = FALSE])
}
