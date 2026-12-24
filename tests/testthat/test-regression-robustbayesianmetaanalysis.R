# The Bayesian publication bias and meta-regression tables follow the layout of the frequentist analyses.
# Titles, columns, labels, and footnotes are checked directly; the estimates are MCMC samples.

robmaData <- data.frame(
  y     = c(-0.89, -1.59, -1.35, -1.44, -0.22, -0.79, -1.62, 0.01, -0.47, -1.37, -0.34, 0.45),
  se    = c(0.57, 0.44, 0.64, 0.14, 0.23, 0.08, 0.47, 0.06, 0.24, 0.27, 0.11, 0.73),
  x     = c(4.4, 5.5, 4.2, 5.2, 1.3, 4.4, 1.9, 1.3, 2.7, 4.2, 1.8, 3.3),
  group = factor(rep(c("a", "b", "c"), 4)),
  sub   = factor(rep(c("first", "second"), each = 6))
)

robmaOptions <- function(analysis) {
  options <- jaspTools::analysisOptions(analysis)
  options$effectSize                    <- "y"
  options$effectSize.types              <- "scale"
  options$effectSizeStandardError       <- "se"
  options$effectSizeStandardError.types <- "scale"
  options$effectSizeMeasure             <- "logRR"
  options$conditionalEstimates          <- TRUE
  options$advancedMcmcChains            <- 2
  options$advancedMcmcAdaptation        <- 500
  options$advancedMcmcBurnin            <- 500
  options$advancedMcmcSamples           <- 1000
  options$autofit                       <- FALSE
  options$setSeed                       <- TRUE
  options$seed                          <- 1
  options
}
runRobma     <- function(analysis, options) jaspTools::runAnalysis(analysis, robmaData, options, view = FALSE)
tableTitles  <- function(container) vapply(unname(container[["collection"]]), `[[`, character(1), "title")
fieldNames   <- function(table) vapply(table[["schema"]][["fields"]], `[[`, character(1), "name")
fieldTitles  <- function(table) vapply(table[["schema"]][["fields"]], `[[`, character(1), "title")
tableColumn  <- function(table, name) vapply(table[["data"]], function(row) as.character(row[[name]]), character(1))
tableNotes   <- function(table) vapply(table[["footnotes"]], `[[`, character(1), "text")

test_that("weight function and PET-PEESE estimates follow the frequentist tables", {
  options <- robmaOptions("RobustBayesianMetaAnalysis")
  options$publicationBiasAdjustmentWeightfunctionEstimates <- TRUE
  options$publicationBiasAdjustmentPetPeeseEstimates       <- TRUE
  options$transformEffectSize                              <- "exponential"
  results <- runRobma("RobustBayesianMetaAnalysis", options)[["results"]]

  weightFunction <- results[["weightFunctionSummary"]]
  expect_identical(weightFunction[["title"]], "Weight Function Summary")
  expect_identical(tableTitles(weightFunction), c("Weight Function Estimates", "Conditional Weight Function Estimates"))
  for (table in weightFunction[["collection"]]) {
    expect_identical(fieldNames(table), c("par", "mean", "median", "lCi", "uCi"))
    expect_identical(fieldTitles(table)[1], "<em>p</em>-Values Interval")
    expect_identical(tableColumn(table, "par"),
                     c("(0, 0.025]", "(0.025, 0.05]", "(0.05, 0.5]", "(0.5, 0.95]", "(0.95, 0.975]", "(0.975, 1]"))
    expect_equal(as.numeric(tableColumn(table, "mean"))[1], 1)
    expect_true("Expected effect direction: negative." %in% tableNotes(table))
  }

  petPeese <- results[["petPeeseSummary"]]
  expect_identical(petPeese[["title"]], "PET-PEESE Summary")
  expect_identical(tableTitles(petPeese), c("Bias Coefficient Estimates", "Conditional Bias Coefficient Estimates"))
  for (table in petPeese[["collection"]]) {
    expect_identical(fieldNames(table), c("par", "mean", "median", "lCi", "uCi"))
    expect_identical(tableColumn(table, "par"), c("PET", "PEESE"))
    expect_true("The coefficients are not transformed." %in% tableNotes(table))
  }
})

test_that("publication bias tables report the subgroups and hide the intervals on request", {
  options <- robmaOptions("RobustBayesianMetaAnalysis")
  options$publicationBiasAdjustmentWeightfunctionEstimates <- TRUE
  options$publicationBiasAdjustmentPetPeeseEstimates       <- TRUE
  options$publicationBiasAdjustment                        <- "PSMA"
  options$conditionalEstimates                             <- FALSE
  options$confidenceIntervals                              <- FALSE
  options$subgroup                                         <- "sub"
  options$subgroup.types                                   <- "nominal"
  options$includeFullDatasetInSubgroupAnalysis             <- TRUE
  results <- runRobma("RobustBayesianMetaAnalysis", options)[["results"]]

  weights <- results[["weightFunctionSummary"]][["collection"]][[1]]
  expect_identical(fieldNames(weights), c("par", "subgroup", "mean", "median"))
  expect_setequal(tableColumn(weights, "subgroup"), c("Full dataset", "first", "second"))
  expect_length(weights[["data"]], 18)

  coefficients <- results[["petPeeseSummary"]][["collection"]][[1]]
  expect_identical(fieldNames(coefficients), c("par", "subgroup", "mean", "median"))
  expect_length(coefficients[["data"]], 6)
  expect_length(coefficients[["footnotes"]], 0)
})

test_that("publication bias tables report the error of a failed model", {
  options <- robmaOptions("RobustBayesianMetaAnalysis")
  options$publicationBiasAdjustmentWeightfunctionEstimates <- TRUE
  options$publicationBiasAdjustmentPetPeeseEstimates       <- TRUE
  testthat::local_mocked_bindings(
    .robmaFitModelFun = function(dataset, options, subgroupName) {
      fit <- try(stop("the model failed"), silent = TRUE)
      attr(fit, "subgroup") <- subgroupName
      attr(fit, "dataset")  <- dataset
      list(fit = fit)
    },
    .package = "jaspMetaAnalysis"
  )
  results <- runRobma("RobustBayesianMetaAnalysis", options)[["results"]]

  for (container in c("weightFunctionSummary", "petPeeseSummary")) {
    expect_length(results[[container]][["collection"]], 2)
    for (table in results[[container]][["collection"]])
      expect_match(table[["error"]][["errorMessage"]], "the model failed")
  }
})

test_that("meta-regression coefficients follow the frequentist table", {
  options <- robmaOptions("BayesianMetaAnalysis")
  options$predictors           <- c("x", "group")
  options$predictors.types     <- c("scale", "nominal")
  options$effectSizeModelTerms <- list(list(components = "x"), list(components = "group"), list(components = c("x", "group")))
  options$metaregressionCoefficientEstimates             <- TRUE
  options$metaregressionStandardizedCoefficientEstimates <- TRUE
  results <- runRobma("BayesianMetaAnalysis", options)[["results"]]

  tables <- Filter(function(table) grepl("Coefficients", table[["title"]]), results[["metaregressionContainer"]][["collection"]])
  expect_identical(tableTitles(list(collection = tables)), c(
    "Effect Size Meta-Regression Coefficients",
    "Conditional Effect Size Meta-Regression Coefficients",
    "Standardized Effect Size Meta-Regression Coefficients",
    "Conditional Standardized Effect Size Meta-Regression Coefficients"
  ))
  interaction <- paste0("x", jaspBase::interactionSymbol, "group")
  for (table in tables) {
    expect_identical(fieldNames(table), c("name", "mean", "median", "lCi", "uCi"))
    expect_identical(tableColumn(table, "name"), c(
      "Intercept", "x", paste0("group (dif: ", c("a", "b", "c"), ")"), paste0(interaction, " (dif: ", c("a", "b", "c"), ")")
    ))
  }
})
