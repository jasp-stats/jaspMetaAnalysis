# Robust Bayesian meta-analysis priors.
#
# Maps the GUI prior settings to RoBMA constructor arguments. Default and
# informed (medicine) prior distributions are resolved by RoBMA itself; only
# custom prior distributions are constructed here. All priors are kept as
# unevaluated calls so that the same objects define the fit and the R code.

.robmaAttachPriors              <- function(options) {

  attr(options, "priors") <- .robmaPriorArguments(options)
  return(options)
}

.robmaPriorArguments            <- function(options) {

  priors   <- list()
  isCustom <- .robmaIsCustomPriors(options)

  # effect size, heterogeneity, and moderators ----
  if (isCustom) {
    priors["prior_effect"]        <- list(.robmaCustomPriorsCall(options[["priorsEffect"]],        type = "continuous"))
    priors["prior_heterogeneity"] <- list(.robmaCustomPriorsCall(options[["priorsHeterogeneity"]], type = "continuous"))
    if (.maIsMetaregression(options))
      priors[["prior_mods"]]      <- .robmaCustomModeratorPriorsCall(options, null = FALSE)
  } else {
    if (options[["priorDistributionsEffectSizeAndHeterogeneity"]] == "medicine") {
      priors[["prior_informed_field"]]    <- "medicine"
      priors[["prior_informed_subfield"]] <- .robmaMedicineSubfield(options)
    }
    if (options[["priorDistributionsScale"]] != 1)
      priors[["rescale_priors"]] <- options[["priorDistributionsScale"]]
  }

  # null hypotheses (a listed NULL omits the component)
  if (!options[["bayesianModelAveragingEffectSize"]])
    priors["prior_effect_null"] <- list(NULL)
  else if (isCustom)
    priors["prior_effect_null"] <- list(.robmaCustomPriorsCall(options[["priorsEffectNull"]], type = "continuous"))

  if (!options[["bayesianModelAveragingHeterogeneity"]])
    priors["prior_heterogeneity_null"] <- list(NULL)
  else if (isCustom)
    priors["prior_heterogeneity_null"] <- list(.robmaCustomPriorsCall(options[["priorsHeterogeneityNull"]], type = "continuous"))

  if (.maIsMetaregression(options)) {
    if (!options[["bayesianModelAveragingModerations"]])
      priors[["prior_mods_null"]] <- .robmaNamedListCall(sapply(.robmaModeratorTerms(options), function(term) NULL, simplify = FALSE))
    else if (isCustom)
      priors[["prior_mods_null"]] <- .robmaCustomModeratorPriorsCall(options, null = TRUE)
  }

  # publication bias ----
  if (.robmaHasPublicationBias(options)) {

    if (options[["publicationBiasAdjustment"]] == "custom") {
      priors["prior_bias"] <- list(.robmaCustomBiasPriorsCall(options, null = FALSE))
    } else {
      priors[["model_type"]] <- switch(
        options[["publicationBiasAdjustment"]],
        "PSMA"     = "PSMA",
        "PP"       = "PP",
        "original" = "2w"
      )
    }

    if (!options[["bayesianModelAveragingPublicationBias"]])
      priors["prior_bias_null"] <- list(NULL)
    else if (options[["publicationBiasAdjustment"]] == "custom")
      priors["prior_bias_null"] <- list(.robmaCustomBiasPriorsCall(options, null = TRUE))
  }

  # base rate of the binomial-normal model ----
  if (options[["analysis"]] == "BiBMA" && isCustom && length(options[["priorsBaseline"]]) > 0)
    priors[["prior_baserate"]] <- .robmaPriorCall(options[["priorsBaseline"]][[1]], type = "baseline")

  .robmaCheckPriorArguments(priors, options)

  return(priors)
}

.robmaCheckPriorArguments       <- function(priors, options) {

  if (!.robmaIsCustomPriors(options) && !(.robmaHasPublicationBias(options) && options[["publicationBiasAdjustment"]] == "custom"))
    return()

  if (.robmaIsOmitted(priors, "prior_effect") && .robmaIsOmitted(priors, "prior_effect_null"))
    .quitAnalysis(gettext("At least one prior distribution for the Effect component has to be specified."))
  if (.robmaIsOmitted(priors, "prior_heterogeneity") && .robmaIsOmitted(priors, "prior_heterogeneity_null"))
    .quitAnalysis(gettext("At least one prior distribution for the Heterogeneity component has to be specified."))

  if (.robmaIsCustomPriors(options) && .maIsMetaregression(options)) {
    for (term in .robmaModeratorTerms(options)) {
      termNull <- if (!is.null(priors[["prior_mods_null"]])) priors[["prior_mods_null"]][[term]]
      if (is.null(priors[["prior_mods"]][[term]]) && is.null(termNull))
        .quitAnalysis(gettextf("At least one prior distribution for the %1$s moderator component has to be specified.", term))
    }
  }

  if (.robmaIsOmitted(priors, "prior_bias") && .robmaIsOmitted(priors, "prior_bias_null"))
    .quitAnalysis(gettext("At least one prior distribution for the Publication Bias component has to be specified."))

  return()
}

.robmaIsOmitted                 <- function(priors, name) {
  # a listed NULL omits the component; an absent argument keeps the RoBMA default
  return(name %in% names(priors) && is.null(priors[[name]]))
}

.robmaIsCustomPriors            <- function(options) {
  return(options[["priorDistributionsEffectSizeAndHeterogeneity"]] == "custom")
}

.robmaMedicineSubfield          <- function(options) {
  # the "General" Cochrane prior distributions are named "Cochrane" in RoBMA
  subfield <- options[["priorDistributionsEffectSizeAndHeterogeneityMedicineSubfield"]]
  return(if (subfield == "general") "Cochrane" else subfield)
}

.robmaModeratorTerms            <- function(options) {
  # term labels of the RoBMA fit (R orders the variables of an interaction by their first appearance in the formula)
  formula <- .maGetFormula(options[["effectSizeModelTerms"]], TRUE)
  if (is.null(formula))
    return(NULL)
  return(attr(stats::terms(formula), "term.labels"))
}

.robmaIsSameTerm                <- function(variables, term) {
  # interaction terms are identified by their variables in any order
  termVariables <- strsplit(term, ":", fixed = TRUE)[[1]]
  return(length(variables) == length(termVariables) && setequal(variables, termVariables))
}

.robmaModeratorTerm             <- function(options, variables) {
  # the term label of the RoBMA fit for the variables of a term
  terms <- .robmaModeratorTerms(options)
  term  <- terms[vapply(terms, function(term) .robmaIsSameTerm(variables, term), logical(1))]
  return(if (length(term) == 1) term else paste(variables, collapse = ":"))
}

.robmaModeratorVariables        <- function(options) {
  return(unique(unlist(lapply(options[["effectSizeModelTerms"]], function(term) term[["components"]]))))
}

# Custom prior distributions ----

.robmaCustomPriorsCall          <- function(optionsPriors, type, null = FALSE) {

  type  <- rep_len(type, length(optionsPriors))
  calls <- lapply(seq_along(optionsPriors), function(i) .robmaPriorCall(optionsPriors[[i]], type = type[i], null = null))
  calls <- calls[!sapply(calls, is.null)]

  if (length(calls) == 0)
    return(NULL)

  return(as.call(c(as.name("list"), calls)))
}

.robmaCustomBiasPriorsCall      <- function(options, null) {

  suffix <- if (null) "Null" else ""
  priors <- list(
    weightfunction = options[[paste0("priorsBiasSelectionModels", suffix)]],
    pet            = options[[paste0("priorsBiasPet", suffix)]],
    peese          = options[[paste0("priorsBiasPeese", suffix)]]
  )

  return(.robmaCustomPriorsCall(
    optionsPriors = do.call(c, unname(priors)),
    type          = rep(names(priors), lengths(priors)),
    null          = null
  ))
}

.robmaCustomModeratorPriorsCall <- function(options, null) {

  priors <- list()
  for (term in .robmaModeratorTerms(options)) {

    isFactor     <- .robmaIsFactorTerm(options, term)
    optionsPrior <- .robmaModeratorPrior(options, term, null)

    priors[term] <- list(.robmaPriorCall(optionsPrior, type = if (isFactor) "factor" else "continuous"))
  }

  return(.robmaNamedListCall(priors))
}

.robmaModeratorPriorRow         <- function(optionsPriors, term) {
  # interaction terms are stored as vectors of their variables (their order may differ from the term label of the fit)
  return(optionsPriors[[which(vapply(optionsPriors, function(optionsPrior) .robmaIsSameTerm(optionsPrior[["value"]], term), logical(1)))]])
}

.robmaIsFactorTerm              <- function(options, term) {
  # factor terms and interactions with a factor use the factor prior distributions
  variables <- strsplit(term, ":", fixed = TRUE)[[1]]
  return(any(options[["predictors.types"]][options[["predictors"]] %in% variables] == "nominal"))
}

.robmaModeratorPrior            <- function(options, term, null) {

  optionsPrior <- .robmaModeratorPriorRow(options[[if (null) "priorsModeratorsNull" else "priorsModerators"]], term)

  # terms with a factor follow the contrasts set at the factors' main effects
  if (.robmaIsFactorTerm(options, term))
    optionsPrior[["contrast"]] <- .robmaTermContrast(.robmaTermFactorContrasts(options, term))

  return(optionsPrior)
}

.robmaTermContrast              <- function(contrasts) {
  # the factor x factor interaction columns are the products of the factors' main-effect codings; when a factor is coded by
  # the (spherical) mean-difference or orthonormal contrast, the interaction prior needs to be spherical too (BayesTools
  # refuses basis-dependent priors); both spherical contrasts are valid for a mean-difference and orthonormal mix
  if ("meandif" %in% contrasts)
    return("meandif")
  if ("orthonormal" %in% contrasts)
    return("orthonormal")
  if ("treatment" %in% contrasts)
    return("treatment")
  return("independent")
}

.robmaFactorContrast            <- function(options, factor) {
  # RoBMA codes a factor by one contrast in all its terms and in both hypotheses;
  # the contrast is set at the factor's main effect in the alternative prior distributions (interactions require their main effects)
  return(.robmaModeratorPriorRow(options[["priorsModerators"]], factor)[["contrast"]])
}

.robmaTermFactorContrasts       <- function(options, term) {
  variables <- strsplit(term, ":", fixed = TRUE)[[1]]
  factors   <- variables[variables %in% options[["predictors"]][options[["predictors.types"]] == "nominal"]]
  return(vapply(factors, function(factor) .robmaFactorContrast(options, factor), character(1)))
}

.robmaFactorContrasts           <- function(options) {

  # contrasts coding each factor in the custom moderator prior distributions (unless all prior distributions of its terms are omitted)
  factors   <- options[["predictors"]][options[["predictors.types"]] == "nominal"]
  terms     <- .robmaModeratorTerms(options)
  contrasts <- sapply(factors, function(factor) character(), simplify = FALSE)

  for (factor in factors) {
    factorTerms <- terms[vapply(strsplit(terms, ":", fixed = TRUE), function(variables) factor %in% variables, logical(1))]
    for (term in factorTerms) {
      for (null in c(FALSE, if (options[["bayesianModelAveragingModerations"]]) TRUE)) {
        if (.robmaModeratorPrior(options, term, null)[["type"]] != "none")
          contrasts[[factor]] <- .robmaFactorContrast(options, factor)
      }
    }
  }

  return(contrasts)
}

.robmaNamedListCall             <- function(x) {
  return(as.call(c(as.name("list"), x)))
}

.robmaPriorCall                 <- function(optionsPrior, type, null = FALSE) {

  optionsPrior <- .robmaEvalOptionsToPriors(optionsPrior)

  # "none" omits the component; only the publication bias null hypothesis has an explicit no-bias model
  if (optionsPrior[["type"]] == "none") {
    if (null && type %in% c("weightfunction", "pet", "peese"))
      return(as.call(list(as.name("prior_none"), prior_weights = optionsPrior[["priorWeight"]])))
    else
      return(NULL)
  }

  if (type == "weightfunction") {
    weights <- if (optionsPrior[["type"]] %in% c("twoSided", "oneSided"))
      as.call(list(as.name("wf_cumulative"), alpha = optionsPrior[["alpha"]]))
    else
      as.call(list(as.name("wf_fixed"), omega = optionsPrior[["omega"]]))
    return(as.call(list(
      as.name("prior_weightfunction"),
      side          = if (optionsPrior[["type"]] %in% c("twoSided", "twoSidedFixed")) "two-sided" else "one-sided",
      steps         = optionsPrior[["pValues"]],
      weights       = weights,
      prior_weights = optionsPrior[["priorWeight"]]
    )))
  }

  constructor <- switch(
    type,
    "continuous" = "prior",
    "baseline"   = "prior",
    "factor"     = "prior_factor",
    "pet"        = "prior_PET",
    "peese"      = "prior_PEESE"
  )

  return(as.call(c(as.name(constructor), .robmaMapOptionsToPriors(optionsPrior, type))))
}

.robmaCleanOptionsToPriors      <- function(x, message = gettext("The priors for publication bias were set incorrectly.")) {

  x <- trimws(x, which = "both")
  x <- trimws(x, which = "both", whitespace = "c")
  x <- trimws(x, which = "both", whitespace = "\\(")
  x <- trimws(x, which = "both", whitespace = "\\)")
  x <- trimws(x, which = "both", whitespace = ",")

  x <- strsplit(x, ",", fixed = TRUE)[[1]]

  x <- trimws(x, which = "both")
  x <- x[x != ""]

  if (anyNA(suppressWarnings(as.numeric(x))))
    .quitAnalysis(message)
  return(as.numeric(x))
}

.robmaEvalOptionsToPriors       <- function(x) {

  if (x[["type"]] %in% c("twoSided", "oneSided")) {
    x[["alpha"]]   <- .robmaCleanOptionsToPriors(x[["alpha"]])
    x[["pValues"]] <- .robmaCleanOptionsToPriors(x[["pValues"]])
  } else if (x[["type"]] %in% c("twoSidedFixed", "oneSidedFixed")) {
    x[["omega"]]   <- .robmaCleanOptionsToPriors(x[["omega"]])
    x[["pValues"]] <- .robmaCleanOptionsToPriors(x[["pValues"]])
  } else if (x[["type"]] != "none") {
    for (n in c("a", "b", "alpha", "beta", "nu", "x0", "mu", "sigma", "theta", "k", "truncationLower", "truncationUpper")) {
      if (!is.null(x[[n]]))
        x[[n]] <- eval(parse(text = gsub("inf", "Inf", x[[n]])))
    }
  }

  x[["priorWeight"]] <- if (is.null(x[["priorWeight"]])) 1 else eval(parse(text = x[["priorWeight"]]))

  return(x)
}

.robmaMapOptionsToPriors        <- function(optionsPrior, type) {

  arguments <- list()

  arguments[["distribution"]] <- switch(
    optionsPrior[["type"]],
    "gammaAB" = "gamma",
    "gammaK0" = "gamma",
    "spike0"  = "spike",
    optionsPrior[["type"]]
  )

  arguments[["parameters"]] <- switch(
    optionsPrior[["type"]],
    "normal"    = list("mean" = optionsPrior[["mu"]], "sd" = optionsPrior[["sigma"]]),
    "mnormal"   = list("mean" = 0, "sd" = optionsPrior[["sigma"]]),
    "t"         = list("location" = optionsPrior[["mu"]], "scale" = optionsPrior[["sigma"]], "df" = optionsPrior[["nu"]]),
    "mt"        = list("location" = 0, "scale" = optionsPrior[["sigma"]], "df" = optionsPrior[["nu"]]),
    "cauchy"    = list("location" = optionsPrior[["x0"]], "scale" = optionsPrior[["theta"]]),
    "gammaAB"   = list("shape" = optionsPrior[["alpha"]], "rate" = optionsPrior[["beta"]]),
    "gammaK0"   = list("shape" = optionsPrior[["k"]], "rate" = 1 / optionsPrior[["theta"]]),
    "invgamma"  = list("shape" = optionsPrior[["alpha"]], "scale" = optionsPrior[["beta"]]),
    "lognormal" = list("meanlog" = optionsPrior[["mu"]], "sdlog" = optionsPrior[["sigma"]]),
    "beta"      = list("alpha" = optionsPrior[["alpha"]], "beta" = optionsPrior[["beta"]]),
    "uniform"   = list("a" = optionsPrior[["a"]], "b" = optionsPrior[["b"]]),
    "spike"     = list("location" = optionsPrior[["x0"]]),
    "spike0"    = list("location" = 0)
  )

  if (!arguments[["distribution"]] %in% c("spike", "uniform", "mnormal", "mt")) {
    arguments[["truncation"]] <- list(
      lower = optionsPrior[["truncationLower"]],
      upper = optionsPrior[["truncationUpper"]]
    )
  }

  # the base rate is the only prior of its component and has no prior model weight
  if (type != "baseline")
    arguments[["prior_weights"]] <- optionsPrior[["priorWeight"]]

  if (type == "factor")
    arguments[["contrast"]] <- optionsPrior[["contrast"]]

  return(arguments)
}
