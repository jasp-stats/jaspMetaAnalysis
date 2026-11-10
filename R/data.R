#' @title Maire 2019 distance matrix
#'
#' @description Distance matrix from Maire et al. (2019) for the example
#' multilevel/multivariate meta-analysis. See dat.maire2019 in the metadat
#' package.
#'
#' @format An Rdata file
#'
#' @return A distance matrix
"exampleMaire2019DistanceMatrix"

.mammGetExampleMaire2019DistanceMatrix <- function() {
  env <- new.env()
  utils::data("exampleMaire2019DistanceMatrix", package = "jaspMetaAnalysis", envir = env)
  return(env[["exampleMaire2019DistanceMatrix"]])
}
