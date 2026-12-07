# Path of a JASP example file of the module (inst/examples/).
# From the source tree it is found at ../../inst/examples; when the tests run against
# the installed package (covr, R CMD check) inst/ is flattened, so fall back to system.file.
exampleJaspFile <- function(name) {
  path <- testthat::test_path("..", "..", "inst", "examples", name)
  if (file.exists(path))
    return(path)

  path <- system.file("examples", name, package = "jaspMetaAnalysis")
  if (path == "")
    stop("Cannot find the example file ", name)

  path
}
