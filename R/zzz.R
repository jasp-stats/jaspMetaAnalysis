.onLoad <- function(libname, pkgname) {

  if (jaspBase:::getOS() == "osx" &&
      isTRUE(try(jaspBase::jaspResultsCalledFromJasp()))
  ) {

    jagsHome <- Sys.getenv("JAGS_HOME")
    options(jags.moddir = file.path(jagsHome, "modules-5"))
    runjags::runjags.options(jagspath = jagsHome)

  }
}
