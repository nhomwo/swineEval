.onLoad <- function(libname, pkgname) {
  S7::methods_register()
   op <- options()
   op.dplyr <- list(
      dplyr.show_progress = TRUE
   )
   toset <- !(names(op.dplyr) %in% names(op))
   if (any(toset)) options(op.dplyr[toset])
   invisible()
}

.onAttach <- function(libname, pkgname) {
   packageStartupMessage("Welcome to my swineEval package version 0.1.2\n
                               Department of Animal Science\n
                          Faculty of Agriculture at Kamphaeng Saen\n
                                  Kasetsart University")
}
