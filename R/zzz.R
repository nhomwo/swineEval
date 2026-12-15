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
   msg <- paste(
      "Welcome to my swineEval package version 0.1.2",
      "Department of Animal Science",
      "Faculty of Agriculture at Kamphaeng Saen",
      "Kasetsart University",
      sep = "\n"
   )
   packageStartupMessage(msg)
}


