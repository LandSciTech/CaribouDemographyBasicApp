# tell shiny where to find images
.onLoad <- function(libname, pkgname) {
  # here to avoid R-CMD-Check warnings
  bookdown::word_document2
  nimble::nimbleCode
  nimbleQuad::drop_algorithm

  shiny::addResourcePath(
    prefix = "www",
    directoryPath = system.file(
      "www",
      package = "CaribouDemographyBasicApp"
    )
  )
}

.onUnload <- function(libname, pkgname) {
  shiny::removeResourcePath("www")
}
