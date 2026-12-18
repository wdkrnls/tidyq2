

.onLoad = function(libname, pkgname) {

}

#' If you don't attach these packages first then nothing works.
.onAttach = function(libname, pkgname) {
  require("tidyfs")
  require("shinyWidgets")
  require("sortable")
  docs_dir = system.file('docs', package = "tidyq2")
  if (nzchar(docs_dir) && dir.exists(docs_dir)) {
    shiny::addResourcePath('docs', docs_dir)
  }
}
