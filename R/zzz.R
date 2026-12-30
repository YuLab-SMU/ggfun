.onLoad <- function(libname, pkgname) {
  .init_s7_elements()
}

#' @importFrom yulab.utils yulab_msg
.onAttach <- function(libname, pkgname) {
  packageStartupMessage(yulab.utils::yulab_msg(pkgname))
}
