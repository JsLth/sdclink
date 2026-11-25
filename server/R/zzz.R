.onLoad <- function(libname, pkgname) {
  register_method(ping, "ping")
  register_method(link, "link")
}
