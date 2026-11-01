.onLoad <- function(libname, pkgname) {
  register_method(ping, "ping")
  log_formatter(formatter_sprintf, namespace = "sdclink")
}
