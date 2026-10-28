.onLoad <- function(libname, pkgname) {
  assign("ping", ping, envir = fun_register)
  log_formatter(formatter_sprintf, namespace = "sdclink")
}
