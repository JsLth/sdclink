fun_register <- new.env(parent = emptyenv())
register_method <- function(fun, name) {
  assign(name, fun, envir = fun_register)
}
