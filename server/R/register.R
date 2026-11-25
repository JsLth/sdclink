fun_register <- new.env(parent = emptyenv())
register_method <- function(fun, name) {
  assign(name, fun, envir = fun_register)
}


file_register <- new.env(parent = emptyenv())
register_files <- function(files) {
  titles <- names(files)
  if (is.null(titles) || any(!nzchar(files))) {
    stop("All files must be named.")
  }

  for (title in titles) {
    assign(title, files[[title]], envir = file_register)
  }
}


get_file <- function(name, default = NULL) {
  file <- get0(name, envir = file_register, ifnotfound = default)
  if (is.null(file)) {
    stop(sprintf("File '%s' has not been registered.", name))
  }
  file
}