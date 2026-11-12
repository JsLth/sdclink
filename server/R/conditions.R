#' Non-confidential conditions
#' 
#' @description
#' Inside a server-side analysis function, signal a non-confidential
#' error to the user. Unlike normal errors, these errors are shown
#' to the user unredacted. 
#' 
#' Errors can disclose confidential information to a user. Use this
#' function if you are sure that an error cannot contain confidential
#' information and you want to make it easier for the user to debug
#' a request.
#' @param ... Arguments passed to \code{\link{stop}}.
#' @returns Throws an error.
#' @export
#' 
#' @examples
#' try(stop("a normal error"))
#' 
#' tryCatch(safe_error("a safe error"), safe_error = function(e) conditionMessage(e))
safe_error <- function(msg, ..., code = 8) {
  fun <- deparse(sys.call()[1])
  cnd <- errorCondition(
    msg,
    extra = list(...),
    fun = fun,
    code = code,
    class = "safe_error"
  )
  stop(cnd)
}


#' @rdname safe_error
#' @export
warnings <- new.env(parent = emptyenv())
safe_warning <- function(msg) {
  wrn <- get0("cache", envir = warnings, mode = "list", ifnotfound = list())
  assign("cache", append(wrn, msg), envir = warnings)
}


is_safe_error <- function(cond) {
  inherits(cond, "safe_error")
}