#' Non-confidential error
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
safe_error <- function(...) {
  cnd <- errorCondition(..., class = "safe_error")
  stop(cnd)
}