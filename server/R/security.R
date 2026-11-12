#' Access control lists
#' 
#' @description DACL helpers to allow or disallow users
#' \code{allow_only()} disallows everyone except for one specific user
#' \code{default_security()} reserves admins all rights and everyone else
#' to read and write.
#' 
#' @param user A user do allow.
#' @returns A \code{\link[winpipe=sd_create]{security descriptor}}.
#' @export
#' 
#' @examples
#' allow_only("S-1-5-32-544")
allow_only <- function(user) {
  winpipe::sd_create(
    winpipe::ace(
      type = "disallow",
      rights = "generic all",
      account = "everyone"
    ),
    winpipe::ace(
      type = "allow",
      rights = c("generic read", "generic write"),
      account = user
    )
  )
}


default_security <- function() {
  winpipe::sd_create(
    winpipe::ace(
      type = "allow",
      rights = c("generic read", "generic write"),
      account = "S-1-5-32-545"
    ),
    winpipe::ace(
      type = "allow",
      rights = "generic all",
      account = "S-1-5-32-544"
    ),
    winpipe::ace(
      type = "allow",
      rights = "generic all",
      account = "local system"
    )
  )
}