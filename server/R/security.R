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
#' @rdname security
#' 
#' @examples
#' allow_only("S-1-5-32-544")
allow_only <- function(user) {
  sd_create(
    ace(
      type = "disallow",
      rights = "generic all",
      account = "everyone"
    ),
    ace(
      type = "allow",
      rights = c("generic read", "generic write"),
      account = user
    )
  )
}


#' @rdname security
#' @export
default_security <- function() {
  sd_create(
    ace(
      type = "allow",
      rights = c("generic read", "generic write"),
      account = "S-1-5-32-545"
    ),
    ace(
      type = "allow",
      rights = "generic all",
      account = "S-1-5-32-544"
    ),
    ace(
      type = "allow",
      rights = "generic all",
      account = "local system"
    )
  )
}


#' @rdname security
#' @export
default_task_security <- function() {
  sd_create(
    ace(
      type = "allow",
      rights = "file all access",
      account = "admins"
    ),
    ace(
      type = "allow",
      rights = "file all access",
      account = "local system"
    ),
    ace(
      type = "allow",
      rights = c("file generic read", "file generic execute"),
      account = "BU"
    )
  )
}