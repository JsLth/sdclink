# D: - discretionary access control list (DACL)
# (type;flags;rights;object_guid;inheritance;account)
# 1st entry (users have read-write access):
#   type: A (allow)
#   flags: none
#   rights: GRGW (Generic Read, Generic Write)
#   object_guid: none
#   inheritance: none
#   account: S-1-5-32-545 (Users)
# 2nd entry (admins have full access):
#   type: A (allow)
#   flags: none
#   rights: GA (Generic All)
#   object_guid: none
#   inheritance: none
#   account: S-1-5-32-544 (Administrators)
# 3rd entry (system has full access):
#   type: A (allow)
#   flags: none
#   rights: GA (Generic All)
#   object_guid: none
#   inheritance: none
#   account: SY (Local System)
SDDL <- "D:(A;;GRGW;;;S-1-5-32-545)(A;;GA;;;S-1-5-32-544)(A;;GA;;;SY)"

fun_register <- new.env(parent = emptyenv())

log_it <- logger(
  threshold = INFO,
  formatter = formatter_sprintf(),
  layout = layout_logging,
  appender = appender_stdout
)

link <- function() {

}


ping <- function() {
  TRUE
}


#' Opens a named pipe, waits for a client and once a payload has been
#' received, reads it and tries to serve it.
#' 
#' Once called, awaits requests until interrupted.
#' 
#' @param pipe Name of a named pipe. Defaults to `\\.\pipe\sdclink`.
#' @param sddl Windows Security Descriptor specifying who can access the pipe.
#' Defaults to read-write for users and full access to admins.
#' @param max_len Maximum length of the request. If the request is larger, it
#' is rejected.
#' @returns Nothing.
#' @import winpipe
#' @import logger
serve <- function(pipe = "sdclink",
                  sddl = SDDL,
                  log_path = log_default(),
                  max_len = 10485760L) {
  log_info("")
  
  repeat {
    with_connection(
      list(server = winpipe(
        pipe,
        server = TRUE,     # this is the server side
        blocking = TRUE,   # wait for a user to connect
        sddl = SDDL,       # specifies who can connect
        max_instances = 1, # only one user can connect at a time
        timeout = Inf      # wait forever if necessary
      )),

      {
        # Wait until client has sent a request
        while (np_peek(server) == 0) {
          Sys.sleep(0.1)
        }

        # Read client's request
        req <- jsonlite::read_json(server, simplifyVector = TRUE)

        # If request is malformed, send error and skip
        if (!req_is_valid(req, server)) {
          next
        }

        fun <- get0(req$fun, envir = fun_register, mode = "function")
        if (is.null(fun)) {
          send_error(server, code = 6)
          next
        }

        res <- tryCatch(
          fun(req$data),
          error = function(e) {
            send_error(
              server,
              code = 7,
              req$fun,
              error = conditionMessage(e)
            )
          }
        )

        send_result(server, res)
      }
    )
  }

  invisible(NULL)
}


sdclink_cache <- function() {
  tools::R_user_dir("sdclink", "data")
}


log_default <- function() {
  file.path(sdclink_cache(), ".log")
}


req_is_valid <- function(req, server) {
  if (!"fun" %in% names(req)) {
    send_error(server, code = 2)
    return(FALSE)
  }

  if (!"data" %in% names(req)) {
    send_error(server, code = 3)
    return(FALSE)
  }

  if (!"pid" %in% names(req$data)) {
    send_error(server, code = 4)
    return(FALSE)
  }

  if (length(names(req$data)) == 1) {
    send_error(server, code = 5)
    return(FALSE)
  }

  return(TRUE)
}


with_connection <- function(con, code) {
  on.exit({
    for (connection in con) {
      close(connection)
    }
  })

  eval(substitute(code), envir = con, enclos = parent.frame())
}


send_result <- function(server, data) {
  resp <- list(
    type = "success",
    data = data
  )

  jsonlite::write_json(resp, server)
  np_disconnect(server)
}


send_error <- function(server, code, ..., error = NULL) {
  resp <- list(
    type = "error",
    code = code,
    message = sprintf(errors[as.character(code)] %except% "Unknown error.", ...) 
  )

  jsonlite::write_json(resp, server)
  np_disconnect(server)
}


errors <- list(
  `1` = "Malformed input. Request expected to be a valid JSON.",
  `2` = "Malformed request. Please specify a method to perform.",
  `3` = "Malformed request. No payload provided.",
  `4` = "Malformed request. No identifier provided.",
  `5` = "Malformed request. No context data provided.",
  `6` = "Unknown method. The method you provided is not registered on the server.",
  `7` = "Error in remote function `%s`. Please consult the logs."
)


"%except%" <- function(x, y) {
  if (inherits(try(x, silent = TRUE), "try-error")) y else x
}