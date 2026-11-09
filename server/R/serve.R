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
default_security <- function() {
  "D:(A;;GRGW;;;S-1-5-32-545)(A;;GA;;;S-1-5-32-544)(A;;GA;;;SY)"
}

fun_register <- new.env(parent = emptyenv())
register_method <- function(fun, name) {
  assign(name, fun, envir = fun_register)
}


ping <- function(...) {
  TRUE
}


set_log_path <- function(path, tee = TRUE) {
  if (tee) {
    log_appender(appender_tee(path), namespace = "sdclink")
  } else {
    log_appender(appender_file(path), namespace = "sdclink")
  }
}


sdc_log <- function(msg, ..., level = INFO) {
  log_level(level, msg, ..., namespace = "sdclink")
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
                  sddl = default_security(),
                  log_path = NULL,
                  max_len = 10485760L) {
  if (!is.null(log_path)) {
    set_log_path(log_path)
  }
  
  on.exit(sdc_log("Shutting down server."))
  sdc_log("Starting server.")
  
  repeat {
    skip <- tryCatch(
      serve_once(pipe, sddl = sddl, max_len = max_len),
      skip_loop = function(cond) TRUE
    )

    if (skip) next
  }

  invisible(NULL)
}


serve_once <- function(pipe, sddl, max_len) {
  sdc_log("Waiting for client...")
  with_connection(
    list(server = winpipe(
      pipe,
      open = "r+b",
      server = TRUE,     # this is the server side
      blocking = TRUE,   # wait for a user to connect
      sddl = sddl,       # specifies who can connect
      max_instances = 1, # only one user can connect at a time
      timeout = Inf      # wait forever if necessary
    )),

    {
      # Identify user
      token <- np_token_info(server)
      log_client(token)

      # Read client's request
      req <- tryCatch(
        read_payload(server),
        error = function(e) {
          send_error(server, code = 1, error = e)
        }
      )
      sdc_log("Payload received.")

      # If request is malformed, send error and skip
      req_assert_valid(req, server)

      if (is.data.frame(req$data)) {
        rows <- nrow(req$data)
        cols <- ncol(req$data)
        sdc_log("Processing data with size %sx%s.", rows, cols)
      }

      fun <- get0(req$fun, envir = fun_register, mode = "function")
      if (is.null(fun)) {
        send_error(server, code = 6)
      }

      sdc_log("Performing function call to %s...", req$fun)
      res <- tryCatch(
        fun(req$data),
        error = function(e) {
          send_error(
            server,
            code = 7,
            req$fun,
            error = e
          )
        }
      )

      sdc_log("Request processed.")
      send_result(server, res)
    }
  )

  return(FALSE)
}


req_assert_valid <- function(req, server) {
  if (!"fun" %in% names(req)) {
    send_error(server, code = 2)
  }

  if (!"data" %in% names(req)) {
    send_error(server, code = 3)
  }
}


with_connection <- function(con, code) {
  force(con)
  on.exit({
    for (connection in con) {
      close(connection)
    }
  })

  eval(substitute(code), envir = con, enclos = parent.frame())
}


log_client <- function(token) {
  sdc_log("Client connected.")

  if (!identical(token$user, token$sid)) {
    sdc_log("  Name:      %s", token$user)
  }

  sdc_log("  SID:       %s", token$sid)
  sdc_log("  Rights:    %s", ifelse(token$elevated, "elevated", "not elevated"))
  sdc_log("  Integrity: %s", token$integrity)
}


read_payload <- function(con) {
  len <- np_peek(con) # take only as much as is given
  msg <- rawToChar(readBin(con, "raw", n = len))
  jsonlite::fromJSON(msg)
}


send_result <- function(server, data) {
  resp <- list(
    type = "success",
    data = data
  )

  jsonlite::write_json(resp, server)
  sdc_log("Sending result back.", level = SUCCESS)
}


send_error <- function(server, code, ..., error = NULL) {
  msg <- errors[[as.character(code)]] %except% "Unknown error."
  if (grepl("%s", msg, fixed = TRUE)) msg <- sprintf(msg, ...) 
  resp <- list(
    type = "error",
    code = code,
    message = msg
  )
  
  if (is.null(error)) {
    sdc_log("User request declined.", level = ERROR)
    sdc_log("  Error code:    %s", code, level = ERROR)
    sdc_log("  Error message: %s", msg, level = ERROR)
  } else {
    sdc_log("User request declined.")
    sdc_log("  Error code:    %s", code, level = ERROR)
    sdc_log("  Error message: %s", conditionMessage(error), level = ERROR)
  }

  jsonlite::write_json(resp, server)
  skip()
}


skip <- function() {
  cnd <- errorCondition("skip", class = "skip_loop")
  stop(cnd)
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