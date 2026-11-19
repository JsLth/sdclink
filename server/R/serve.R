#' Opens a named pipe, waits for a client and once a payload has been
#' received, reads it and tries to serve it.
#' 
#' Once called, awaits requests until interrupted.
#' 
#' @param files Character vector of files to use for serving a client.
#' @param pipe Name of a named pipe. Defaults to `\\.\pipe\sdclink`.
#' @param sddl Windows Security Descriptor specifying who can access the pipe.
#' Defaults to read-write for users and full access to admins.
#' @param max_len Maximum length of the request. If the request is larger, it
#' is rejected.
#' @returns Nothing.
#' @export
#' @import winpipe
#' @import logger
serve <- function(files,
                  pipe = "sdclink",
                  sddl = default_security(),
                  log_path = NULL,
                  max_len = 10485760L) {
  if (!is.null(log_path)) {
    set_log_path(log_path)
  }
  
  register_files(files)

  on.exit(sdc_log("Shutting down server."))
  sdc_log("Starting server.")
  
  repeat {
    skip <- tryCatch(
      withCallingHandlers(
        serve_once(pipe, sddl = sddl, max_len = max_len),
        warning = function(cond) sdc_log(conditionMessage(cond)),
        message = function(cond) sdc_log(conditionMessage(cond))
      ),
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

      wait_for_message(server)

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
        do.call(fun, req$data),
        error = function(e) {
          if (is_safe_error(e)) {
            send_error(
              server,
              code = e$code,
              req$fun,
              conditionMessage(e),
              error = e
            )
          } else {
            send_error(
              server,
              code = 7,
              req$fun,
              error = e
            )
          }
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


wait_for_message <- function(con) {
  while (np_peek(con) == 0) {
    Sys.sleep(0.05)
  }
}


read_payload <- function(con) {
  len <- np_peek(con) # take only as much as is given
  msg <- rawToChar(readBin(con, "raw", n = len))
  t <- try(jsonlite::fromJSON(msg))
  if (inherits(t, "try-error")) browser()
  t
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
  `7` = "Error in remote function `%s`. Please consult the logs.", # unsafe error
  `8` = "Error in remote function `%s`: %s" # safe error
)
