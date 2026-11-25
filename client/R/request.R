supported_types <- c("ags", "nuts")


#' Is sdclink running?
#' 
#' @description
#' Sends a ping to `sdclink` to see if it is running.
#' 
#' @returns `TRUE` if running, `FALSE` if not.
#' @export
#' 
#' @examples
#' \dontrun{
#' sdclink_start()
#' sdc_is_alive()}
sdc_is_alive <- function() {
  if (!np_exists("sdclink")) return(FALSE)
  tryCatch(sdc_request("ping", list()), error = function(e) FALSE)
}


#' Link context data
#' 
#' @description
#' Given a SUF and a context dataset, links them using
#' a given identifier.
#' 
#' @param survey A survey dataset from a Scientific Use File.
#'   It should contain at least the PID to link by.
#' @param context A context dataset to link to `survey`.
#'   It should contain exactly one identifier to link by.
#' @param by A named character vector giving the keys to link by.
#'   The name of the vector is the key of `survey` and the
#'   value is the key of `context`, e.g. `c("pid" = "ags")` to
#'   link by `"pid"` in `survey` and `"ags"` in `context`.
#' @param type The type of key variable in `context`. This has
#'   to be an identifier included in the survey. By default, it
#'   is `"ags"` (German municipal key).
#' 
#' @returns The linked dataset with all sensitive identifiers
#'   removed.
#' @export
sdc_link <- function(survey, context, by, type = "ags") {
  match.arg(type, supported_types)
  by_x = names(by)[1] %||% by[1]
  by_y = by[1]

  if (!by_x %in% names(survey)) {
    stop("The column in `by` must be present in `survey`.")
  }

  if (!by_y %in% names(context)) {
    stop("The column in `by` must be present in `context`.")
  }

  survey <- survey[c(by_x, setdiff(names(survey), by_x))]
  context <- context[c(by_y, setdiff(names(context), by_y))]
  names(survey)[1] <- "pid"
  names(context)[1] <- type

  sdc_request("link", data = list(survey = survey, context = context))
}


#' Send a request to `sdclink`
#' 
#' @description
#' Sends a generic request to `sdclink`. This is the basis for
#' [`sdc_link()`].
#' 
#' @param method Method to invoke. The method must be registered
#'   on the server side.
#' @param data A payload to send to the server. Must be serializable
#'   by \code{\link[jsonlite]{write_json}}.
#' @returns The server's response.
#' @export
#' @import winpipe
sdc_request <- function(method, data) {
  # client starts looking for five seconds
  # if no server is found, 
  client <- tryCatch(
    winpipe("sdclink", open = "r+b", blocking = TRUE, timeout = 5),
    error = function(e) {
      msg <- conditionMessage(e)
      if (startsWith(msg, "Timed out")) {
        stop(
          "Could not connect to the linking service. Please notify the staff.",
          call. = FALSE
        )
      }
    }
  )
  on.exit(close(client))

  # Prepare and send payload
  req <- list(fun = method, data = data)
  jsonlite::write_json(req, client)
  flush(client)

  # Wait for response
  while (np_connected(client) && np_peek(client, warn = FALSE) == 0) {
    Sys.sleep(0.1)
  }

  # Read response
  resp <- tryCatch({
    resp <- readBin(client, "raw", n = np_peek(client))
    jsonlite::fromJSON(rawToChar(resp))
  }, error = function(e) {
    stop("Linking service returned a bad response. Please notify the staff.")
  })

  if (!is.null(resp$warnings)) {
    warning(sprintf(
      "Linking service signaled the following warnings:\n%s",
      paste(paste("-", resp$warnings), collapse = "\n")
    ))
  }

  # If error is returned, convert it to a real errror
  if (identical(resp$type, "error")) {
    stop(
      sprintf("Linking service returned error: %s (code %s)", resp$message, resp$code),
      call. = FALSE
    )
  }

  resp$data
}
