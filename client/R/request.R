sdc_is_alive <- function() {
  tryCatch(sdc_request("ping", list()), error = function(e) FALSE)
}


#' @import winpipe
#' @noRd
sdc_request <- function(method, data, pipe = "sdclink") {
  # client starts looking for five seconds
  # if no server is found, 
  client <- tryCatch(
    winpipe(pipe, open = "r+b", blocking = TRUE, timeout = 5),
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

  # If error is returned, convert it to a real errror
  if (identical(resp$type, "error")) {
    stop(
      sprintf("Linking service returned error: %s (code %s)", resp$code, resp$message),
      call. = FALSE
    )
  }

  resp$data
}
