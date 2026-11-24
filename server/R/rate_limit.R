rate_state <- new.env(parent = emptyenv())

rate_limit_exceeded <- function(identity, limit, window, now = as.numeric(Sys.time())) {
  identity <- as.character(identity)[1]
  requests <- get0(identity, envir = rate_state, ifnotfound = numeric())
  requests <- requests[requests > now - window]

  if (length(requests) >= limit) {
    assign(identity, requests, envir = rate_state)
    return(TRUE)
  }

  assign(identity, c(requests, now), envir = rate_state)
  FALSE
}