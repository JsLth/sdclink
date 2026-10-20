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


#' Read a user request from a named pipe.
#' @param h Named pipe handle.
#' @returns Named list giving the transfered user request.
read_request <- function(h, max_len = 10000000L) {
  p <- np_read(h, 4L)
  len <- sum(as.integer(p) * 2 ^ c(24, 16, 8, 0))

  if (len > max_len) {
    stop(sprintf("User request exceeds maximum of %d bytes", max_len))
  }

  jsonlite::fromJSON(rawToChar(np_read(h, len)), simplifyVector = TRUE)
}


#' Writes the response to a user request to a named pipe.
#' @param h Named pipe handle.
#' @param res Linking result.
#' @returns Nothing.
write_response <- function(h, res) {
  payload <- charToRaw(jsonlite::toJSON(res, auto_unbox = TRUE))
  header <- writeBin(
    as.integer(length(data)),
    raw(),
    size = 4L,
    endian = "big"
  )

  np_write(h, c(header, payload))
}


#' Retrieves user name of the requesting client.
#' @param h Named pipe handle.
#' @returns User name of the requesting user.
get_client <- function(h) {
  np_impersonate(h)
  tryCatch(np_get_username(), finally = np_revert())
}


#' Cleans up after a named pipe handle by disconnecting
#' and closing it.
#' @param h Named pipe handle.
#' @returns Nothing.
np_finalize <- function(h) {
  np_disconnect(h)
  np_close(h)
}


link <- function()


#' Reads linking request from a named pipe, processes the request
#' and sends the result back to the named pipe for the client to
#' read.
#' 
#' Once called, awaits requests until interrupted.
#' 
#' @param pipe Name of a named pipe. Defaults to `\\.\pipe\linkd`.
#' @param sddl Windows Security Descriptor specifying who can access the pipe.
#' Defaults to read-write for users and full access to admins.
#' @param max_len Maximum length of the request. If the request is larger, it
#' is rejected.
#' @returns Nothing.
serve <- function(pipe = "\\\\.\\pipe\\linkd", sddl = SDDL, max_len = 10000000L) {
  repeat {
    h <- np_create(pipe, sddl)

    tryCatch(
      {
        np_connect(h)
        request <- read_request(h, max_len = max_len)
        user <- get_client(h)

        res <- tryCatch(
          link(request),
          error = function(e) {
            log_error(paste("Request failed:", conditionMessage(e)))
            list(error = conditionMessage(e))
          }
        )

        np_flush()
      },

      finally = np_finalize(h)
    )
  }

  invisible(NULL)
}