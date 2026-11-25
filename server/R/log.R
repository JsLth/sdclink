set_log_path <- function(path, tee = FALSE) {
  log_appender(appender_tee(path), namespace = "sdclink_tee")
  log_appender(appender_file(path), namespace = "sdclink")
}


set_log_formatter <- function() {
  log_formatter(formatter_sprintf, namespace = "sdclink")
  log_formatter(formatter_sprintf, namespace = "sdclink_tee")
}


#' Logging
#' @description
#' Logs a message using the `"sdclink"` namespace.
#' 
#' @param msg A message to log.
#' @param ... Arguments passed to `[sprintf()]`.
#' @param level Log level. See `[logger::log_level()]`.
#' @param tee Whether to show log message in log file and console
#'   or in the console only. Defaults to log file only.
#' @returns Nothing.
#' @export
sdc_log <- function(msg, ..., level = INFO, tee = FALSE) {
  ns <- "sdclink"
  if (tee) {
    ns <- paste0(ns, "_tee")
  }
  log_level(level, msg, ..., namespace = ns)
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


log_params <- function(files, pipe, sddl, log_path, max_len, rate_limit, rate_window, tee = TRUE) {
  if (is.null(names(files)) || any(!nzchar(names(files)))) {
    stop("All files must be named.")
  }

  sdc_log("Running with the following parameters:")
  sdc_log("  Mounting the following files:")
  for (nm in names(files)) {
    sdc_log("    %s: %s", nm, files[[nm]])
  }

  if (inherits(sddl, "winpipe_sd")) {
    sddl <- winpipe::sd_build(sddl)
  }

  sdc_log("  Serving \\\\.\\pipe\\%s", pipe, tee = TRUE)
  sdc_log("  Security descriptor: %s", sddl)
  sdc_log("  Log path: %s", log_path %||% "none")
  sdc_log("  Maximum size: %s MB", max_len / 1024 / 1024, tee = TRUE)
  sdc_log("  Rate limit: %s requests / %s s", rate_limit, rate_window, tee = TRUE)
}


catch_log <- function(cond, type) {
  sdc_log(conditionMessage(cond))
  restart <- switch(type, message = "muffleMessage", warning = "muffleWarning")
  tryInvokeRestart(restart)
}