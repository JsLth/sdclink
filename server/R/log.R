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


log_client <- function(token) {
  sdc_log("Client connected.")

  if (!identical(token$user, token$sid)) {
    sdc_log("  Name:      %s", token$user)
  }

  sdc_log("  SID:       %s", token$sid)
  sdc_log("  Rights:    %s", ifelse(token$elevated, "elevated", "not elevated"))
  sdc_log("  Integrity: %s", token$integrity)
}