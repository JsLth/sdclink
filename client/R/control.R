#' Start or stop the linking service
#'
#' `sdclink_start()` asks Windows to run the scheduled task that hosts the
#' sdclink server and waits until the server answers. `sdclink_stop()` ends
#' that task and waits until the server's pipe is gone. The task must have been
#' registered beforehand.
#'
#' @param task Name of the scheduled task.
#' @param timeout Seconds to wait for the server to come up or go down.
#'
#' @returns `TRUE`, invisibly.
#' @export
sdclink_start <- function(task = "sdclink-server", timeout = 30) {
  if (sdclink_alive()) return(invisible(TRUE))

  run_schtasks(c("/run", "/tn", task), "start")

  if (!wait_for(sdclink_alive, timeout)) {
    stop(
      "The linking service did not respond within ", timeout,
      " seconds. Please notify the staff.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


#' @rdname sdclink_start
#' @export
sdclink_stop <- function(task = "sdclink-server", timeout = 30) {
  if (!np_exists("sdclink")) return(invisible(TRUE))

  run_schtasks(c("/end", "/tn", task), "stop")
  kill_server(task)

  if (!wait_for(function() !np_exists("sdclink"), timeout)) {
    stop(
      "The linking service did not stop within ", timeout,
      " seconds. Please notify the staff.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


#' @describeIn sdclink_start `sdclink_status()` reports the scheduled task's
#' state (for example "Ready" or "Running"), the time of its last run and its
#' last result (0 means success). Returns `NULL` if the task is not registered.
#' @export
sdclink_status <- function(task = getOption("sdclink.task", "sdclink-server")) {
  if (.Platform$OS.type != "windows") {
    stop("sdclink is only supported on Windows.", call. = FALSE)
  }

  t <- gsub("'", "''", task, fixed = TRUE)
  cmd <- sprintf(
    paste0(
      "$ErrorActionPreference = 'Stop'; ",
      "$t = Get-ScheduledTask -TaskName '%s'; ",
      "$i = Get-ScheduledTaskInfo -TaskName '%s'; ",
      "'{0}|{1}|{2}' -f $t.State, $i.LastTaskResult, $i.LastRunTime.ToString('s')"
    ),
    t, t
  )
  out <- suppressWarnings(system2(
    "powershell",
    c("-NoProfile", "-Command", shQuote(cmd)),
    stdout = TRUE, stderr = TRUE
  ))
  if (!is.null(attr(out, "status"))) return(NULL)

  parts <- strsplit(out[length(out)], "|", fixed = TRUE)[[1]]
  list(
    state = parts[1],
    last_result = as.integer(parts[2]),
    last_run = as.POSIXct(parts[3], format = "%Y-%m-%dT%H:%M:%S")
  )
}


# `sdc_is_alive()` returns the ping result on success, which may not be TRUE
sdclink_alive <- function() {
  !isFALSE(sdc_is_alive())
}


run_schtasks <- function(args, action) {
  if (.Platform$OS.type != "windows") {
    stop("sdclink is only supported on Windows.", call. = FALSE)
  }

  out <- suppressWarnings(system2("schtasks", args, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L

  if (status != 0L) {
    stop(
      sprintf(
        "Could not %s the linking service (schtasks exit code %s):\n%s\nPlease notify the staff.",
        action, status, paste(out, collapse = "\n")
      ),
      call. = FALSE
    )
  }
  invisible(out)
}


kill_server <- function(task) {
  task <- gsub("'", "''", task, fixed = TRUE)
  cmd <- sprintf(
    paste0(
      "$task = Get-ScheduledTask -TaskName '%s'; ",
      "$script = [regex]::Match($task.Actions[0].Arguments, '(?i)\"([^\"]+\\.R)\"').Groups[1].Value; ",
      "if ($script) { ",
      "Get-CimInstance Win32_Process -Filter \"Name = 'Rscript.exe'\" | ",
      "Where-Object { $_.CommandLine -and $_.CommandLine.IndexOf($script, [System.StringComparison]::OrdinalIgnoreCase) -ge 0 } | ",
      "ForEach-Object { Stop-Process -Id $_.ProcessId -Force } }"
    ),
    task
  )
  suppressWarnings(system2(
    "powershell",
    c("-NoProfile", "-Command", shQuote(cmd)),
    stdout = TRUE, stderr = TRUE
  ))
  invisible(NULL)
}


wait_for <- function(condition, timeout) {
  deadline <- Sys.time() + timeout
  repeat {
    if (condition()) return(TRUE)
    if (Sys.time() >= deadline) return(FALSE)
    Sys.sleep(0.1)
  }
}
