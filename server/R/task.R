#' Register, check and remove the server's scheduled task
#'
#' `register_task()` creates a Windows scheduled task that runs an R script file in a
#' background `Rscript` process. By default the task has no trigger and is
#' started on demand, for example by the client's `sdclink_start()`. It runs as
#' the user calling `register_task()`.
#'
#' @param script Path to an R script to register.
#' @param dir Working directory of the task. Defaults to the current working
#' directory.
#' @param stderr Optional path of a file that receives the task's standard
#' error, for debugging failures that happen before the script can log, such as
#' a missing package. Relative paths are resolved against `dir`. If set, the
#' task runs Rscript through `cmd.exe` and appends to the file.
#' @param task Name of the scheduled task.
#' @param trigger When to start the task automatically: `"none"` (on demand
#' only), `"logon"` or `"startup"`.
#' @param rscript Path to `Rscript.exe`. Defaults to the `x64` binary of the R
#' installation in use. The launcher in `bin/` starts the real process as a
#' child, which the scheduler cannot stop, so the `x64` binary is used directly.
#' @param hidden If `TRUE`, the task runs non-interactively ("run whether user
#' is logged on or not", without storing a password), so no console window
#' opens. Defaults to `TRUE` if the user token is elevated, otherwise `FALSE`.
#' @param task_sddl Security descriptor of the task, controlling who may run it.
#' Defaults to full access for administrators and SYSTEM and read/execute for
#' users.
#'
#' @returns `register_task()` returns `TRUE` if a new task was registered or `FALSE`
#' if an old task already exists that cannot be overwritten. `task_exists()` returns
#' a logical. `unregister_task()` returns `TRUE` invisibly if a task was
#' removed and `FALSE` if there was none.
#' @export
register_task <- function(script,
                          dir = getwd(),
                          stderr = "sdclink_error.log",
                          task = "sdclink-server",
                          trigger = c("none", "logon", "startup"),
                          rscript = default_rscript(),
                          hidden = is_admin(),
                          task_sddl = default_task_security()) {
  if (task_exists(task)) {
    warning(
      sprintf("Task %s already exists. Unregister it first, then try again.", dQuote(task, q = FALSE)),
      call. = FALSE
    )
    return(invisible(FALSE))
  }
  
  trigger <- match.arg(trigger)
  task_sddl <- format(task_sddl)

  if (!file.exists(rscript)) {
    stop("Rscript not found at '", rscript, "'.", call. = FALSE)
  }
  dir <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  script <- normalizePath(abs_path(script, dir), winslash = "/", mustWork = TRUE)

  if (!is.null(stderr)) {
    stderr <- file.path(
      normalizePath(dirname(abs_path(stderr, dir)), winslash = "/", mustWork = TRUE),
      basename(stderr)
    )
  }

  if (is.null(stderr)) {
    exe <- rscript
    arguments <- shQuote(script)
  } else {
    exe <- "cmd.exe"
    arguments <- sprintf('/s /c ""%s" "%s" 2>> "%s""', rscript, script, stderr)
  }

  trigger_line <- switch(
    trigger,
    none = "$trigger = @{}",
    logon = "$trigger = @{ Trigger = New-ScheduledTaskTrigger -AtLogOn }",
    startup = "$trigger = @{ Trigger = New-ScheduledTaskTrigger -AtStartup }"
  )

  run_powershell(c(
    sprintf(
      "$action = New-ScheduledTaskAction -Execute %s -Argument %s -WorkingDirectory %s",
      ps_quote(exe),
      ps_quote(arguments),
      ps_quote(dir)
    ),
    trigger_line,
    if (hidden) {
      paste(
        "$principal = New-ScheduledTaskPrincipal",
        "-UserId ([Security.Principal.WindowsIdentity]::GetCurrent().Name)",
        "-LogonType S4U"
      )
    } else {
      "$principal = New-ScheduledTaskPrincipal -UserId ([Security.Principal.WindowsIdentity]::GetCurrent().Name) -LogonType Interactive"
    },
    paste(
      "$settings = New-ScheduledTaskSettingsSet -MultipleInstances IgnoreNew",
      "-ExecutionTimeLimit ([TimeSpan]::Zero) -RestartCount 3",
      "-RestartInterval (New-TimeSpan -Minutes 1)"
    ),
    sprintf(
      "Register-ScheduledTask -TaskName %s -Action $action @trigger -Settings $settings -Principal $principal -Force | Out-Null",
      ps_quote(task)
    ),
    "$svc = New-Object -ComObject Schedule.Service; $svc.Connect()",
    sprintf(
      "$svc.GetFolder('\\').GetTask(%s).SetSecurityDescriptor(%s, 0)",
      ps_quote(task), ps_quote(task_sddl)
    )
  ))

  invisible(TRUE)
}


#' @rdname register_task
#' @export
task_exists <- function(task = "sdclink-server") {
  status <- attr(
    suppressWarnings(system2("schtasks", c("/query", "/tn", task), stdout = TRUE, stderr = TRUE)),
    "status"
  )
  is.null(status) || status == 0L
}


#' @rdname register_task
#' @export
unregister_task <- function(task = "sdclink-server") {
  if (!task_exists(task)) return(invisible(FALSE))

  # Stop a running instance first
  suppressWarnings(system2("schtasks", c("/end", "/tn", task), stdout = TRUE, stderr = TRUE))

  out <- suppressWarnings(
    system2("schtasks", c("/delete", "/tn", task, "/f"), stdout = TRUE, stderr = TRUE)
  )
  status <- attr(out, "status"); if (is.null(status)) status <- 0L
  if (status != 0L) {
    stop("Could not remove task '", task, "':\n", paste(out, collapse = "\n"), call. = FALSE)
  }
  invisible(TRUE)
}


default_rscript <- function() {
  x64 <- file.path(R.home("bin"), "x64", "Rscript.exe")
  if (file.exists(x64)) x64 else file.path(R.home("bin"), "Rscript.exe")
}


check_windows <- function() {
  if (.Platform$OS.type != "windows") {
    stop("Scheduled tasks are only supported on Windows.", call. = FALSE)
  }
}


abs_path <- function(path, dir) {
  if (grepl("^([A-Za-z]:|[/\\\\])", path)) path else file.path(dir, path)
}


ps_quote <- function(x) {
  paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
}


run_powershell <- function(lines) {
  script <- tempfile(fileext = ".ps1")
  on.exit(unlink(script))
  writeLines(c("$ErrorActionPreference = 'Stop'", lines), script)

  out <- suppressWarnings(system2(
    "powershell",
    c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(script)),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status"); if (is.null(status)) status <- 0L
  if (status != 0L) {
    stop(
      "Could not register the task (PowerShell exit code ", status, "):\n",
      paste(out, collapse = "\n"),
      if (any(grepl("Access is denied", out))) {
        paste0(
          "\nThis usually means R is not running as administrator, which ",
          "`hidden = TRUE` requires. Restart R as administrator, or use ",
          "`hidden = FALSE`."
        )
      },
      call. = FALSE
    )
  }
  invisible(out)
}


is_admin <- function() {
  isTRUE(np_token_info()$elevated)
}