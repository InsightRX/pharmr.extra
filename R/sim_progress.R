#' Report a finished regimen of a multi-regimen simulation
#'
#' Prints e.g. `[2/21] q8w (1 min 5 s)`.
#'
#' @param index position of the regimen in the run.
#' @param total number of regimens in the run.
#' @param label regimen label.
#' @param started `proc.time()[["elapsed"]]` from before the regimen started.
#'
#' @returns `NULL`, invisibly. Called for its message.
#' @noRd
report_regimen_done <- function(index, total, label, started) {
  label <- as.character(label)
  duration <- format_duration(proc.time()[["elapsed"]] - started)
  cli::cli_alert_success("[{index}/{total}] {label} ({duration})")
  invisible(NULL)
}

#' Format a duration in seconds as e.g. `8 s`, `1 min 5 s` or `2 h 3 min`
#'
#' @param seconds duration in seconds.
#'
#' @returns character string.
#' @noRd
format_duration <- function(seconds) {
  if(seconds < 1) return("<1 s")
  seconds <- round(seconds)
  if(seconds < 60) return(paste(seconds, "s"))
  if(seconds < 3600) return(paste(seconds %/% 60, "min", seconds %% 60, "s"))
  minutes <- seconds %/% 60
  paste(minutes %/% 60, "h", minutes %% 60, "min")
}
