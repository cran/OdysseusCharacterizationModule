#' Define analysis windows
#'
#' @param startDays Integer vector of start days relative to cohort start date.
#' @param endDays Integer vector of end days relative to cohort start date.
#' @param windowNames Optional character vector of names for each window.
#'
#' @return A list of `analysisWindow` objects.
#' @export
defineAnalysisWindows <- function(
    startDays = c(-365, -180, -30, 0, 1, 30, 180, 365),
    endDays = c(-1, -1, -1, 0, 30, 180, 365, 700),
    windowNames = NULL) {
  if (length(startDays) != length(endDays)) {
    stop("startDays and endDays must have the same length.", call. = FALSE)
  }

  if (!is.numeric(startDays) || !is.numeric(endDays)) {
    stop("startDays and endDays must be numeric.", call. = FALSE)
  }

  startDays <- as.integer(startDays)
  endDays <- as.integer(endDays)

  if (any(startDays > endDays)) {
    stop("Each startDay must be <= its corresponding endDay.", call. = FALSE)
  }

  if (is.null(windowNames)) {
    windowNames <- paste0(startDays, " to ", endDays)
  }

  if (!is.character(windowNames) || length(windowNames) != length(startDays)) {
    stop("windowNames must be a character vector of the same length as startDays.", call. = FALSE)
  }

  if (any(is.na(windowNames)) || any(nchar(trimws(windowNames)) == 0L)) {
    stop("windowNames must contain non-empty strings.", call. = FALSE)
  }

  windows <- pmap(list(startDays, endDays, windowNames), ~ structure(
    list(startDay = ..1, endDay = ..2, windowName = ..3),
    class = "analysisWindows"  ))
  windows
}
