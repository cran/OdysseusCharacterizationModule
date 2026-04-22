
#' Get Feature Configurations
#'
#' @returns A list of feature configurations
#'
#'
#' @noRd
getFeatureConfigs <- function() {
  list(
    drugExposure = list(
      table = "drug_exposure",
      conceptIdCol = "drug_concept_id",
      dateCol = "drug_exposure_start_date",
      analysisName = "Drug exposure"
    ),
    drugEra = list(
      table = "drug_era",
      conceptIdCol = "drug_concept_id",
      dateCol = "drug_era_start_date",
      dateColEnd = "drug_era_end_date",
      analysisName = "Drug era"
    ),
    conditionOccurrence = list(
      table = "condition_occurrence",
      conceptIdCol = "condition_concept_id",
      dateCol = "condition_start_date",
      analysisName = "Condition occurrence"
    ),
    conditionEra = list(
      table = "condition_era",
      conceptIdCol = "condition_concept_id",
      dateCol = "condition_era_start_date",
      dateColEnd = "condition_era_end_date",
      analysisName = "Condition era"
    ),
    measurement = list(
      table = "measurement",
      conceptIdCol = "measurement_concept_id",
      dateCol = "measurement_date",
      analysisName = "Measurement"
    ),
    procedureOccurrence = list(
      table = "procedure_occurrence",
      conceptIdCol = "procedure_concept_id",
      dateCol = "procedure_date",
      analysisName = "Procedure occurrence"
    ),
    visits = list(
      table = "visit_occurrence",
      conceptIdCol = "visit_concept_id",
      dateCol = "visit_start_date",
      dateColEnd = "visit_end_date",
      analysisName = "Visit occurrence"
    ),
    observation = list(
      table = "observation",
      conceptIdCol = "observation_concept_id",
      dateCol = "observation_date",
      analysisName = "Observation"
    ),
    deviceExposure = list(
      table = "device_exposure",
      conceptIdCol = "device_concept_id",
      dateCol = "device_exposure_start_date",
      analysisName = "Device exposure"
    ),
    payerPlanPeriod = list(
      table = "payer_plan_period",
      conceptIdCol = "payer_concept_id",
      dateCol = "payer_plan_period_start_date",
      dateColEnd = "payer_plan_period_end_date",
      analysisName = "Payer plan period"
    ),
    cohortCovariate = list(
      table = "@cohort_covariate",
      dateCol = "cohort_start_date",
      dateColEnd = "cohort_end_date",
      analysisName = "Cohort covariate"
    )
  )
}

#' Check Whether ANSI Styling Is Available
#'
#' Determines whether the current session supports ANSI escape codes for
#' styled terminal output.
#'
#' The function first checks the package-specific option
#' \code{OdysseusCharacterizationModule.useAnsi}.
#' If the option is set, its logical value is returned directly.
#' Otherwise, styling is enabled when the session is interactive
#' (i.e., \code{\link{interactive}()} returns \code{TRUE}).
#'
#' @return A single logical value: \code{TRUE} if ANSI styling should be
#'   used, \code{FALSE} otherwise.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCharacterizationModule.useAnsi}}{Logical.
#'     When set, overrides the default behaviour.
#'     Set to \code{TRUE} to force ANSI output or \code{FALSE} to suppress it.}
#' }
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_style}}
#'
#' @keywords internal
#' @noRd
.ocm_can_style <- function() {

  opt <- getOption("OdysseusCharacterizationModule.useAnsi", NULL)
  if (!is.null(opt)) {
    return(isTRUE(opt))
  }

  interactive()
}
#' Check Whether Unicode Symbols Are Available
#'
#' Determines whether the current locale supports UTF-8 encoded Unicode
#' characters for use in console messages.
#'
#' The function first checks the package-specific option
#' \code{OdysseusCharacterizationModule.useUnicode}.
#' If the option is set, its logical value is returned directly.
#' Otherwise, the result of \code{\link{l10n_info}()[["UTF-8"]]} is used.
#'
#' @return A single logical value: \code{TRUE} if Unicode symbols should be
#'   used, \code{FALSE} otherwise.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCharacterizationModule.useUnicode}}{Logical.
#'     When set, overrides the default locale-based detection.
#'     Set to \code{TRUE} to force Unicode symbols or \code{FALSE} to use
#'     ASCII fallbacks.}
#' }
#'
#' @seealso \code{\link{.ocm_can_style}}, \code{\link{.ocm_symbols}}
#'
#' @keywords internal
#' @noRd
.ocm_can_unicode <- function() {
  opt <- getOption("OdysseusCharacterizationModule.useUnicode", NULL)
  if (!is.null(opt)) {
    return(isTRUE(opt))
  }

  l10n_info()[["UTF-8"]]
}


#' Apply ANSI Colour / Style Code to Text
#'
#' Wraps \code{text} in ANSI Select Graphic Rendition (SGR) escape sequences
#' when styling is available.
#' If \code{code} is \code{NULL} or the session does not support ANSI
#' (as determined by \code{\link{.ocm_can_style}}), the text is returned
#' unchanged.
#'
#' @param text Character string to style.
#' @param code Character string containing one or more ANSI SGR parameter
#'   codes (e.g., \code{"1;36"} for bold cyan, \code{"32"} for green).
#'   If \code{NULL}, no styling is applied.
#'
#' @return A character string, possibly wrapped in ANSI escape sequences.
#'
#' @details
#' The function emits the escape sequence
#' \code{\\033[<code>m<text>\\033[39m}, which sets the foreground colour
#' (and optionally weight) for \code{text} and then resets the foreground
#' colour to the terminal default.
#'
#' @seealso \code{\link{.ocm_can_style}}
#'
#' @keywords internal
#' @noRd
.ocm_style <- function(text, code = NULL) {
  if (is.null(code) || !.ocm_can_style()) {
    return(text)
  }

  paste0("\033[", code, "m", text, "\033[39m")
}


#' Get Console Symbol Set
#'
#' Returns a named list of symbols used as bullet-point prefixes in
#' console messages.
#' When the session supports Unicode (see \code{\link{.ocm_can_unicode}}),
#' typographic symbols are used; otherwise plain ASCII fallbacks are
#' returned.
#'
#' @return A named list with the following character elements:
#' \describe{
#'   \item{\code{start}}{Symbol for section / pipeline start
#'     (\code{"\u25b6"} or \code{">"}).}
#'   \item{\code{step}}{Symbol for an informational step
#'     (\code{"\u2022"} or \code{"-"}).}
#'   \item{\code{done}}{Symbol for a successfully completed step
#'     (\code{"\u2713"} or \code{"v"}).}
#'   \item{\code{skip}}{Symbol for a skipped step
#'     (\code{"\u25cb"} or \code{"o"}).}
#'   \item{\code{warn}}{Symbol for a warning (\code{"!"}).}
#' }
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_prefix}}
#'
#' @keywords internal
#' @noRd
.ocm_symbols <- function() {
  if (.ocm_can_unicode()) {
    list(start = "\u25b6", step = "\u2022", done = "\u2713", skip = "\u25cb", warn = "!")
  } else {
    list(start = ">", step = "-", done = "v", skip = "o", warn = "!")
  }
}


#' Build a Styled Message Prefix
#'
#' Constructs a prefix string consisting of an optional indentation,
#' a coloured symbol, and a trailing space.
#' The symbol and colour are determined by \code{level}.
#'
#' @param level Character string indicating the message severity.
#'   Must be one of \code{"start"}, \code{"step"}, \code{"done"},
#'   \code{"skip"}, or \code{"warn"}.
#' @param indent Non-negative integer specifying the indentation depth.
#'   Each unit adds two spaces of leading whitespace.
#'
#' @return A single character string suitable for prepending to a
#'   console message.
#'
#' @details
#' Colour codes applied per level (when ANSI is available):
#' \describe{
#'   \item{\code{start}}{Bold cyan (\code{"1;36"}).}
#'   \item{\code{step}}{Blue (\code{"34"}).}
#'   \item{\code{done}}{Green (\code{"32"}).}
#'   \item{\code{skip}}{Grey (\code{"90"}).}
#'   \item{\code{warn}}{Yellow (\code{"33"}).}
#' }
#'
#' @seealso \code{.ocm_symbols()}, \code{.ocm_style()},
#'   \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_prefix <- function(level = c("start", "step", "done", "skip", "warn"), indent = 0) {
  level <- match.arg(level)
  symbol <- .ocm_symbols()[[level]]
  symbol <- switch(level,
                   start = .ocm_style(symbol, "1;36"),
                   step = .ocm_style(symbol, "34"),
                   done = .ocm_style(symbol, "32"),
                   skip = .ocm_style(symbol, "90"),
                   warn = .ocm_style(symbol, "33"),
                   symbol
  )

  paste0(strrep("  ", indent), symbol, " ")
}


#' Emit a Styled Console Message
#'
#' Sends a message to the user via \code{\link{message}}, prefixed with a
#' level-appropriate symbol and optional indentation.
#' Messages are silenced when the option \code{OdysseusCharacterizationModule.quiet} is
#' \code{TRUE}.
#'
#' @param ... Character strings that are concatenated (with no separator)
#'   to form the message body.
#' @param level Character string indicating the message severity.
#'   Must be one of \code{"step"} (default), \code{"start"}, \code{"done"},
#'   \code{"skip"}, or \code{"warn"}.
#' @param indent Non-negative integer specifying the indentation depth.
#'   Each unit adds two spaces of leading whitespace.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCharacterizationModule.quiet}}{Logical.
#'     When \code{TRUE}, all messages emitted by this function are
#'     suppressed.
#'     Defaults to \code{FALSE}.}
#' }
#'
#' @seealso \code{\link{.ocm_prefix}}, \code{\link{.ocm_section}},
#'   \code{\link{.ocm_step}}, \code{\link{.ocm_done}},
#'   \code{\link{.ocm_skip}}
#'
#' @keywords internal
#' @noRd
.ocm_message <- function(..., level = c("step", "start", "done", "skip", "warn"), indent = 0) {
  level <- match.arg(level)

  if (isTRUE(getOption("OdysseusCharacterizationModule.quiet", FALSE))) {
    return(invisible(NULL))
  }

  message(.ocm_prefix(level = level, indent = indent), paste0(..., collapse = ""))
  invisible(NULL)
}


#' Create a Section Rule Line
#'
#' Builds a horizontal rule string with an embedded label, suitable for
#' visually separating sections in console output.
#' The total width is fixed at approximately 60 characters.
#'
#' @param label Character string to embed in the rule.
#'
#' @return A single character string of the form
#'   \code{"== <label> ====..."} (Unicode) or
#'   \code{"-- <label> ----..."} (ASCII).
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_section}}
#'
#' @keywords internal
#' @noRd
.ocm_rule <- function(label) {
  width <- max(1L, 56L - nchar(label, type = "width"))
  if (.ocm_can_unicode()) {
    paste0("== ", label, " ", strrep("=", width))
  } else {
    paste0("-- ", label, " ", strrep("-", width))
  }
}


#' Emit a Section Header Message
#'
#' Convenience wrapper that emits a section-level message consisting of a
#' horizontal rule with an embedded title.
#'
#' @param title Character string used as the section heading.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{.ocm_rule()}, \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_section <- function(title) {
  .ocm_message(.ocm_rule(title), level = "start")
}


#' Emit a Step-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"step"} level.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_step <- function(text, indent = 0) {
  .ocm_message(text, level = "step", indent = indent)
}


#' Emit a Done-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"done"} level, indicating successful completion.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{\link{.ocm_message}}
#'
#' @keywords internal
#' @noRd
.ocm_done <- function(text, indent = 0) {
  .ocm_message(text, level = "done", indent = indent)
}


#' Emit a Skip-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"skip"} level, indicating a step was bypassed.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{\link{.ocm_message}}
#'
#' @keywords internal
#' @noRd
.ocm_skip <- function(text, indent = 1) {
  .ocm_message(text, level = "skip", indent = indent)
}



