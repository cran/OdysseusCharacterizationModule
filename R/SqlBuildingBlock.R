# ============================================================================
# SqlBuildingBlock.R — SQL template loading and rendering for singleNodeSpec
# ============================================================================


#' Load SQL Template Block
#'
#' Reads the parameterised SQL templates from
#' \code{inst/sql/sql_server/} and concatenates the domain-raw extraction
#' query with an optional aggregation step.
#'
#' @param aggregated Logical scalar. When \code{TRUE} (default), the
#'   aggregation SQL is appended after the raw extraction, producing a
#'   single combined template.
#'
#' @return A single character string with SqlRender-style
#'   \code{@@placeholder} tokens, ready for rendering via
#'   \code{\link{renderSpecSql}}.
#'
#' @noRd
.returnSqlBlock <- function(aggregated = TRUE) {
  rawSql <- SqlRender::readSql(
    system.file("sql", "sql_server", "domainRaw.sql",
                package = "OdysseusCharacterizationModule",
                mustWork = TRUE)
  )

  # Remove trailing whitespace and semicolons to avoid double-;
  rawSql <- sub("[;\\s]+$", "", rawSql)

  if (isTRUE(aggregated)) {
    aggSql <- SqlRender::readSql(
      system.file("sql", "sql_server", "aggregation.sql",
                  package = "OdysseusCharacterizationModule",
                  mustWork = TRUE)
    )
    aggSql <- sub("[;\\s]+$", "", aggSql)
    paste(rawSql, aggSql, sep = "\n;\n")
  } else {
    rawSql
  }
}


#' Load Cohort Covariate SQL Template
#'
#' Reads the standalone cohort covariate SQL template from
#' \code{inst/sql/sql_server/cohortCovariate.sql}. This template
#' produces a single aggregated row per cohort feature per window.
#'
#' @return A single character string with SqlRender-style placeholders.
#' @noRd
.returnCohortCovariateSqlBlock <- function() {
  SqlRender::readSql(
    system.file("sql", "sql_server", "cohortCovariate.sql",
                package = "OdysseusCharacterizationModule",
                mustWork = TRUE)
  )
}


#' Render a Single-Node SQL Specification
#'
#' Takes a \code{singleNodeSpec} object whose \code{sql} field contains
#' a parameterised SQL template and resolves every \code{@@placeholder}
#' using the spec's own fields.
#'
#' @param spec A \code{singleNodeSpec} object as produced by
#'   \code{\link{singleNodeSetting}}.
#' @param targetDialect Character string (optional).
#'   When supplied, the rendered SQL is additionally translated to the
#'   target DBMS dialect via \code{\link[SqlRender]{translate}}.
#'   Common values: \code{"postgresql"}, \code{"redshift"},
#'   \code{"oracle"}, \code{"bigquery"}, \code{"spark"}.
#'   Default \code{NULL} returns SQL Server syntax.
#' @param tempEmulationSchema Character string or \code{NULL}.
#'   Passed to \code{\link[SqlRender]{translate}} for platforms that
#'   emulate temp tables (Oracle, BigQuery).
#'
#' @return A single character string of executable SQL.
#'
#' @export
renderSpecSql <- function(spec,
                          targetDialect = NULL,
                          tempEmulationSchema = NULL) {
  if (!inherits(spec, "singleNodeSpec")) {
    stop("`spec` must be a 'singleNodeSpec' object.", call. = FALSE)
  }

  if (is.null(spec$sql) || !nzchar(spec$sql)) {
    stop(
      "spec$sql is empty.  Was the spec built with an unimplemented ",
      "`.returnSqlBlock()`?",
      call. = FALSE
    )
  }

  params <- list(
    sql                        = spec$sql,
    cohort_database_schema     = spec$cohortDatabaseSchema,
    cohort_table               = spec$cohortTable,
    table_database_schema      = spec$tableDatabaseSchema,
    table                      = spec$domainTable,
    concept_id_col             = spec$conceptIdCol,
    date_col                   = spec$dateCol,
    date_end_col               = if (!is.null(spec$dateColEnd)) spec$dateColEnd else "",
    person_id_col              = spec$personIdCol,
    start_day                  = spec$startDay,
    end_day                    = spec$endDay,
    analysis_id                = spec$analysisId,
    cohort_id                  = spec$cohortId,
    overlap_clause             = spec$overlap,
    concept_set                = spec$conceptSet,
    atc                        = spec$atc,
    drug_atc_class              = if (isTRUE(spec$atc)) .atcLevelToClassId(spec$atcLevels) else "",
    row_id_field               = if (!is.null(spec$rowIdField)) spec$rowIdField else "subject_id",
    binary_mode                = identical(spec$type, "binary"),
    feature_cohort_id          = if (!is.null(spec$featureCohortId)) spec$featureCohortId else 0L,
    feature_cohort_name        = if (!is.null(spec$featureCohortName)) spec$featureCohortName else "",
    warnOnMissingParameters    = FALSE
  )

  # vocabulary_database_schema needed for aggregation and inline ATC joins
  if (isTRUE(spec$aggregated) || isTRUE(spec$atc)) {
    params$vocabulary_database_schema <- spec$vocabularyDatabaseSchema
  }

  rendered <- suppressWarnings(do.call(SqlRender::render, params))

  if (!is.null(targetDialect)) {
    rendered <- SqlRender::translate(
      sql                  = rendered,
      targetDialect        = targetDialect,
      tempEmulationSchema  = tempEmulationSchema
    )
  }

  rendered
}


#' Render SQL for All Specs in a singleNodeSettingList
#'
#' Convenience wrapper that calls \code{\link{renderSpecSql}} on every
#' element of a \code{singleNodeSettingList}.
#'
#' @param specs A \code{singleNodeSettingList} object.
#' @param targetDialect Character or \code{NULL}. Passed to
#'   \code{\link{renderSpecSql}}.
#' @param tempEmulationSchema Character or \code{NULL}. Passed to
#'   \code{\link{renderSpecSql}}.
#'
#' @return A named character vector of rendered SQL statements, one per
#'   spec.  Names are the analysis IDs (as character).
#'
#' @export
renderAllSpecSql <- function(specs,
                             targetDialect = NULL,
                             tempEmulationSchema = NULL) {
  if (!inherits(specs, "singleNodeSettingList")) {
    stop("`specs` must be a 'singleNodeSettingList' object.", call. = FALSE)
  }

  rendered <- map_chr(specs, ~ renderSpecSql(.x,
                    targetDialect = targetDialect,
                    tempEmulationSchema = tempEmulationSchema)
  )

  names(rendered) <- map_chr(specs, ~ as.character(.x$analysisId))
  rendered
}


#' Convert ATC Level to OMOP concept_class_id
#' @param atcLevel Integer (1--5).
#' @return Character, e.g. "ATC 5th".
#' @noRd
.atcLevelToClassId <- function(atcLevel) {
  paste0("ATC ", switch(
    as.character(atcLevel),
    "1" = "1st", "2" = "2nd", "3" = "3rd", "4" = "4th", "5" = "5th"
  ))
}
