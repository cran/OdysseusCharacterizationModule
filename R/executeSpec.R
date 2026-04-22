# ============================================================================
# executeSpec.R — Execute singleNodeSpec SQL against a database
# ============================================================================


#' Execute a Single Analysis Specification
#'
#' Renders the SQL for a \code{singleNodeSpec} object, translates it to
#' the target DBMS dialect, executes it against an open
#' \code{\link[DatabaseConnector]{connect}} connection, and returns the
#' result set as a \code{data.frame}.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param spec A \code{singleNodeSpec} object as returned by
#'   \code{\link{singleNodeSetting}}.
#' @param targetDialect Character string. The target DBMS dialect for SQL
#'   translation (e.g., \code{"postgresql"}, \code{"redshift"},
#'   \code{"sql server"}, \code{"oracle"}, \code{"spark"}).
#'   Defaults to the dialect stored on the connection via
#'   \code{\link[DatabaseConnector]{dbms}}.
#' @param tempEmulationSchema Character string or \code{NULL}.
#'   Schema used for temporary-table emulation on platforms that do not
#'   natively support temp tables (e.g., Oracle, BigQuery).
#'   Passed through to \code{\link[SqlRender]{translate}} and
#'   \code{\link[DatabaseConnector]{executeSql}} /
#'   \code{\link[DatabaseConnector]{querySql}}.
#'
#' @return For aggregated specs: a \code{data.frame} with columns
#'   \code{cohort_definition_id}, \code{covariate_id},
#'   \code{covariate_name}, \code{concept_id}, \code{analysis_id},
#'   \code{sum_value}, \code{mean_value}.
#'   For non-aggregated specs: a \code{data.frame} with the raw
#'   patient-level rows inserted into \code{#domain_raw_results}.
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item Renders all \code{@@placeholder} tokens via
#'     \code{\link{renderSpecSql}}.
#'   \item Splits the rendered SQL into individual statements.
#'   \item For aggregated specs, executes the INSERT statement(s) via
#'     \code{\link[DatabaseConnector]{executeSql}}, then runs the final
#'     SELECT (aggregation) via
#'     \code{\link[DatabaseConnector]{querySql}}.
#'   \item For non-aggregated specs, executes all statements via
#'     \code{\link[DatabaseConnector]{executeSql}}, then queries the
#'     temp table for rows matching the current \code{analysis_id}.
#' }
#'
#' @seealso
#' \code{\link{executeSpecs}} for batch execution of multiple specs,
#' \code{\link{renderSpecSql}} for SQL rendering,
#' \code{\link{singleNodeSetting}} for creating specs.
#'
#' @examples
#' \dontrun{
#' conn <- DatabaseConnector::connect(dbms = "postgresql",
#'                                    server = "localhost/ohdsi",
#'                                    user = "user", password = "pass")
#'
#' result <- executeSpec(conn, specs[[1]])
#' head(result)
#'
#' DatabaseConnector::disconnect(conn)
#' }
#'
#' @export
executeSpec <- function(connection,
                        spec,
                        targetDialect = NULL,
                        tempEmulationSchema = NULL) {

  # ---- Input validation ----
  if (is.null(connection) || !inherits(connection, "DatabaseConnectorConnection")) {
    stop("`connection` must be a DatabaseConnector connection object.", call. = FALSE)
  }

  if (!inherits(spec, "singleNodeSpec")) {
    stop("`spec` must be a 'singleNodeSpec' object.", call. = FALSE)
  }

  if (is.null(targetDialect)) {
    targetDialect <- DatabaseConnector::dbms(connection)
  }

  # ---- Create concept set temp table if needed ----
  if (isTRUE(spec$conceptSet) && length(spec$conceptSetItems) > 0L) {
    csExpr <- list(items = spec$conceptSetItems)
    csName <- spec$conceptSetName %||% "concept_set"
    csQuery <- buildConceptSetQuery(
      conceptSetExpression     = csExpr,
      conceptSetName           = csName,
      vocabularyDatabaseSchema = spec$vocabularyDatabaseSchema
    )
    createConceptSetTempTable(
      connection               = connection,
      csQueries                = stats::setNames(list(csQuery), csName),
      vocabularyDatabaseSchema = spec$vocabularyDatabaseSchema,
      tempTableName            = "#concept_sets_c",
      tempEmulationSchema      = tempEmulationSchema
    )
  }

  # ---- Render SQL ----
  renderedSql <- renderSpecSql(
    spec              = spec,
    targetDialect     = targetDialect,
    tempEmulationSchema = tempEmulationSchema
  )

  # ---- Split into statements ----
  statements <- SqlRender::splitSql(renderedSql)
  statements <- statements[nzchar(trimws(statements))]

  if (length(statements) == 0L) {
    stop("Rendered SQL produced no executable statements.", call. = FALSE)
  }

  .ocm_step(
    sprintf("Executing spec %d: %s", spec$analysisId, spec$analysisName)
  )

  if (isTRUE(spec$aggregated)) {
    # Aggregated: non-SELECT statements are DDL/DML, last SELECT is the query
    lastStmt <- statements[length(statements)]
    isLastSelect <- grepl("^\\s*SELECT\\b", lastStmt, ignore.case = TRUE)

    if (isLastSelect && length(statements) == 1L) {
      # Single SELECT (e.g., cohort covariate) — query directly
      result <- DatabaseConnector::querySql(
        connection          = connection,
        sql                 = lastStmt
      )
    } else if (isLastSelect && length(statements) > 1L) {
      # Execute all but last (the INSERT into temp + aggregation body)
      dmlStatements <- statements[-length(statements)]
      dmlSql <- paste(dmlStatements, collapse = ";\n")
      DatabaseConnector::executeSql(
        connection          = connection,
        sql                 = dmlSql,
        progressBar         = FALSE,
        reportOverallTime   = FALSE
      )

      # Query the aggregation SELECT
      result <- DatabaseConnector::querySql(
        connection          = connection,
        sql                 = lastStmt
      )
    } else {
      # All DML — run everything then query the temp table
      DatabaseConnector::executeSql(
        connection          = connection,
        sql                 = renderedSql,
        progressBar         = FALSE,
        reportOverallTime   = FALSE
      )
      fallbackSql <- SqlRender::translate(
        sprintf("SELECT * FROM #domain_raw_results WHERE analysis_id = %d",
                spec$analysisId),
        targetDialect       = targetDialect,
        tempEmulationSchema = tempEmulationSchema
      )
      result <- DatabaseConnector::querySql(
        connection = connection,
        sql        = fallbackSql
      )
    }
  } else {
    # Non-aggregated: execute all, then read from temp table
    DatabaseConnector::executeSql(
      connection          = connection,
      sql                 = renderedSql,
      progressBar         = FALSE,
      reportOverallTime   = FALSE
    )
    rawQuerySql <- SqlRender::translate(
      sprintf("SELECT * FROM #domain_raw_results WHERE analysis_id = %d",
              spec$analysisId),
      targetDialect       = targetDialect,
      tempEmulationSchema = tempEmulationSchema
    )
    result <- DatabaseConnector::querySql(
      connection = connection,
      sql        = rawQuerySql
    )
  }

  .ocm_done(
    sprintf("  %d rows returned", nrow(result)),
    indent = 1
  )

  result
}


#' Execute Multiple Analysis Specifications
#'
#' Iterates over a \code{singleNodeSettingList} and executes each spec
#' sequentially against the database. All specs share the same
#' \code{#domain_raw_results} temp table across executions.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param specs A \code{singleNodeSettingList} object as returned by
#'   \code{\link{singleNodeSetting}}.
#' @param targetDialect Character string or \code{NULL}.
#'   Target DBMS dialect. Defaults to the dialect on the connection.
#' @param tempEmulationSchema Character string or \code{NULL}.
#'   Schema for temp-table emulation.
#' @param stopOnError Logical. If \code{TRUE} (default), execution stops
#'   on the first error. If \code{FALSE}, errors are captured and
#'   reported in the output, and execution continues with the next spec.
#'
#' @param cleanTempTables Logical. If \code{TRUE}, attempts to drop the
#'
#' @return A named list of \code{data.frame} objects, one per spec.
#'   Names are the analysis IDs (as character strings).
#'   When \code{stopOnError = FALSE}, failed specs produce a
#'   \code{data.frame} with zero rows and an \code{"error"} attribute
#'   containing the error message.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Logs a summary header.
#'   \item Calls \code{\link{executeSpec}} for each spec in order.
#'   \item Drops the shared \code{#domain_raw_results} temp table after
#'     all specs have been executed (cleanup).
#'   \item Returns all results as a named list.
#' }
#'
#' @seealso
#' \code{\link{executeSpec}} for single-spec execution,
#' \code{\link{singleNodeSetting}} for creating specs.
#'
#' @examples
#' \dontrun{
#' conn <- DatabaseConnector::connect(dbms = "postgresql",
#'                                    server = "localhost/ohdsi",
#'                                    user = "user", password = "pass")
#'
#' results <- executeSpecs(conn, specs)
#' lapply(results, head)
#'
#' DatabaseConnector::disconnect(conn)
#' }
#'
#' @export
executeSpecs <- function(connection,
                         specs,
                         targetDialect = NULL,
                         tempEmulationSchema = NULL,
                         cleanTempTables = FALSE,
                         stopOnError = TRUE) {

  # ---- Input validation ----
  if (is.null(connection) || !inherits(connection, "DatabaseConnectorConnection")) {
    stop("`connection` must be a DatabaseConnector connection object.", call. = FALSE)
  }

  if (!inherits(specs, "singleNodeSettingList")) {
    stop("`specs` must be a 'singleNodeSettingList' object.", call. = FALSE)
  }

  checkmate::assertLogical(stopOnError, len = 1L, any.missing = FALSE)

  if (is.null(targetDialect)) {
    targetDialect <- DatabaseConnector::dbms(connection)
  }

  nSpecs <- length(specs)
  .ocm_section(sprintf("Executing %d analysis spec(s)", nSpecs))

  results <- vector("list", nSpecs)
  names(results) <- vapply(specs, function(s) as.character(s$analysisId), character(1L))

  succeeded <- 0L
  failed <- 0L

  for (i in seq_len(nSpecs)) {
    s <- specs[[i]]
    specId <- as.character(s$analysisId)

    if (isTRUE(stopOnError)) {
      results[[i]] <- executeSpec(
        connection          = connection,
        spec                = s,
        targetDialect       = targetDialect,
        tempEmulationSchema = tempEmulationSchema
      )
      succeeded <- succeeded + 1L
    } else {
      tryCatch({
        results[[i]] <- executeSpec(
          connection          = connection,
          spec                = s,
          targetDialect       = targetDialect,
          tempEmulationSchema = tempEmulationSchema
        )
        succeeded <- succeeded + 1L
      }, error = function(e) {
        failed <<- failed + 1L
        .ocm_message(
          sprintf("Spec %s failed: %s", specId, conditionMessage(e)),
          level = "warn"
        )
        # Return an empty data.frame with the error attached
        emptyDf <- data.frame(
          cohort_definition_id = integer(0),
          covariate_id         = numeric(0),
          covariate_name       = character(0),
          concept_id           = integer(0),
          analysis_id          = integer(0),
          sum_value            = integer(0),
          mean_value           = numeric(0)
        )
        attr(emptyDf, "error") <- conditionMessage(e)
        results[[i]] <<- emptyDf
      })
    }
  }

  # ---- Cleanup temp tables ----
  if(cleanTempTables) {
    tryCatch({
      cleanupSql <- "DROP TABLE IF EXISTS #domain_raw_results;\nDROP TABLE IF EXISTS #concept_sets_c;"
      DatabaseConnector::executeSql(
        connection          = connection,
        sql                 = SqlRender::translate(
          cleanupSql,
          targetDialect       = targetDialect,
          tempEmulationSchema = tempEmulationSchema
        ),
        progressBar         = FALSE,
        reportOverallTime   = FALSE
      )
    }, error = function(e) {
      .ocm_message(
        sprintf("Temp table cleanup warning: %s", conditionMessage(e)),
        level = "warn"
      )
    })
  }


  .ocm_done(sprintf(
    "Complete: %d succeeded, %d failed out of %d",
    succeeded, failed, nSpecs
  ))

  results
}
