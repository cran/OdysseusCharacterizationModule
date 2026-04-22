# ============================================================================
# covariateData.R — FeatureExtraction custom covariate builder
# ============================================================================


#' Create Custom Covariate Settings for FeatureExtraction
#'
#' Creates a \code{covariateSettings} object that can be passed directly to
#' \code{FeatureExtraction::getDbCovariateData()} as a custom covariate
#' builder. The settings specify which OdysseusCharacterizationModule analyses
#' to run, including time windows, base features, cohort features, and
#' concept-set features.
#'
#' @param analysisWindows An \code{analysisWindows} object as returned by
#'   \code{\link{defineAnalysisWindows}}.
#' @param useBaseFeatures Named list of domain configurations, same structure
#'   as in \code{\link{planAnalysis}}.
#' @param useCohortFeatures List specifying cohort-based feature extraction,
#'   same structure as in \code{\link{planAnalysis}}.
#' @param useConceptSetFeatures List specifying concept-set-based feature
#'   extraction, same structure as in \code{\link{planAnalysis}}.
#'
#' @return An S3 object of class \code{covariateSettings} with an attribute
#'   \code{fun} set to \code{"getDbOcmCovariateData"}. This object can be
#'   passed as the \code{covariateSettings} argument to
#'   \code{FeatureExtraction::getDbCovariateData()}, or used standalone by
#'   calling \code{\link{getDbOcmCovariateData}} directly.
#'
#' @seealso
#' \code{\link{getDbOcmCovariateData}} for the corresponding builder function,
#' \code{\link{planAnalysis}} for parameter documentation.
#'
#' @examples
#' settings <- createOcmCovariateSettings(
#'   analysisWindows = defineAnalysisWindows(
#'     startDays = c(-365, -30),
#'     endDays   = c(-1, -1)
#'   ),
#'   useBaseFeatures = list(
#'     drug_exposure = list(include = TRUE, atc = FALSE),
#'     condition_occurrence = list(include = TRUE, type = "start"),
#'     condition_era = list(include = FALSE),
#'     drug_era = list(include = FALSE),
#'     procedure_occurrence = list(include = FALSE),
#'     observation = list(include = FALSE),
#'     device_exposure = list(include = FALSE),
#'     visit_occurrence = list(include = FALSE),
#'     measurement = list(include = FALSE)
#'   )
#' )
#'
#' @export
createOcmCovariateSettings <- function(
    analysisWindows = defineAnalysisWindows(
      startDays = c(-365, -180, -30, 0, 1, 30, 180, 365),
      endDays   = c(-1, -1, -1, 0, 30, 180, 365, 700)
    ),
    useBaseFeatures = list(
      drug_exposure        = list(include = FALSE, atc = FALSE,
                                  atcLevels = c(1L, 2L, 3L, 4L, 5L)),
      condition_occurrence = list(include = FALSE, type = "start"),
      condition_era        = list(include = FALSE, type = "start"),
      drug_era             = list(include = FALSE, type = "start",
                                  atc = FALSE, atcLevels = c(5L)),
      procedure_occurrence = list(include = FALSE),
      observation          = list(include = FALSE),
      device_exposure      = list(include = FALSE),
      visit_occurrence     = list(include = TRUE, type = "start"),
      measurement          = list(include = FALSE)
    ),
    useCohortFeatures = list(
      include = FALSE,
      type = "start",
      cohortIds = NULL,
      cohortNames = NULL,
      cohortTable = NULL,
      covariateSchema = NULL
    ),
    useConceptSetFeatures = list(
      conceptSets = NULL,
      include = FALSE,
      type = "binary"
    )
) {

  # Validate by delegating to planAnalysis — this reuses all existing checks
  planAnalysis(
    analysisWindows       = analysisWindows,
    useBaseFeatures       = useBaseFeatures,
    useCohortFeatures     = useCohortFeatures,
    useConceptSetFeatures = useConceptSetFeatures
  )

  covariateSettings <- list(
    analysisWindows       = analysisWindows,
    useBaseFeatures       = useBaseFeatures,
    useCohortFeatures     = useCohortFeatures,
    useConceptSetFeatures = useConceptSetFeatures
  )

  attr(covariateSettings, "fun") <- "getDbOcmCovariateData"
  class(covariateSettings) <- "covariateSettings"
  covariateSettings
}


#' Get Custom Covariate Data from the Database
#'
#' Builder function that implements the FeatureExtraction custom covariate
#' builder interface. It executes the OdysseusCharacterizationModule pipeline
#' and returns a \code{CovariateData} object (an Andromeda object with
#' \code{covariates}, \code{covariateRef}, and \code{analysisRef} tables).
#'
#' This function is normally not called directly. Instead, create a settings
#' object with \code{\link{createOcmCovariateSettings}} and pass it to
#' \code{FeatureExtraction::getDbCovariateData()}.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param tempEmulationSchema Character or \code{NULL}. Schema for temp-table
#'   emulation on platforms like Oracle or BigQuery.
#' @param cdmDatabaseSchema Character. Schema containing the OMOP CDM tables.
#' @param cdmVersion Character. OMOP CDM version (\code{"5"}).
#' @param cohortTable Character. Fully qualified name of the cohort table
#'   (e.g., \code{"results.cohort"} or \code{"#cohort_person"}).
#' @param cohortIds Integer vector. Cohort definition IDs to extract
#'   covariates for. Use \code{c(-1)} for all cohorts.
#' @param rowIdField Character. Column name in the cohort table used as the
#'   row identifier. Typically \code{"subject_id"} or a custom row key.
#' @param covariateSettings An object created by
#'   \code{\link{createOcmCovariateSettings}}.
#' @param aggregated Logical. Currently only \code{FALSE} (person-level) is
#'   supported. If \code{TRUE} an error is raised.
#' @param minCharacterizationMean Numeric. Minimum mean value for filtering
#'   (currently unused; present for interface compatibility).
#' @param ... Additional arguments passed by
#'   \code{FeatureExtraction::getDbCovariateData()} (e.g.,
#'   \code{targetCovariateTable}, \code{targetCovariateRefTable}). Silently
#'   ignored.
#'
#' @return A \code{CovariateData} object (Andromeda) with:
#'   \describe{
#'     \item{\code{covariates}}{Sparse table: \code{rowId}, \code{covariateId},
#'       \code{covariateValue}.}
#'     \item{\code{covariateRef}}{Reference: \code{covariateId},
#'       \code{covariateName}, \code{analysisId}, \code{conceptId}.}
#'     \item{\code{analysisRef}}{Reference: \code{analysisId},
#'       \code{analysisName}, \code{domainId}, \code{startDay}, \code{endDay},
#'       \code{isBinary}, \code{missingMeansZero}.}
#'   }
#'
#' @seealso
#' \code{\link{createOcmCovariateSettings}} for creating the settings object.
#'
#' @export
getDbOcmCovariateData <- function(connection,
                                  tempEmulationSchema = NULL,
                                  cdmDatabaseSchema,
                                  cdmVersion = "5",
                                  cohortTable = "#cohort_person",
                                  cohortIds = c(-1),
                                  rowIdField = "subject_id",
                                  covariateSettings,
                                  aggregated = FALSE,
                                  minCharacterizationMean = 0,
                                  ...) {

  if (!requireNamespace("Andromeda", quietly = TRUE)) {
    stop(
      "Package 'Andromeda' is required to build CovariateData objects. ",
      "Install it with: install.packages('Andromeda')",
      call. = FALSE
    )
  }

  if (isTRUE(aggregated)) {
    stop(
      "Aggregated CovariateData is not yet supported by ",
      "getDbOcmCovariateData(). Use aggregated = FALSE.",
      call. = FALSE
    )
  }

  # ---- Resolve cohort table parts ----
  # FeatureExtraction passes cohortTable as either a temp table

  # ("#cohort_person") or "schema.table". When it's a temp table, the

  # schema is empty.
  isTemp <- startsWith(cohortTable, "#")
  if (isTemp) {
    cohortDatabaseSchema <- ""
    cohortTableName <- cohortTable
  } else {
    parts <- strsplit(cohortTable, "\\.")[[1]]
    if (length(parts) >= 2L) {
      cohortDatabaseSchema <- paste(parts[-length(parts)], collapse = ".")
      cohortTableName <- parts[length(parts)]
    } else {
      cohortDatabaseSchema <- cdmDatabaseSchema
      cohortTableName <- cohortTable
    }
  }

  targetDialect <- DatabaseConnector::dbms(connection)

  # ---- Build plan from stored settings ----
  plan <- planAnalysis(
    analysisWindows       = covariateSettings$analysisWindows,
    useBaseFeatures       = covariateSettings$useBaseFeatures,
    useCohortFeatures     = covariateSettings$useCohortFeatures,
    useConceptSetFeatures = covariateSettings$useConceptSetFeatures
  )

  # ---- Resolve which cohort IDs to process ----
  if (length(cohortIds) == 1L && cohortIds[1L] == -1L) {
    # Query distinct cohort IDs from the cohort table
    idSql <- SqlRender::render(
      "SELECT DISTINCT cohort_definition_id FROM @cohort_table;",
      cohort_table = cohortTable
    )
    idSql <- SqlRender::translate(idSql,
      targetDialect       = targetDialect,
      tempEmulationSchema = tempEmulationSchema
    )
    cohortIdDf <- DatabaseConnector::querySql(connection, idSql)
    resolvedIds <- cohortIdDf[[1]]
    if (length(resolvedIds) == 0L) {
      warning("No cohort IDs found in the cohort table.", call. = FALSE)
      resolvedIds <- integer(0)
    }
  } else {
    resolvedIds <- as.integer(cohortIds)
  }

  # ---- Execute per cohort ID and collect results ----
  allResults <- list()
  allSpecs <- list()

  for (cid in resolvedIds) {
    specs <- singleNodeSetting(
      plan                    = plan,
      cohortId                = cid,
      cohortDatabaseSchema    = cohortDatabaseSchema,
      cohortTable             = cohortTableName,
      cdmDatabaseSchema       = cdmDatabaseSchema,
      vocabularyDatabaseSchema = cdmDatabaseSchema,
      aggregated              = FALSE,
      rowIdField              = rowIdField
    )

    results <- executeSpecs(
      connection          = connection,
      specs               = specs,
      targetDialect       = targetDialect,
      tempEmulationSchema = tempEmulationSchema,
      cleanTempTables     = TRUE,
      stopOnError         = FALSE
    )

    allResults <- c(allResults, results)
    allSpecs   <- c(allSpecs, as.list(specs))
  }

  # ---- Assemble CovariateData ----
  .assembleCovariateData(
    results           = allResults,
    specs             = allSpecs,
    connection        = connection,
    cdmDatabaseSchema = cdmDatabaseSchema,
    targetDialect     = targetDialect,
    tempEmulationSchema = tempEmulationSchema
  )
}


#' Assemble CovariateData from Raw Results
#'
#' Internal helper that transforms the list of data.frames returned by
#' \code{\link{executeSpecs}} into a \code{CovariateData} Andromeda object
#' following the FeatureExtraction schema.
#'
#' @param results Named list of data.frames from \code{executeSpecs}.
#' @param specs List of \code{singleNodeSpec} objects (for metadata).
#' @param connection DatabaseConnector connection (for concept name lookup).
#' @param cdmDatabaseSchema Schema for the CONCEPT table.
#' @param targetDialect Target DBMS dialect.
#' @param tempEmulationSchema Temp emulation schema or NULL.
#'
#' @return A \code{CovariateData} Andromeda object.
#'
#' @noRd
.assembleCovariateData <- function(results,
                                   specs,
                                   connection,
                                   cdmDatabaseSchema,
                                   targetDialect,
                                   tempEmulationSchema = NULL) {

  # ---- Build covariates table ----
  covariateRows <- list()

  for (i in seq_along(results)) {
    df <- results[[i]]
    if (is.null(df) || nrow(df) == 0L) next

    # Column names are uppercased by DatabaseConnector::querySql
    colnames(df) <- tolower(colnames(df))

    covariateRows[[length(covariateRows) + 1L]] <- data.frame(
      rowId          = df$row_id,
      covariateId    = as.numeric(df$table_concept_id) * 1000 + df$analysis_id,
      covariateValue = rep(1, nrow(df)),
      stringsAsFactors = FALSE
    )
  }

  if (length(covariateRows) > 0L) {
    covariates <- do.call(rbind, covariateRows)
    # Deduplicate — same row_id + covariateId should appear once
    covariates <- unique(covariates)
  } else {
    covariates <- data.frame(
      rowId          = integer(0),
      covariateId    = numeric(0),
      covariateValue = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  # ---- Build analysisRef table ----
  specLookup <- list()
  for (s in specs) {
    specLookup[[as.character(s$analysisId)]] <- s
  }

  analysisRefRows <- lapply(unique(names(specLookup)), function(aid) {
    s <- specLookup[[aid]]
    domainId <- .domainIdFromTable(s$domainTable)
    data.frame(
      analysisId       = s$analysisId,
      analysisName     = s$analysisName,
      domainId         = domainId,
      startDay         = s$startDay,
      endDay           = s$endDay,
      isBinary         = "Y",
      missingMeansZero = "Y",
      stringsAsFactors = FALSE
    )
  })

  analysisRef <- if (length(analysisRefRows) > 0L) {
    do.call(rbind, analysisRefRows)
  } else {
    data.frame(
      analysisId       = integer(0),
      analysisName     = character(0),
      domainId         = character(0),
      startDay         = integer(0),
      endDay           = integer(0),
      isBinary         = character(0),
      missingMeansZero = character(0),
      stringsAsFactors = FALSE
    )
  }

  # ---- Build covariateRef table ----
  uniqueCovariateIds <- unique(covariates$covariateId)

  if (length(uniqueCovariateIds) > 0L) {
    # Extract concept IDs (reverse the covariate_id formula)
    # covariateId = concept_id * 1000 + analysis_id
    conceptIds <- unique(as.integer(floor(uniqueCovariateIds / 1000)))
    conceptNames <- .lookupConceptNames(
      connection          = connection,
      cdmDatabaseSchema   = cdmDatabaseSchema,
      conceptIds          = conceptIds,
      targetDialect       = targetDialect,
      tempEmulationSchema = tempEmulationSchema
    )

    covariateRefRows <- lapply(uniqueCovariateIds, function(covId) {
      conceptId <- as.integer(floor(covId / 1000))
      analysisId <- as.integer(covId %% 1000)
      # Try to get analysis-level modifiers if analysisId > 999
      # (ATC specs use analysisId * 10 + level)
      conceptName <- conceptNames[[as.character(conceptId)]]
      if (is.null(conceptName)) conceptName <- paste0("Concept ", conceptId)

      specMeta <- specLookup[[as.character(analysisId)]]
      analysisLabel <- if (!is.null(specMeta)) specMeta$analysisName else ""

      data.frame(
        covariateId    = covId,
        covariateName  = paste0(conceptName, " - ", analysisLabel),
        analysisId     = analysisId,
        conceptId      = conceptId,
        stringsAsFactors = FALSE
      )
    })

    covariateRef <- do.call(rbind, covariateRefRows)
  } else {
    covariateRef <- data.frame(
      covariateId    = numeric(0),
      covariateName  = character(0),
      analysisId     = integer(0),
      conceptId      = integer(0),
      stringsAsFactors = FALSE
    )
  }

  # ---- Create Andromeda / CovariateData ----
  result <- Andromeda::andromeda(
    covariates   = covariates,
    covariateRef = covariateRef,
    analysisRef  = analysisRef
  )

  metaData <- list(
    call = match.call()
  )
  attr(result, "metaData") <- metaData

  # CovariateData is an S4 class defined by FeatureExtraction.
  # Only assign it when FeatureExtraction is loaded so the S4 class
  # is registered; otherwise keep the plain Andromeda object intact.
  if (requireNamespace("FeatureExtraction", quietly = TRUE)) {
    class(result) <- "CovariateData"
  }
  result
}


#' Look Up Concept Names from the CONCEPT Table
#'
#' @param connection Database connection.
#' @param cdmDatabaseSchema CDM schema.
#' @param conceptIds Integer vector of concept IDs.
#' @param targetDialect Target dialect.
#' @param tempEmulationSchema Temp emulation schema or NULL.
#'
#' @return A named list: names are concept_id (as character), values are
#'   concept_name strings.
#'
#' @noRd
.lookupConceptNames <- function(connection,
                                cdmDatabaseSchema,
                                conceptIds,
                                targetDialect,
                                tempEmulationSchema = NULL) {
  if (length(conceptIds) == 0L) return(list())

  # Batch in chunks of 1000 to avoid SQL IN clause limits
  chunkSize <- 1000L
  chunks <- split(conceptIds, ceiling(seq_along(conceptIds) / chunkSize))
  allNames <- list()

  for (chunk in chunks) {
    idString <- paste(chunk, collapse = ", ")
    sql <- SqlRender::render(
      "SELECT concept_id, concept_name FROM @cdm_database_schema.concept WHERE concept_id IN (@concept_ids);",
      cdm_database_schema = cdmDatabaseSchema,
      concept_ids = idString
    )
    sql <- SqlRender::translate(
      sql,
      targetDialect       = targetDialect,
      tempEmulationSchema = tempEmulationSchema
    )
    df <- DatabaseConnector::querySql(connection, sql)
    colnames(df) <- tolower(colnames(df))
    for (j in seq_len(nrow(df))) {
      allNames[[as.character(df$concept_id[j])]] <- df$concept_name[j]
    }
  }

  allNames
}


#' Map Domain Table Name to FeatureExtraction domainId
#'
#' @param tableName Character. CDM table name.
#' @return Character. The FeatureExtraction-style domain ID.
#' @noRd
.domainIdFromTable <- function(tableName) {
  mapping <- c(
    drug_exposure        = "Drug",
    drug_era             = "Drug",
    condition_occurrence = "Condition",
    condition_era        = "Condition",
    procedure_occurrence = "Procedure",
    measurement          = "Measurement",
    observation          = "Observation",
    device_exposure      = "Device",
    visit_occurrence     = "Visit",
    payer_plan_period    = "Payer"
  )
  result <- unname(mapping[tableName])
  if (is.na(result) || is.null(result)) "Other"
  else result
}
