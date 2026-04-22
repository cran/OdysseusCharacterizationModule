#' Create a Single Node Analysis Specification
#'
#' @description
#' Translates a \code{characterizationSettings} object (as returned by
#' \code{\link{planAnalysis}}) into a list of executable SQL-based analysis
#' specifications. Each specification ("node") pairs a feature domain, a time
#' window, and the appropriate SQL template with all placeholders resolved.
#'
#' @details
#' This function iterates over every enabled domain in \code{useBaseFeatures},
#' \code{useCohortFeatures}, and \code{useConceptSetFeatures}, crosses each with
#' every analysis window, and produces a fully parameterised run specification.
#'
#' The returned list can be passed directly to an execution engine that renders
#' and translates the SQL via \code{SqlRender}.
#'
#' ## Analysis ID Assignment
#' Each specification receives a unique \code{analysisId} constructed as:
#' \code{domainIndex * 1000 + windowIndex}, ensuring stable, reproducible
#' identifiers across runs.
#'
#' @param plan A \code{characterizationSettings} object as returned by
#'   \code{\link{planAnalysis}}.
#' @param cohortId Integer scalar. The target cohort definition ID.
#' @param cohortDatabaseSchema Character scalar. Schema containing the target
#'   cohort table.
#' @param cohortTable Character scalar. Name of the target cohort table.
#' @param cdmDatabaseSchema Character scalar. Schema containing the OMOP CDM
#'   tables.
#' @param vocabularyDatabaseSchema Character scalar. Schema containing the OMOP
#'   vocabulary tables. Used for concept name lookups in aggregated output.
#'   Defaults to \code{cdmDatabaseSchema}.
#' @param aggregated Logical scalar. If \code{TRUE}, features are aggregated
#'   across patients (counts and proportions). If \code{FALSE}, patient-level
#'   rows are returned. Default: \code{TRUE}.
#' @param rowIdField Character scalar. Name of the column in the cohort table
#'   to use as the row identifier in the output. Defaults to
#'   \code{"subject_id"}. Pass a custom field (e.g., a unique row key) when
#'   multiple cohort entries exist per person, such as when used inside
#'   \code{FeatureExtraction::getDbCovariateData()}.
#'
#' @return A list of S3 objects of class \code{singleNodeSpec}. Each element
#'   contains:
#'   \describe{
#'     \item{\code{analysisId}}{Integer. Unique analysis identifier.}
#'     \item{\code{analysisName}}{Character. Human-readable analysis label.}
#'     \item{\code{domainTable}}{Character. CDM table name.}
#'     \item{\code{conceptIdCol}}{Character. Concept ID column in the domain
#'       table.}
#'     \item{\code{dateCol}}{Character. Start date column.}
#'     \item{\code{dateColEnd}}{Character or \code{NULL}. End date column (for
#'       overlap logic).}
#'     \item{\code{startDay}}{Integer. Window start day relative to index.}
#'     \item{\code{endDay}}{Integer. Window end day relative to index.}
#'     \item{\code{type}}{Character. Temporal logic (\code{"start"} or
#'       \code{"overlap"}).}
#'     \item{\code{overlap}}{Logical. Whether overlap logic is used.}
#'     \item{\code{atc}}{Logical. Whether ATC roll-up is applied.}
#'     \item{\code{atcLevels}}{Integer vector or \code{NULL}. ATC levels.}
#'     \item{\code{conceptSet}}{Logical. Whether a concept set filter is
#'       applied.}
#'     \item{\code{conceptSetItems}}{List or \code{NULL}. Concept set items.}
#'     \item{\code{aggregated}}{Logical. Aggregation flag.}
#'     \item{\code{cohortId}}{Integer. Target cohort ID.}
#'     \item{\code{cohortDatabaseSchema}}{Character. Cohort schema.}
#'     \item{\code{cohortTable}}{Character. Cohort table name.}
#'     \item{\code{cdmDatabaseSchema}}{Character. CDM schema.}
#'     \item{\code{sql}}{Character. Parameterised SQL template.}
#'     \item{\code{source}}{Character. Origin: \code{"base"}, \code{"cohort"},
#'       or \code{"conceptSet"}.}
#'   }
#'
#' @seealso
#' \code{\link{planAnalysis}} for creating the analysis plan.
#'
#' @examples
#' \donttest{
#' plan <- planAnalysis(
#'   useBaseFeatures = list(
#'     condition_occurrence = list(include = TRUE, type = "start"),
#'     drug_exposure = list(include = FALSE),
#'     condition_era = list(include = FALSE),
#'     drug_era = list(include = FALSE),
#'     procedure_occurrence = list(include = FALSE),
#'     observation = list(include = FALSE),
#'     device_exposure = list(include = FALSE),
#'     visit_occurrence = list(include = FALSE),
#'     measurement = list(include = FALSE)
#'   ),
#'   useCohortFeatures = list(include = FALSE),
#'   useConceptSetFeatures = list(include = FALSE)
#' )
#'
#' specs <- singleNodeSetting(
#'   plan = plan,
#'   cohortId = 1L,
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   cdmDatabaseSchema = "cdm"
#' )
#' }
#'
#' @export
singleNodeSetting <- function(
  plan,
  cohortId,
  cohortDatabaseSchema,
  cohortTable,
  cdmDatabaseSchema,
  vocabularyDatabaseSchema = cdmDatabaseSchema,
  aggregated = TRUE,
  rowIdField = "subject_id"
) {
  # ---- Input validation ----
  if (!inherits(plan, "characterizationSettings")) {
    stop(
      "`plan` must be a 'characterizationSettings' object from `planAnalysis()`.",
      call. = FALSE
    )
  }
  checkmate::assertIntegerish(cohortId, len = 1L, any.missing = FALSE)
  checkmate::assertString(cohortDatabaseSchema)
  checkmate::assertString(cohortTable)
  checkmate::assertString(cdmDatabaseSchema)
  checkmate::assertString(vocabularyDatabaseSchema)
  checkmate::assertLogical(aggregated, len = 1L, any.missing = FALSE)
  checkmate::assertString(rowIdField)

  # ---- Retrieve metadata and SQL template ----
  featureConfigs <- getFeatureConfigs()
  sqlTemplate <- .returnSqlBlock(aggregated = aggregated)


  # Map OMOP table names to featureConfig keys
  tableToConfigKey <- c(
    drug_exposure        = "drugExposure",
    drug_era             = "drugEra",
    condition_occurrence = "conditionOccurrence",
    condition_era        = "conditionEra",
    measurement          = "measurement",
    procedure_occurrence = "procedureOccurrence",
    visit_occurrence     = "visits",
    observation          = "observation",
    device_exposure      = "deviceExposure"
  )

  # Extract windows
  windows <- plan$analysisWindows
  nWindows <- length(windows)

  specs <- list()
  domainIndex <- 0L

  # ---- Base features ----
  for (domainName in names(plan$useBaseFeatures)) {
    domainCfg <- plan$useBaseFeatures[[domainName]]

    if (!isTRUE(domainCfg$include)) next

    configKey <- tableToConfigKey[[domainName]]
    if (is.null(configKey)) {
      warning("No feature config found for domain '", domainName, "'. Skipping.",
        call. = FALSE
      )
      next
    }

    fc <- featureConfigs[[configKey]]
    domainIndex <- domainIndex + 1L

    domainType <- domainCfg$type %||% "start"
    isOverlap <- identical(domainType, "overlap")
    useAtc <- isTRUE(domainCfg$atc)
    atcLevels <- if (useAtc) domainCfg$atcLevels else NULL

    # Resolve concept_id_col placeholder for drug tables
    conceptIdCol <- fc$conceptIdCol
    if (identical(conceptIdCol, "@concept_id_col")) {
      if (useAtc) {
        conceptIdCol <- "ingredient_concept_id"
      } else {
        conceptIdCol <- paste0(
          gsub("_exposure$|_era$", "", domainName), "_concept_id"
        )
      }
    }

    dateColEnd <- fc$dateColEnd

    # Validate overlap requires end date column
    if (isOverlap && is.null(dateColEnd)) {
      warning(
        "Overlap type requested for '", domainName,
        "' but no end date column is available. Falling back to 'start'.",
        call. = FALSE
      )
      isOverlap <- FALSE
    }

    for (wIdx in seq_len(nWindows)) {
      w <- windows[[wIdx]]
      analysisId <- domainIndex * 1000L + wIdx

      spec <- list(
        analysisId = analysisId,
        analysisName = paste0(
          fc$analysisName, " [", w$startDay, ", ", w$endDay, "]"
        ),
        domainTable = fc$table,
        conceptIdCol = conceptIdCol,
        dateCol = fc$dateCol,
        dateColEnd = dateColEnd,
        startDay = w$startDay,
        endDay = w$endDay,
        type = domainType,
        overlap = isOverlap,
        atc = useAtc,
        atcLevels = atcLevels,
        conceptSet = FALSE,
        conceptSetItems = NULL,
        aggregated = aggregated,
        cohortId = cohortId,
        cohortDatabaseSchema = cohortDatabaseSchema,
        cohortTable = cohortTable,
        cdmDatabaseSchema = cdmDatabaseSchema,
        tableDatabaseSchema = cdmDatabaseSchema,
        personIdCol = "person_id",
        vocabularyDatabaseSchema = vocabularyDatabaseSchema,
        rowIdField = rowIdField,
        sql = sqlTemplate,
        source = "base"
      )

      # If ATC is enabled, generate one spec per ATC level
      if (useAtc && length(atcLevels) > 0L) {
        for (atcLevel in atcLevels) {
          atcSpec <- spec
          atcSpec$analysisId <- analysisId * 10L + atcLevel
          atcSpec$analysisName <- paste0(
            fc$analysisName, " ATC", atcLevel,
            " [", w$startDay, ", ", w$endDay, "]"
          )
          atcSpec$atcLevels <- atcLevel
          class(atcSpec) <- "singleNodeSpec"
          specs <- c(specs, list(atcSpec))
        }
      } else {
        class(spec) <- "singleNodeSpec"
        specs <- c(specs, list(spec))
      }
    }
  }

  # ---- Cohort features ----
  if (isTRUE(plan$useCohortFeatures$include)) {
    cohortCfg <- plan$useCohortFeatures
    fc <- featureConfigs[["cohortCovariate"]]
    domainIndex <- domainIndex + 1L
    cohortCovSqlTemplate <- .returnCohortCovariateSqlBlock()

    cohortType <- cohortCfg$type %||% "start"
    isOverlap <- identical(cohortType, "overlap")

    cohortIds <- cohortCfg$cohortIds
    cohortNames <- cohortCfg$cohortNames %||% paste0("Cohort_", cohortIds)

    for (cIdx in seq_along(cohortIds)) {
      for (wIdx in seq_len(nWindows)) {
        w <- windows[[wIdx]]
        analysisId <- (domainIndex * 1000L + cIdx) * 100L + wIdx

        spec <- list(
          analysisId = analysisId,
          analysisName = paste0(
            "Cohort: ", cohortNames[cIdx],
            " [", w$startDay, ", ", w$endDay, "]"
          ),
          domainTable = cohortCfg$cohortTable,
          conceptIdCol = "cohort_definition_id",
          dateCol = fc$dateCol,
          dateColEnd = fc$dateColEnd,
          startDay = w$startDay,
          endDay = w$endDay,
          type = cohortType,
          overlap = isOverlap,
          atc = FALSE,
          atcLevels = NULL,
          conceptSet = FALSE,
          conceptSetItems = NULL,
          featureCohortId = cohortIds[cIdx],
          featureCohortName = cohortNames[cIdx],
          aggregated = aggregated,
          cohortId = cohortId,
          cohortDatabaseSchema = cohortDatabaseSchema,
          cohortTable = cohortTable,
          cdmDatabaseSchema = cdmDatabaseSchema,
          tableDatabaseSchema = cohortCfg$covariateSchema,
          personIdCol = "subject_id",
          vocabularyDatabaseSchema = vocabularyDatabaseSchema,
          rowIdField = rowIdField,
          sql = cohortCovSqlTemplate,
          source = "cohort"
        )

        class(spec) <- "singleNodeSpec"
        specs <- c(specs, list(spec))
      }
    }
  }

  # ---- Concept set features ----
  if (isTRUE(plan$useConceptSetFeatures$include)) {
    csCfg <- plan$useConceptSetFeatures
    csType <- csCfg$type %||% "binary"

    for (csName in names(csCfg$conceptSets)) {
      cs <- csCfg$conceptSets[[csName]]
      domainIndex <- domainIndex + 1L

      for (tbl in cs$tables) {
        configKey <- tableToConfigKey[[tbl]]
        if (is.null(configKey)) {
          warning(
            "No feature config for table '", tbl,
            "' in concept set '", csName, "'. Skipping.",
            call. = FALSE
          )
          next
        }

        fc <- featureConfigs[[configKey]]

        # Resolve concept_id_col
        conceptIdCol <- fc$conceptIdCol
        if (identical(conceptIdCol, "@concept_id_col")) {
          conceptIdCol <- paste0(
            gsub("_exposure$|_era$", "", tbl), "_concept_id"
          )
        }

        for (wIdx in seq_len(nWindows)) {
          w <- windows[[wIdx]]
          analysisId <- domainIndex * 10000L +
            match(tbl, names(tableToConfigKey)) * 100L + wIdx

          spec <- list(
            analysisId = analysisId,
            analysisName = paste0(
              "Concept set: ", csName, " (", fc$analysisName, ")",
              " [", w$startDay, ", ", w$endDay, "]"
            ),
            domainTable = fc$table,
            conceptIdCol = conceptIdCol,
            dateCol = fc$dateCol,
            dateColEnd = fc$dateColEnd,
            startDay = w$startDay,
            endDay = w$endDay,
            type = csType,
            overlap = FALSE,
            atc = FALSE,
            atcLevels = NULL,
            conceptSet = TRUE,
            conceptSetName = csName,
            conceptSetItems = cs$items,
            conceptSetTables = cs$tables,
            aggregated = aggregated,
            cohortId = cohortId,
            cohortDatabaseSchema = cohortDatabaseSchema,
            cohortTable = cohortTable,
            cdmDatabaseSchema = cdmDatabaseSchema,
            tableDatabaseSchema = cdmDatabaseSchema,
            personIdCol = "person_id",
            vocabularyDatabaseSchema = vocabularyDatabaseSchema,
            rowIdField = rowIdField,
            sql = sqlTemplate,
            source = "conceptSet"
          )

          class(spec) <- "singleNodeSpec"
          specs <- c(specs, list(spec))
        }
      }
    }
  }

  if (length(specs) == 0L) {
    warning("No analysis specifications were generated. Check that at least ",
      "one domain or feature source is enabled.",
      call. = FALSE
    )
  }

  structure(specs, class = "singleNodeSettingList")
}


#' Print Single Node Setting List
#'
#' @param x A \code{singleNodeSettingList} object.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns \code{x}.
#' @export
print.singleNodeSettingList <- function(x, ...) {
  cat("Single Node Analysis Specifications\n")
  cat(strrep("=", 40), "\n")
  cat("Total specs:", length(x), "\n\n")

  sources <- map_chr(x, "source")
  sourceTable <- table(sources)

  iwalk(sourceTable, function(count, src) {
    cat(sprintf("  %-12s: %d\n", src, count))
  })

  if (length(x) > 0L) {
    cat("\nFirst 5 analyses:\n")
    walk(seq_len(min(5L, length(x))), function(i) {
      cat(sprintf(
        "  [%d] %s (id=%d)\n",
        i, x[[i]]$analysisName, x[[i]]$analysisId
      ))
    })
    if (length(x) > 5L) {
      cat(sprintf("  ... and %d more\n", length(x) - 5L))
    }
  }

  invisible(x)
}


#' Print Single Node Spec
#'
#' @param x A \code{singleNodeSpec} object.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns \code{x}.
#' @export
print.singleNodeSpec <- function(x, ...) {
  cat("Single Node Spec\n")
  cat(strrep("-", 30), "\n")
  fields <- list(
    "Analysis ID" = x$analysisId,
    "Name"        = x$analysisName,
    "Table"       = x$domainTable,
    "Window"      = sprintf("[%d, %d]", x$startDay, x$endDay),
    "Type"        = x$type,
    "Overlap"     = x$overlap,
    "ATC"         = x$atc,
    "Concept Set" = x$conceptSet,
    "Aggregated"  = x$aggregated,
    "Source"      = x$source
  )
  iwalk(fields, function(val, label) {
    cat(sprintf("  %-14s %s\n", paste0(label, ":"), val))
  })
  invisible(x)
}
