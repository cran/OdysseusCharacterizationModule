#' Plan Characterization Analyses
#'
#' @description
#' Creates a comprehensive characterization analysis plan for patient-level
#' feature extraction from an OMOP Common Data Model (CDM) database. The plan
#' defines time windows, base clinical features, cohort-based features, and
#' concept-set-based features to be extracted relative to a target cohort's
#' index date.
#'
#' @details
#' This function assembles a `characterizationSettings` object that serves as a
#' blueprint for downstream feature extraction. It supports three complementary
#' feature extraction strategies:
#'
#' ## Base Features
#' Standard OMOP CDM domain tables are used to construct binary or count-based
#' covariates. Supported domains include:
#' \itemize{
#'   \item \strong{drug_exposure} / \strong{drug_era}: Drug concepts, optionally
#'     rolled up to ATC hierarchy levels 1--5.
#'   \item \strong{condition_occurrence} / \strong{condition_era}: Condition
#'     concepts with configurable temporal logic.
#'   \item \strong{procedure_occurrence}: Procedure concepts.
#'   \item \strong{observation}: Observation concepts.
#'   \item \strong{device_exposure}: Device concepts.
#'   \item \strong{visit_occurrence}: Visit concepts.
#'   \item \strong{measurement}: Measurement concepts.
#' }
#'
#' Each domain accepts:
#' \describe{
#'   \item{\code{include}}{Logical. Whether to extract features from this domain.}
#'   \item{\code{type}}{Character. Temporal logic: \code{"start"} uses the record
#'     start date; \code{"overlap"} uses era-style overlap with the time window.
#'     Applicable to era tables and visit_occurrence.}
#'   \item{\code{atc}}{Logical. Whether to roll up drug concepts to ATC hierarchy
#'     levels. Applicable to drug_exposure and drug_era only.}
#'   \item{\code{atcLevels}}{Integer vector. ATC hierarchy levels to include
#'     (1--5). Applicable when \code{atc = TRUE}.}
#' }
#'
#' ## Cohort Features
#' Pre-defined cohorts (stored in a cohort table) are used as binary covariates,
#' indicating whether a patient belongs to each specified cohort within each
#' time window.
#'
#' ## Concept Set Features
#' User-defined concept sets (analogous to ATLAS concept sets) are used to create
#' targeted covariates. Each concept set specifies one or more concepts
#' (optionally including descendants) and the CDM tables to search. Output type
#' can be \code{"binary"} (presence/absence) or \code{"counts"} (frequency).
#'
#' @param analysisWindows An object of class \code{analysisWindows} as returned
#'   by \code{\link{defineAnalysisWindows}}, defining one or more time windows
#'   relative to the cohort index date. Each window is defined by a
#'   \code{startDay} and \code{endDay} (inclusive). Negative values indicate days
#'   before the index date; positive values indicate days after.
#'
#' @param useBaseFeatures A named list of domain configurations. Each element
#'   name must correspond to a supported OMOP CDM table (e.g.,
#'   \code{"drug_exposure"}, \code{"condition_occurrence"}). Each element is a
#'   list with the following components:
#'   \describe{
#'     \item{\code{include}}{Logical scalar. If \code{TRUE}, features are
#'       extracted from this domain. Default varies by domain (see Usage).}
#'     \item{\code{type}}{Character scalar (\code{"start"} or \code{"overlap"}).
#'       Determines how records are matched to time windows. \code{"start"} uses
#'       the record start date; \code{"overlap"} checks whether the record's
#'       date range overlaps the window. Only applicable to era tables and
#'       \code{visit_occurrence}. Default: \code{"start"}.}
#'     \item{\code{atc}}{Logical scalar. If \code{TRUE}, drug concepts are
#'       rolled up to ATC classification levels. Only applicable to
#'       \code{drug_exposure} and \code{drug_era}. Default: \code{TRUE}.}
#'     \item{\code{atcLevels}}{Integer vector. ATC levels to include, from
#'       \code{1L} (anatomical main group) to \code{5L} (chemical substance).
#'       Only applicable when \code{atc = TRUE}. Default:
#'       \code{c(1L, 2L, 3L, 4L, 5L)}.}
#'   }
#'
#' @param useCohortFeatures A list specifying cohort-based feature extraction
#'   with the following components:
#'   \describe{
#'     \item{\code{include}}{Logical scalar. If \code{TRUE}, cohort-based
#'       features are included. Default: \code{TRUE}.}
#'     \item{\code{type}}{Character scalar (\code{"start"} or \code{"overlap"}).
#'       Determines how cohort membership is matched to time windows. Default:
#'       \code{"start"}.}
#'     \item{\code{cohortIds}}{Integer vector or \code{NULL}. Cohort definition
#'       IDs to use as features. Required when \code{include = TRUE}.}
#'     \item{\code{cohortNames}}{Character vector or \code{NULL}. Human-readable
#'       names corresponding to \code{cohortIds}. Must be the same length as
#'       \code{cohortIds}.}
#'     \item{\code{cohortTable}}{Character scalar or \code{NULL}. Name of the
#'       cohort table containing the feature cohorts. Required when
#'       \code{include = TRUE}.}
#'     \item{\code{covariateSchema}}{Character scalar or \code{NULL}. Database
#'       schema where \code{cohortTable} resides. Required when
#'       \code{include = TRUE}.}
#'   }
#'
#' @param useConceptSetFeatures A list specifying concept-set-based feature
#'   extraction with the following components:
#'   \describe{
#'     \item{\code{conceptSets}}{A named list of concept set definitions. Each
#'       element is a list with:
#'       \describe{
#'         \item{\code{items}}{A list of concept items. Each item is a list with:
#'           \describe{
#'             \item{\code{concept}}{A list containing at minimum
#'               \code{CONCEPT_ID} (integer).}
#'             \item{\code{includeDescendants}}{Logical scalar. If \code{TRUE},
#'               all descendant concepts are included via the
#'               \code{concept_ancestor} table. Default: \code{FALSE}.}
#'           }
#'         }
#'         \item{\code{tables}}{Character vector. OMOP CDM table names to search
#'           for matching concepts (e.g., \code{"condition_occurrence"},
#'           \code{"drug_exposure"}).}
#'       }
#'     }
#'     \item{\code{include}}{Logical scalar. If \code{TRUE}, concept-set-based
#'       features are included. Default: \code{TRUE}.}
#'     \item{\code{type}}{Character scalar (\code{"binary"} or \code{"counts"}).
#'       \code{"binary"} produces 0/1 indicators; \code{"counts"} produces
#'       record counts within each time window. Default: \code{"binary"}.}
#'   }
#'
#' @return An S3 object of class \code{characterizationSettings} containing:
#'   \describe{
#'     \item{\code{analysisWindows}}{The validated analysis windows.}
#'     \item{\code{useBaseFeatures}}{The validated base feature configuration.}
#'     \item{\code{useCohortFeatures}}{The validated cohort feature configuration.}
#'     \item{\code{useConceptSetFeatures}}{The validated concept set feature
#'       configuration.}
#'   }
#'
#' @seealso
#' \code{\link{defineAnalysisWindows}} for creating time window definitions.
#'
#' @examples
#' # Minimal plan with default settings
#' plan <- planAnalysis()
#'
#' # Custom plan: conditions and drugs only, two time windows
#' plan <- planAnalysis(
#'   analysisWindows = defineAnalysisWindows(
#'     startDays = c(-365, 1),
#'     endDays   = c(-1, 365)
#'   ),
#'   useBaseFeatures = list(
#'     drug_exposure = list(
#'       include = TRUE,
#'       atc = TRUE,
#'       atcLevels = c(3L, 5L)
#'     ),
#'     condition_occurrence = list(
#'       include = TRUE,
#'       type = "start"
#'     ),
#'     condition_era       = list(include = FALSE),
#'     drug_era            = list(include = FALSE),
#'     procedure_occurrence = list(include = FALSE),
#'     observation         = list(include = FALSE),
#'     device_exposure     = list(include = FALSE),
#'     visit_occurrence    = list(include = FALSE),
#'     measurement         = list(include = FALSE)
#'   ),
#'   useCohortFeatures = list(include = FALSE),
#'   useConceptSetFeatures = list(include = FALSE)
#' )
#'
#' # Plan with cohort features
#' plan <- planAnalysis(
#'   useCohortFeatures = list(
#'     include = TRUE,
#'     type = "start",
#'     cohortIds = c(101L, 102L, 103L),
#'     cohortNames = c("T2DM", "Hypertension", "CKD"),
#'     cohortTable = "my_cohort_table",
#'     covariateSchema = "results_schema"
#'   )
#' )
#'
#' # Plan with custom concept sets
#' plan <- planAnalysis(
#'   useConceptSetFeatures = list(
#'     conceptSets = list(
#'       diabetes = list(
#'         items = list(
#'           list(concept = list(CONCEPT_ID = 201820L),
#'                includeDescendants = TRUE)
#'         ),
#'         tables = c("condition_occurrence")
#'       )
#'     ),
#'     include = TRUE,
#'     type = "counts"
#'   )
#' )
#'
#' @export
planAnalysis <- function(
    analysisWindows = defineAnalysisWindows(
      startDays = c(-365, -180, -30, 0, 1, 30, 180, 365),
      endDays = c(-1, -1, -1, 0, 30, 180, 365, 700)
    ),
    useBaseFeatures = list(
      drug_exposure = list(
        include = TRUE,
        atc = TRUE,
        atcLevels = c(1L, 2L, 3L, 4L, 5L)
      ),
      condition_occurrence = list(
        include = TRUE,
        type = "start"
      ),
      condition_era = list(
        include = TRUE,
        type = "start"
      ),
      drug_era = list(
        include = TRUE,
        type = "start",
        atc = TRUE,
        atcLevels = c(1L, 2L, 3L, 4L, 5L)
      ),
      procedure_occurrence = list(
        include = TRUE
      ),
      observation = list(include = TRUE),
      device_exposure = list(include = TRUE),
      visit_occurrence = list(
        include = TRUE,
        type = "start"
      ),
      measurement = list(
        include = TRUE
      )
    ),
    useCohortFeatures = list(
      include = TRUE,
      type = "start",
      cohortIds = NULL,
      cohortNames = NULL,
      cohortTable = NULL,
      covariateSchema = NULL
    ),
    useConceptSetFeatures = list(
      conceptSets = NULL,
      include = TRUE,
      type = "binary"
    )
) {

  # ---- Supported domains ----
  supportedDomains <- c(
    "drug_exposure", "condition_occurrence", "condition_era",
    "drug_era", "procedure_occurrence", "observation",
    "device_exposure", "visit_occurrence", "measurement"
  )

  drugDomains <- c("drug_exposure", "drug_era")

  typeDomains <- c(
    "condition_occurrence", "condition_era",
    "drug_era", "visit_occurrence"
  )

  validTypes <- c("start", "overlap")
  validConceptSetTypes <- c("binary", "counts")

  # ---- Validate analysisWindows ----
  if (!inherits(analysisWindows, "analysisWindows")) {
    stop(
      "`analysisWindows` must be an object of class 'analysisWindows' ",
      "as returned by `defineAnalysisWindows()`.",
      call. = FALSE
    )
  }

  # ---- Validate useBaseFeatures ----
  checkmate::assertList(useBaseFeatures, names = "named", min.len = 1L)

  unknownDomains <- setdiff(names(useBaseFeatures), supportedDomains)
  if (length(unknownDomains) > 0L) {
    stop(
      "Unknown domain(s) in `useBaseFeatures`: ",
      paste(unknownDomains, collapse = ", "), ". ",
      "Supported domains: ", paste(supportedDomains, collapse = ", "), ".",
      call. = FALSE
    )
  }

  for (domain in names(useBaseFeatures)) {
    cfg <- useBaseFeatures[[domain]]
    checkmate::assertList(cfg, .var.name = paste0("useBaseFeatures$", domain))
    checkmate::assertLogical(
      cfg$include, len = 1L, any.missing = FALSE,
      .var.name = paste0("useBaseFeatures$", domain, "$include")
    )

    if (!isTRUE(cfg$include)) next

    # Validate type
    if (!is.null(cfg$type)) {
      if (!domain %in% typeDomains) {
        warning(
          "`type` is ignored for domain '", domain, "'. ",
          "Applicable to: ", paste(typeDomains, collapse = ", "), ".",
          call. = FALSE
        )
      } else {
        checkmate::assertChoice(
          cfg$type, choices = validTypes,
          .var.name = paste0("useBaseFeatures$", domain, "$type")
        )
      }
    }

    # Validate ATC
    if (isTRUE(cfg$atc)) {
      if (!domain %in% drugDomains) {
        stop(
          "`atc = TRUE` is only valid for drug domains (",
          paste(drugDomains, collapse = ", "), "), not '", domain, "'.",
          call. = FALSE
        )
      }
      checkmate::assertIntegerish(
        cfg$atcLevels, lower = 1L, upper = 5L, min.len = 1L,
        any.missing = FALSE, unique = TRUE,
        .var.name = paste0("useBaseFeatures$", domain, "$atcLevels")
      )
    }
  }

  # ---- Validate useCohortFeatures ----
  checkmate::assertList(useCohortFeatures, .var.name = "useCohortFeatures")
  checkmate::assertLogical(
    useCohortFeatures$include, len = 1L, any.missing = FALSE,
    .var.name = "useCohortFeatures$include"
  )

  if (isTRUE(useCohortFeatures$include)) {
    if (!is.null(useCohortFeatures$type)) {
      checkmate::assertChoice(
        useCohortFeatures$type, choices = validTypes,
        .var.name = "useCohortFeatures$type"
      )
    }

    if (is.null(useCohortFeatures$cohortIds)) {
      stop(
        "`useCohortFeatures$cohortIds` must be provided when ",
        "`useCohortFeatures$include = TRUE`.",
        call. = FALSE
      )
    }
    checkmate::assertIntegerish(
      useCohortFeatures$cohortIds, min.len = 1L, any.missing = FALSE,
      .var.name = "useCohortFeatures$cohortIds"
    )

    if (!is.null(useCohortFeatures$cohortNames)) {
      checkmate::assertCharacter(
        useCohortFeatures$cohortNames,
        len = length(useCohortFeatures$cohortIds),
        any.missing = FALSE,
        .var.name = "useCohortFeatures$cohortNames"
      )
    }

    checkmate::assertString(
      useCohortFeatures$cohortTable,
      .var.name = "useCohortFeatures$cohortTable"
    )
    checkmate::assertString(
      useCohortFeatures$covariateSchema,
      .var.name = "useCohortFeatures$covariateSchema"
    )
  }

  # ---- Validate useConceptSetFeatures ----
  checkmate::assertList(
    useConceptSetFeatures,
    .var.name = "useConceptSetFeatures"
  )
  checkmate::assertLogical(
    useConceptSetFeatures$include, len = 1L, any.missing = FALSE,
    .var.name = "useConceptSetFeatures$include"
  )

  if (isTRUE(useConceptSetFeatures$include)) {
    if (!is.null(useConceptSetFeatures$type)) {
      checkmate::assertChoice(
        useConceptSetFeatures$type, choices = validConceptSetTypes,
        .var.name = "useConceptSetFeatures$type"
      )
    }

    checkmate::assertList(
      useConceptSetFeatures$conceptSets,
      names = "named", min.len = 1L,
      .var.name = "useConceptSetFeatures$conceptSets"
    )

    for (csName in names(useConceptSetFeatures$conceptSets)) {
      cs <- useConceptSetFeatures$conceptSets[[csName]]
      prefix <- paste0("useConceptSetFeatures$conceptSets$", csName)

      checkmate::assertList(cs$items, min.len = 1L,
                            .var.name = paste0(prefix, "$items"))

      for (i in seq_along(cs$items)) {
        item <- cs$items[[i]]
        itemPrefix <- paste0(prefix, "$items[[", i, "]]")

        checkmate::assertList(item$concept, .var.name = paste0(itemPrefix, "$concept"))

        if (is.null(item$concept$CONCEPT_ID)) {
          stop(
            "`", itemPrefix, "$concept$CONCEPT_ID` is required.",
            call. = FALSE
          )
        }
        checkmate::assertIntegerish(
          item$concept$CONCEPT_ID, len = 1L, any.missing = FALSE,
          .var.name = paste0(itemPrefix, "$concept$CONCEPT_ID")
        )
      }

      checkmate::assertCharacter(
        cs$tables, min.len = 1L, any.missing = FALSE,
        .var.name = paste0(prefix, "$tables")
      )

      unknownTables <- setdiff(cs$tables, supportedDomains)
      if (length(unknownTables) > 0L) {
        stop(
          "Unknown table(s) in concept set '", csName, "': ",
          paste(unknownTables, collapse = ", "), ". ",
          "Supported tables: ", paste(supportedDomains, collapse = ", "), ".",
          call. = FALSE
        )
      }
    }
  }

  # ---- Assemble and return ----
  settings <- list(
    analysisWindows = analysisWindows,
    useBaseFeatures = useBaseFeatures,
    useCohortFeatures = useCohortFeatures,
    useConceptSetFeatures = useConceptSetFeatures
  )

  structure(settings, class = "characterizationSettings")
}


#' Print Characterization Settings
#'
#' @description
#' Prints a human-readable summary of a \code{characterizationSettings} object.
#'
#' @param x A \code{characterizationSettings} object.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns \code{x}.
#'
#' @export
print.characterizationSettings <- function(x, ...) {
  cat("Characterization Analysis Plan\n")
  cat(strrep("=", 40), "\n\n")

  # Windows
  nWindows <- length(x$analysisWindows)
  cat("Analysis Windows:", nWindows, "\n")

  # Base features
  activeDomains <- Filter(
    function(cfg) isTRUE(cfg$include),
    x$useBaseFeatures
  )
  cat("Base Feature Domains:", length(activeDomains), "of",
      length(x$useBaseFeatures), "enabled\n")
  if (length(activeDomains) > 0L) {
    cat("  ", paste(names(activeDomains), collapse = ", "), "\n")
  }

  # Cohort features
  if (isTRUE(x$useCohortFeatures$include)) {
    nCohorts <- length(x$useCohortFeatures$cohortIds)
    cat("Cohort Features:", nCohorts, "cohort(s) from",
        paste0(x$useCohortFeatures$covariateSchema, ".",
               x$useCohortFeatures$cohortTable), "\n")
  } else {
    cat("Cohort Features: disabled\n")
  }

  # Concept set features
  if (isTRUE(x$useConceptSetFeatures$include)) {
    nSets <- length(x$useConceptSetFeatures$conceptSets)
    cat("Concept Set Features:", nSets, "concept set(s),",
        "type =", x$useConceptSetFeatures$type, "\n")
    cat("  ", paste(names(x$useConceptSetFeatures$conceptSets),
                    collapse = ", "), "\n")
  } else {
    cat("Concept Set Features: disabled\n")
  }

  invisible(x)
}
