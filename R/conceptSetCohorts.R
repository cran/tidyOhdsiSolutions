#' Map domain to CirceR criteria key
#'
#' @param domain Character string of the OMOP domain (case-insensitive).
#' @return A list with `criteriaKey` (e.g., "ConditionOccurrence") and
#'   `sourceKey` (e.g., "ConditionSourceConcept").
#' @keywords internal
domainToCriteria <- function(domain) {
  domain <- tolower(domain)
  mapping <- list(
    condition   = list(criteriaKey = "ConditionOccurrence",  sourceKey = "ConditionSourceConcept"),
    drug        = list(criteriaKey = "DrugExposure",         sourceKey = "DrugSourceConcept"),
    procedure   = list(criteriaKey = "ProcedureOccurrence",  sourceKey = "ProcedureSourceConcept"),
    observation = list(criteriaKey = "Observation",          sourceKey = "ObservationSourceConcept"),
    measurement = list(criteriaKey = "Measurement",          sourceKey = "MeasurementSourceConcept"),
    visit       = list(criteriaKey = "VisitOccurrence",      sourceKey = "VisitSourceConcept"),
    device      = list(criteriaKey = "DeviceExposure",       sourceKey = "DeviceSourceConcept")
  )
  result <- mapping[[domain]]
  if (is.null(result)) {
    stop(sprintf("Unsupported domain: '%s'. Supported: %s",
                 domain, paste(names(mapping), collapse = ", ")),
         call. = FALSE)
  }
  result
}


#' Build a CirceR-compatible concept set expression from an R list
#'
#' @param conceptSetExpression An R list with `$items`, each containing `$concept`
#'   (with CONCEPT_ID, CONCEPT_NAME, STANDARD_CONCEPT, INVALID_REASON, CONCEPT_CODE,
#'   DOMAIN_ID, VOCABULARY_ID, CONCEPT_CLASS_ID) and optional logical flags
#'   `includeDescendants`, `includeMapped`, `isExcluded`.
#' @param id Integer. The concept set ID to assign.
#' @param name Character. The concept set name.
#' @return A list in CirceR ConceptSet format.
#' @keywords internal
buildCirceConceptSet <- function(conceptSetExpression, id = 0L, name = "Concept Set") {

  if (!is.list(conceptSetExpression) || is.null(conceptSetExpression$items)) {
    stop("`conceptSetExpression` must be a list with an `items` element.", call. = FALSE)
  }

  items <- lapply(conceptSetExpression$items, function(item) {
    concept <- item$concept
    list(
      concept = list(
        CONCEPT_ID         = as.integer(concept$CONCEPT_ID),
        CONCEPT_NAME       = as.character(concept$CONCEPT_NAME %||% ""),
        STANDARD_CONCEPT   = as.character(concept$STANDARD_CONCEPT %||% ""),
        STANDARD_CONCEPT_CAPTION = as.character(concept$STANDARD_CONCEPT_CAPTION %||% ""),
        INVALID_REASON     = as.character(concept$INVALID_REASON %||% ""),
        INVALID_REASON_CAPTION = as.character(concept$INVALID_REASON_CAPTION %||% ""),
        CONCEPT_CODE       = as.character(concept$CONCEPT_CODE %||% ""),
        DOMAIN_ID          = as.character(concept$DOMAIN_ID %||% ""),
        VOCABULARY_ID      = as.character(concept$VOCABULARY_ID %||% ""),
        CONCEPT_CLASS_ID   = as.character(concept$CONCEPT_CLASS_ID %||% "")
      ),
      isExcluded         = isTRUE(item$isExcluded),
      includeDescendants = isTRUE(item$includeDescendants),
      includeMapped      = isTRUE(item$includeMapped)
    )
  })

  list(
    id = as.integer(id),
    name = as.character(name),
    expression = list(items = items)
  )
}


#' Extract unique domains from a concept set expression
#'
#' @param conceptSetExpression An R list with `$items`.
#' @return Character vector of unique lowercase domain IDs.
#' @keywords internal
getConceptSetDomains <- function(conceptSetExpression) {
  domains <- vapply(conceptSetExpression$items, function(item) {
    tolower(as.character(item$concept$DOMAIN_ID))
  }, character(1L))
  unique(domains)
}


#' Build a primary criteria entry for a single domain
#'
#' @param criteriaKey Character. The CirceR criteria key (e.g., "ConditionOccurrence").
#' @param codesetId Integer. The concept set ID to reference.
#' @return A named list representing one criteria entry.
#' @keywords internal
buildCriteriaEntry <- function(criteriaKey, codesetId) {
  entry <- list()
  entry[[criteriaKey]] <- list(CodesetId = as.integer(codesetId))
  entry
}


#' Build a source concept criteria entry for a single domain
#'
#' @param criteriaKey Character. The CirceR criteria key (e.g., "ConditionOccurrence").
#' @param sourceKey Character. The source concept key (e.g., "ConditionSourceConcept").
#' @param codesetId Integer. The concept set ID to reference.
#' @return A named list representing one source criteria entry.
#' @keywords internal
buildSourceCriteriaEntry <- function(criteriaKey, sourceKey, codesetId) {
  entry <- list()
  entry[[criteriaKey]] <- list()
  entry[[criteriaKey]][[sourceKey]] <- as.integer(codesetId)
  entry
}


#' Build the end strategy portion of a cohort definition
#'
#' @param end Character. One of "observation_period_end_date", "drug_exit", "fixed_exit".
#' @param endArgs A list of end strategy parameters. See details.
#' @param codesetId Integer. The concept set ID (used for drug_exit).
#' @return A list representing the end strategy in CirceR format.
#' @details
#' For `"observation_period_end_date"`: no additional args needed.
#'
#' For `"drug_exit"`: uses `endArgs$persistenceWindow` (default 30),
#'   `endArgs$surveillanceWindow` (default 0), `endArgs$daysSupplyOverride` (optional).
#'
#' For `"fixed_exit"`: uses `endArgs$index` ("startDate" or "endDate", default "startDate"),
#'   `endArgs$offsetDays` (default 0).
#' @keywords internal
buildEndStrategy <- function(end, endArgs = list(), codesetId = 0L) {

  end <- match.arg(end, c("observation_period_end_date", "drug_exit", "fixed_exit"))

  if (end == "observation_period_end_date") {
    return(list(
      DateOffset = list(
        DateField = "EndDate",
        Offset = 0L
      )
    ))
  }

  if (end == "drug_exit") {
    persistenceWindow <- as.integer(endArgs$persistenceWindow %||% 30L)
    surveillanceWindow <- as.integer(endArgs$surveillanceWindow %||% 0L)
    drugExit <- list(
      DrugCodesetId = as.integer(codesetId),
      GapDays = persistenceWindow,
      Offset = surveillanceWindow
    )
    if (!is.null(endArgs$daysSupplyOverride)) {
      drugExit$DaysSupplyOverride <- as.integer(endArgs$daysSupplyOverride)
    }
    return(list(CustomEra = drugExit))
  }

  if (end == "fixed_exit") {
    index <- match.arg(endArgs$index %||% "startDate", c("startDate", "endDate"))
    dateField <- if (index == "startDate") "StartDate" else "EndDate"
    offsetDays <- as.integer(endArgs$offsetDays %||% 0L)
    return(list(
      DateOffset = list(
        DateField = dateField,
        Offset = offsetDays
      )
    ))
  }
}


#' Build the continuous observation (required observation) structure
#'
#' @param requiredObservation Integer vector of length 2: c(priorDays, postDays).
#' @return A list with PriorDays and PostDays.
#' @keywords internal
buildObservationWindow <- function(requiredObservation = c(0L, 0L)) {
  list(
    PriorDays = as.integer(requiredObservation[1L]),
    PostDays  = as.integer(requiredObservation[2L])
  )
}


#' Create a CirceR-compatible cohort definition from a concept set expression
#'
#' Builds a complete cohort definition as a nested R list that matches the
#' structure expected by \code{CirceR::cohortExpressionFromJson()} and
#' \code{CirceR::buildCohortQuery()}. No Java or Capr dependency required.
#'
#' @param conceptSetExpression An R list with `$items` in CIRCE concept set format.
#'   Each item must have a `$concept` list with at minimum `CONCEPT_ID` and `DOMAIN_ID`.
#' @param name Character. Cohort / concept set name. Default \code{"Concept Set Cohort"}.
#' @param limit Character. Event limit: \code{"first"}, \code{"all"}, or \code{"last"}.
#'   Default \code{"first"}.
#' @param requiredObservation Integer vector of length 2: days of continuous observation
#'   required \code{c(prior, post)}. Default \code{c(0, 0)}.
#' @param end Character. End strategy: \code{"observation_period_end_date"},
#'   \code{"drug_exit"}, or \code{"fixed_exit"}. Default \code{"observation_period_end_date"}.
#' @param endArgs A list of parameters for the chosen end strategy. See
#'   \code{\link{buildEndStrategy}} for details.
#' @param addSourceCriteria Logical. If \code{TRUE}, duplicate each primary criteria
#'   entry with a source concept variant. Default \code{FALSE}.
#' @param codesetId Integer. The concept set ID to use internally. Default \code{0L}.
#'
#' @return A nested R list representing a complete CirceR cohort expression.
#'   Can be serialized to JSON via \code{jsonlite::toJSON()} and passed to
#'   \code{CirceR::buildCohortQuery()} or \code{CirceR::cohortExpressionFromJson()}.
#'
#' @export
createConceptSetCohort <- function(
    conceptSetExpression,
    name = "Concept Set Cohort",
    limit = "first",
    requiredObservation = c(0L, 0L),
    end = "observation_period_end_date",
    endArgs = list(),
    addSourceCriteria = FALSE,
    codesetId = 0L) {

  # --- Argument validation ---
  if (!is.list(conceptSetExpression) || is.null(conceptSetExpression$items)) {
    stop("`conceptSetExpression` must be a list with an `items` element.", call. = FALSE)
  }
  if (length(conceptSetExpression$items) == 0L) {
    stop("`conceptSetExpression$items` must have at least one item.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be a single non-NA character string.", call. = FALSE)
  }
  limit <- match.arg(limit, c("first", "all", "last"))
  limitFormatted <- switch(limit,
                           first = "First",
                           all   = "All",
                           last  = "Last"
  )
  if (!is.numeric(requiredObservation) || length(requiredObservation) != 2L ||
      any(is.na(requiredObservation)) || any(requiredObservation < 0)) {
    stop("`requiredObservation` must be a non-negative numeric vector of length 2.", call. = FALSE)
  }
  end <- match.arg(end, c("observation_period_end_date", "drug_exit", "fixed_exit"))
  if (!is.list(endArgs)) {
    stop("`endArgs` must be a list.", call. = FALSE)
  }
  if (!is.logical(addSourceCriteria) || length(addSourceCriteria) != 1L || is.na(addSourceCriteria)) {
    stop("`addSourceCriteria` must be TRUE or FALSE.", call. = FALSE)
  }
  codesetId <- as.integer(codesetId)

  # --- Build concept set ---
  circeConceptSet <- buildCirceConceptSet(conceptSetExpression, id = codesetId, name = name)

  # --- Determine domains and build primary criteria ---
  domains <- getConceptSetDomains(conceptSetExpression)

  criteriaList <- lapply(domains, function(d) {
    mapping <- domainToCriteria(d)
    buildCriteriaEntry(mapping$criteriaKey, codesetId)
  })

  # --- Add source criteria if requested ---
  if (addSourceCriteria) {
    sourceCriteriaList <- lapply(domains, function(d) {
      mapping <- domainToCriteria(d)
      buildSourceCriteriaEntry(mapping$criteriaKey, mapping$sourceKey, codesetId)
    })
    criteriaList <- c(criteriaList, sourceCriteriaList)
  }

  # --- Build end strategy ---
  endStrategy <- buildEndStrategy(end, endArgs, codesetId)

  cohort <- list(
    ConceptSets = list(circeConceptSet),
    PrimaryCriteria = list(
      CriteriaList = criteriaList,
      ObservationWindow = buildObservationWindow(requiredObservation),
      PrimaryCriteriaLimit = list(Type = limitFormatted)
    ),
    QualifiedLimit = list(Type = limitFormatted),
    ExpressionLimit = list(Type = limitFormatted),
    InclusionRules = list(),
    EndStrategy = endStrategy,
    CensoringCriteria = list(),
    CollapseSettings = list(
      CollapseType = "ERA",
      EraPad = 0L
    ),
    CensorWindow = list(
      StartDate = jsonlite::unbox(NA),
      EndDate   = jsonlite::unbox(NA)
    )
  )
  cohort
}

#' Create a CirceR-compatible cohort definition from multiple concept set expressions
#'
#' Builds a complete cohort definition from a named list of concept set expressions.
#' Each concept set is assigned an auto-incremented ID (starting at 0) and all domains
#' across all concept sets contribute to the primary criteria.
#'
#' @param conceptSetList A named list of concept set expressions. Each element must
#'   be a list with an `$items` element in CIRCE concept set format.
#' @param limit Character. Event limit: \code{"earliest"}, \code{"all"}, or \code{"latest"}.
#'   Default \code{"earliest"}.
#' @param requiredObservation Integer vector of length 2: days of continuous observation
#'   required \code{c(prior, post)}. Default \code{c(0, 0)}.
#' @param end Character. End strategy: \code{"observation_period_end_date"},
#'   \code{"drug_exit"}, or \code{"fixed_exit"}. Default \code{"observation_period_end_date"}.
#' @param endArgs A list of parameters for the chosen end strategy. See
#'   \code{\link{buildEndStrategy}} for details.
#' @param addSourceCriteria Logical. If \code{TRUE}, duplicate each primary criteria
#'   entry with a source concept variant. Default \code{FALSE}.
#'
#' @return A nested R list representing a complete CirceR cohort expression.
#'   Can be converted to valid JSON via \code{\link{cohortToJson}}.
#'
#' @export
cohortFromConceptSet <- function(
    conceptSetList,
    limit = "earliest",
    requiredObservation = c(0L, 0L),
    end = "observation_period_end_date",
    endArgs = list(),
    addSourceCriteria = FALSE) {

  # --- Argument validation ---
  if (!is.list(conceptSetList) || is.data.frame(conceptSetList)) {
    stop("`conceptSetList` must be a named list of concept set expressions.", call. = FALSE)
  }
  nms <- names(conceptSetList)
  if (is.null(nms) || any(nms == "") || any(is.na(nms))) {
    stop("`conceptSetList` must be a named list. All elements must have non-empty names.", call. = FALSE)
  }
  if (length(conceptSetList) == 0L) {
    stop("`conceptSetList` must contain at least one element.", call. = FALSE)
  }
  for (nm in nms) {
    expr <- conceptSetList[[nm]]
    if (!is.list(expr) || is.null(expr$items)) {
      stop(sprintf("`conceptSetList[['%s']]` must be a list with an `items` element.", nm), call. = FALSE)
    }
    if (length(expr$items) == 0L) {
      stop(sprintf("`conceptSetList[['%s']]$items` must have at least one item.", nm), call. = FALSE)
    }
  }

  limit <- match.arg(limit, c("earliest", "all", "latest"))
  limitFormatted <- switch(limit,
                           earliest = "First",
                           all      = "All",
                           latest   = "Last"
  )

  if (!is.numeric(requiredObservation) || length(requiredObservation) != 2L ||
      any(is.na(requiredObservation)) || any(requiredObservation < 0)) {
    stop("`requiredObservation` must be a non-negative numeric vector of length 2.", call. = FALSE)
  }
  end <- match.arg(end, c("observation_period_end_date", "drug_exit", "fixed_exit"))
  if (!is.list(endArgs)) {
    stop("`endArgs` must be a list.", call. = FALSE)
  }
  if (!is.logical(addSourceCriteria) || length(addSourceCriteria) != 1L || is.na(addSourceCriteria)) {
    stop("`addSourceCriteria` must be TRUE or FALSE.", call. = FALSE)
  }

  # --- Build concept sets and criteria ---
  circeConceptSets <- list()
  criteriaList <- list()

  for (i in seq_along(conceptSetList)) {
    nm <- nms[i]
    expr <- conceptSetList[[nm]]
    codesetId <- as.integer(i - 1L)

    circeConceptSets[[i]] <- buildCirceConceptSet(expr, id = codesetId, name = nm)

    domains <- getConceptSetDomains(expr)

    domainCriteria <- lapply(domains, function(d) {
      mapping <- domainToCriteria(d)
      buildCriteriaEntry(mapping$criteriaKey, codesetId)
    })
    criteriaList <- c(criteriaList, domainCriteria)

    if (addSourceCriteria) {
      sourceCriteria <- lapply(domains, function(d) {
        mapping <- domainToCriteria(d)
        buildSourceCriteriaEntry(mapping$criteriaKey, mapping$sourceKey, codesetId)
      })
      criteriaList <- c(criteriaList, sourceCriteria)
    }
  }

  # --- Build end strategy (use first codeset for drug_exit) ---
  endStrategy <- buildEndStrategy(end, endArgs, codesetId = 0L)

  cohort <- list(
    ConceptSets = circeConceptSets,
    PrimaryCriteria = list(
      CriteriaList = criteriaList,
      ObservationWindow = buildObservationWindow(requiredObservation),
      PrimaryCriteriaLimit = list(Type = limitFormatted)
    ),
    QualifiedLimit = list(Type = limitFormatted),
    ExpressionLimit = list(Type = limitFormatted),
    InclusionRules = list(),
    EndStrategy = endStrategy,
    CensoringCriteria = list(),
    CollapseSettings = list(
      CollapseType = "ERA",
      EraPad = 0L
    ),
    CensorWindow = list(
      StartDate = jsonlite::unbox(NA),
      EndDate   = jsonlite::unbox(NA)
    )
  )
  cohort
}

#' Serialize a Cohort Expression to JSON
#'
#' Converts the nested R list produced by \code{\link{createConceptSetCohort}}
#' or \code{\link{cohortFromConceptSet}} to a JSON character string that is
#' compatible with \code{CirceR::cohortExpressionFromJson()} and
#' \code{CirceR::buildCohortQuery()}.
#'
#' @param cohort A list produced by \code{\link{createConceptSetCohort}} or
#'   \code{\link{cohortFromConceptSet}}.
#' @return A single character string of pretty-printed JSON.
#' @seealso \code{\link{createConceptSetCohort}}, \code{\link{cohortFromConceptSet}}
#' @export
cohortToJson <- function(cohort) {
  jsonlite::toJSON(cohort, auto_unbox = TRUE, pretty = TRUE, null = "null") |>
    as.character()
}
