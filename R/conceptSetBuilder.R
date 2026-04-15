#' Convert Concept Set Expression Tibble(s) to Concept Set Expression Lists
#'
#' Takes a named list of tibbles (each with concept details and flags) and
#' converts them to the full R list structure matching the CIRCE concept set
#' format. Optionally resolves concept metadata from a CDM database connection.
#'
#' @param x A named list of data.frames/tibbles. Each must contain at minimum:
#'   \describe{
#'     \item{concept_id}{Integer. The OMOP concept ID.}
#'   }
#'   Optional columns (defaults applied if missing):
#'   \describe{
#'     \item{excluded}{Logical. Whether the concept is excluded. Default \code{FALSE}.}
#'     \item{descendants}{Logical. Whether to include descendants. Default \code{FALSE}.}
#'     \item{mapped}{Logical. Whether to include mapped concepts. Default \code{FALSE}.}
#'     \item{concept_name}{Character. Concept name.}
#'     \item{domain_id}{Character. Domain ID (e.g., "Condition", "Drug").}
#'     \item{vocabulary_id}{Character. Vocabulary ID (e.g., "SNOMED", "RxNorm").}
#'     \item{concept_class_id}{Character. Concept class ID.}
#'     \item{standard_concept}{Character. Standard concept flag ("S", "C", etc.).}
#'     \item{concept_code}{Character. Source concept code.}
#'     \item{invalid_reason}{Character. Validity flag ("V" = valid).}
#'   }
#'
#' @param connection Optional. A \code{DatabaseConnector} connection object.
#'   If provided, concept metadata will be resolved from the vocabulary tables.
#' @param vocabularyDatabaseSchema Character. Required if \code{connection} is provided.
#'   The schema containing the OMOP vocabulary tables.
#'
#' @return A named list of concept set expressions, each with an `$items` element
#'   in CIRCE format.
#'
#' @export
toConceptSets <- function(x,
                          connection = NULL,
                          vocabularyDatabaseSchema = NULL) {

  # --- Argument validation ---
  if (!is.list(x) || is.data.frame(x)) {
    stop("`x` must be a named list of data.frames/tibbles.", call. = FALSE)
  }
  nms <- names(x)
  if (is.null(nms) || any(nms == "") || any(is.na(nms))) {
    stop("`x` must be a named list. All elements must have non-empty names.", call. = FALSE)
  }
  if (length(x) == 0L) {
    stop("`x` must contain at least one element.", call. = FALSE)
  }

  for (nm in nms) {
    df <- x[[nm]]
    if (!is.data.frame(df)) {
      stop(sprintf("`x[['%s']]` must be a data.frame or tibble.", nm), call. = FALSE)
    }
    if (nrow(df) == 0L) {
      stop(sprintf("`x[['%s']]` must have at least one row.", nm), call. = FALSE)
    }
    if (!"concept_id" %in% colnames(df)) {
      stop(sprintf("`x[['%s']]` must contain a `concept_id` column.", nm), call. = FALSE)
    }
    if (any(is.na(df[["concept_id"]]))) {
      stop(sprintf("`x[['%s']]$concept_id` must not contain NA values.", nm), call. = FALSE)
    }
    if (!is.numeric(df[["concept_id"]])) {
      stop(sprintf("`x[['%s']]$concept_id` must be numeric.", nm), call. = FALSE)
    }
  }

  # Validate connection args
  useDb <- !is.null(connection)
  if (useDb) {
    if (!inherits(connection, "DatabaseConnectorConnection")) {
      stop("`connection` must be a DatabaseConnector connection object.", call. = FALSE)
    }
    if (is.null(vocabularyDatabaseSchema) || !is.character(vocabularyDatabaseSchema) ||
        length(vocabularyDatabaseSchema) != 1L || is.na(vocabularyDatabaseSchema) ||
        nchar(trimws(vocabularyDatabaseSchema)) == 0L) {
      stop("`vocabularyDatabaseSchema` must be provided as a non-empty string when `connection` is supplied.",
           call. = FALSE)
    }
  }

  # --- Resolve concept metadata from DB if connection provided ---
  conceptLookup <- NULL
  if (useDb) {
    allIds <- unique(unlist(lapply(x, function(df) as.integer(df[["concept_id"]]))))
    idString <- paste(allIds, collapse = ",")

    sql <- sprintf(
      "SELECT
         concept_id,
         concept_name,
         domain_id,
         vocabulary_id,
         concept_class_id,
         standard_concept,
         concept_code,
         invalid_reason
       FROM %s.concept
       WHERE concept_id IN (%s)",
      vocabularyDatabaseSchema, idString
    )

    conceptLookup <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = FALSE)
    colnames(conceptLookup) <- tolower(colnames(conceptLookup))
    rownames(conceptLookup) <- as.character(conceptLookup[["concept_id"]])
  }

  # --- Helper: safely extract a column value ---
  .safeCol <- function(df, i, colName, default = "") {
    if (colName %in% colnames(df)) {
      val <- df[[colName]][i]
      if (is.na(val)) default else as.character(val)
    } else {
      default
    }
  }

  # --- Helper: safely extract a logical flag ---
  .safeFlag <- function(df, i, colName, default = FALSE) {
    if (colName %in% colnames(df)) {
      val <- df[[colName]][i]
      if (is.na(val)) default else isTRUE(as.logical(val))
    } else {
      default
    }
  }

  # --- Helper: build standard_concept caption ---
  .standardCaption <- function(sc) {
    sc <- as.character(sc)
    if (is.na(sc) || sc == "") return("Unknown")
    switch(sc,
           "S" = "Standard",
           "C" = "Classification",
           "Non-Standard"
    )
  }

  # --- Helper: build invalid_reason caption ---
  .invalidCaption <- function(ir) {
    ir <- as.character(ir)
    if (is.na(ir) || ir == "") return("Valid")
    switch(ir,
           "V" = "Valid",
           "D" = "Deleted",
           "U" = "Updated",
           "Unknown"
    )
  }

  # --- Convert each tibble to concept set expression ---
  result <- lapply(nms, function(nm) {
    df <- x[[nm]]

    items <- lapply(seq_len(nrow(df)), function(i) {

      cid <- as.integer(df[["concept_id"]][i])
      cidChar <- as.character(cid)

      # Resolve metadata: DB first, then columns, then defaults
      if (!is.null(conceptLookup) && cidChar %in% rownames(conceptLookup)) {
        dbRow <- conceptLookup[cidChar, ]
        conceptName    <- as.character(dbRow[["concept_name"]])
        domainId       <- as.character(dbRow[["domain_id"]])
        vocabularyId   <- as.character(dbRow[["vocabulary_id"]])
        conceptClassId <- as.character(dbRow[["concept_class_id"]])
        standardConcept <- as.character(dbRow[["standard_concept"]])
        conceptCode    <- as.character(dbRow[["concept_code"]])
        invalidReason  <- as.character(dbRow[["invalid_reason"]])
      } else {
        conceptName    <- .safeCol(df, i, "concept_name", "")
        domainId       <- .safeCol(df, i, "domain_id", "")
        vocabularyId   <- .safeCol(df, i, "vocabulary_id", "")
        conceptClassId <- .safeCol(df, i, "concept_class_id", "")
        standardConcept <- .safeCol(df, i, "standard_concept", "")
        conceptCode    <- .safeCol(df, i, "concept_code", "")
        invalidReason  <- .safeCol(df, i, "invalid_reason", "")
      }

      # Handle NA from DB
      if (is.na(conceptName))    conceptName    <- ""
      if (is.na(domainId))       domainId       <- ""
      if (is.na(vocabularyId))   vocabularyId   <- ""
      if (is.na(conceptClassId)) conceptClassId <- ""
      if (is.na(standardConcept)) standardConcept <- ""
      if (is.na(conceptCode))    conceptCode    <- ""
      if (is.na(invalidReason))  invalidReason  <- ""

      list(
        concept = list(
          CONCEPT_ID               = cid,
          CONCEPT_NAME             = conceptName,
          DOMAIN_ID                = domainId,
          VOCABULARY_ID            = vocabularyId,
          CONCEPT_CLASS_ID         = conceptClassId,
          STANDARD_CONCEPT         = standardConcept,
          STANDARD_CONCEPT_CAPTION = .standardCaption(standardConcept),
          CONCEPT_CODE             = conceptCode,
          INVALID_REASON           = invalidReason,
          INVALID_REASON_CAPTION   = .invalidCaption(invalidReason)
        ),
        isExcluded         = .safeFlag(df, i, "excluded", FALSE),
        includeDescendants = .safeFlag(df, i, "descendants", FALSE),
        includeMapped      = .safeFlag(df, i, "mapped", FALSE)
      )
    })

    list(items = items)
  })

  names(result) <- nms
  result
}


#' Convert a single data.frame to a concept set expression list
#'
#' Convenience wrapper around \code{toConceptSets} for a single concept set.
#'
#' @param df A data.frame/tibble with at minimum a `concept_id` column.
#' @param name Character. Name for the concept set.
#' @param connection Optional DatabaseConnector connection.
#' @param vocabularyDatabaseSchema Optional vocabulary schema.
#'
#' @return A single concept set expression list with `$items`.
#' @export
toConceptSet <- function(df,
                         name = "Concept Set",
                         connection = NULL,
                         vocabularyDatabaseSchema = NULL) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be a single non-NA character string.", call. = FALSE)
  }
  input <- list(df)
  names(input) <- name
  toConceptSets(input, connection = connection,
                vocabularyDatabaseSchema = vocabularyDatabaseSchema)[[1L]]
}


