#' Extract Concept Set Expressions from a Cohort Definition
#'
#' Iterates over the \code{ConceptSets} element of a CirceR-style cohort
#' definition list and returns the concept set expressions as a named list.
#' Names are derived from the concept set names, cleaned to lower camel case.
#'
#' @param cohortDonor A named list with the structure of a CirceR cohort
#'   definition.  Must contain a \code{ConceptSets} element where each entry
#'   has a \code{name} and an \code{expression} field.
#'
#' @return A named list where each name is a lower-camel-case concept set
#'   name and each value is the corresponding CIRCE concept set expression.
#' @export
collectCsFromCohort <- function(cohortDonor) {

  # ---- Validation (base R) ----
  if (!is.list(cohortDonor)) stop("cohortDonor must be a named list")
  if (is.null(names(cohortDonor))) stop("cohortDonor must be a named list")
  if (!"ConceptSets" %in% names(cohortDonor)) stop("cohortDonor must contain 'ConceptSets'")
  if (!"expression" %in% names(cohortDonor$ConceptSets[[1]])) stop("ConceptSets[[1]] must contain 'expression'")

  # ---- Extract expressions (purrr::map -> our map) ----
  .all_cs <- map(cohortDonor$ConceptSets, ~ pluck(.x, "expression"))

  # ---- Extract and clean names (purrr::map_chr -> our map_chr) ----
  .nms <- map_chr(cohortDonor$ConceptSets, ~ {
    raw_name <- pluck(.x, "name")

    clean_name <- gsub("[^[:alnum:] ]", "", raw_name)

    to_lower_camel_case(clean_name)
  })

  caprLst <-  stats::setNames(.all_cs, .nms)

  return(caprLst)
}

#' Build SQL to resolve a concept set expression without Java/CirceR
#'
#' @param conceptSetExpression An R list with structure matching CIRCE concept set format,
#'   or a JSON character string representing such a list. Must contain an `items` element,
#'   where each item has at minimum a `concept` list with a numeric `CONCEPT_ID`.
#' @param vocabularyDatabaseSchema Character string. Schema where vocabulary tables live.
#'   Defaults to \code{"@vocabulary_database_schema"} for use with SqlRender.
#' @return A SQL query string that resolves to a set of concept_ids
#' @export
buildConceptSetQuery <- function(
    conceptSetExpression,
    vocabularyDatabaseSchema = "@vocabulary_database_schema") {

  # --- Argument validation ---

  # vocabularyDatabaseSchema
  if (!is.character(vocabularyDatabaseSchema) || length(vocabularyDatabaseSchema) != 1L) {
    stop("`vocabularyDatabaseSchema` must be a single character string.", call. = FALSE)
  }
  if (is.na(vocabularyDatabaseSchema) || nchar(trimws(vocabularyDatabaseSchema)) == 0L) {
    stop("`vocabularyDatabaseSchema` must not be NA or empty.", call. = FALSE)
  }

  # conceptSetExpression: accept JSON string or list
  if (is.character(conceptSetExpression)) {
    if (length(conceptSetExpression) != 1L || is.na(conceptSetExpression)) {
      stop("`conceptSetExpression` when provided as character must be a single non-NA JSON string.", call. = FALSE)
    }
    conceptSetExpression <- tryCatch(
      jsonlite::fromJSON(conceptSetExpression, simplifyVector = FALSE),
      error = function(e) {
        stop(
          "`conceptSetExpression` is not valid JSON: ", conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }

  if (!is.list(conceptSetExpression)) {
    stop(
      "`conceptSetExpression` must be a list or a JSON character string. Got: ",
      class(conceptSetExpression)[1L],
      call. = FALSE
    )
  }

  items <- conceptSetExpression$items

  if (is.null(items)) {
    stop(
      "`conceptSetExpression` must contain an `items` element.",
      call. = FALSE
    )
  }

  if (!is.list(items)) {
    stop("`conceptSetExpression$items` must be a list.", call. = FALSE)
  }

  # Validate each item
  for (i in seq_along(items)) {
    item <- items[[i]]
    prefix <- sprintf("`conceptSetExpression$items[[%d]]`", i)

    if (!is.list(item)) {
      stop(prefix, " must be a list.", call. = FALSE)
    }

    # concept element
    if (is.null(item$concept)) {
      stop(prefix, " must contain a `concept` element.", call. = FALSE)
    }
    if (!is.list(item$concept)) {
      stop(prefix, "$concept must be a list.", call. = FALSE)
    }

    # CONCEPT_ID
    cid <- item$concept$CONCEPT_ID
    if (is.null(cid)) {
      stop(prefix, "$concept must contain a `CONCEPT_ID`.", call. = FALSE)
    }
    if (!is.numeric(cid) || length(cid) != 1L || is.na(cid)) {
      stop(prefix, "$concept$CONCEPT_ID must be a single non-NA numeric value.", call. = FALSE)
    }
    if (cid != as.integer(cid)) {
      stop(prefix, "$concept$CONCEPT_ID must be a whole number.", call. = FALSE)
    }

    # Optional logical flags
    logicalFields <- c("includeDescendants", "includeMapped", "isExcluded")
    for (field in logicalFields) {
      val <- item[[field]]
      if (!is.null(val)) {
        if (!is.logical(val) || length(val) != 1L) {
          stop(prefix, "$", field, " must be a single logical value (TRUE/FALSE) or NULL.", call. = FALSE)
        }
        # Allow NA? Treat as FALSE downstream, but warn:
        if (is.na(val)) {
          warning(prefix, "$", field, " is NA; treating as FALSE.", call. = FALSE)
        }
      }
    }
  }

  # --- End argument validation ---

  if (length(items) == 0L) {
    return("")
  }
  # Accept either an R list or a JSON string
  if (is.character(conceptSetExpression)) {
    items <- jsonlite::fromJSON(conceptSetExpression, simplifyVector = FALSE)$items
  } else {
    items <- conceptSetExpression$items
  }

  if (is.null(items) || length(items) == 0) {
    return("")
  }

  # Separate included vs excluded items
  includedItems <- list()
  excludedItems <- list()

  for (item in items) {
    isExcluded <- isTRUE(item$isExcluded)
    if (isExcluded) {
      excludedItems <- c(excludedItems, list(item))
    } else {
      includedItems <- c(includedItems, list(item))
    }
  }

  # Helper: collect concept IDs by flags
  classifyItems <- function(itemList) {
    plain <- c()        # no descendants, no mapped
    descendants <- c()  # includeDescendants = TRUE
    mapped <- c()       # includeMapped = TRUE
    descAndMapped <- c() # both

    for (item in itemList) {
      cid <- item$concept$CONCEPT_ID
      hasDesc   <- isTRUE(item$includeDescendants)
      hasMapped <- isTRUE(item$includeMapped)

      if (hasDesc && hasMapped) {
        descAndMapped <- c(descAndMapped, cid)
      } else if (hasDesc) {
        descendants <- c(descendants, cid)
      } else if (hasMapped) {
        mapped <- c(mapped, cid)
      } else {
        plain <- c(plain, cid)
      }
    }

    list(plain = plain, descendants = descendants, mapped = mapped, descAndMapped = descAndMapped)
  }

  # Helper: build UNION blocks for a classified set of items
  buildUnionBlocks <- function(classified, vocabSchema) {
    blocks <- c()

    # All concept IDs that appear directly (plain + descendants + mapped + descAndMapped)
    allDirect <- c(classified$plain, classified$descendants, classified$mapped, classified$descAndMapped)

    if (length(allDirect) > 0) {
      idList <- paste(allDirect, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select concept_id from %s.CONCEPT where (concept_id in (%s))",
        vocabSchema, idList
      ))
    }

    # Descendants (includeDescendants only, no mapped)
    descOnly <- c(classified$descendants, classified$descAndMapped)
    if (length(descOnly) > 0) {
      idList <- paste(descOnly, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select c.concept_id\n  from %s.CONCEPT c\n  join %s.CONCEPT_ANCESTOR ca on c.concept_id = ca.descendant_concept_id\n  WHERE c.invalid_reason is null\n  and (ca.ancestor_concept_id in (%s))",
        vocabSchema, vocabSchema, idList
      ))
    }

    # Mapped (includeMapped only, no descendants)
    if (length(classified$mapped) > 0) {
      idList <- paste(classified$mapped, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select cr.concept_id_2 as concept_id\n  from %s.CONCEPT_RELATIONSHIP cr\n  join %s.CONCEPT c on cr.concept_id_2 = c.concept_id\n  WHERE cr.relationship_id = 'Maps to'\n  and cr.invalid_reason is null\n  and c.invalid_reason is null\n  and (cr.concept_id_1 in (%s))",
        vocabSchema, vocabSchema, idList
      ))
    }

    # Both descendants AND mapped
    if (length(classified$descAndMapped) > 0) {
      idList <- paste(classified$descAndMapped, collapse = ",")
      # Mapped from descendants
      blocks <- c(blocks, sprintf(
        "  select cr.concept_id_2 as concept_id\n  from %s.CONCEPT_RELATIONSHIP cr\n  join %s.CONCEPT c on cr.concept_id_2 = c.concept_id\n  join %s.CONCEPT_ANCESTOR ca on cr.concept_id_1 = ca.descendant_concept_id\n  WHERE cr.relationship_id = 'Maps to'\n  and cr.invalid_reason is null\n  and c.invalid_reason is null\n  and (ca.ancestor_concept_id in (%s))",
        vocabSchema, vocabSchema, vocabSchema, idList
      ))
    }

    blocks
  }

  # --- Build INCLUDED ---
  inclClassified <- classifyItems(includedItems)
  inclBlocks <- buildUnionBlocks(inclClassified, vocabularyDatabaseSchema)

  if (length(inclBlocks) == 0) return("")

  inclSql <- paste(inclBlocks, collapse = "\nUNION\n")

  # --- Build EXCLUDED ---
  exclClassified <- classifyItems(excludedItems)
  exclBlocks <- buildUnionBlocks(exclClassified, vocabularyDatabaseSchema)

  if (length(exclBlocks) == 0) {
    sql <- sprintf("select distinct I.concept_id FROM\n( \n%s\n) I\n", inclSql)
  } else {
    exclSql <- paste(exclBlocks, collapse = "\nUNION\n")
    sql <- sprintf(
      "select distinct I.concept_id FROM\n( \n%s\n) I\nLEFT JOIN\n(\n%s\n) E ON I.concept_id = E.concept_id\nWHERE E.concept_id is null\n",
      inclSql, exclSql
    )
  }

  return(sql)
}

#' Resolve Multiple Concept Sets to SQL
#'
#' Applies \code{\link{buildConceptSetQuery}} to every element of a named
#' list of concept set expressions and returns the results as a named list
#' of SQL strings.
#'
#' @param conceptSetList A named list of concept set expressions,
#'   each in CIRCE format (a list with an \code{$items} element).
#' @param vocabularyDatabaseSchema Character. Schema containing the OMOP
#'   vocabulary tables. Defaults to \code{"vocabulary"}.
#' @return A named list of SQL query strings, one per concept set.
#' @seealso \code{\link{buildConceptSetQuery}}
#' @export
buildConceptSetQueries <- function(
    conceptSetList,
    vocabularyDatabaseSchema = "vocabulary") {
  map(conceptSetList, buildConceptSetQuery, vocabularyDatabaseSchema = vocabularyDatabaseSchema)
}
