#' Convert a character vector to lower camel case.
#'
#' @param x A character vector to convert to lower camel case. Each element will be processed independently. Non-alphanumeric characters (including spaces, underscores, and dots) are treated as word separators. Leading and trailing whitespace is ignored.
#'
#' @returns A character vector where each element is the lower camel case version of the corresponding element in `x`. Non-alphanumeric characters are treated as word separators. Leading and trailing whitespace is ignored.
#' @noRd
to_lower_camel_case <- function(x) {
  words <- strsplit(trimws(x), "[\\s_\\.]+", perl = TRUE)
  sapply(words, function(w) {
    if (length(w) == 0) return("")
    first <- tolower(w[1])
    rest  <- sapply(w[-1], function(word) {
      paste0(toupper(substring(word, 1, 1)), tolower(substring(word, 2)))
    })
    paste0(c(first, rest), collapse = "")
  })
}
