# =============================================================================
# Package Messaging System - Base R Implementation
# Inspired by cli package, zero dependencies
# =============================================================================

# --- ANSI Color & Style Codes ------------------------------------------------

.ansi <- list(
  reset      = "\033[0m",
  bold       = "\033[1m",
  dim        = "\033[2m",
  italic     = "\033[3m",
  underline  = "\033[4m",
  # Foreground colors
  black      = "\033[30m",
  red        = "\033[31m",
  green      = "\033[32m",
  yellow     = "\033[33m",
  blue       = "\033[34m",
  magenta    = "\033[35m",
  cyan       = "\033[36m",
  white      = "\033[37m",
  # Bright foreground
  br_red     = "\033[91m",
  br_green   = "\033[92m",
  br_yellow  = "\033[93m",
  br_blue    = "\033[94m",
  br_magenta = "\033[95m",
  br_cyan    = "\033[96m",
  br_white   = "\033[97m",
  # Background
  bg_red     = "\033[41m",
  bg_green   = "\033[42m",
  bg_yellow  = "\033[43m",
  bg_blue    = "\033[44m"
)

# --- Terminal Detection -------------------------------------------------------

#' Check if terminal supports ANSI colors
#' @noRd
.supports_ansi <- function() {
  # Respect user opt-out
  if (isTRUE(getOption("pkg.no_color", FALSE))) return(FALSE)
  if (!is.null(getOption("crayon.enabled"))) return(getOption("crayon.enabled"))
  # Check environment variables
  if (identical(Sys.getenv("NO_COLOR"), "1"))   return(FALSE)
  if (identical(Sys.getenv("TERM"), "dumb"))    return(FALSE)
  # Check if output is a terminal
  isatty(stdout()) || isatty(stderr())
}

#' Apply ANSI code if terminal supports it
#' @noRd
.style <- function(x, ...) {
  if (!.supports_ansi()) return(x)
  codes  <- c(...)
  prefix <- paste0(codes, collapse = "")
  paste0(prefix, x, .ansi$reset)
}

# Convenience style helpers
.bold      <- function(x) .style(x, .ansi$bold)
.italic    <- function(x) .style(x, .ansi$italic)
.underline <- function(x) .style(x, .ansi$underline)
.col       <- function(x, color) .style(x, .ansi[[color]])
.col_bold  <- function(x, color) .style(x, .ansi$bold, .ansi[[color]])

# --- Symbol Definitions -------------------------------------------------------

#' Get symbols (Unicode or ASCII fallback)
#' @noRd
.sym <- function(name) {
  unicode <- list(
    tick      = "\u2714",   # ✔
    cross     = "\u2716",   # ✖
    warning   = "\u26A0",   # ⚠
    info      = "\u2139",   # ℹ
    arrow     = "\u2192",   # →
    bullet    = "\u2022",   # •
    pointer   = "\u276F",   # ❯
    line      = "\u2500",   # ─
    ellipsis  = "\u2026",   # …
    play      = "\u25B6",   # ▶
    star      = "\u2605",   # ★
    circle    = "\u25CF",   # ●
    sq_small  = "\u25AA",   # ▪
    hourglass = "\u29D6",   # ⧖
    wrench    = "\u2692",   # ⚒
    package   = "\U1F4E6",  # 📦
    sparkle   = "\u2728"    # ✨
  )
  ascii <- list(
    tick      = "v",
    cross     = "x",
    warning   = "!",
    info      = "i",
    arrow     = "->",
    bullet    = "*",
    pointer   = ">",
    line      = "-",
    ellipsis  = "...",
    play      = ">",
    star      = "*",
    circle    = "o",
    sq_small  = "-",
    hourglass = "~",
    wrench    = "#",
    package   = "[pkg]",
    sparkle   = "*"
  )

  use_unicode <- getOption("pkg.unicode",
                           default = l10n_info()[["UTF-8"]] && .supports_ansi()
  )

  syms <- if (use_unicode) unicode else ascii
  syms[[name]] %||% "?"
}

# --- String Helpers -----------------------------------------------------------

#' Null coalescing operator
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Truncate string to width
#' @noRd
.truncate <- function(x, width = getOption("width", 80L), suffix = "...") {
  ifelse(
    nchar(x) > width,
    paste0(substr(x, 1, width - nchar(suffix)), suffix),
    x
  )
}

#' Wrap text to console width
#' @noRd
.wrap <- function(x, width = getOption("width", 80L), indent = 0L) {
  prefix <- strrep(" ", indent)
  strwrap(x, width = width - indent, prefix = prefix, initial = prefix)
}

#' Pluralize: choose singular or plural form
#' @noRd
.plural <- function(n, singular, plural = paste0(singular, "s")) {
  if (n == 1L) singular else plural
}

#' Format number with pluralization
#' @noRd
.n_items <- function(n, noun) {
  sprintf("%d %s", n, .plural(n, noun))
}

#' Collapse vector to string
#' @noRd
.collapse <- function(x, sep = ", ", last = NULL) {
  if (length(x) == 0L) return("")
  if (length(x) == 1L) return(as.character(x))
  if (!is.null(last) && length(x) >= 2L) {
    head_part <- paste(x[-length(x)], collapse = sep)
    return(paste0(head_part, last, x[length(x)]))
  }
  paste(x, collapse = sep)
}

#' Quote items
#' @noRd
.quote  <- function(x, q = "'")  paste0(q, x, q)
.bquote <- function(x)           .quote(x, "`")
.dquote <- function(x)           .quote(x, '"')

# --- Core Message Builders ----------------------------------------------------

#' Build a prefixed, styled message line
#' @noRd
.build_msg <- function(symbol, symbol_color, text, text_color = NULL) {
  sym  <- .col_bold(.sym(symbol), symbol_color)
  body <- if (!is.null(text_color)) .col(text, text_color) else text
  paste0(sym, " ", body)
}

# --- Public Messaging Functions -----------------------------------------------

#' Print a success message
#'
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_success <- function(...) {
  txt <- paste0(...)
  message(.build_msg("tick", "br_green", txt))
  invisible(NULL)
}

#' Print an informational message
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_info <- function(...) {
  txt <- paste0(...)
  message(.build_msg("info", "br_blue", txt))
  invisible(NULL)
}

#' Print a warning message (styled, non-stopping)
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_warn <- function(...) {
  txt <- paste0(...)
  message(.build_msg("warning", "br_yellow", txt, "yellow"))
  invisible(NULL)
}

#' Print a danger / error message (styled, non-stopping)
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_danger <- function(...) {
  txt <- paste0(...)
  message(.build_msg("cross", "br_red", txt, "red"))
  invisible(NULL)
}

#' Print a process / action message
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_process <- function(...) {
  txt <- paste0(...)
  message(.build_msg("arrow", "br_cyan", txt))
  invisible(NULL)
}

#' Print a bullet point
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_bullet <- function(...) {
  txt <- paste0(...)
  message(.build_msg("bullet", "br_white", txt))
  invisible(NULL)
}

#' Print a todo item
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_todo <- function(...) {
  txt <- paste0(...)
  message(.build_msg("sq_small", "br_magenta", txt))
  invisible(NULL)
}

#' Print a debug message (only when option is set)
#' @param ... Message parts (pasted together)
#' @return No return value, called for side effects.
#' @export
msg_debug <- function(...) {
  if (!isTRUE(getOption("pkg.debug", FALSE))) return(invisible(NULL))
  txt <- paste0(...)
  prefix <- .col_bold("[DEBUG]", "dim")
  message(prefix, " ", .col(txt, "dim"))
  invisible(NULL)
}

# --- Headers & Dividers -------------------------------------------------------

#' Print a section header
#'
#' @param title Header text
#' @param char  Line character
#' @param width Console width
#' @return No return value, called for side effects.
#' @export
msg_header <- function(title,
                       char  = .sym("line"),
                       width = getOption("width", 80L)) {
  title_str  <- paste0(" ", title, " ")
  line_width <- max(0L, width - nchar(title_str) - 2L)
  left       <- strrep(char, floor(line_width / 2))
  right      <- strrep(char, ceiling(line_width / 2))
  out        <- paste0(left, title_str, right)
  message(.col_bold(out, "br_blue"))
  invisible(NULL)
}

#' Print a simple rule / divider
#'
#' @param char Line character
#' @param width Console width
#' @return No return value, called for side effects.
#' @export
msg_rule <- function(char  = .sym("line"),
                     width = getOption("width", 80L)) {
  message(.col(strrep(char, width), "dim"))
  invisible(NULL)
}

#' Print a blank line
#' @return No return value, called for side effects.
#' @export
msg_blank <- function() {
  message("")
  invisible(NULL)
}

# --- Structured Lists ---------------------------------------------------------

#' Print a named list of items
#'
#' @param items  Named character vector or list
#' @param header Optional header line
#' @return No return value, called for side effects.
#' @export
msg_list <- function(items, header = NULL) {
  if (!is.null(header)) msg_info(header)
  nms <- names(items)
  for (i in seq_along(items)) {
    key <- if (!is.null(nms) && nzchar(nms[i])) {
      paste0(.col_bold(nms[i], "br_cyan"), ": ")
    } else {
      ""
    }
    message("  ", .col(.sym("pointer"), "dim"), " ", key, items[[i]])
  }
  invisible(NULL)
}

#' Print a two-column key-value table
#'
#' @param x     Named vector / list
#' @param pad   Padding between columns
#' @return No return value, called for side effects.
#' @export
msg_kv <- function(x, pad = 2L) {
  nms     <- names(x)
  max_key <- max(nchar(nms), na.rm = TRUE)
  for (i in seq_along(x)) {
    key <- formatC(nms[i], width = max_key, flag = "-")
    message(
      "  ",
      .col_bold(key, "br_cyan"),
      strrep(" ", pad),
      x[[i]]
    )
  }
  invisible(NULL)
}

# --- Abort / Warning Wrappers -------------------------------------------------

#' Stop with a styled error message
#'
#' @param ...   Message parts
#' @param call. Include call in error? Default FALSE
#' @param class Optional condition class(es)
#' @return Does not return; stops execution by throwing an error condition.
#' @export
msg_abort <- function(..., call. = FALSE, class = NULL) {
  txt  <- paste0(...)
  sym  <- .sym("cross")
  # Plain text for the condition (no ANSI in condition message)
  plain <- paste0(sym, " ", txt)
  cond  <- structure(
    class = c(class, "error", "condition"),
    list(message = plain, call = if (call.) sys.call(-1L) else NULL)
  )
  stop(cond)
}

#' Warn with a styled warning message
#'
#' @param ...   Message parts
#' @param call. Include call in warning? Default FALSE
#' @param class Optional condition class(es)
#' @return No return value, called for side effects.
#' @export
msg_warning <- function(..., call. = FALSE, class = NULL) {
  txt   <- paste0(...)
  sym   <- .sym("warning")
  plain <- paste0(sym, " ", txt)
  cond  <- structure(
    class = c(class, "warning", "condition"),
    list(message = plain, call = if (call.) sys.call(-1L) else NULL)
  )
  warning(cond)
  invisible(NULL)
}

# --- Progress Indicator -------------------------------------------------------

#' Simple inline progress counter
#'
#' @param total   Total number of items
#' @param prefix  Text before counter
#' @param suffix  Text after counter
#'
#' @return A list with `$tick()`, `$reset()`, `$done()` methods
#' @export
#'
#' @examples
#' pb <- msg_progress(10, prefix = "Processing")
#' for (i in 1:10) { Sys.sleep(0.05); pb$tick() }
#' pb$done()
msg_progress <- function(total,
                         prefix = "Progress",
                         suffix = "") {
  current <- 0L
  width   <- getOption("width", 80L)

  .render <- function() {
    pct     <- round(current / total * 100)
    bar_w   <- min(30L, width - nchar(prefix) - nchar(suffix) - 20L)
    filled  <- round(bar_w * current / total)
    bar     <- paste0(
      .col(strrep("=", filled),      "br_green"),
      .col(strrep("-", bar_w - filled), "dim")
    )
    line <- sprintf("\r%s [%s] %3d%% (%d/%d) %s",
                    .col_bold(prefix, "br_cyan"),
                    bar, pct, current, total, suffix)
    cat(line)
    utils::flush.console()
  }

  list(
    tick = function(n = 1L) {
      current <<- min(current + n, total)
      .render()
    },
    reset = function() {
      current <<- 0L
      .render()
    },
    done = function(msg = "Done!") {
      current <<- total
      .render()
      cat("\n")
      msg_success(msg)
    }
  )
}

# --- Spinner ------------------------------------------------------------------

#' Animated spinner for long-running tasks
#'
#' @param msg     Message to display
#' @param frames  Spinner frames (character vector)
#'
#' @return A list with `$spin()`, `$done()`, `$fail()` methods
#' @export
#'
#' @examples
#' sp <- msg_spinner("Loading data")
#' for (i in 1:20) { Sys.sleep(0.05); sp$spin() }
#' sp$done()
msg_spinner <- function(msg    = "Working",
                        frames = c("|", "/", "-", "\\")) {
  i <- 0L
  list(
    spin = function() {
      i <<- (i %% length(frames)) + 1L
      cat(sprintf("\r%s %s ",
                  .col(frames[i], "br_cyan"),
                  msg))
      utils::flush.console()
    },
    done = function(done_msg = "Done!") {
      cat("\r", strrep(" ", nchar(msg) + 10L), "\r", sep = "")
      msg_success(done_msg)
    },
    fail = function(fail_msg = "Failed!") {
      cat("\r", strrep(" ", nchar(msg) + 10L), "\r", sep = "")
      msg_danger(fail_msg)
    }
  )
}

# --- Timing -------------------------------------------------------------------

#' Time a block and report duration
#'
#' @param expr    Expression to time
#' @param msg     Label for the timing message
#' @param digits  Decimal places for seconds
#' @return The value of \code{expr}, returned invisibly.
#' @export
#'
#' @examples
#' msg_timed(Sys.sleep(0.1), "Sleep")
msg_timed <- function(expr, msg = "Elapsed", digits = 2L) {
  t0  <- proc.time()[["elapsed"]]
  out <- force(expr)
  dt  <- proc.time()[["elapsed"]] - t0
  msg_info(msg, ": ", .col_bold(.fmt_time(dt, digits), "br_yellow"))
  invisible(out)
}

#' Format seconds into human-readable string
#' @noRd
.fmt_time <- function(secs, digits = 2L) {
  if (secs < 60)   return(sprintf("%.*fs",   digits, secs))
  if (secs < 3600) return(sprintf("%dm %.*fs", secs %/% 60, digits, secs %% 60))
  sprintf("%dh %dm %.*fs",
          secs %/% 3600,
          (secs %% 3600) %/% 60,
          digits,
          secs %% 60)
}

# --- Conditional Messaging ----------------------------------------------------

#' Message only when verbose option is TRUE
#'
#' @param ...     Passed to `msg_info()`
#' @param verbose Override; uses `getOption("pkg.verbose")` if NULL
#' @return No return value, called for side effects.
#' @export
msg_verbose <- function(..., verbose = NULL) {
  v <- verbose %||% getOption("pkg.verbose", default = TRUE)
  if (isTRUE(v)) msg_info(...)
  invisible(NULL)
}

#' Run expr and catch + style any errors/warnings
#'
#' @param expr    Expression to evaluate
#' @param on_error  What to do: "abort" (re-stop), "warn", "message", "ignore"
#' @return The value of \code{expr} if evaluation succeeds, or \code{NULL}
#'   invisibly if an error is caught and \code{on_error} is not \code{"abort"}.
#' @export
msg_try <- function(expr, on_error = "abort") {
  withCallingHandlers(
    tryCatch(
      expr,
      error = function(e) {
        switch(on_error,
               abort   = msg_abort(conditionMessage(e)),
               warn    = msg_warn(conditionMessage(e)),
               message = msg_danger(conditionMessage(e)),
               ignore  = invisible(NULL)
        )
      }
    ),
    warning = function(w) {
      msg_warn(conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
}


#' To lower camel case
#'
#' @param x Character vector to convert
#'
#' @returns Character vector in lower camel case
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
