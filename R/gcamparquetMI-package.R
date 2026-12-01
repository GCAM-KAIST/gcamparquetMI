#' @keywords internal
"_PACKAGE"

#' @import data.table
#' @importFrom Rcpp evalCpp
#' @useDynLib gcamparquetMI, .registration = TRUE
NULL

# Column names used inside data.table's `[` (non-standard evaluation), declared for R CMD check.
utils::globalVariables(c(
  "Units", "active", "akey", "builder", "depth", "document", "document_id", "elem", "end_id", "g", "group",
  "i.depth", "i.end_id", "i.unit", "id", "inner", "kind", "name", "node", "ord", "parent", "path", "position", "r",
  "rundate", "scenario", "tag", "tg", "type", "unit", "val", "value"
))

# Package-wide state: the skeleton cache (see R/store.R).
.gpq_env <- new.env(parent = emptyenv())

# ---- Conditions ---------------------------------------------------------------------------------------------------
# Every error inherits `gpq_error`, every warning `gpq_warning`. The message text is stable; candidates
# and the next step travel as fields of the condition.

.gpq_abort <- function(class, message, ..., call = NULL) {
  stop(errorCondition(message, ..., class = c(class, "gpq_error"), call = call))
}

.gpq_warn <- function(class, message, ..., call = NULL) {
  warning(warningCondition(message, ..., class = c(class, "gpq_warning"), call = call))
}

.gpq_inform <- function(message) {
  cond <- structure(class = c("gpq_message_progress", "message", "condition"),
                    list(message = paste0(message, "\n"), call = NULL))
  message(cond)
}

# Closest candidates for a "not found" message.
.gpq_suggest <- function(x, choices, n = 5L) {
  if (!length(choices)) return(character())
  d <- utils::adist(tolower(x), tolower(choices), partial = FALSE)[1, ]
  hit <- grepl(tolower(x), tolower(choices), fixed = TRUE)
  choices[order(!hit, d)][seq_len(min(n, length(choices)))]
}

`%||%` <- function(a, b) if (is.null(a)) b else a
