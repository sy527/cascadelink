#' Normalize a key for matching
#'
#' Upper case; drops apostrophes, periods and backticks (`O'BRIEN` -> `OBRIEN`);
#' turns any other character that is not a letter or digit into a space; squeezes
#' spaces. `NA` becomes `""`. An empty key never matches anything.
#'
#' @param x A vector.
#' @return A character vector.
#' @export
#' @examples
#' normalize_key(c(" O'Brien,  Jr. ", "Smith-Jones", NA))
normalize_key <- function(x) {
  x <- toupper(as.character(x))
  x <- gsub("['.`]", "", x)
  x <- gsub("[^A-Z0-9 ]", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  x[is.na(x)] <- ""
  x
}

#' Keep letters only
#'
#' Upper case and drops everything but A-Z (`"Mary-Ann"` -> `"MARYANN"`).
#' `NA` becomes `""`.
#'
#' @param x A vector.
#' @return A character vector.
#' @export
letters_only <- function(x) {
  x <- gsub("[^A-Z]", "", toupper(as.character(x)))
  x[is.na(x)] <- ""
  x
}

# by = c("last", first = "fname") -> list(x = c("last", "first"), y = c("last", "fname"))
.resolve_by <- function(by, arg = "by") {
  if (!is.character(by) || !length(by)) stop("`", arg, "` must be a non-empty character vector", call. = FALSE)
  xn <- names(by)
  if (is.null(xn)) xn <- unname(by)
  xn[xn == ""] <- unname(by)[xn == ""]
  list(x = xn, y = unname(by))
}

.norm_fun <- function(normalize) {
  if (isTRUE(normalize)) return(structure(normalize_key, cache_tag = "default"))
  if (isFALSE(normalize)) return(structure(function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }, cache_tag = "raw"))
  if (is.function(normalize)) return(function(x) { x <- as.character(normalize(x)); x[is.na(x)] <- ""; x })
  stop("`normalize` must be TRUE, FALSE or a function", call. = FALSE)
}

.as_checks <- function(checks) {
  if (is.null(checks)) return(list())
  if (is.function(checks)) return(list(checks))
  if (is.list(checks) && all(vapply(checks, is.function, logical(1)))) return(checks)
  stop("`checks` must be a function or a list of functions", call. = FALSE)
}

.need_cols <- function(d, cols, side) {
  miss <- setdiff(cols, names(d))
  if (length(miss)) stop("column(s) not in ", side, ": ", paste(sub("\\.[xy]$", "", miss), collapse = ", "), call. = FALSE)
}

# "-score" -> descending
.order_spec <- function(cols) {
  if (is.null(cols)) return(list(cols = character(), order = integer()))
  list(cols = sub("^-", "", cols), order = ifelse(startsWith(cols, "-"), -1L, 1L))
}
