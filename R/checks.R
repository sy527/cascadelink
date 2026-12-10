#' Share of women among people with each first name
#'
#' Builds the reference table for [check_gender()] from any list of people
#' with a recorded gender (e.g. the `y` registry itself).
#'
#' @param first First names.
#' @param gender Genders coded `"F"` / `"M"` (case ignored; anything else is skipped).
#' @param min_n Keep names seen at least this often. Default 20.
#' @return A data.table with `first` (letters only), `n`, `share_f`.
#' @export
#' @examples
#' first_name_gender(c(rep("MARY", 30), rep("JOHN", 25)), c(rep("F", 30), rep("M", 25)))
first_name_gender <- function(first, gender, min_n = 20) {
  d <- data.table(first = letters_only(first), g = toupper(as.character(gender)))
  d <- d[nzchar(first) & g %in% c("F", "M")]
  d[, .(n = .N, share_f = mean(g == "F")), by = first][n >= min_n]
}

#' Credential type written in a name
#'
#' Finds a degree or credential in a name string and returns its type
#' (first match in the order of `types`), or `""`.
#'
#' @param x Names (e.g. "SMITH JOHN DDS").
#' @param types Named list of word patterns. Default [credential_types()].
#' @return A character vector.
#' @export
#' @examples
#' credential_type(c("SMITH JOHN DDS", "DOE JANE M.D.", "LEE ANN FNP", "BROWN BOB"))
credential_type <- function(x, types = credential_types()) {
  s <- toupper(as.character(x)); s[is.na(s)] <- ""
  s <- gsub("\\.", "", s)
  out <- rep("", length(s))
  for (k in rev(names(types))) out[grepl(paste0("\\b(", types[[k]], ")\\b"), s, perl = TRUE)] <- k
  out
}

#' @rdname credential_type
#' @export
credential_types <- function() {
  list(dentist = "DDS|DMD", podiatrist = "DPM", physician = "MD|DO",
       np = "NP|FNP|APRN|ARNP|CRNP|CNP", pa = "PA|PA-C|RPA-C|PAC")
}

#' More checks for matching steps
#'
#' * `check_gender()`: drop pairs where the `x` first name is almost always
#'   one gender (share at or beyond `cutoff` in `table`) and the `y` record
#'   is the other. Not applied when the first names are equal, or when the
#'   `y` record's gender contradicts its own first name (a likely data error).
#' * `check_compatible()`: drop pairs whose categories contradict, e.g. a
#'   credential in the `x` name against the `y` profession. `allowed` lists,
#'   for each `x` category, the `y` categories that fit; `x` categories not
#'   listed and blanks always pass.
#' * `check_in()`: keep pairs whose value on one side is in `values` (or,
#'   with `exclude = TRUE`, is not), e.g. drop `y` records whose profession
#'   cannot hold the license.
#'
#' Column names are given without the `.x` / `.y` suffix.
#'
#' @param x_first First-name column of `x`.
#' @param y_gender Gender column of `y` (`"F"` / `"M"`).
#' @param table A [first_name_gender()] table.
#' @param y_first Optional first-name column of `y`.
#' @param cutoff Share of one gender that makes a name "almost always" that
#'   gender. Default 0.95.
#' @param x_col,y_col Columns of `x` and `y`.
#' @param allowed Named list: `x` category -> `y` categories that fit.
#' @param col Column to test.
#' @param values Values to keep (or to drop, with `exclude`).
#' @param side `"y"` (default) or `"x"`.
#' @param exclude Drop pairs whose value is in `values` instead.
#' @param blank_ok Whether a blank value passes.
#' @return A function for `checks` in [exact_step()] / [fuzzy_step()].
#' @seealso [checks] for the name, equality and range checks.
#' @name more_checks
#' @examples
#' cred_fit <- check_compatible("cred", "profession",
#'   allowed = list(physician = c("physician", "dentist"), np = c("np", "other_aprn")))
#' d <- data.frame(cred.x = c("physician", "np", "", "pa"),
#'                 profession.y = c("dentist", "physician", "np", "np"))
#' cred_fit(d)  # TRUE FALSE TRUE TRUE (pa not listed: passes)
NULL

#' @rdname more_checks
#' @export
check_gender <- function(x_first, y_gender, table, y_first = NULL, cutoff = 0.95) {
  force(x_first); force(y_gender); force(table); force(y_first)
  tb <- as.data.table(table)
  function(d) {
    a <- letters_only(d[[paste0(x_first, ".x")]]); g <- toupper(as.character(d[[paste0(y_gender, ".y")]]))
    g[is.na(g)] <- ""
    sf <- tb$share_f[match(a, tb$first)]
    bad <- !is.na(sf) & ((sf <= 1 - cutoff & g == "F") | (sf >= cutoff & g == "M"))
    if (!is.null(y_first)) {
      b <- letters_only(d[[paste0(y_first, ".y")]])
      sfb <- tb$share_f[match(b, tb$first)]
      suspect <- !is.na(sfb) & ((g == "F" & sfb <= 1 - cutoff) | (g == "M" & sfb >= cutoff))
      bad <- bad & a != b & !suspect
    }
    !bad
  }
}

#' @rdname more_checks
#' @export
check_compatible <- function(x_col, y_col = x_col, allowed) {
  force(x_col); force(y_col)
  if (!is.list(allowed) || is.null(names(allowed))) stop("`allowed` must be a named list", call. = FALSE)
  function(d) {
    a <- trimws(as.character(d[[paste0(x_col, ".x")]])); b <- trimws(as.character(d[[paste0(y_col, ".y")]]))
    a[is.na(a)] <- ""; b[is.na(b)] <- ""
    ok <- !nzchar(a) | !nzchar(b) | !a %in% names(allowed)
    chk <- which(!ok)
    ok[chk] <- mapply(function(u, v) v %in% allowed[[u]], a[chk], b[chk])
    ok
  }
}

#' @rdname more_checks
#' @export
check_in <- function(col, values, side = c("y", "x"), exclude = FALSE, blank_ok = TRUE) {
  side <- match.arg(side); force(col); force(values)
  function(d) {
    v <- trimws(as.character(d[[paste0(col, ".", side)]])); v[is.na(v)] <- ""
    hit <- v %in% values
    ok <- if (exclude) !hit else hit
    ok[!nzchar(v)] <- blank_ok
    ok
  }
}
