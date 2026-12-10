#' Define an exact matching step
#'
#' Candidate pairs are the rows of `x` and `y` whose keys are all equal (after
#' `normalize`). A row with any empty key is skipped in this step.
#'
#' Steps are run in the order given to [cascade_link()], so list them from the
#' most specific (e.g. full name + full address) to the least specific
#' (e.g. surname + first initial + city).
#'
#' @param by Key columns. Use `c("last", "zip")` when the names are the same in
#'   both tables, and `c(last = "surname")` for column `last` in `x` and
#'   `surname` in `y`. To match on a part of a field (first 3 letters, ZIP5),
#'   add that column to both tables first.
#' @param label Name of the step in the results. Default: the keys.
#' @param unique How to accept links for one `x` record:
#'   `"one"` (default) only when exactly one `y` id is a candidate;
#'   `"best"` the top-ranked candidate (by `order_by` here, since every exact
#'   score is 1), ambiguous if tied;
#'   `"all"` every candidate (many links per record).
#' @param checks A function, or a list of functions, that takes the candidate
#'   pairs and returns `TRUE` for each pair to keep. The pairs hold every column
#'   of `x` with suffix `.x` and every column of `y` with suffix `.y`, plus
#'   `.score`. See [check_first_name()] for ready-made checks.
#' @param check_mode `"filter"` (default): drop failing pairs, then apply
#'   `unique` to the rest. `"veto"`: apply `unique` to all candidates, then
#'   drop the chosen pair if it fails, so a failing candidate still makes a
#'   record ambiguous (more conservative).
#' @param order_by Columns of the candidate pairs to rank candidates by (prefix
#'   `-` for descending), used by `unique = "best"` and to choose among
#'   duplicate rows of one pair.
#' @param normalize `TRUE` (default) uses [normalize_key()]; `FALSE` compares
#'   values as they are; or a function.
#' @return A step object for [cascade_link()].
#' @export
#' @examples
#' exact_step(c("last", "first", "zip"))
#' exact_step(c(last = "surname", "state"), label = "surname + state")
exact_step <- function(by, label = NULL, unique = c("one", "best", "all"), checks = NULL,
                       check_mode = c("filter", "veto"), order_by = NULL, normalize = TRUE) {
  by <- .resolve_by(by)
  structure(list(type = "exact", by = by,
                 label = if (is.null(label)) paste("exact:", paste(by$x, collapse = " + ")) else label,
                 unique = match.arg(unique), checks = .as_checks(checks), check_mode = match.arg(check_mode),
                 order_by = order_by, normalize = .norm_fun(normalize)),
            class = c("cl_exact", "cl_step"))
}

#' Define a fuzzy matching step
#'
#' Candidate pairs are the rows of `x` and `y` that agree exactly on `block`;
#' for each `compare` field the string similarity (0-1, from
#' [stringdist::stringsim()]) is computed. A pair is a candidate when every
#' field reaches `min_sim` and the weighted mean, `.score`, reaches `threshold`.
#'
#' @param compare Fields to compare, written like `by` in [exact_step()].
#' @param block Exact keys that candidates must share (e.g. state, ZIP).
#'   `NULL` compares every pair, which is only feasible for small tables.
#' @param threshold Minimum weighted mean similarity. Default 0.85.
#' @param min_sim Minimum similarity for each field: one number, or one per
#'   `compare` field (named by the `x` column).
#' @param weights Weight of each field in `.score`. Default equal.
#' @param method A [stringdist::stringsim()] method. Default `"jw"`
#'   (Jaro-Winkler).
#' @param p Jaro-Winkler prefix weight (only for `method = "jw"`). Default 0.1;
#'   0 gives plain Jaro.
#' @param unique How to accept links for one `x` record: `"best"` (default)
#'   the highest `.score` (then `order_by`), ambiguous if the top two are tied
#'   or closer than `min_gap`; `"one"` only when exactly one `y` id is a
#'   candidate; `"all"` every candidate.
#' @param min_gap With `unique = "best"`, how far the best score must be above
#'   the second best. Default 0 (only exact ties are ambiguous).
#' @param max_pairs Stop if a step would compare more pairs than this; block
#'   more finely instead.
#' @param ... Passed to [stringdist::stringsim()] (e.g. `q` for `"qgram"`).
#' @inheritParams exact_step
#' @return A step object for [cascade_link()]. The candidate pairs also carry
#'   one similarity column per field, `.sim_<field>`, for use in `checks`.
#' @export
#' @examples
#' # similar full name among people in the same ZIP code
#' fuzzy_step(compare = "full_name", block = "zip", threshold = 0.9)
#' # surname at least 0.9, mean of surname and first name at least 0.85
#' fuzzy_step(c("last", "first"), block = "state", min_sim = c(last = 0.9, first = 0))
fuzzy_step <- function(compare, block = NULL, threshold = 0.85, min_sim = 0, weights = NULL,
                       method = "jw", p = 0.1, unique = c("best", "one", "all"), min_gap = 0,
                       checks = NULL, check_mode = c("filter", "veto"), order_by = NULL,
                       normalize = TRUE, label = NULL, max_pairs = 5e7, ...) {
  compare <- .resolve_by(compare, "compare")
  if (!is.null(block)) block <- .resolve_by(block, "block")
  k <- length(compare$x)
  if (is.null(weights)) weights <- rep(1, k)
  if (length(weights) != k) stop("`weights` needs one value per `compare` field", call. = FALSE)
  if (!is.null(names(min_sim))) {
    if (!all(names(min_sim) %in% compare$x)) stop("names of `min_sim` must be `compare` fields", call. = FALSE)
    ms <- rep(0, k); names(ms) <- compare$x; ms[names(min_sim)] <- min_sim; min_sim <- ms
  } else min_sim <- rep_len(min_sim, k)
  if (is.null(label))
    label <- paste0("fuzzy: ", paste(compare$x, collapse = " + "),
                    if (!is.null(block)) paste0(" | block ", paste(block$x, collapse = " + ")))
  structure(list(type = "fuzzy", compare = compare, block = block, threshold = threshold,
                 min_sim = unname(min_sim), weights = weights / sum(weights), method = method, p = p,
                 unique = match.arg(unique), min_gap = min_gap, checks = .as_checks(checks),
                 check_mode = match.arg(check_mode), order_by = order_by,
                 normalize = .norm_fun(normalize), label = label, max_pairs = max_pairs,
                 dots = list(...)),
            class = c("cl_fuzzy", "cl_step"))
}

#' @export
print.cl_step <- function(x, ...) {
  cat("<cascadelink step>", x$label, "\n")
  if (x$type == "exact") {
    cat("  exact keys:", paste0(x$by$x, ifelse(x$by$x == x$by$y, "", paste0("=", x$by$y)), collapse = ", "), "\n")
  } else {
    cat("  compare:", paste0(x$compare$x, ifelse(x$compare$x == x$compare$y, "", paste0("=", x$compare$y)),
                             " (min ", x$min_sim, ")", collapse = ", "), "\n")
    cat("  block:", if (is.null(x$block)) "none" else paste(x$block$x, collapse = ", "), "\n")
    cat("  method:", x$method, " threshold:", x$threshold, "\n")
  }
  cat("  unique:", x$unique, " checks:", length(x$checks), "(", x$check_mode, ")\n")
  invisible(x)
}
