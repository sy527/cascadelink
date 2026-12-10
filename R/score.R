.truth_table <- function(truth, x_id, y_id) {
  t <- as.data.table(truth)
  cols <- if (all(c(x_id, y_id) %in% names(t)) && x_id != y_id) c(x_id, y_id) else names(t)[1:2]
  unique(data.table(.xid = as.character(t[[cols[1]]]), .yid = as.character(t[[cols[2]]]))[!is.na(.xid) & !is.na(.yid)])
}

#' Score links against known true links
#'
#' For each step: how many links it made for records whose true match is
#' known, and the share of those that are correct. A record may have several
#' true `y` ids (any of them counts as correct).
#'
#' @param links A [cascade_link()] result, or a table of links with the two id
#'   columns and `step`.
#' @param truth Known links: columns named like the ids, or the first two
#'   columns (`x` id, `y` id).
#' @param x_id,y_id Id columns of `links` (taken from the result when `links`
#'   is a [cascade_link()] result).
#' @return A data.table: `step`, `links` (all links made), `with_truth` (links
#'   for records in `truth`), `correct`, `accuracy` (%), and a last row
#'   `all steps`. Attribute `recall`: share of `truth` records that got their
#'   true link.
#' @export
score_links <- function(links, truth, x_id = NULL, y_id = NULL) {
  if (inherits(links, "cascadelink")) {
    ids <- links$id_names; tx <- links$x_id; ty <- links$y_id; links <- links$links
  } else {
    if (is.null(x_id) || is.null(y_id)) stop("give `x_id` and `y_id`", call. = FALSE)
    ids <- c(x_id, y_id); tx <- x_id; ty <- y_id
  }
  L <- as.data.table(links)
  L <- data.table(.xid = as.character(L[[ids[1]]]), .yid = as.character(L[[ids[2]]]),
                  step = if ("step" %in% names(L)) L$step else "all",
                  step_no = if ("step_no" %in% names(L)) L$step_no else 1L)
  T <- .truth_table(truth, tx, ty)
  L[, has_truth := .xid %in% T$.xid]
  L[, correct := paste(.xid, .yid) %in% paste(T$.xid, T$.yid)]
  by_step <- L[, .(links = .N, with_truth = sum(has_truth), correct = sum(correct)), by = .(step_no, step)][order(step_no)]
  tot <- L[, .(step_no = NA_integer_, step = "all steps", links = .N, with_truth = sum(has_truth), correct = sum(correct))]
  out <- rbind(by_step, tot)
  out[, accuracy := round(100 * correct / with_truth, 2)]
  out[, step_no := NULL]
  setattr(out, "recall", uniqueN(L[correct == TRUE]$.xid) / uniqueN(T$.xid))
  out[]
}

#' Validate each step on records with known true links
#'
#' Runs every step on its own (not as a cascade) on the `x` records that have a
#' known link in `truth`, as the strictest test of each rule. For each step it
#' reports how many records it links and how many correctly.
#'
#' With `absent_test = TRUE` it also runs each step after removing the true
#' `y` ids from `y`. Any link it then makes is wrong, so `false_link_pct`
#' estimates how often the step links a record whose true match is not in
#' `y` at all (e.g. a person missing from the registry).
#'
#' @inheritParams cascade_link
#' @param truth Known links (see [score_links()]).
#' @param absent_test Run the true-match-removed test. Default `TRUE`.
#' @param verbose Print one line per step.
#' @return A data.table with one row per step: `n_truth` (records tested),
#'   `links`, `correct`, `accuracy` (%), `coverage` (% of tested records
#'   linked correctly), and, with `absent_test`, `absent_links` and
#'   `false_link_pct`.
#' @export
validate_steps <- function(x, y, steps, x_id, y_id = x_id, truth, one_to_one = FALSE, absent_test = TRUE,
                           verbose = TRUE) {
  if (inherits(steps, "cl_step")) steps <- list(steps)
  T <- .truth_table(truth, x_id, y_id)
  xs <- as.data.table(x)[as.character(get(x_id)) %in% T$.xid]
  n <- uniqueN(xs[[x_id]])
  if (!n) stop("no `x` records have a link in `truth`", call. = FALSE)
  X <- .prep(xs, x_id, ".x", ".xid", ".xr")
  Y <- .prep(y, y_id, ".y", ".yid", ".yr")
  cache <- new.env(parent = emptyenv())
  labels <- make.unique(vapply(steps, `[[`, "", "label"), sep = " #")
  rbindlist(lapply(seq_along(steps), function(k) {
    run <- function(drop) .cascade(X, Y, steps[k], x_id, y_id, one_to_one = one_to_one, verbose = FALSE,
                                   cache = cache, y_drop = drop)
    s <- score_links(run(NULL), truth)[step != "all steps"]
    row <- data.table(step = labels[k], n_truth = n, links = sum(s$links), correct = sum(s$correct))
    row[, `:=`(accuracy = round(100 * correct / links, 2), coverage = round(100 * correct / n_truth, 2))]
    if (absent_test) {
      r2 <- run(T$.yid)
      row[, `:=`(absent_links = nrow(r2$links), false_link_pct = round(100 * nrow(r2$links) / n_truth, 2))]
    }
    if (verbose) message(sprintf("validated %-40s links %d, accuracy %s%%", labels[k], row$links, row$accuracy))
    row
  }))
}
