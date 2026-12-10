#' cascade package that links two datasets with a list of matching steps (exact matching and then fuzzy matching)
#'
#' The package runs `steps` in order. Each step looks only at the `x` data that no
#' earlier step linked, then finds their candidates in `y` data, drops pairs that fail the
#' step's `checks`, and accepts a link only when the step's `unique` rule is met.
#' Records with several equally good match candidates are written to `review` and
#' stay in the pool for later steps (unless `ambiguous = "hold"`).
#'
#' `x` and `y` may hold several rows per id, e.g. one row per address (mailing,
#' practice mailing address) or per name (maiden name). Candidates are counted per `y` id, so
#' variants of one person never compete with each other.
#'
#' @param x The data table to find links for (e.g. a customer list).
#' @param y The reference data table to link to (e.g. a business registry).
#' @param steps A list of [exact_step()] and [fuzzy_step()] objects, or one step.
#' @param x_id,y_id Id columns of `x` and `y`. Ids are compared as character.
#' @param truth Optional known links (columns `x_id`, `y_id`, or the first two
#'   columns): adds `$score`, see [score_links()].
#' @param one_to_one If `TRUE`, each `y` id is linked at most once: a `y` id
#'   picked by several `x` records in one step links none of them, and linked
#'   `y` ids leave the pool. Default `FALSE` (one person may hold several
#'   records, e.g. several accounts).
#' @param ambiguous `"continue"` (default): ambiguous records go on to the next
#'   step. `"hold"`: they are taken out of later steps.
#' @param keep_candidates Keep every step's candidate pairs in `$candidates`.
#' @param verbose Print one line per step.
#' @return A `cascadelink` object: a list with
#'   \describe{
#'   \item{links}{one row per link: the two ids, `step`, `step_no`, `score`}
#'   \item{unmatched}{`x` ids with no link}
#'   \item{review}{ambiguous records per step, with their candidate ids}
#'   \item{summary}{one row per step: records in, records with candidates,
#'     candidate pairs, pairs failing checks, ambiguous, linked, cumulative}
#'   \item{score}{answer-key accuracy per step, if `truth` was given}
#'   \item{candidates}{if `keep_candidates`}
#'   }
#' @export
#' @examples
#' x <- data.frame(id = 1:3, last = c("Smith", "Jones", "Brown"),
#'                 first = c("John", "Mary", "Robert"), zip = c("10001", "10002", "10003"))
#' y <- data.frame(pid = c("A", "B", "C"), last = c("SMITH", "JONES", "BROWNE"),
#'                 first = c("JOHN", "MARY", "BOB"), zip = c("10001", "10002", "10003"))
#' res <- cascade_link(x, y, x_id = "id", y_id = "pid", steps = list(
#'   exact_step(c("last", "first", "zip")),
#'   fuzzy_step("last", block = "zip", threshold = 0.9)
#' ))
#' res
#' res$links
cascade_link <- function(x, y, steps, x_id, y_id = x_id, truth = NULL, one_to_one = FALSE,
                         ambiguous = c("continue", "hold"), keep_candidates = FALSE, verbose = TRUE) {
  ambiguous <- match.arg(ambiguous)
  if (inherits(steps, "cl_step")) steps <- list(steps)
  if (!length(steps) || !all(vapply(steps, inherits, logical(1), "cl_step")))
    stop("`steps` must be a list of exact_step() / fuzzy_step() objects", call. = FALSE)
  X <- .prep(x, x_id, ".x", ".xid", ".xr")
  Y <- .prep(y, y_id, ".y", ".yid", ".yr")
  out <- .cascade(X, Y, steps, x_id, y_id, one_to_one = one_to_one, ambiguous = ambiguous,
                  keep_candidates = keep_candidates, verbose = verbose, cache = new.env(parent = emptyenv()))
  if (!is.null(truth)) out$score <- score_links(out, truth)
  out
}

# X, Y from .prep(); cache: normalized columns, shared across steps (and across runs in validate_steps);
# y_drop: y ids left out of the pool
.cascade <- function(X, Y, steps, x_id, y_id, one_to_one = FALSE, ambiguous = "continue",
                     keep_candidates = FALSE, verbose = TRUE, cache = new.env(parent = emptyenv()),
                     y_drop = NULL) {
  ids <- .id_names(x_id, y_id)
  remaining <- unique(X$.xid); n_total <- length(remaining)
  y_ok <- if (is.null(y_drop)) rep(TRUE, nrow(Y)) else !Y$.yid %in% y_drop
  links <- list(); review <- list(); summ <- list(); cands <- list()
  labels <- make.unique(vapply(steps, `[[`, "", "label"), sep = " #")

  for (k in seq_along(steps)) {
    st <- steps[[k]]; lab <- labels[k]
    # row indices only: the steps read columns from X / Y
    xs <- X[.xid %in% remaining, .(.xr, .xid)]
    ys <- data.table(.yr = Y$.yr[y_ok])
    cand <- .candidates(st, xs, ys, X, Y, cache)
    n_pairs <- nrow(cand)
    if (n_pairs) {
      cand[, .pass := .run_checks(st$checks, cand, lab)]
      spec <- .order_spec(st$order_by)
      setorderv(cand, c(".xid", ".yid", ".pass", ".score", spec$cols), c(1L, 1L, -1L, -1L, spec$order))
      cand <- unique(cand, by = c(".xid", ".yid"))
    } else cand[, .pass := logical(0)]
    n_fail <- sum(!cand$.pass)
    pool <- if (st$check_mode == "filter") cand[.pass == TRUE] else cand
    d <- .decide(pool, st)
    if (one_to_one && nrow(d$win)) {
      d$win[, .n := uniqueN(.xid), by = .yid]
      contested <- d$win[.n > 1]
      if (nrow(contested))
        d$amb <- rbind(d$amb, contested[, .(.n = uniqueN(.yid), .cands = .yid[1],
                                            reason = "y id picked by several x records"), by = .xid])
      d$win <- d$win[.n == 1]
    }
    win <- d$win
    if (nrow(win)) links[[k]] <- win[, .(.xid, .yid, step = lab, step_no = k, score = .score)]
    if (nrow(d$amb)) review[[k]] <- d$amb[, .(.xid, step = lab, step_no = k, n_candidates = .n,
                                              candidates = .cands, reason)]
    if (keep_candidates) cands[[lab]] <- cand
    remaining <- setdiff(remaining, win$.xid)
    if (ambiguous == "hold") remaining <- setdiff(remaining, d$amb$.xid)
    if (one_to_one && nrow(win)) y_ok <- y_ok & !Y$.yid %in% win$.yid
    summ[[k]] <- data.table(step_no = k, step = lab, type = st$type, records_in = nrow(unique(xs, by = ".xid")),
                            with_candidates = uniqueN(cand$.xid), pairs = n_pairs, pairs_failed_checks = n_fail,
                            vetoed = d$n_veto, ambiguous = nrow(d$amb), linked = uniqueN(win$.xid))
    if (verbose) message(sprintf("step %d %-40s linked %d of %d (ambiguous %d, pairs failing checks %d)",
                                 k, lab, uniqueN(win$.xid), summ[[k]]$records_in, nrow(d$amb), n_fail))
  }

  L <- rbindlist(links)
  if (!nrow(L)) L <- data.table(.xid = character(), .yid = character(), step = character(),
                                step_no = integer(), score = numeric())
  S <- rbindlist(summ)
  S[, `:=`(cum_linked = cumsum(linked), cum_pct = round(100 * cumsum(linked) / n_total, 2))]
  R <- rbindlist(review)
  if (!nrow(R)) R <- data.table(.xid = character(), step = character(), step_no = integer(),
                                n_candidates = integer(), candidates = character(), reason = character())
  R[, linked_later := .xid %in% L$.xid]
  U <- data.table(.xid = setdiff(unique(X$.xid), L$.xid))
  setnames(L, c(".xid", ".yid"), ids); setnames(R, ".xid", ids[1]); setnames(U, ".xid", ids[1])

  out <- structure(list(links = L[], unmatched = U[], review = R[], summary = S[], n_x = n_total,
                        x_id = x_id, y_id = y_id, id_names = ids,
                        candidates = if (keep_candidates) cands else NULL),
                   class = "cascadelink")
  out
}

.id_names <- function(x_id, y_id) if (x_id == y_id) paste0(x_id, c(".x", ".y")) else c(x_id, y_id)

.prep <- function(d, id, suffix, idcol, rowcol) {
  d <- as.data.table(d)
  if (!id %in% names(d)) stop("id column `", id, "` not found", call. = FALSE)
  ok <- !is.na(d[[id]]) & as.character(d[[id]]) != ""
  if (!all(ok)) { warning(sum(!ok), " row(s) with a missing `", id, "` dropped", call. = FALSE); d <- d[ok] }
  out <- copy(d)
  setnames(out, paste0(names(out), suffix))
  set(out, j = idcol, value = as.character(d[[id]]))
  set(out, j = rowcol, value = seq_len(nrow(out)))
  out
}

# candidate pairs as row numbers into X / Y, with .score (and .sim_* for fuzzy), then the full columns
.candidates <- function(st, xs, ys, X, Y, cache = NULL) {
  # normalize the whole column once (cached for the built-in normalizers), then take the step's rows
  key_side <- function(d, cols, sfx, norm, prefix) {
    cols <- paste0(cols, sfx); full <- if (sfx == ".x") X else Y; rows <- d[[if (sfx == ".x") ".xr" else ".yr"]]
    .need_cols(full, cols, if (sfx == ".x") "x" else "y")
    tag <- attr(norm, "cache_tag")
    k <- as.data.table(lapply(cols, function(cc) {
      if (is.null(cache) || is.null(tag)) return(norm(full[[cc]][rows]))
      key <- paste(tag, cc)
      if (is.null(cache[[key]])) assign(key, norm(full[[cc]]), envir = cache)
      cache[[key]][rows]
    }))
    setnames(k, paste0(prefix, seq_along(cols)))
    k
  }
  nonblank <- function(k) Reduce(`&`, lapply(k, nzchar))
  if (st$type == "exact") {
    a <- key_side(xs, st$by$x, ".x", st$normalize, ".k"); a[, .xr := xs$.xr]
    b <- key_side(ys, st$by$y, ".y", st$normalize, ".k"); b[, .yr := ys$.yr]
    keys <- grep("^\\.k", names(a), value = TRUE)
    m <- merge(a[nonblank(a[, keys, with = FALSE])], b[nonblank(b[, keys, with = FALSE])],
               by = keys, allow.cartesian = TRUE)[, .(.xr, .yr)]
    m[, .score := 1]
  } else {
    ca <- key_side(xs, st$compare$x, ".x", st$normalize, ".c")
    cb <- key_side(ys, st$compare$y, ".y", st$normalize, ".c")
    if (is.null(st$block)) {
      np <- as.numeric(nrow(xs)) * nrow(ys)
      if (np > st$max_pairs) stop("step '", st$label, "' would compare ", format(np, big.mark = ","),
                                  " pairs; add a `block` (or raise `max_pairs`)", call. = FALSE)
      m <- CJ(.i = seq_len(nrow(xs)), .j = seq_len(nrow(ys)))
    } else {
      a <- key_side(xs, st$block$x, ".x", st$normalize, ".b"); a[, .i := seq_len(.N)]
      b <- key_side(ys, st$block$y, ".y", st$normalize, ".b"); b[, .j := seq_len(.N)]
      keys <- grep("^\\.b", names(a), value = TRUE)
      a <- a[nonblank(a[, keys, with = FALSE])]; b <- b[nonblank(b[, keys, with = FALSE])]
      cnt <- merge(a[, .N, by = keys], b[, .N, by = keys], by = keys)
      np <- sum(as.numeric(cnt$N.x) * cnt$N.y)
      if (np > st$max_pairs) stop("step '", st$label, "' would compare ", format(np, big.mark = ","),
                                  " pairs; use a finer `block` (or raise `max_pairs`)", call. = FALSE)
      m <- merge(a, b, by = keys, allow.cartesian = TRUE)[, .(.i, .j)]
    }
    ok <- rep(TRUE, nrow(m)); score <- numeric(nrow(m))
    sims <- vector("list", length(st$compare$x))
    for (f in seq_along(st$compare$x)) {
      va <- ca[[f]][m$.i]; vb <- cb[[f]][m$.j]
      args <- c(list(va, vb, method = st$method), if (st$method == "jw") list(p = st$p), st$dots)
      s <- do.call(stringdist::stringsim, args)
      s[!nzchar(va) | !nzchar(vb) | is.na(s)] <- 0
      sims[[f]] <- s
      ok <- ok & s >= st$min_sim[f]
      score <- score + st$weights[f] * s
    }
    ok <- ok & score >= st$threshold
    m <- data.table(.xr = xs$.xr[m$.i[ok]], .yr = ys$.yr[m$.j[ok]], .score = score[ok])
    for (f in seq_along(sims)) set(m, j = paste0(".sim_", st$compare$x[f]), value = sims[[f]][ok])
  }
  cbind(m, X[m$.xr, setdiff(names(X), ".xr"), with = FALSE], Y[m$.yr, setdiff(names(Y), ".yr"), with = FALSE])
}

.run_checks <- function(checks, cand, lab) {
  pass <- rep(TRUE, nrow(cand))
  for (f in checks) {
    r <- f(cand)
    if (!is.logical(r) || length(r) != nrow(cand))
      stop("a check in step '", lab, "' must return TRUE/FALSE for each candidate pair", call. = FALSE)
    pass <- pass & (r %in% TRUE)
  }
  pass
}

.decide <- function(pool, st) {
  empty_amb <- data.table(.xid = character(), .n = integer(), .cands = character(), reason = character())
  if (!nrow(pool)) return(list(win = pool[0], amb = empty_amb, n_veto = 0L))
  spec <- .order_spec(st$order_by)
  setorderv(pool, c(".xid", ".score", spec$cols), c(1L, -1L, spec$order))
  pool[, `:=`(.rk = seq_len(.N), .n = .N), by = .xid]
  if (st$unique == "all") {
    win <- pool; amb_x <- character()
  } else if (st$unique == "one") {
    win <- pool[.n == 1]; amb_x <- unique(pool[.n > 1]$.xid)
  } else {
    top <- pool[.rk == 1]; sec <- pool[.rk == 2][match(top$.xid, pool[.rk == 2]$.xid)]
    has2 <- !is.na(sec$.xid)
    same_rank <- rep(TRUE, nrow(top))
    for (cc in spec$cols) same_rank <- same_rank & (top[[cc]] == sec[[cc]] | (is.na(top[[cc]]) & is.na(sec[[cc]])))
    same_rank[is.na(same_rank)] <- FALSE
    gap <- top$.score - sec$.score
    mg <- if (is.null(st$min_gap)) 0 else st$min_gap
    tie <- has2 & ((mg > 0 & gap < mg) | (gap == 0 & same_rank))
    win <- top[!tie]; amb_x <- top$.xid[tie]
  }
  n_veto <- 0L
  if (st$check_mode == "veto") { n_veto <- sum(!win$.pass); win <- win[.pass == TRUE] }
  amb <- if (length(amb_x)) pool[.xid %in% amb_x, .(.n = uniqueN(.yid), .cands = paste(utils::head(unique(.yid), 10), collapse = ";"),
                                                    reason = if (st$unique == "best") "tied best candidates" else "several candidates"),
                                 by = .xid] else empty_amb
  list(win = win, amb = amb, n_veto = n_veto)
}

#' @export
print.cascadelink <- function(x, ...) {
  cat(sprintf("<cascadelink> %s of %s x records linked (%.1f%%) in %d steps; %s unmatched\n",
              format(uniqueN(x$links[[x$id_names[1]]]), big.mark = ","), format(x$n_x, big.mark = ","),
              100 * uniqueN(x$links[[x$id_names[1]]]) / max(x$n_x, 1), nrow(x$summary),
              format(nrow(x$unmatched), big.mark = ",")))
  print(x$summary[, .(step_no, step, records_in, with_candidates, ambiguous, linked, cum_pct)], row.names = FALSE)
  if (!is.null(x$score)) { cat("\nanswer key:\n"); print(x$score, row.names = FALSE) }
  invisible(x)
}

#' @export
summary.cascadelink <- function(object, ...) object$summary

#' Add the links to the x table
#'
#' Returns `x` with the linked `y` id, the step and the score (`NA` when
#' unmatched). With `unique = "all"` steps a record can appear more than once.
#'
#' @param x The `x` table given to [cascade_link()].
#' @param result A [cascade_link()] result.
#' @return A data.table.
#' @export
attach_links <- function(x, result) {
  stopifnot(inherits(result, "cascadelink"))
  xx <- as.data.table(x)
  ids <- result$id_names
  L <- copy(result$links); L[, .key := get(ids[1])]; L[, (ids[1]) := NULL]
  if (ids[2] %in% names(xx)) setnames(L, ids[2], paste0(ids[2], ".link"))
  xx[, .key := as.character(get(result$x_id))]
  out <- merge(xx, L, by = ".key", all.x = TRUE, sort = FALSE)
  out[, .key := NULL]
  out[]
}
