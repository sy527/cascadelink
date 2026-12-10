#' cascadelink: record linkage by a cascade of exact, then fuzzy, steps
#'
#' Link a dataset `x` to a dataset `y` when they share no common identifier.
#' Build the steps with [exact_step()] and [fuzzy_step()], run them with
#' [cascade_link()], and check them against known links with
#' [validate_steps()] or [score_links()].
#'
#' @keywords internal
#' @import data.table
#' @importFrom stringdist stringsim
"_PACKAGE"

utils::globalVariables(c(".xid", ".yid", ".xr", ".yr", ".score", ".pass", ".rk", ".n", ".tie",
                         ".s2", ".cands", "step", "step_no", "correct", "has_truth", "N", "linked_later", ".key",
                         "accuracy", ".i", ".j", "reason", "linked", "coverage", "n_truth", "links", ".", "ambiguous",
                         "cum_pct", "records_in", "with_candidates", "with_truth", "g", "n", "first"))
