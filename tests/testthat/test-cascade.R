x <- data.frame(id = c("d1", "d2", "d3", "d4", "d5"),
                last = c("Smith", "Jones", "Brown", "Lee", "Garcia"),
                first = c("John", "Mary", "Robert", "Ann", "Luis"),
                mid = c("A", "", "T", "", ""),
                zip = c("10001", "10002", "10003", "10004", ""),
                state = c("NY", "NY", "NY", "NY", "CA"))
y <- data.frame(npi = c("n1", "n2", "n3", "n4", "n5", "n6"),
                last = c("SMITH", "JONES", "BROWNE", "LEE", "LEE", "GARCIA"),
                first = c("JOHN", "MARY", "ROBERT", "ANN", "ANN", "LUIS"),
                mid = c("A", "K", "T", "", "", ""),
                zip = c("10001", "99999", "10003", "10004", "10004", "90001"),
                state = c("NY", "NY", "NY", "NY", "NY", "CA"))

test_that("cascade runs steps in order and removes linked records", {
  r <- cascade_link(x, y, x_id = "id", y_id = "npi", verbose = FALSE, steps = list(
    exact_step(c("last", "first", "zip")),
    exact_step(c("last", "first", "state")),
    fuzzy_step(c("last", "first"), block = "zip", threshold = 0.9)))
  L <- r$links
  expect_equal(L[id == "d1"]$npi, "n1"); expect_equal(L[id == "d1"]$step_no, 1L)
  expect_equal(L[id == "d2"]$npi, "n2"); expect_equal(L[id == "d2"]$step_no, 2L)
  expect_equal(L[id == "d3"]$npi, "n3"); expect_equal(L[id == "d3"]$step_no, 3L)
  expect_equal(L[id == "d5"]$step_no, 2L)          # blank zip: not in step 1, linked on state
  expect_false("d4" %in% L$id)                     # two people named ANN LEE in 10004
  expect_true("d4" %in% r$review$id)
  expect_equal(r$unmatched$id, "d4")
  expect_equal(r$summary$records_in, c(5L, 4L, 2L))
  expect_false(anyDuplicated(L$id) > 0)
})

test_that("several rows of one y id are one candidate", {
  y2 <- rbind(y, data.frame(npi = "n4", last = "LEE", first = "ANN", mid = "", zip = "20000", state = "NY"))
  y2 <- y2[y2$npi != "n5", ]
  r <- cascade_link(x, y2, exact_step(c("last", "first", "state")), x_id = "id", y_id = "npi", verbose = FALSE)
  expect_equal(r$links[id == "d4"]$npi, "n4")
})

test_that("blank keys never match", {
  xb <- data.frame(id = 1:2, k = c("", NA)); yb <- data.frame(pid = 1:2, k = c("", NA))
  r <- cascade_link(xb, yb, exact_step("k"), x_id = "id", y_id = "pid", verbose = FALSE)
  expect_equal(nrow(r$links), 0)
})

test_that("checks: filter keeps the passing candidate, veto makes the record fail", {
  xm <- data.frame(id = "d1", last = "SMITH", first = "JOHN", mid = "A", state = "NY")
  ym <- data.frame(npi = c("n1", "n2"), last = "SMITH", first = "JOHN", mid = c("A", "B"), state = "NY")
  ck <- check_middle_initial("mid")
  rf <- cascade_link(xm, ym, exact_step(c("last", "first", "state"), checks = ck), x_id = "id", y_id = "npi", verbose = FALSE)
  expect_equal(rf$links$npi, "n1")
  rv <- cascade_link(xm, ym, exact_step(c("last", "first", "state"), checks = ck, check_mode = "veto"),
                     x_id = "id", y_id = "npi", verbose = FALSE)
  expect_equal(nrow(rv$links), 0)
  expect_equal(rv$summary$pairs_failed_checks, 1L)
})

test_that("best rule picks the highest score, ties go to review, min_gap is enforced", {
  xf <- data.frame(id = "a", nm = "JONATHAN SMITH", z = "1")
  yf <- data.frame(pid = c("p1", "p2", "p3"), nm = c("JONATHAN SMITHE", "JONATHON SMITH", "XAVIER QUINN"), z = "1")
  r <- cascade_link(xf, yf, fuzzy_step("nm", block = "z", threshold = 0.8), x_id = "id", y_id = "pid", verbose = FALSE)
  expect_equal(r$links$pid, "p1")
  yt <- data.frame(pid = c("p1", "p2"), nm = c("JONATHAN SMYTH", "JONATHAN SMYTH"), z = "1")
  rt <- cascade_link(xf, yt, fuzzy_step("nm", block = "z"), x_id = "id", y_id = "pid", verbose = FALSE)
  expect_equal(nrow(rt$links), 0); expect_equal(rt$review$n_candidates, 2L)
  rg <- cascade_link(xf, yf, fuzzy_step("nm", block = "z", threshold = 0.8, min_gap = 0.5), x_id = "id", y_id = "pid", verbose = FALSE)
  expect_equal(nrow(rg$links), 0)
})

test_that("order_by breaks ties", {
  xf <- data.frame(id = "a", nm = "ANN LEE", z = "1")
  yt <- data.frame(pid = c("p1", "p2"), nm = "ANN LEE", z = "1", rank = c(2, 1))
  r <- cascade_link(xf, yt, exact_step(c("nm", "z"), unique = "best", order_by = "rank.y"),
                    x_id = "id", y_id = "pid", verbose = FALSE)
  expect_equal(r$links$pid, "p2")
})

test_that("fuzzy per-field minimum and .sim columns", {
  xf <- data.frame(id = "a", last = "BROWN", first = "BOB", z = "1")
  yf <- data.frame(pid = "p1", last = "BROWNE", first = "ROBERT", z = "1")
  st <- fuzzy_step(c("last", "first"), block = "z", threshold = 0, min_sim = c(last = 0.9))
  r <- cascade_link(xf, yf, st, x_id = "id", y_id = "pid", keep_candidates = TRUE, verbose = FALSE)
  expect_true(".sim_last" %in% names(r$candidates[[1]]))
  st2 <- fuzzy_step(c("last", "first"), block = "z", threshold = 0, min_sim = c(first = 0.9))
  expect_equal(nrow(cascade_link(xf, yf, st2, x_id = "id", y_id = "pid", verbose = FALSE)$links), 0)
})

test_that("one_to_one stops two x records taking the same y", {
  xo <- data.frame(id = c("a", "b"), nm = "ANN LEE")
  yo <- data.frame(pid = "p1", nm = "ANN LEE")
  expect_equal(nrow(cascade_link(xo, yo, exact_step("nm"), x_id = "id", y_id = "pid", verbose = FALSE)$links), 2)
  r <- cascade_link(xo, yo, exact_step("nm"), x_id = "id", y_id = "pid", one_to_one = TRUE, verbose = FALSE)
  expect_equal(nrow(r$links), 0)
})

test_that("ambiguous = 'hold' takes records out of later steps", {
  st <- list(exact_step(c("last", "first", "zip")), exact_step(c("last", "first")))
  r <- cascade_link(x, y, st, x_id = "id", y_id = "npi", ambiguous = "hold", verbose = FALSE)
  expect_equal(r$summary$records_in[2], 3L)  # d1 linked, d4 held; d2, d3, d5 go on
  r2 <- cascade_link(x, y, st, x_id = "id", y_id = "npi", verbose = FALSE)
  expect_equal(r2$summary$records_in[2], 4L)
})

test_that("max_pairs guards unblocked fuzzy steps", {
  expect_error(cascade_link(x, y, fuzzy_step("last", max_pairs = 10), x_id = "id", y_id = "npi", verbose = FALSE),
               "would compare")
})

test_that("same id name in x and y, and attach_links", {
  xs <- data.frame(id = 1:2, nm = c("A B", "C D")); ys <- data.frame(id = c(10, 20), nm = c("A B", "Z"))
  r <- cascade_link(xs, ys, exact_step("nm"), x_id = "id", verbose = FALSE)
  expect_named(r$links, c("id.x", "id.y", "step", "step_no", "score"))
  a <- attach_links(xs, r)
  expect_equal(nrow(a), 2); expect_equal(a[id == 1]$id.y, "10"); expect_true(is.na(a[id == 2]$id.y))
})

test_that("score_links and validate_steps", {
  truth <- data.frame(id = c("d1", "d2", "d3", "d4"), npi = c("n1", "n2", "n3", "n4"))
  st <- list(exact_step(c("last", "first", "zip")), fuzzy_step(c("last", "first"), block = "zip", threshold = 0.9))
  r <- cascade_link(x, y, st, x_id = "id", y_id = "npi", truth = truth, verbose = FALSE)
  s <- r$score
  expect_equal(s[step == "all steps"]$accuracy, 100)
  expect_equal(attr(s, "recall"), 2 / 4)
  v <- validate_steps(x, y, st, x_id = "id", y_id = "npi", truth = truth)
  expect_equal(v$links, c(1L, 2L)); expect_equal(v$correct, c(1L, 2L))
  expect_true(all(c("absent_links", "false_link_pct") %in% names(v)))
  # with the true NPIs removed, the 10004 step finds the other ANN LEE (n5): a false link
  expect_gte(v$absent_links[2], 1)
})
