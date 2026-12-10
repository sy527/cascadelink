test_that("normalize and letters_only", {
  expect_equal(normalize_key(c(" O'Brien,  Jr. ", NA, "a-b")), c("OBRIEN JR", "", "A B"))
  expect_equal(letters_only("Mary-Ann 2"), "MARYANN")
})

test_that("clean_name drops credentials and keeps surnames when asked", {
  expect_equal(clean_name("Smith, John A. MD"), "SMITH JOHN A")
  expect_equal(clean_name("Mary Do, PA-C"), "MARY")
  expect_equal(clean_name("Mary Do, PA-C", keep = "DO"), "MARY DO")
})

test_that("parse_name handles both formats, commas and suffixes", {
  p <- parse_name(c("Smith, John A. MD", "JONES MARY", "Robert T. Brown Jr."))
  expect_equal(p$last, c("SMITH", "JONES", "ROBERT"))
  q <- parse_name(c("Smith, John A. MD", "Mary Jones", "Robert T. Brown Jr."), format = "first_last")
  expect_equal(q$last, c("SMITH", "JONES", "BROWN"))
  expect_equal(q$first, c("JOHN", "MARY", "ROBERT"))
  expect_equal(q$middle, c("A", "", "T"))
  expect_equal(q$suffix, c("", "", "JR"))
})

test_that("first names and middle initials", {
  expect_equal(first_name_fits(c("J", "BILL", "JON", "MARK", ""), c("JOHN", "WILLIAM", "JOHN", "SUSAN", "X")),
               c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_true(first_name_fits("BETH", "LIZZY", b_other = "BETH"))
  expect_equal(canon_first(c("Bill", "Stephen", "Zoe")), c("WILLIAM", "STEVEN", "ZOE"))
  expect_equal(canon_first("PEG", nickname_table(c(PEG = "MARGARET"))), "MARGARET")
  expect_equal(middle_initial_conflict(c("A", "ANN", "", "B"), c("B", "A", "C", "J"), a_first = c("", "", "", "JOHN")),
               c(TRUE, FALSE, FALSE, FALSE))
})

test_that("check_equal and check_within", {
  d <- data.frame(g.x = c("F", "M", ""), g.y = c("F", "F", "M"), yr.x = c(2010, 2010, NA), yr.y = c(2011, 2013, 2000))
  expect_equal(check_equal("g")(d), c(TRUE, FALSE, TRUE))
  expect_equal(check_within("yr", range = c(-Inf, 1))(d), c(TRUE, FALSE, TRUE))
})
