test_that("first_name_gender and check_gender", {
  tb <- first_name_gender(c(rep("MARY", 30), rep("JOHN", 25), rep("PAT", 40), "RARE"),
                          c(rep("F", 30), rep("M", 25), rep(c("F", "M"), 20), "F"))
  expect_equal(sort(tb$first), c("JOHN", "MARY", "PAT"))
  d <- data.frame(first.x = c("MARY", "MARY", "PAT", "JOHN", "MARY", "MARY"),
                  sex.y   = c("F", "M", "M", "F", "M", "M"),
                  fn.y    = c("MARY", "MARIE", "PAT", "JON", "MARY", "JOHN"))
  expect_equal(check_gender("first", "sex", tb)(d), c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
  # same first name, or y's own name contradicts its gender (JOHN recorded F? here MARY->M with y JOHN is consistent)
  expect_equal(check_gender("first", "sex", tb, y_first = "fn")(d), c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE))
  d2 <- data.frame(first.x = "MARY", sex.y = "M", fn.y = "MARY ANN")
  expect_true(check_gender("first", "sex", tb, y_first = "fn")(d2) == FALSE)
})

test_that("credential_type", {
  expect_equal(credential_type(c("SMITH JOHN DDS", "DOE JANE M.D.", "LEE ANN FNP", "BROWN BOB", "KIM PA-C")),
               c("dentist", "physician", "np", "", "pa"))
})

test_that("check_compatible and check_in", {
  f <- check_compatible("cred", "prof", allowed = list(physician = c("physician", "dentist"), np = "np"))
  d <- data.frame(cred.x = c("physician", "np", "", "pa", NA), prof.y = c("dentist", "physician", "np", "np", "x"))
  expect_equal(f(d), c(TRUE, FALSE, TRUE, TRUE, TRUE))
  d <- data.frame(t.y = c("other", "physician", "", NA))
  expect_equal(check_in("t", "other", exclude = TRUE)(d), c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(check_in("t", "physician", blank_ok = FALSE)(d), c(FALSE, TRUE, FALSE, FALSE))
})
