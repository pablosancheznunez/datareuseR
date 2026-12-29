test_that("values, order, columns and names change, and the changes are written down", {
  d <- dr_read(dr_example("loans_csv"))
  a <- dr_adapt(d, replace = list(library = c(Sur = "South")), sort = c("year", "loans"), decreasing = c(FALSE, TRUE),
                columns = c("year", "library", "loans"), rename = c(library = "branch"))
  expect_equal(names(a), c("year", "branch", "loans"))
  expect_equal(nrow(a), nrow(d))
  expect_equal(sum(a$branch == "South"), sum(d$library == "Sur"))
  expect_false(is.unsorted(a$year))
  one <- a$loans[a$year == 2018]
  expect_equal(one[!is.na(one)], sort(one, decreasing = TRUE))
  expect_true(is.na(utils::tail(one, 1)))
  log <- attr(a, "dr_log")
  expect_equal(utils::tail(log$step, 4), c("value", "sorted", "columns", "column_name"))
  expect_equal(nrow(log), nrow(attr(d, "dr_log")) + 4)
  # Every value of a row goes on together.
  back <- merge(a, d, by = c("year", "loans"))
  expect_true(all(back$branch == ifelse(back$library == "Sur", "South", back$library)))
})

test_that("values keep the type of their column", {
  d <- data.frame(n = c(1L, 999L, 3L), x = c(1.5, 2, 2), f = factor(c("a", "b", "b")), day = as.Date("2024-01-01") + 0:2,
                  l = c(TRUE, FALSE, NA), t = c("x", NA, "y"))
  a <- dr_adapt(d, replace = list(n = c("999" = NA), x = c("2" = 2.5), f = c(b = "c"), day = c("2024-01-02" = "2024-02-02"),
                                  l = c("FALSE" = TRUE), t = c(x = "z")))
  expect_identical(a$n, c(1L, NA, 3L))
  expect_equal(a$x, c(1.5, 2.5, 2.5))
  expect_equal(levels(a$f), c("a", "c"))
  expect_equal(a$day[2], as.Date("2024-02-02"))
  expect_equal(a$l, c(TRUE, TRUE, NA))
  expect_equal(a$t, c("z", NA, "y"))
  # Two values that change places do not become the same.
  expect_equal(dr_adapt(d, replace = list(t = c(x = "y", y = "x")))$t, c("y", NA, "x"))
})

test_that("what cannot be done is said", {
  d <- data.frame(n = 1:3, t = c("a", "b", "c"))
  expect_error(dr_adapt(1), "data frame")
  expect_error(dr_adapt(d, columns = "z"), "Not in the data: z")
  expect_error(dr_adapt(d, columns = c("n", "n")), "repeats a column")
  expect_error(dr_adapt(d, rename = c(n = "t")), "already a column called 't'")
  expect_error(dr_adapt(d, rename = "x"), "new names")
  expect_error(dr_adapt(d, replace = list(n = c("9" = 1))), "'9' is not in the column 'n'")
  expect_error(dr_adapt(d, replace = list(n = c("1" = "many"))), "does not fit")
  expect_error(dr_adapt(d, replace = c(a = "b")), "must be a list")
  expect_error(dr_adapt(d, sort = "n", decreasing = c(TRUE, FALSE)), "decreasing")
  expect_equal(dr_adapt(d, rename = c(n = "t", t = "n"))$n, d$t)
})
