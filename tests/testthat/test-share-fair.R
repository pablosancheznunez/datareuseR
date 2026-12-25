one <- data.frame(year = 2023:2025, loans = c(3, 5, 4))
state <- function(r, p, v = NULL) { t <- ds_fair(one, r, v); t$state[match(p, t$principle)] }

test_that("an empty record leaves everything to be done", {
  t <- ds_fair(one, ds_record("A"))
  expect_equal(t$principle, c("F1", "F2", "F3", "F4", "A1", "A1.1", "A1.2", "A2", "I1", "I2", "I3", "R1", "R1.1", "R1.2", "R1.3"))
  expect_false("done" %in% t$state)
  expect_match(t$detail[t$principle == "F2"], "description, authors, keywords")
  expect_match(t$detail[t$principle == "R1"], "2 variables")
})

test_that("each principle changes with what it depends on", {
  v <- ds_variables(one, meaning = c(year = "Year", loans = "Loans"))
  r <- function(...) ds_record("A", description = "B", creators = "Ejemplo, Ana", publisher = "U", source = "S", limits = "L",
                               keywords = "k", licence = "CC-BY-4.0", theme = "EDUC", ...)
  p <- c("F1", "F2", "F3", "I1", "I2", "R1", "R1.1", "R1.2")
  expect_equal(state(r(), p, v), c("later", "done", "later", "done", "check", "done", "done", "done"))
  expect_equal(state(r(doi = "10.1234/ab"), c("F1", "F3"), v), c("done", "done"))
  # An address is not a persistent identifier.
  expect_equal(state(r(url = "https://example.org"), "F1", v), "later")
  expect_equal(state(r(), "R1"), "missing")
  expect_equal(state(ds_record("A", doi = "10.1234/ab"), c("F1", "F3")), c("done", "missing"))
})

test_that("only an open licence gives stars", {
  n <- function(...) sum(ds_stars(ds_record("A", ...))$reached)
  expect_equal(n(), 0)
  for (i in seq_len(nrow(datareuseR:::.ds_licences))) {
    expect_equal(n(licence = datareuseR:::.ds_licences$id[i]), if (datareuseR:::.ds_licences$open[i]) 3 else 0)
  }
  first <- function(...) ds_stars(ds_record("A", licence = "CC-BY-4.0", ...))$detail[1]
  expect_false(first() == first(url = "https://example.org"))
})

test_that("the review is written in both languages", {
  for (l in c("en", "es")) {
    expect_true(all(nzchar(unlist(ds_fair(one, ds_record("A"), lang = l)))))
    expect_false(anyNA(c(ds_stars(ds_record("A"), l)$detail, ds_fair(one, ds_record("A"), lang = l)$detail)))
  }
  expect_match(ds_fair(one, ds_record("A"), lang = "es")$label[1], "persistente")
})
