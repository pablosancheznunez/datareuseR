two <- function() data.frame(v = c(5.1, 4.8, 6.0, 5.5, 5.2, 4.9, 5.7, 6.3, 6.8, 7.1, 6.0, 6.6, 7.4, 6.9), g = rep(c("a", "b"), each = 7))

test_that("each kind of data gets its test, with the figures of R", {
  d <- dr_read(dr_example("loans_csv"))
  same <- function(r, t) {
    expect_equal(r$p_value, t$p.value)
    expect_equal(unname(r$statistic), unname(t$statistic))
  }
  cases <- list(list(two(), "v", "g", "welch"), list(iris, "Sepal.Length", "Species", "anova"), list(iris, "Sepal.Length", "Sepal.Width", "cor"),
                list(d, "loans", "municipality", "kruskal"), list(transform(mtcars, gearbox = ifelse(am == 1, "manual", "auto")), "cyl", "gearbox", "wilcox"))
  for (k in cases) {
    r <- dr_test(k[[1]], k[[2]], k[[3]])
    d <- k[[1]]
    expect_match(r$code, switch(k[[4]], welch = "t.test", anova = "oneway.test", cor = "cor.test", kruskal = "kruskal.test", wilcox = "wilcox.test"), fixed = TRUE)
    same(r, suppressWarnings(eval(parse(text = r$code))))
  }
  # Categories
  a <- data.frame(x = rep(c("x", "y"), c(40, 60)), y = c(rep("p", 30), rep("q", 10), rep("p", 20), rep("q", 40)))
  r <- dr_test(a, "y", "x")
  same(r, chisq.test(table(a$x, a$y), correct = FALSE))
  expect_equal(r$effect$value, sqrt(r$statistic[[1]] / 100))
  b <- a[c(1:5, 31:32, 41:43, 61:70), ]
  expect_equal(dr_test(b, "y", "x")$p_value, fisher.test(table(b$x, b$y))$p.value)
  # The question can be asked the other way round.
  expect_equal(dr_test(two(), "g", "v")$p_value, dr_test(two(), "v", "g")$p_value)
})

test_that("the chosen method is used, and the other one is told", {
  m <- dr_test(two(), "v", "g", method = "means")
  k <- dr_test(two(), "v", "g", method = "ranks")
  expect_equal(k$p_value, suppressWarnings(wilcox.test(v ~ g, two()))$p.value)
  expect_equal(m$other$p_value, k$p_value)
  x <- two()
  x$v[14] <- 900
  r <- dr_test(x, "v", "g")
  expect_equal(r$test, "Mann-Whitney test")
  expect_equal(r$checks$status[2], "no")
  expect_false(r$other$agrees)
  expect_match(paste(r$text, collapse = " "), "the conclusion changes")
})

test_that("what is measured several times counts once", {
  d <- dr_read(dr_example("loans_csv"))
  r <- dr_test(d, "loans", "municipality")
  expect_equal(r$follow, "library")
  expect_equal(r$checks$status[1], "no")
  expect_match(r$text[2], "cannot be trusted")
  expect_false(any(grepl("same conclusion|real difference", r$text)))
  # Constant in each library: its mean
  r <- dr_test(d, "loans", "area_m2", id = "library")
  k <- !is.na(d$loans)
  m <- tapply(d$loans[k], d$library[k], mean)
  a <- tapply(d$area_m2[k], d$library[k], mean)
  expect_equal(r$n, 6)
  expect_equal(r$p_value, cor.test(m, a)$p.value)
  # In pairs
  r <- dr_test(d, "loans", "year", id = "library", groups = c(2019, 2020))
  w <- merge(d[d$year == 2019, c("library", "loans")], d[d$year == 2020, c("library", "loans")], by = "library")
  expect_equal(r$p_value, t.test(w$loans.x, w$loans.y, paired = TRUE)$p.value)
  r <- dr_test(d, "loans", "year", id = "library", groups = 2017:2019)
  z <- d[d$year %in% 2017:2019, ]
  expect_equal(r$p_value, friedman.test(tapply(z$loans, list(z$library, z$year), mean))$p.value)
  # Within each one: the same as a model with a level for each library
  r <- dr_test(d, "users", "year", id = "library")
  s <- summary(lm(users ~ library + year, d))$coefficients["year", ]
  expect_equal(unname(r$statistic), s[["t value"]])
  expect_equal(r$p_value, s[["Pr(>|t|)"]])
  # Two values in the same people
  p <- data.frame(who = rep(1:20, 2), when = rep(c("1 before", "2 after"), each = 20), says = c(rep("no", 15), rep("yes", 5), rep("yes", 11), rep("no", 6), rep("yes", 3)))
  r <- dr_test(p, "says", "when", id = "who")
  expect_equal(r$p_value, binom.test(11, 13)$p.value)
  expect_match(r$text[1], "11 changed to .yes. and 2 stopped")
})

test_that("the text says what the figures say, in both languages", {
  r <- dr_test(two(), "v", "g")
  expect_match(r$text[1], "higher in b (6.73) than in a (5.31)", fixed = TRUE)
  expect_match(r$text[2], "point to a real difference")
  n <- two()
  n$v <- rep(c(1, 2, 3, 4, 5, 6, 7), 2) + rep(c(0, 0.1), each = 7)
  r <- dr_test(n, "v", "g", lang = "es")
  expect_match(r$text[2], "no demuestran una diferencia")
  expect_false(any(grepl("puede explicarlo", r$text)))
  expect_match(r$write, "Prueba t de Welch: t(12) = -0,09, p = 0,932", fixed = TRUE)
  expect_output(print(r), "Para escribirlo")
  for (l in c("en", "es")) for (m in c("means", "ranks")) {
    r <- dr_test(iris, "Sepal.Length", "Species", method = m, lang = l)
    expect_equal(nrow(r$pairs), 3)
    expect_false(anyNA(unlist(r[c("question", "test", "why", "text", "write")])))
  }
})

test_that("data that cannot be compared are refused with a reason", {
  d <- dr_read(dr_example("loans_csv"))
  expect_error(dr_test(d, "loans", "nothing"), "Not a column")
  expect_error(dr_test(d, "loans", "loans"), "different columns")
  expect_error(dr_test(d[1:2, ], "loans", "area_m2"), "at least four")
  expect_error(dr_test(transform(d, k = 1), "k", "year"), "same value")
  expect_error(dr_test(d, "loans", "year", groups = c(2019, 1900)), "Not a value")
  expect_error(dr_test(data.frame(t = paste("text", 1:40), n = 1:40 / 3), "n", "t"), "too many")
  expect_error(dr_test(data.frame(v = c(1, 2, 3, 4), g = c("a", "b", "c", "c")), "v", "g"), "Fewer than two groups")
})

test_that("the interval of a difference has the sign of the sentence", {
  d <- data.frame(who = rep(1:12, 2), when = rep(c("after", "before"), each = 12),
                  hits = c(7, 8, 6, 8, 7, 7, 9, 5, 6, 8, 8, 5, 4, 5, 3, 6, 5, 4, 7, 2, 5, 4, 6, 3))
  a <- dr_test(d, "hits", "when", id = "who")
  d$when <- ifelse(d$when == "after", "z", "before")
  b <- dr_test(d, "hits", "when", id = "who")
  size <- function(x) grep("real difference between", x$text, value = TRUE)
  expect_match(size(a), "between after and before is probably between [0-9]")
  expect_equal(size(b), gsub("after", "z", size(a)))
  # The sentence for a paper keeps the order of the groups.
  expect_lt(b$effect$value, 0)
})
