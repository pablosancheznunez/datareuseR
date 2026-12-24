# Does the mean describe these values well? NA when they are too few to tell.
.dr_shape <- function(v) {
  n <- length(v)
  if (n < 5) return(NA)
  s <- sqrt(mean((v - mean(v))^2))
  if (s == 0) return(TRUE)
  skew <- mean(((v - mean(v)) / s)^3)
  if (n >= 30) return(abs(skew) <= 2)
  q <- stats::quantile(v, c(0.25, 0.75), names = FALSE)
  far <- diff(q) > 0 && any(v < q[1] - 3 * diff(q) | v > q[2] + 3 * diff(q))
  abs(skew) <= 1 && !far
}

# In data that follow the same places or people over time, the column that
# says who they are, and that of the time.
.dr_unit <- function(data) {
  type <- .dr_types(data)
  n <- nrow(data)
  best <- NULL
  most <- 2
  for (t in which(type %in% c("year", "date"))) for (j in which(type %in% c("category", "identifier"))) {
    u <- length(unique(data[[j]]))
    m <- length(unique(data[[t]]))
    if (u <= most || m < 2 || u > n / 2 || m > n / 2 || u * m > 2 * n || anyNA(data[[j]])) next
    if (mean(duplicated(data[c(j, t)])) > 0.01) next
    best <- list(unit = names(data)[j], time = names(data)[t])
    most <- u
  }
  best
}

#' Which test, and what does it say?
#'
#' Answers whether a column changes with another one. It chooses a suitable
#' statistical test, checks whether it can be trusted with these data, and
#' explains the result in words.
#'
#' The test depends on what is compared:
#'
#' * A number in two groups: Welch's t-test, or Mann-Whitney. With `id`, when the
#'   same things are in both groups: paired t-test, or Wilcoxon.
#' * A number in three groups or more: Welch's analysis of variance, or
#'   Kruskal-Wallis. With `id`: Friedman.
#' * Two numbers: Pearson's correlation, or Spearman's. With `id`, when both change
#'   within each one: the correlation within them.
#' * Two categories: chi-squared, or Fisher's exact test when some
#'   combinations have few rows. With `id`, for two values: McNemar.
#'
#' With `method = "auto"`, the first test of the numbers (`"means"`) is used when the
#' mean describes the values well: in groups of fewer than 30 rows, a skewness of up
#' to 1 and no value beyond three interquartile ranges; in larger ones, a
#' skewness of up to 2. Otherwise, the second (`"ranks"`) is used, which
#' depends less on extreme values. The result of the other one is also given.
#' In a study, decide the test before looking at the results, and set it with `method`.
#'
#' Tests need independent rows. Ten yearly rows of the same library are not
#' ten libraries: `id` says who or what is repeated, so that it counts once.
#' When the data seem to follow the same things over time, a check warns of it.
#'
#' The size of the effect is called small, medium or large with the usual
#' limits of Cohen: 0.2, 0.5 and 0.8 for the difference of means; 0.1, 0.3 and
#' 0.5 for correlations and similar measures; 0.01, 0.06 and 0.14 for eta and epsilon
#' squared. They are a guide: whether a difference matters depends on the subject.
#'
#' It compares one column with another one. To take more columns into account
#' at once, a regression model is needed, such as those of [stats::lm()].
#'
#' @param data A data frame.
#' @param outcome Column that may change: a number or a category.
#' @param by Column that it may change with: groups, a number, a year or a
#'   date.
#' @param id Optional column that says who or what is measured several times.
#' @param groups Optional values of `by` to compare, e.g. `c(2019, 2020)`. With
#'   them, a year is compared as groups.
#' @param method `"auto"`, `"means"` or `"ranks"`.
#' @param lang `"en"` or `"es"`.
#' @return A list of class `dr_test`: `question`, `test`, `why` it was chosen,
#'   `statistic`, `df`, `p_value`, `effect` (its measure, value and size, and
#'   the 95% interval of `about`), `groups` (summary of each one, or table of counts),
#'   `pairs` (which groups differ, with p-values adjusted by Holm), `checks`,
#'   `other` (result of the other test), `text` (what it says), `write` (how to write
#'   it in a paper), `summary` (a table with one row, for [dr_export()]) and `code`
#'   (the same test in R without this package, when it is one line).
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' # Did loans change from 2019 to 2020 in the same libraries?
#' dr_test(d, "loans", "year", id = "library", groups = c(2019, 2020))
#'
#' # Do larger libraries lend more?
#' r <- dr_test(d, "loans", "area_m2", id = "library")
#' r$checks
#' r$write
dr_test <- function(data, outcome, by, id = NULL, groups = NULL, method = c("auto", "means", "ranks"), lang = c("en", "es")) {
  method <- match.arg(method)
  lang <- match.arg(lang)
  es <- lang == "es"
  B <- function(en, sp) if (es) sp else en
  Q <- function(x) if (es) paste0("\u00ab", x, "\u00bb") else paste0("\u201c", x, "\u201d")
  N <- function(v, k = 3) .dr_num(v, lang, k)
  F2 <- function(v) format(round(v, 2), nsmall = 2, big.mark = "", decimal.mark = B(".", ","), trim = TRUE, scientific = FALSE)
  P <- function(p) if (p < 0.001) paste("<", B("0.001", "0,001")) else paste("=", format(round(p, 3), nsmall = 3, decimal.mark = B(".", ","), scientific = FALSE))
  data <- .dr_prepare(data)
  .dr_need(data, c(outcome, by, id))
  if (length(outcome) != 1 || length(by) != 1 || length(id) > 1) stop("Give one column in `outcome`, one in `by` and one at most in `id`.", call. = FALSE)
  if (anyDuplicated(c(outcome, by, id))) stop("`outcome`, `by` and `id` must be different columns.", call. = FALSE)

  kind <- function(k) {
    v <- data[[k]]
    t <- .dr_type(v, k)
    u <- length(unique(v[!is.na(v)]))
    if (t == "empty") stop("Column '", k, "' is empty.", call. = FALSE)
    if (u < 2) stop("Column '", k, "' always has the same value.", call. = FALSE)
    if (t %in% c("number", "coordinate", "year", "date") && u > 2) return("number")
    if (u > 20) stop("Column '", k, "' has too many different values to compare them as groups.", call. = FALSE)
    "category"
  }
  total <- nrow(data)
  if (!is.null(groups)) {
    data <- data[as.character(data[[by]]) %in% as.character(groups), , drop = FALSE]
    miss <- setdiff(as.character(groups), as.character(data[[by]]))
    if (length(miss)) stop("Not a value of '", by, "': ", paste(miss, collapse = ", "), call. = FALSE)
    if (length(unique(as.character(groups))) < 2) stop("Give at least two values in `groups`.", call. = FALSE)
    total <- nrow(data)
  }
  keep <- !is.na(data[[outcome]]) & !is.na(data[[by]])
  if (!is.null(id)) keep <- keep & !is.na(data[[id]])
  data <- data[keep, , drop = FALSE]
  if (nrow(data) < 4) stop("There are not enough rows with data: at least four are needed.", call. = FALSE)
  ky <- kind(outcome)
  kx <- if (is.null(groups)) kind(by) else "category"
  # A category that may change with a number is the same question the other way round.
  yn <- outcome
  xn <- by
  if (ky == "category" && kx == "number") { yn <- by; xn <- outcome; ky <- "number"; kx <- "category" }
  y <- data[[yn]]
  x <- data[[xn]]
  y <- if (ky == "number") as.numeric(y) else factor(y)
  x <- if (kx == "number") as.numeric(x) else factor(x)
  if (kx == "category" && nlevels(x) > 20) stop("Column '", xn, "' has too many different values to compare them as groups.", call. = FALSE)
  design <- "rows"
  noun <- B("rows", "filas")
  averaged <- FALSE
  said <- character(0)
  follow <- if (is.null(id)) .dr_unit(data)

  if (!is.null(id)) {
    u <- factor(data[[id]])
    noun <- B(paste("values of", Q(id)), paste("valores de", Q(id)))
    same <- function(v) all(tapply(as.integer(factor(v)), u, function(z) length(unique(z))) == 1)
    if (kx == "number") {
      if (same(x)) {
        averaged <- anyDuplicated(u) > 0
        y <- as.numeric(tapply(y, u, mean))
        x <- as.numeric(tapply(x, u, mean))
        design <- "units"
      } else {
        design <- "within"
        noun <- B("rows", "filas")
      }
    } else if (same(x)) {
      if (ky == "category") {
        if (!same(y)) stop("Column '", yn, "' changes within the same value of '", id, "'. Keep one row for each one.", call. = FALSE)
        one <- !duplicated(u)
        y <- y[one]
        x <- x[one]
      } else {
        averaged <- anyDuplicated(u) > 0
        first <- x[match(levels(u), u)]
        y <- as.numeric(tapply(y, u, mean))
        x <- first
      }
      design <- "units"
    } else {
      design <- "pairs"
      if (ky == "category" && (nlevels(x) != 2 || nlevels(y) != 2)) {
        stop("With `id`, two categories can only be compared when each has two values.", call. = FALSE)
      }
      if (ky == "category" && anyDuplicated(data.frame(u, x))) stop("There are several rows for the same '", id, "' and '", xn, "'.", call. = FALSE)
      wide <- tapply(as.numeric(y), list(u, x), mean)
      full <- stats::complete.cases(wide)
      if (sum(full) < 3) stop("Fewer than three values of '", id, "' have data in all the groups. Compare fewer groups.", call. = FALSE)
      if (any(!full)) said <- c(said, B(sprintf("Left out, without data in all the groups: %d %s.", sum(!full), noun), sprintf("Fuera, por no tener datos en todos los grupos: %d %s.", sum(!full), noun)))
      averaged <- anyDuplicated(data.frame(u, x)) > 0
      wide <- wide[full, , drop = FALSE]
    }
  }
  if (kx == "category" && design != "pairs" && ky == "number") {
    if (nlevels(x) < 2) stop("Fewer than two groups have two or more values to compare.", call. = FALSE)
    few <- names(which(table(x) < 2))
    if (length(few)) {
      if (nlevels(x) - length(few) < 2) stop("Fewer than two groups have two or more values to compare.", call. = FALSE)
      said <- c(said, paste0(B("Groups with a single value were left out: ", "Se han dejado fuera los grupos con un solo valor: "), paste(few, collapse = ", "), "."))
      ok <- !x %in% few
      y <- y[ok]
      x <- factor(x[ok])
    }
    if (length(unique(y)) < 2) stop("Column '", yn, "' always has the same value.", call. = FALSE)
  }

  add_check <- function(check, status, detail) {
    checks <<- rbind(checks, data.frame(check = check, status = status, detail = detail, stringsAsFactors = FALSE))
  }
  checks <- NULL
  # Can each row count as a different case?
  if (design == "rows" && is.null(follow)) {
    add_check(B("Independent rows", "Filas independientes"), "ask",
      B("Only you can know it: each row must be a different case. If the same person or place appears several times, say which column names it.",
        "Solo t\u00fa puedes saberlo: cada fila tiene que ser un caso distinto. Si la misma persona o el mismo lugar aparece varias veces, indica qu\u00e9 columna lo nombra."))
  } else if (design == "rows") {
    who <- if (follow$unit %in% c(outcome, by)) follow$time else follow$unit
    if (who %in% c(outcome, by)) who <- NULL
    add_check(B("Independent rows", "Filas independientes"), "no", paste0(
      B(sprintf("The rows repeat the same values of %s in each %s, so p is smaller than it should be.", Q(follow$unit), Q(follow$time)),
        sprintf("Las filas repiten los mismos valores de %s en cada %s, as\u00ed que p sale m\u00e1s peque\u00f1a de lo debido.", Q(follow$unit), Q(follow$time))),
      if (!is.null(who)) B(sprintf(" Use id = \"%s\".", who), sprintf(" Usa id = \"%s\".", who))))
  } else {
    add_check(B("Independent rows", "Filas independientes"), "yes", switch(design,
      units = if (averaged) B(sprintf("Each value of %s counts once, with its mean.", Q(id)), sprintf("Cada valor de %s cuenta una vez, con su media.", Q(id))) else
        B(sprintf("Each value of %s counts once.", Q(id)), sprintf("Cada valor de %s cuenta una vez.", Q(id))),
      pairs = B(sprintf("Each value of %s is compared with itself.", Q(id)), sprintf("Cada valor de %s se compara consigo mismo.", Q(id))),
      within = B(sprintf("Only the changes within each value of %s are measured.", Q(id)), sprintf("Solo se miden los cambios dentro de cada valor de %s.", Q(id)))))
  }
  quiet <- function(e) suppressWarnings(e)
  effect <- function(measure, value, cuts, about = NA_character_, low = NA_real_, high = NA_real_, scale = value) {
    i <- findInterval(abs(scale), cuts) + 1
    data.frame(measure = measure, value = value, size = B(c("very small", "small", "medium", "large"), c("muy peque\u00f1o", "peque\u00f1o", "mediano", "grande"))[i],
               about = about, low = low, high = high, stringsAsFactors = FALSE)
  }
  r_cuts <- c(0.1, 0.3, 0.5)
  tests <- list(
    welch = B("Welch's t-test", "Prueba t de Welch"), mann = B("Mann-Whitney test", "Prueba de Mann-Whitney"),
    anova = B("Welch's analysis of variance", "An\u00e1lisis de la varianza de Welch"), kruskal = B("Kruskal-Wallis test", "Prueba de Kruskal-Wallis"),
    paired = B("Paired t-test", "Prueba t para datos emparejados"), signed = B("Wilcoxon signed-rank test", "Prueba de los rangos con signo de Wilcoxon"),
    friedman = B("Friedman test", "Prueba de Friedman"), pearson = B("Pearson's correlation", "Correlaci\u00f3n de Pearson"),
    spearman = B("Spearman's correlation", "Correlaci\u00f3n de Spearman"), within = B("Correlation within each unit", "Correlaci\u00f3n dentro de cada unidad"),
    chi = B("Chi-squared test", "Prueba de ji cuadrado"), fisher = B("Fisher's exact test", "Prueba exacta de Fisher"), mcnemar = B("McNemar's exact test", "Prueba exacta de McNemar"))
  summary_of <- function(v) data.frame(n = length(v), mean = mean(v), sd = stats::sd(v), median = stats::median(v), min = min(v), max = max(v))
  pairs <- groups_table <- other <- NULL
  gives <- list(means = B("the mean describes these values well", "la media describe bien estos valores"),
                ranks = B("there are extreme or very uneven values, which pull the mean", "hay valores extremos o muy desiguales, que arrastran la media"),
                asked = B("you chose it", "la has elegido t\u00fa"))

  if (kx == "category" && ky == "number") {
    # A number in groups
    two <- if (design == "pairs") ncol(wide) == 2 else nlevels(x) == 2
    lev <- if (design == "pairs") colnames(wide) else levels(x)
    parts <- if (design == "pairs") lapply(seq_along(lev), function(j) unname(wide[, j])) else unname(split(y, x))
    groups_table <- cbind(data.frame(group = lev, stringsAsFactors = FALSE), do.call(rbind, lapply(parts, summary_of)))
    n <- if (design == "pairs") nrow(wide) else length(y)
    judged <- if (design == "pairs") list(if (two) parts[[1]] - parts[[2]] else 0) else parts
    if (design == "pairs" && all(vapply(parts, function(p) all(p == parts[[1]]), NA))) stop("The values are the same in all the groups.", call. = FALSE)
    shape <- vapply(judged, .dr_shape, NA)
    flat <- vapply(judged, function(v) stats::var(v) == 0, NA)
    no_means <- if (two) all(flat) else any(flat)
    use <- if (design == "pairs" && !two) "ranks" else if (no_means) "ranks" else if (method != "auto") method else if (any(!shape, na.rm = TRUE)) "ranks" else "means"
    run <- function(use) {
      if (two && design == "pairs") {
        if (use == "means") {
          t <- stats::t.test(parts[[1]], parts[[2]], paired = TRUE)
          dif <- parts[[1]] - parts[[2]]
          list(key = "paired", t = t, effect = effect("Cohen's d", mean(dif) / stats::sd(dif), c(0.2, 0.5, 0.8), "difference", t$conf.int[1], t$conf.int[2]))
        } else {
          dif <- parts[[1]] - parts[[2]]
          dif <- dif[dif != 0]
          k <- rank(abs(dif))
          list(key = "signed", t = quiet(stats::wilcox.test(parts[[1]], parts[[2]], paired = TRUE)), effect = effect(B("rank-biserial correlation", "correlaci\u00f3n biserial de rangos"), sum(k * sign(dif)) / sum(k), r_cuts))
        }
      } else if (two) {
        if (use == "means") {
          t <- stats::t.test(parts[[1]], parts[[2]])
          s <- sqrt((stats::var(parts[[1]]) + stats::var(parts[[2]])) / 2)
          list(key = "welch", t = t, effect = effect("Cohen's d", (mean(parts[[1]]) - mean(parts[[2]])) / s, c(0.2, 0.5, 0.8), "difference", t$conf.int[1], t$conf.int[2]))
        } else {
          t <- quiet(stats::wilcox.test(parts[[1]], parts[[2]]))
          list(key = "mann", t = t, effect = effect(B("rank-biserial correlation", "correlaci\u00f3n biserial de rangos"), 2 * unname(t$statistic) / length(parts[[1]]) / length(parts[[2]]) - 1, r_cuts))
        }
      } else if (design == "pairs") {
        t <- stats::friedman.test(wide)
        list(key = "friedman", t = t, effect = effect(B("Kendall's W", "W de Kendall"), unname(t$statistic) / (nrow(wide) * (ncol(wide) - 1)), r_cuts))
      } else if (use == "means") {
        g <- mean(y)
        m <- vapply(parts, mean, 0)
        list(key = "anova", t = stats::oneway.test(y ~ x), effect = effect(B("eta squared", "eta cuadrado"), sum(lengths(parts) * (m - g)^2) / sum((y - g)^2), c(0.01, 0.06, 0.14)))
      } else {
        t <- stats::kruskal.test(y, x)
        list(key = "kruskal", t = t, effect = effect(B("epsilon squared", "\u00e9psilon cuadrado"), unname(t$statistic) / (length(y) - 1), c(0.01, 0.06, 0.14)))
      }
    }
    res <- run(use)
    if (!(design == "pairs" && !two)) other <- tryCatch(run(setdiff(c("means", "ranks"), use)), error = function(e) NULL)
    if (length(lev) > 2 && length(lev) <= 10) {
      ij <- utils::combn(length(lev), 2)
      p <- apply(ij, 2, function(k) {
        a <- parts[[k[1]]]
        b <- parts[[k[2]]]
        tryCatch(quiet(if (use == "means") stats::t.test(a, b) else stats::wilcox.test(a, b, paired = design == "pairs"))$p.value, error = function(e) NA_real_)
      })
      mid <- if (use == "means") groups_table$mean else groups_table$median
      pairs <- data.frame(a = lev[ij[1, ]], b = lev[ij[2, ]], difference = mid[ij[1, ]] - mid[ij[2, ]], p_adjusted = stats::p.adjust(p, "holm"), stringsAsFactors = FALSE)
    }
    few_groups <- min(lengths(parts))
    what <- B("difference", "diferencia")
    question <- B(sprintf("Does %s change with %s?", Q(yn), Q(xn)), sprintf("\u00bfCambia %s seg\u00fan %s?", Q(yn), Q(xn)))
    why <- paste0(if (design == "pairs") B(sprintf("It compares a number in %d groups with the same %s", length(lev), noun), sprintf("Compara un n\u00famero en %d grupos con los mismos %s", length(lev), noun)) else
      B(sprintf("It compares a number in %d groups", length(lev)), sprintf("Compara un n\u00famero en %d grupos", length(lev))),
      if (design == "pairs" && !two) B(", by the order of the values in each one.", ", por el orden de los valores en cada uno.") else
        if (method != "auto" && !no_means) paste0(B(", and ", ", y "), gives$asked, ".") else if (no_means) B(", and the values do not vary within some group.", ", y en alg\u00fan grupo los valores no var\u00edan.") else paste0(B(", and ", ", y "), gives[[use]], "."))
    if (!(design == "pairs" && !two)) {
      bad <- if (design == "pairs") character(0) else lev[which(!shape)]
      add_check(B("The mean describes the values", "La media describe los valores"), if (any(!shape, na.rm = TRUE)) "no" else if (anyNA(shape)) "ask" else "yes",
        if (any(!shape, na.rm = TRUE)) paste0(B("There are extreme or very uneven values", "Hay valores extremos o muy desiguales"), if (length(bad)) paste0(B(" in ", " en "), paste(bad, collapse = ", ")), ". ",
            if (use == "ranks") B("That is why their order is compared.", "Por eso se compara su orden.") else B("Compare with the result by ranks.", "Compara con el resultado por rangos.")) else
          if (anyNA(shape)) B("Some group has fewer than five values: it cannot be known.", "Alg\u00fan grupo tiene menos de cinco valores: no se puede saber.") else
            B("Without extreme values that pull it.", "Sin valores extremos que la arrastren."))
    }
    if (two) {
      a <- groups_table[1, ]
      b <- groups_table[2, ]
      up <- if (use == "means") a$mean >= b$mean else res$effect$value >= 0
      hi <- if (up) a else b
      lo <- if (up) b else a
      if (use == "means") {
        found <- if (a$mean == b$mean) B("In these data, both means are the same.", "En estos datos, las dos medias son iguales.") else
          B(sprintf("In these data, the mean of %s is higher in %s (%s) than in %s (%s): %s more.", Q(yn), hi$group, N(hi$mean), lo$group, N(lo$mean), N(hi$mean - lo$mean)),
            sprintf("En estos datos, la media de %s es mayor en %s (%s) que en %s (%s): %s m\u00e1s.", Q(yn), hi$group, N(hi$mean), lo$group, N(lo$mean), N(hi$mean - lo$mean)))
      } else if (design == "pairs") {
        d <- parts[[1]] - parts[[2]]
        w <- if (up) sum(d > 0) else sum(d < 0)
        found <- B(sprintf("In these data, %s is higher in %s than in %s in %d of the %d %s.", Q(yn), hi$group, lo$group, w, n, noun),
                   sprintf("En estos datos, %s es mayor en %s que en %s en %d de los %d %s.", Q(yn), hi$group, lo$group, w, n, noun))
      } else {
        found <- B(sprintf("In these data, if you take one value of %s and one of %s, that of %s is the higher one %s%% of the times, counting ties as half. The medians are %s and %s.", hi$group, lo$group, hi$group, N(100 * (abs(res$effect$value) + 1) / 2), N(hi$median), N(lo$median)),
                   sprintf("En estos datos, si coges un valor de %s y otro de %s, el de %s es el mayor el %s %% de las veces, contando los empates como la mitad. Las medianas son %s y %s.", hi$group, lo$group, hi$group, N(100 * (abs(res$effect$value) + 1) / 2), N(hi$median), N(lo$median)))
      }
    } else {
      mid <- if (use == "means") groups_table$mean else groups_table$median
      i <- which.max(mid)
      j <- which.min(mid)
      found <- B(sprintf("In these data, the highest %s of %s is that of %s (%s), and the lowest that of %s (%s).", if (use == "means") "mean" else "median", Q(yn), lev[i], N(mid[i]), lev[j], N(mid[j])),
                 sprintf("En estos datos, la %s de %s m\u00e1s alta es la de %s (%s), y la m\u00e1s baja la de %s (%s).", if (use == "means") "media" else "mediana", Q(yn), lev[i], N(mid[i]), lev[j], N(mid[j])))
    }
  } else if (kx == "number") {
    # Two numbers
    if (length(unique(x)) < 2) stop("Column '", xn, "' always has the same value.", call. = FALSE)
    if (length(unique(y)) < 2) stop("Column '", yn, "' always has the same value.", call. = FALSE)
    n <- few_groups <- length(y)
    if (n < 4) stop("There are not enough rows with data: at least four are needed.", call. = FALSE)
    what <- B("relation", "relaci\u00f3n")
    if (design == "within") {
      cx <- x - stats::ave(x, u)
      cy <- y - stats::ave(y, u)
      df <- n - nlevels(u) - 1
      if (df < 3) stop("There are not enough rows with data: at least four are needed.", call. = FALSE)
      if (sum(cy^2) < 1e-12 * sum(y^2)) stop("Column '", yn, "' does not change within each value of '", id, "'.", call. = FALSE)
      r <- max(-1, min(1, sum(cx * cy) / sqrt(sum(cx^2) * sum(cy^2))))
      t <- r * sqrt(df / max(1 - r^2, 1e-15))
      ci <- tanh(atanh(max(-1 + 1e-15, min(1 - 1e-15, r))) + c(-1, 1) * stats::qnorm(0.975) / sqrt(df - 1))
      res <- list(key = "within", t = list(statistic = c(t = t), parameter = c(df = df), p.value = 2 * stats::pt(-abs(t), df)), effect = effect("r", r, r_cuts, "r", ci[1], ci[2]))
      shape <- c(.dr_shape(cx), .dr_shape(cy))
      use <- "means"
      sx <- cx
      sy <- cy
    } else {
      shape <- c(.dr_shape(x), .dr_shape(y))
      sx <- x
      sy <- y
    }
    bent <- NA
    if (n >= 10 && length(unique(sx)) >= 4) {
      z <- as.numeric(scale(sx))
      one <- stats::lm(sy ~ z)
      two <- stats::lm(sy ~ z + I(z^2))
      left <- sum(stats::residuals(one)^2)
      gain <- left - sum(stats::residuals(two)^2)
      all_ <- sum((sy - mean(sy))^2)
      p2 <- if (left > 1e-10 * all_) quiet(stats::anova(one, two))$`Pr(>F)`[2] else 1
      bent <- isTRUE(p2 < 0.01) && gain / all_ > 0.05
    }
    if (design != "within") {
      use <- if (method != "auto") method else if (any(!shape, na.rm = TRUE) || isTRUE(bent)) "ranks" else "means"
      run <- function(use) if (use == "means") {
        t <- stats::cor.test(x, y)
        ci <- if (is.null(t$conf.int)) c(NA_real_, NA_real_) else t$conf.int
        list(key = "pearson", t = t, effect = effect("r", unname(t$estimate), r_cuts, "r", ci[1], ci[2]))
      } else {
        t <- quiet(stats::cor.test(x, y, method = "spearman", exact = FALSE))
        list(key = "spearman", t = t, effect = effect("rho", unname(t$estimate), r_cuts))
      }
      res <- run(use)
      other <- run(setdiff(c("means", "ranks"), use))
    }
    question <- B(sprintf("Do %s and %s go together?", Q(yn), Q(xn)), sprintf("\u00bfVan juntos %s y %s?", Q(yn), Q(xn)))
    why <- paste0(if (design == "within") B(sprintf("It relates two numbers that change within each value of %s.", Q(id)), sprintf("Relaciona dos n\u00fameros que cambian dentro de cada valor de %s.", Q(id))) else
      paste0(B("It relates two numbers, and ", "Relaciona dos n\u00fameros, y "), if (method != "auto") gives$asked else if (isTRUE(bent)) B("they do not follow a straight line", "no siguen una l\u00ednea recta") else
        if (use == "means") B("they do not have extreme values", "no tienen valores extremos") else gives$ranks, "."))
    add_check(B("Without extreme values", "Sin valores extremos"), if (any(!shape, na.rm = TRUE)) "no" else if (anyNA(shape)) "ask" else "yes",
      if (any(!shape, na.rm = TRUE)) B(paste0("There are extreme or very uneven values. ", if (use == "ranks") "That is why their order is compared." else "One of them can change the result: look at the chart."),
                                       paste0("Hay valores extremos o muy desiguales. ", if (use == "ranks") "Por eso se compara su orden." else "Uno solo puede cambiar el resultado: mira el gr\u00e1fico.")) else
        if (anyNA(shape)) B("There are fewer than five values: it cannot be known.", "Hay menos de cinco valores: no se puede saber.") else B("None stands far from the rest.", "Ninguno queda lejos de los dem\u00e1s."))
    add_check(B("In a straight line", "En l\u00ednea recta"), if (is.na(bent)) "ask" else if (bent) "no" else "yes",
      if (is.na(bent)) B("There are too few values to tell: look at the chart.", "Hay pocos valores para saberlo: mira el gr\u00e1fico.") else if (bent) B("The relation bends, and a single number does not describe it well: look at the chart.", "La relaci\u00f3n se curva, y un solo n\u00famero no la describe bien: mira el gr\u00e1fico.") else
        B("No clear curve was found.", "No se ha encontrado una curva clara."))
    r <- res$effect$value
    inside <- if (design == "within") B(sprintf(" within each value of %s", Q(id)), sprintf(" dentro de cada valor de %s", Q(id))) else ""
    found <- if (abs(r) < 0.1) B(sprintf("In these data, %s hardly changes when %s rises%s.", Q(yn), Q(xn), inside), sprintf("En estos datos, %s apenas cambia cuando sube %s%s.", Q(yn), Q(xn), inside)) else
      B(sprintf("In these data, when %s rises, %s tends to %s%s.", Q(xn), Q(yn), if (r > 0) "rise" else "fall", inside), sprintf("En estos datos, cuando sube %s, %s tiende a %s%s.", Q(xn), Q(yn), if (r > 0) "subir" else "bajar", inside))
  } else if (design == "pairs") {
    # The same things, two values before and after
    n <- few_groups <- nrow(wide)
    yes <- levels(y)[2]
    b <- sum(wide[, 1] == 1 & wide[, 2] == 2)
    c <- sum(wide[, 1] == 2 & wide[, 2] == 1)
    if (b + c == 0) stop("The values are the same in all the groups.", call. = FALSE)
    t <- stats::binom.test(b, b + c)
    res <- list(key = "mcnemar", t = list(statistic = NULL, parameter = NULL, p.value = t$p.value), effect = effect("Cohen's g", b / (b + c) - 0.5, c(0.05, 0.15, 0.25)))
    lev <- colnames(wide)
    groups_table <- data.frame(group = lev, stringsAsFactors = FALSE)
    for (k in 1:2) groups_table[[levels(y)[k]]] <- colSums(wide == k)
    what <- B("difference", "diferencia")
    question <- B(sprintf("Does %s change with %s?", Q(yn), Q(xn)), sprintf("\u00bfCambia %s seg\u00fan %s?", Q(yn), Q(xn)))
    why <- B(sprintf("It compares two values in the same %s, before and after.", noun), sprintf("Compara dos valores en los mismos %s, antes y despu\u00e9s.", noun))
    found <- B(sprintf("In these data, from %s to %s, %d changed to %s and %d stopped being so.", lev[1], lev[2], b, Q(yes), c),
               sprintf("En estos datos, de %s a %s, %d pasaron a %s y %d dejaron de serlo.", lev[1], lev[2], b, Q(yes), c))
  } else {
    # Two categories
    x <- factor(x)
    y <- factor(y)
    if (nlevels(x) < 2 || nlevels(y) < 2) stop("Column '", if (nlevels(x) < 2) xn else yn, "' always has the same value.", call. = FALSE)
    tab <- table(x, y)
    n <- sum(tab)
    few_groups <- min(rowSums(tab))
    t <- quiet(stats::chisq.test(tab, correct = FALSE))
    low <- mean(t$expected < 5)
    fits <- low <= 0.2 && min(t$expected) >= 1
    small <- min(dim(tab)) - 1
    v <- sqrt(unname(t$statistic) / n / small)
    e <- effect(B("Cramer's V", "V de Cramer"), v, r_cuts, scale = v * sqrt(small))
    ex <- if (!fits && (n <= 500 || all(dim(tab) == 2))) tryCatch(stats::fisher.test(tab, workspace = 2e6), error = function(e) NULL)
    res <- if (is.null(ex)) list(key = "chi", t = t, effect = e) else list(key = "fisher", t = list(statistic = NULL, parameter = NULL, p.value = ex$p.value), effect = e)
    if (!is.null(ex)) other <- list(key = "chi", t = t)
    m <- unclass(tab)
    groups_table <- cbind(data.frame(group = rownames(m), stringsAsFactors = FALSE), as.data.frame.matrix(m), row.names = NULL)
    what <- B("relation", "relaci\u00f3n")
    question <- B(sprintf("Does %s change with %s?", Q(yn), Q(xn)), sprintf("\u00bfCambia %s seg\u00fan %s?", Q(yn), Q(xn)))
    why <- if (is.null(ex)) B("It compares two categories by the number of rows of each combination.", "Compara dos categor\u00edas por el n\u00famero de filas de cada combinaci\u00f3n.") else
      B("It compares two categories, and some combinations have few rows.", "Compara dos categor\u00edas, y algunas combinaciones tienen pocas filas.")
    add_check(B("Enough rows in each combination", "Filas suficientes en cada combinaci\u00f3n"), if (fits) "yes" else "no",
      if (fits) B("Almost all have five or more expected.", "En casi todas se esperan cinco o m\u00e1s.") else if (is.null(ex)) B("Some have too few, and p is only approximate. Put together the less frequent values.", "En algunas hay muy pocas, y p es solo aproximada. Junta los valores menos frecuentes.") else
        B("Some have few. That is why an exact test is used.", "En algunas hay pocas. Por eso se usa una prueba exacta."))
    k <- which(t$stdres == max(t$stdres), arr.ind = TRUE)[1, ]
    found <- B(sprintf("In these data, %s and %s appear together more than expected: %s times, against %s if they had nothing to do with each other.", Q(rownames(tab)[k[1]]), Q(colnames(tab)[k[2]]), N(tab[k[1], k[2]]), N(t$expected[k[1], k[2]])),
               sprintf("En estos datos, %s y %s coinciden m\u00e1s de lo esperado: %s veces, frente a %s si no tuvieran nada que ver.", Q(rownames(tab)[k[1]]), Q(colnames(tab)[k[2]]), N(tab[k[1], k[2]]), N(t$expected[k[1], k[2]])))
  }
  p <- unname(res$t$p.value)
  if (!is.finite(p)) stop("The test cannot be calculated with these data.", call. = FALSE)
  clear <- p < 0.05
  numbers <- kx == "number"
  enough <- few_groups >= if (numbers) 10 else 5
  risk <- if (enough) "." else if (clear) B(": the size of the effect is not precise.", ": el tama\u00f1o del efecto es poco preciso.") else
    B(sprintf(": a real %s can easily go unnoticed.", what), sprintf(": una %s real puede pasar desapercibida.", what))
  add_check(B("Enough data", "Datos suficientes"), if (enough) "yes" else "no", paste0(if (numbers || design == "pairs") paste(N(few_groups), noun) else
    B(paste("The smallest group has", N(few_groups)), paste("El grupo m\u00e1s peque\u00f1o tiene", N(few_groups))), risk))
  if (design == "within" && .dr_type(data[[xn]], xn) %in% c("year", "date")) {
    add_check(B("Time", "Tiempo"), "ask", B("Values that follow each other in time tend to look alike, and then p is smaller than it should be.", "Los valores seguidos en el tiempo suelen parecerse, y entonces p sale m\u00e1s peque\u00f1a de lo debido."))
  }

  e <- res$effect
  # What p means, without saying more than it does.
  share <- if (p < 0.001) B("fewer than 0.1%", "menos del 0,1 %") else if (p > 0.999) B("almost 100%", "casi el 100 %") else paste0(N(100 * p, 2), B("%", " %"))
  meaning <- paste(B(sprintf("If there were really no %s, chance alone would give one at least this large in %s of the studies like this one.", what, share),
                     sprintf("Si en realidad no hubiera %s, el azar dar\u00eda una al menos as\u00ed de grande en %s de los estudios como este.", what, if (p >= 0.001 && p <= 0.999) paste("el", share) else share)),
                   # Without independent rows, nothing can be concluded from p.
                   if (checks$status[1] == "no") B("But the rows are not independent, so this figure cannot be trusted: see the checks.", "Pero las filas no son independientes, as\u00ed que esta cifra no es de fiar: mira las comprobaciones.") else
                   if (clear) B(sprintf("That is seldom, so the data point to a real %s.", what), sprintf("Es poco, as\u00ed que los datos apuntan a una %s real.", what)) else
                     B(sprintf("That is not rare, so the data do not show a %s. It does not prove that there is none.", what), sprintf("No es raro, as\u00ed que los datos no demuestran una %s. Eso no prueba que no la haya.", what)))
  size <- B(sprintf("The effect in these data is %s (%s = %s).", e$size, e$measure, F2(e$value)), sprintf("El efecto en estos datos es %s (%s = %s).", e$size, sub("^Cohen's (.)$", "\\1 de Cohen", e$measure), F2(e$value)))
  if (!is.na(e$low)) size <- paste(size, if (e$about == "difference") B(sprintf("The real difference between %s and %s is probably between %s and %s.", lev[1], lev[2], N(e$low), N(e$high)), sprintf("La diferencia real entre %s y %s estar\u00e1 probablemente entre %s y %s.", lev[1], lev[2], N(e$low), N(e$high))) else
    B(sprintf("The real correlation is probably between %s and %s.", F2(e$low), F2(e$high)), sprintf("La correlaci\u00f3n real estar\u00e1 probablemente entre %s y %s.", F2(e$low), F2(e$high))))
  text <- c(found, meaning, size)
  if (!is.null(pairs) && clear && checks$status[1] != "no") {
    k <- which(pairs$p_adjusted < 0.05)
    text <- c(text, if (length(k)) paste0(B("Compared two by two, these are different: ", "Comparados de dos en dos, son distintos: "), paste(paste(pairs$a[k], B("and", "y"), pairs$b[k])[seq_len(min(6, length(k)))], collapse = "; "), if (length(k) > 6) B(sprintf("; and %d more", length(k) - 6), sprintf("; y %d m\u00e1s", length(k) - 6)), ".") else
      B("Compared two by two, no pair is clearly different: more data are needed to know which ones are.", "Comparados de dos en dos, ninguna pareja es claramente distinta: hacen falta m\u00e1s datos para saber cu\u00e1les lo son."))
  }
  if (!is.null(other) && is.finite(other$t$p.value)) {
    q <- unname(other$t$p.value)
    other <- list(test = tests[[other$key]], p_value = q, agrees = (q < 0.05) == clear)
    if (checks$status[1] != "no") text <- c(text, if (other$agrees) B(sprintf("Another test leads to the same conclusion: %s, p %s.", other$test, P(q)), sprintf("Con otra prueba se llega a la misma conclusi\u00f3n: %s, p %s.", other$test, P(q))) else
      B(sprintf("Be careful: with another test the conclusion changes: %s, p %s.", other$test, P(q)), sprintf("Cuidado: con otra prueba la conclusi\u00f3n cambia: %s, p %s.", other$test, P(q))))
  } else other <- NULL
  if (clear && checks$status[1] != "no") text <- c(text, B("It does not say why: a third thing may explain it.", "No dice por qu\u00e9: puede explicarlo una tercera cosa."))
  left <- total - sum(keep)
  if (left > 0) said <- c(said, B(sprintf("Rows left out, without data: %s.", N(left)), sprintf("Filas que se han dejado fuera, sin datos: %s.", N(left))))

  # As it is written in a paper
  s <- res$t$statistic
  df <- res$t$parameter
  sym <- switch(res$key, welch = , paired = , within = "t", mann = "U", signed = "W", anova = "F", kruskal = "H", friedman = , chi = "\u03c7\u00b2", pearson = "t", spearman = "S", "")
  short <- c("eta squared" = "\u03b7\u00b2", "eta cuadrado" = "\u03b7\u00b2", "epsilon squared" = "\u03b5\u00b2", "\u00e9psilon cuadrado" = "\u03b5\u00b2", "Cohen's d" = "d", "Cohen's g" = "g", "Cramer's V" = "V", "V de Cramer" = "V", "Kendall's W" = "W", "W de Kendall" = "W")
  sign <- if (e$measure %in% names(short)) short[[e$measure]] else if (grepl("biserial", e$measure)) "r" else if (e$measure == "rho") "\u03c1" else e$measure
  dfs <- if (length(df)) paste0("(", paste(vapply(df, function(z) if (abs(z - round(z)) < 1e-6) format(round(z), scientific = FALSE) else F2(z), ""), collapse = B(", ", "; ")), ")") else ""
  between <- if (!is.na(e$low)) paste0(B(", 95% CI ", ", IC del 95 % "), if (e$about == "difference") B("of the difference ", "de la diferencia "), "[", if (e$about == "difference") N(e$low) else F2(e$low), B(", ", "; "), if (e$about == "difference") N(e$high) else F2(e$high), "]") else ""
  write <- paste0(tests[[res$key]], ": ", if (nzchar(sym) && res$key != "spearman") paste0(sym, dfs, " = ", F2(s), ", "), "p ", P(p), ", ", sign, " = ", F2(e$value), between, ", n = ", N(n), ".")
  if (ky == "number" && kx == "category" && length(lev) <= 6) {
    write <- paste(write, paste0(paste(sprintf(if (use == "means") B("%s: M = %s, SD = %s", "%s: M = %s, DT = %s") else B("%s: median = %s, n = %s", "%s: mediana = %s, n = %s"), lev,
      if (use == "means") N(groups_table$mean) else N(groups_table$median), if (use == "means") N(groups_table$sd) else N(groups_table$n)), collapse = "; "), "."))
  }

  # The same without this package
  tick <- function(k) if (make.names(k) == k) k else paste0("`", k, "`")
  code <- NULL
  if (design == "rows" && !any(grepl("single value|un solo valor", said)) && !inherits(data[[yn]], "Date") && !(kx == "number" && inherits(data[[xn]], "Date"))) {
    sub_ <- if (!is.null(groups)) paste0(", subset = ", tick(by), " %in% ", paste(deparse(groups, width.cutoff = 500), collapse = ""))
    f <- paste0(tick(yn), " ~ ", tick(xn), ", data = d", sub_)
    both <- paste0("table(na.omit(d[c(", paste(encodeString(c(xn, yn), quote = "\""), collapse = ", "), ")]))")
    code <- switch(res$key, welch = paste0("t.test(", f, ")"), mann = paste0("wilcox.test(", f, ")"), anova = paste0("oneway.test(", f, ")"), kruskal = paste0("kruskal.test(", f, ")"),
      pearson = paste0("cor.test(~ ", tick(xn), " + ", tick(yn), ", data = d)"), spearman = paste0("cor.test(~ ", tick(xn), " + ", tick(yn), ", data = d, method = \"spearman\", exact = FALSE)"),
      chi = if (is.null(groups)) paste0("chisq.test(", both, ", correct = FALSE)"), fisher = if (is.null(groups)) paste0("fisher.test(", both, ", workspace = 2e6)"))
  }
  one <- data.frame(outcome = yn, by = xn, test = tests[[res$key]], statistic = if (length(s)) unname(s) else NA_real_, df = if (length(df)) paste(vapply(df, function(z) format(round(z, 2), scientific = FALSE), ""), collapse = ", ") else NA_character_,
                    p_value = p, effect = e$measure, value = e$value, size = e$size, n = n, stringsAsFactors = FALSE)
  row.names(groups_table) <- NULL
  structure(list(question = question, test = tests[[res$key]], why = why, statistic = s, df = df, p_value = p, effect = e, groups = groups_table, pairs = pairs, checks = checks,
                 other = other, text = text, notes = said, write = write, summary = one, code = code, n = n, follow = if (!is.null(follow)) who, lang = lang), class = "dr_test")
}

#' @export
print.dr_test <- function(x, ...) {
  es <- x$lang == "es"
  say <- function(...) cat(strwrap(paste0(...), width = 78, exdent = 2), sep = "\n")
  cat(x$question, "\n\n", sep = "")
  say(x$test, ". ", x$why)
  cat("\n")
  for (t in x$text) say("- ", t)
  cat("\n", if (es) "\u00bfSe puede confiar en la prueba?" else "Can the test be trusted?", "\n", sep = "")
  mark <- if (es) c(yes = "s\u00ed", no = "NO", ask = "?") else c(yes = "yes", no = "NO", ask = "?")
  for (i in seq_len(nrow(x$checks))) say("  [", mark[[x$checks$status[i]]], "] ", x$checks$check[i], ": ", x$checks$detail[i])
  for (t in x$notes) say("  ", t)
  if (!is.null(x$groups)) {
    cat("\n")
    g <- x$groups
    for (k in names(g)) if (is.numeric(g[[k]])) g[[k]] <- .dr_num(g[[k]], x$lang, 4)
    print(g, row.names = FALSE)
  }
  cat("\n", if (es) "Para escribirlo:" else "To write it:", "\n", sep = "")
  say("  ", x$write)
  invisible(x)
}
