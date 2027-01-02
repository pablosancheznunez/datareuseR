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
#' Cohen's dz, that of the paired t-test, divides by the standard deviation of the
#' differences, not by that of the values. It is often larger than d: do not compare them.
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
dr_test <- function(data, outcome, by, id = NULL, groups = NULL, method = c("auto", "means", "ranks"),
                    lang = c("en", "es")) {
  method <- .dr_pick(method)
  say <- .dr_test_say(.dr_pick(lang))
  s <- .dr_test_data(.dr_prepare(data), outcome, by, id, groups, say)
  rows <- .dr_test_rows(s, outcome, by, say)
  r <- if (s$ky == "number" && s$kx == "category") {
    .dr_test_groups(s, method, say)
  } else if (s$kx == "number") {
    .dr_test_numbers(s, method, say)
  } else if (s$design == "pairs") {
    .dr_test_change(s, say)
  } else {
    .dr_test_counts(s, say)
  }
  p <- unname(r$res$t$p.value)
  if (!is.finite(p)) stop("The test cannot be calculated with these data.", call. = FALSE)
  checks <- rbind(rows$check, r$checks, .dr_test_enough(s, r, p < 0.05, say))
  trust <- checks$status[1] != "no"
  other <- NULL
  if (!is.null(r$other) && is.finite(r$other$t$p.value)) {
    q <- unname(r$other$t$p.value)
    other <- list(test = say$tests[[r$other$key]], p_value = q, agrees = (q < 0.05) == (p < 0.05))
  }
  name <- say$tests[[r$res$key]]
  stat <- r$res$t$statistic
  df <- r$res$t$parameter
  e <- r$res$effect
  row.names(r$groups) <- NULL
  wrote <- .dr_test_write(s, r, p, say)
  for (k in intersect(c("mean", "median", "min", "max"), if (s$ky == "number") names(r$groups))) {
    if (s$dates[["y"]]) r$groups[[k]] <- as.Date(round(r$groups[[k]]), origin = "1970-01-01")
  }
  if (s$ky == "number" && identical(s$y_type, "year") && !is.null(r$groups)) attr(r$groups, "years") <- TRUE
  one <- data.frame(
    outcome = s$yn, by = s$xn, test = name, statistic = if (length(stat)) unname(stat) else NA_real_,
    df = if (length(df)) paste(vapply(df, function(z) format(round(z, 2), scientific = FALSE), ""),
                               collapse = ", ") else NA_character_,
    p_value = p, effect = e$measure, value = e$value, size = e$size, n = r$n, stringsAsFactors = FALSE
  )
  structure(
    list(question = r$question, test = name, why = r$why, statistic = stat, df = df, p_value = p, effect = e,
         groups = r$groups, pairs = r$pairs, checks = checks, other = other,
         text = .dr_test_text(r, p, other, trust, say), notes = s$said,
         write = wrote, summary = one, code = .dr_test_code(s, r$res$key, by, groups),
         n = r$n, follow = rows$who, lang = say$lang),
    class = "dr_test"
  )
}

# Words and figures in the language chosen.
.dr_test_say <- function(lang) {
  es <- lang == "es"
  B <- function(en, sp) if (es) sp else en
  mark <- B(".", ",")
  tests <- list(
    welch = B("Welch's t-test", "Prueba t de Welch"),
    mann = B("Mann-Whitney test", "Prueba de Mann-Whitney"),
    anova = B("Welch's analysis of variance", "An\u00e1lisis de la varianza de Welch"),
    kruskal = B("Kruskal-Wallis test", "Prueba de Kruskal-Wallis"),
    paired = B("Paired t-test", "Prueba t para datos emparejados"),
    signed = B("Wilcoxon signed-rank test", "Prueba de los rangos con signo de Wilcoxon"),
    friedman = B("Friedman test", "Prueba de Friedman"),
    pearson = B("Pearson's correlation", "Correlaci\u00f3n de Pearson"),
    spearman = B("Spearman's correlation", "Correlaci\u00f3n de Spearman"),
    within = B("Correlation within each unit", "Correlaci\u00f3n dentro de cada unidad"),
    chi = B("Chi-squared test", "Prueba de ji cuadrado"),
    fisher = B("Fisher's exact test", "Prueba exacta de Fisher"),
    mcnemar = B("McNemar's exact test", "Prueba exacta de McNemar")
  )
  list(
    lang = lang, es = es, B = B, tests = tests,
    Q = function(x) if (es) paste0("\u00ab", x, "\u00bb") else paste0("\u201c", x, "\u201d"),
    N = function(v, k = 3) .dr_num(v, lang, k),
    F2 = function(v) {
      format(round(v, 2), nsmall = 2, big.mark = "", decimal.mark = mark, trim = TRUE, scientific = FALSE)
    },
    P = function(p) {
      if (p < 0.001) return(paste("<", B("0.001", "0,001")))
      paste("=", format(round(p, 3), nsmall = 3, decimal.mark = mark, scientific = FALSE))
    },
    means = B("the mean describes these values well", "la media describe bien estos valores"),
    ranks = B("there are extreme or very uneven values, which pull the mean",
              "hay valores extremos o muy desiguales, que arrastran la media"),
    asked = B("you chose it", "la has elegido t\u00fa"),
    biserial = B("rank-biserial correlation", "correlaci\u00f3n biserial de rangos")
  )
}

.dr_check <- function(check, status, detail) {
  data.frame(check = check, status = status, detail = detail, stringsAsFactors = FALSE)
}

# Size of an effect, with the usual limits, and the interval of what `about` says.
.dr_effect <- function(say, measure, value, cuts, about = NA_character_, ci = c(NA_real_, NA_real_), scale = value) {
  size <- say$B(c("very small", "small", "medium", "large"), c("muy peque\u00f1o", "peque\u00f1o", "mediano", "grande"))
  data.frame(measure = measure, value = value, size = size[findInterval(abs(scale), cuts) + 1],
             about = about, low = ci[1], high = ci[2], stringsAsFactors = FALSE)
}
.dr_r_cuts <- c(0.1, 0.3, 0.5)

.dr_same_value <- function(k) stop("Column '", k, "' always has the same value.", call. = FALSE)
.dr_too_many <- function(k) {
  stop("Column '", k, "' has too many different values to compare them as groups.", call. = FALSE)
}
.dr_few_rows <- function() {
  stop("There are not enough rows with data: at least four are needed.", call. = FALSE)
}

# Is this column compared as a number or as a category?
.dr_test_kind <- function(data, k) {
  v <- data[[k]]
  t <- .dr_type(v, k)
  u <- length(unique(v[!is.na(v)]))
  if (t == "empty") stop("Column '", k, "' is empty.", call. = FALSE)
  if (u < 2) .dr_same_value(k)
  # Numbers in a row, such as 1, 2, 3, are only codes when their name says so.
  if (t == "identifier" && is.numeric(v) && !grepl(.dr_id_name, .dr_simple_names(k))) t <- "number"
  if (t %in% c("number", "coordinate", "year", "date") && u > 2) return("number")
  if (u > 20) .dr_too_many(k)
  "category"
}

# The two columns, ready to compare: `y` changes with `x`. `design` says what
# each value is: a row, a unit (of `id`), or several measures of each unit.
.dr_test_data <- function(data, outcome, by, id, groups, say) {
  .dr_need(data, c(outcome, by, id))
  data <- .dr_finite(data, c(outcome, by))
  if (length(outcome) != 1 || length(by) != 1 || length(id) > 1) {
    stop("Give one column in `outcome`, one in `by` and one at most in `id`.", call. = FALSE)
  }
  if (anyDuplicated(c(outcome, by, id))) {
    stop("`outcome`, `by` and `id` must be different columns.", call. = FALSE)
  }
  if (!is.null(groups)) {
    miss <- setdiff(as.character(groups), as.character(data[[by]]))
    if (length(miss)) stop("Not a value of '", by, "': ", paste(miss, collapse = ", "), call. = FALSE)
    if (length(unique(as.character(groups))) < 2) stop("Give at least two values in `groups`.", call. = FALSE)
    data <- data[as.character(data[[by]]) %in% as.character(groups), , drop = FALSE]
  }
  keep <- stats::complete.cases(data[c(outcome, by, id)])
  data <- data[keep, , drop = FALSE]
  if (nrow(data) < 4) .dr_few_rows()
  for (k in if (is.null(groups)) c(outcome, by) else outcome) {
    months <- .dr_month(data[[k]])
    if (!is.null(months)) data[[k]] <- months
  }
  ky <- .dr_test_kind(data, outcome)
  kx <- if (is.null(groups)) .dr_test_kind(data, by) else "category"
  s <- list(yn = outcome, xn = by, ky = ky, kx = kx, id = id, design = "rows", averaged = FALSE,
            noun = say$B("rows", "filas"), said = character(0))
  # A category that may change with a number is the same question the other way round.
  if (ky == "category" && kx == "number") s[c("yn", "xn", "ky", "kx")] <- list(by, outcome, "number", "category")
  as <- function(k, kind) if (kind == "number") as.numeric(data[[k]]) else factor(data[[k]])
  s$y <- as(s$yn, s$ky)
  s$x <- as(s$xn, s$kx)
  s$x_type <- .dr_type(data[[s$xn]], s$xn)
  s$y_type <- .dr_type(data[[s$yn]], s$yn)
  s$dates <- c(y = inherits(data[[s$yn]], "Date"), x = inherits(data[[s$xn]], "Date"))
  if (s$kx == "category" && nlevels(s$x) > 20) .dr_too_many(s$xn)
  if (is.null(id)) s$follow <- .dr_unit(data) else s <- .dr_test_units(s, factor(data[[id]]), say)
  if (s$kx == "category" && s$design != "pairs" && s$ky == "number") s <- .dr_test_single(s, say)
  left <- sum(!keep)
  if (left > 0) {
    s$said <- c(s$said, say$B(sprintf("Rows left out, without data: %s.", say$N(left)),
                              sprintf("Filas que se han dejado fuera, sin datos: %s.", say$N(left))))
  }
  s
}

# With `id`, each unit counts once, or is compared with itself.
.dr_test_units <- function(s, u, say) {
  s$u <- u
  s$noun <- say$B(paste("values of", say$Q(s$id)), paste("valores de", say$Q(s$id)))
  same <- function(v) all(tapply(as.integer(factor(v)), u, function(z) length(unique(z))) == 1)
  if (!same(s$x)) {
    if (s$kx == "category") return(.dr_test_wide(s, say))
    s$design <- "within"
    s$noun <- say$B("rows", "filas")
    return(s)
  }
  s$design <- "units"
  first <- match(levels(u), u)
  if (s$ky == "category") {
    if (!same(s$y)) {
      stop("Column '", s$yn, "' changes within the same value of '", s$id, "'. Keep one row for each one.",
           call. = FALSE)
    }
    s$y <- s$y[first]
  } else {
    s$averaged <- anyDuplicated(u) > 0
    s$y <- as.numeric(tapply(s$y, u, mean))
  }
  s$x <- if (s$kx == "number") as.numeric(tapply(s$x, u, mean)) else s$x[first]
  s
}

# One row for each unit and one column for each group.
.dr_test_wide <- function(s, say) {
  s$design <- "pairs"
  if (s$ky == "category") {
    if (nlevels(s$x) != 2 || nlevels(s$y) != 2) {
      stop("With `id`, two categories can only be compared when each has two values.", call. = FALSE)
    }
    if (anyDuplicated(data.frame(s$u, s$x))) {
      stop("There are several rows for the same '", s$id, "' and '", s$xn, "'.", call. = FALSE)
    }
  }
  wide <- tapply(as.numeric(s$y), list(s$u, s$x), mean)
  full <- stats::complete.cases(wide)
  if (sum(full) < 3) {
    stop("Fewer than three values of '", s$id, "' have data in all the groups. Compare fewer groups.", call. = FALSE)
  }
  if (any(!full)) {
    s$said <- c(s$said, say$B(sprintf("Left out, without data in all the groups: %d %s.", sum(!full), s$noun),
                              sprintf("Fuera, por no tener datos en todos los grupos: %d %s.", sum(!full), s$noun)))
  }
  s$wide <- wide[full, , drop = FALSE]
  s
}

# A group with a single value cannot be compared.
.dr_test_single <- function(s, say) {
  few <- names(which(table(s$x) < 2))
  if (nlevels(s$x) < 2 || nlevels(s$x) - length(few) < 2) {
    stop("Fewer than two groups have two or more values to compare.", call. = FALSE)
  }
  if (length(few)) {
    s$said <- c(s$said, paste0(say$B("Groups with a single value were left out: ",
                                     "Se han dejado fuera los grupos con un solo valor: "),
                               paste(few, collapse = ", "), "."))
    ok <- !s$x %in% few
    s$y <- s$y[ok]
    s$x <- factor(s$x[ok])
    s$single <- TRUE
  }
  if (length(unique(s$y)) < 2) .dr_same_value(s$yn)
  s
}

# Can each row count as a different case?
.dr_test_rows <- function(s, outcome, by, say) {
  B <- say$B
  Q <- say$Q
  title <- B("Independent rows", "Filas independientes")
  who <- NULL
  if (s$design == "rows" && is.null(s$follow)) {
    k <- .dr_check(title, "ask", B(
      "Only you can know it: each row must be a different case. If the same person or place appears several times, say which column names it.",
      "Solo t\u00fa puedes saberlo: cada fila tiene que ser un caso distinto. Si la misma persona o el mismo lugar aparece varias veces, indica qu\u00e9 columna lo nombra."))
  } else if (s$design == "rows") {
    f <- s$follow
    who <- if (f$unit %in% c(outcome, by)) f$time else f$unit
    if (who %in% c(outcome, by)) who <- NULL
    k <- .dr_check(title, "no", paste0(
      B(sprintf("The rows repeat the same values of %s in each %s, so p is smaller than it should be.", Q(f$unit),
                Q(f$time)),
        sprintf("Las filas repiten los mismos valores de %s en cada %s, as\u00ed que p sale m\u00e1s peque\u00f1a de lo debido.", Q(f$unit), Q(f$time))),
      if (!is.null(who)) sprintf(B(" Use id = \"%s\".", " Usa id = \"%s\"."), who)))
  } else {
    detail <- switch(s$design,
      units = if (s$averaged) B("Each value of %s counts once, with its mean.",
                                "Cada valor de %s cuenta una vez, con su media.") else
        B("Each value of %s counts once.", "Cada valor de %s cuenta una vez."),
      pairs = B("Each value of %s is compared with itself.", "Cada valor de %s se compara consigo mismo."),
      within = B("Only the changes within each value of %s are measured.",
                 "Solo se miden los cambios dentro de cada valor de %s."))
    k <- .dr_check(title, "yes", sprintf(detail, Q(s$id)))
  }
  list(check = k, who = who)
}

# Are there enough data? What it means depends on the result.
.dr_test_enough <- function(s, r, clear, say) {
  B <- say$B
  numbers <- s$kx == "number"
  enough <- r$few >= if (numbers) 10 else 5
  risk <- if (enough) "." else if (clear) B(": the size of the effect is not precise.",
                                            ": el tama\u00f1o del efecto es poco preciso.") else
    B(sprintf(": a real %s can easily go unnoticed.", r$what),
      sprintf(": una %s real puede pasar desapercibida.", r$what))
  count <- if (numbers || s$design == "pairs") paste(say$N(r$few), s$noun) else
    paste(B("The smallest group has", "El grupo m\u00e1s peque\u00f1o tiene"), say$N(r$few))
  out <- .dr_check(B("Enough data", "Datos suficientes"), if (enough) "yes" else "no", paste0(count, risk))
  if (s$design == "within" && s$x_type %in% c("year", "date")) {
    out <- rbind(out, .dr_check(B("Time", "Tiempo"), "ask", B(
      "Values that follow each other in time tend to look alike, and then p is smaller than it should be.",
      "Los valores seguidos en el tiempo suelen parecerse, y entonces p sale m\u00e1s peque\u00f1a de lo debido.")))
  }
  out
}

# A number in two groups or more
.dr_test_groups <- function(s, method, say) {
  B <- say$B
  paired <- s$design == "pairs"
  lev <- if (paired) colnames(s$wide) else levels(s$x)
  two <- length(lev) == 2
  parts <- if (paired) lapply(seq_along(lev), function(j) unname(s$wide[, j])) else unname(split(s$y, s$x))
  if (paired && all(vapply(parts, function(p) all(p == parts[[1]]), NA))) {
    stop("The values are the same in all the groups.", call. = FALSE)
  }
  about <- function(v) {
    data.frame(n = length(v), mean = mean(v), sd = stats::sd(v), median = stats::median(v), min = min(v), max = max(v))
  }
  table <- cbind(data.frame(group = lev, stringsAsFactors = FALSE), do.call(rbind, lapply(parts, about)))
  # In pairs, what counts is the difference.
  judged <- if (!paired) parts else list(if (two) parts[[1]] - parts[[2]] else 0)
  shape <- vapply(judged, .dr_shape, NA)
  flat <- vapply(judged, function(v) stats::var(v) == 0, NA)
  no_means <- if (two) all(flat) else any(flat)
  only <- paired && !two
  use <- if (only || no_means) "ranks" else if (method != "auto") method else
    if (any(!shape, na.rm = TRUE)) "ranks" else "means"
  run <- function(use) {
    if (paired && two) return(.dr_run_paired(parts, use, say))
    if (two) return(.dr_run_two(parts, use, say))
    if (paired) return(.dr_run_friedman(s$wide, say))
    .dr_run_many(s$y, s$x, use, say)
  }
  res <- run(use)
  other <- if (!only) tryCatch(run(setdiff(c("means", "ranks"), use)), error = function(e) NULL)
  why <- paste0(
    if (paired) {
      sprintf(B("It compares a number in %d groups with the same %s",
                "Compara un n\u00famero en %d grupos con los mismos %s"), length(lev), s$noun)
    } else sprintf(B("It compares a number in %d groups", "Compara un n\u00famero en %d grupos"), length(lev)),
    if (only) {
      B(", by the order of the values in each one.", ", por el orden de los valores en cada uno.")
    } else if (no_means) {
      B(", and the values do not vary within some group.", ", y en alg\u00fan grupo los valores no var\u00edan.")
    } else paste0(B(", and ", ", y "), if (method != "auto") say$asked else say[[use]], "."))
  found <- if (!two) .dr_found_many(table, use, s, say) else .dr_found_two(table, parts, res, use, paired, s, say)
  list(
    res = res, other = other, groups = table, use = use, lev = lev, found = found, why = why,
    pairs = if (length(lev) > 2 && length(lev) <= 10) .dr_two_by_two(parts, table, use, paired),
    checks = if (!only) .dr_check_means(shape, lev, use, paired, say),
    n = if (paired) nrow(s$wide) else length(s$y), few = min(lengths(parts)), what = B("difference", "diferencia"),
    question = sprintf(B("Does %s change with %s?", "\u00bfCambia %s seg\u00fan %s?"), say$Q(s$yn), say$Q(s$xn))
  )
}

.dr_run_paired <- function(parts, use, say) {
  a <- parts[[1]]
  b <- parts[[2]]
  d <- a - b
  if (use == "means") {
    t <- stats::t.test(a, b, paired = TRUE)
    e <- .dr_effect(say, "Cohen's dz", mean(d) / stats::sd(d), c(0.2, 0.5, 0.8), "difference", t$conf.int)
    return(list(key = "paired", t = t, effect = e))
  }
  d <- d[d != 0]
  k <- rank(abs(d))
  list(key = "signed", t = suppressWarnings(stats::wilcox.test(a, b, paired = TRUE)),
       effect = .dr_effect(say, say$biserial, sum(k * sign(d)) / sum(k), .dr_r_cuts))
}

.dr_run_two <- function(parts, use, say) {
  a <- parts[[1]]
  b <- parts[[2]]
  if (use == "means") {
    t <- stats::t.test(a, b)
    d <- (mean(a) - mean(b)) / sqrt((stats::var(a) + stats::var(b)) / 2)
    return(list(key = "welch", t = t, effect = .dr_effect(say, "Cohen's d", d, c(0.2, 0.5, 0.8), "difference",
                                                          t$conf.int)))
  }
  t <- suppressWarnings(stats::wilcox.test(a, b))
  r <- 2 * unname(t$statistic) / length(a) / length(b) - 1
  list(key = "mann", t = t, effect = .dr_effect(say, say$biserial, r, .dr_r_cuts))
}

.dr_run_friedman <- function(wide, say) {
  t <- stats::friedman.test(wide)
  w <- unname(t$statistic) / (nrow(wide) * (ncol(wide) - 1))
  list(key = "friedman", t = t, effect = .dr_effect(say, say$B("Kendall's W", "W de Kendall"), w, .dr_r_cuts))
}

.dr_run_many <- function(y, x, use, say) {
  cuts <- c(0.01, 0.06, 0.14)
  if (use == "means") {
    eta <- sum((stats::ave(y, x) - mean(y))^2) / sum((y - mean(y))^2)
    e <- .dr_effect(say, say$B("eta squared", "eta cuadrado"), eta, cuts)
    return(list(key = "anova", t = stats::oneway.test(y ~ x), effect = e))
  }
  t <- stats::kruskal.test(y, x)
  e <- .dr_effect(say, say$B("epsilon squared", "\u00e9psilon cuadrado"), unname(t$statistic) / (length(y) - 1), cuts)
  list(key = "kruskal", t = t, effect = e)
}

# Which groups differ from which.
.dr_two_by_two <- function(parts, table, use, paired) {
  ij <- utils::combn(length(parts), 2)
  p <- apply(ij, 2, function(k) {
    a <- parts[[k[1]]]
    b <- parts[[k[2]]]
    test <- function() if (use == "means") stats::t.test(a, b) else stats::wilcox.test(a, b, paired = paired)
    tryCatch(suppressWarnings(test())$p.value, error = function(e) NA_real_)
  })
  mid <- if (use == "means") table$mean else table$median
  data.frame(a = table$group[ij[1, ]], b = table$group[ij[2, ]], difference = mid[ij[1, ]] - mid[ij[2, ]],
             p_adjusted = stats::p.adjust(p, "holm"), stringsAsFactors = FALSE)
}

.dr_check_means <- function(shape, lev, use, paired, say) {
  B <- say$B
  title <- B("The mean describes the values", "La media describe los valores")
  if (any(!shape, na.rm = TRUE)) {
    bad <- if (!paired) lev[which(!shape)]
    return(.dr_check(title, "no", paste0(
      B("There are extreme or very uneven values", "Hay valores extremos o muy desiguales"),
      if (length(bad)) paste0(B(" in ", " en "), paste(bad, collapse = ", ")), ". ",
      if (use == "ranks") B("That is why their order is compared.", "Por eso se compara su orden.") else
        B("Compare with the result by ranks.", "Compara con el resultado por rangos."))))
  }
  if (anyNA(shape)) {
    return(.dr_check(title, "ask", B("Some group has fewer than five values: it cannot be known.",
                                     "Alg\u00fan grupo tiene menos de cinco valores: no se puede saber.")))
  }
  .dr_check(title, "yes", B("Without extreme values that pull it.", "Sin valores extremos que la arrastren."))
}

# A mean or a median of dates is a date, and a year has no mark for the thousands.
.dr_say_value <- function(s, say) {
  if (s$dates[["y"]]) return(function(z) ifelse(is.na(z), "", format(as.Date(round(z), origin = "1970-01-01"))))
  if (!identical(s$y_type, "year")) return(say$N)
  function(z) ifelse(is.na(z), "", sub(".", say$B(".", ","), format(round(z, 1), trim = TRUE, nsmall = 0), fixed = TRUE))
}

.dr_found_many <- function(table, use, s, say) {
  V <- .dr_say_value(s, say)
  mid <- if (use == "means") table$mean else table$median
  i <- which.max(mid)
  j <- which.min(mid)
  middle <- if (use == "means") say$B("mean", "media") else say$B("median", "mediana")
  sprintf(say$B("In these data, the highest %s of %s is that of %s (%s), and the lowest that of %s (%s).",
                "En estos datos, la %s de %s m\u00e1s alta es la de %s (%s), y la m\u00e1s baja la de %s (%s)."),
          middle, say$Q(s$yn), table$group[i], V(mid[i]), table$group[j], V(mid[j]))
}

.dr_found_two <- function(table, parts, res, use, paired, s, say) {
  B <- say$B
  N <- say$N
  V <- .dr_say_value(s, say)
  more <- if (s$dates[["y"]]) B(" days", " d\u00edas") else ""
  up <- if (use == "means") table$mean[1] >= table$mean[2] else res$effect$value >= 0
  hi <- table[if (up) 1 else 2, ]
  lo <- table[if (up) 2 else 1, ]
  if (use == "means") {
    if (hi$mean == lo$mean) return(B("In these data, both means are the same.",
                                     "En estos datos, las dos medias son iguales."))
    return(sprintf(B("In these data, the mean of %s is higher in %s (%s) than in %s (%s): %s%s more.",
                     "En estos datos, la media de %s es mayor en %s (%s) que en %s (%s): %s%s m\u00e1s."),
                   say$Q(s$yn), hi$group, V(hi$mean), lo$group, V(lo$mean), N(hi$mean - lo$mean), more))
  }
  if (paired) {
    d <- parts[[1]] - parts[[2]]
    return(sprintf(B("In these data, %s is higher in %s than in %s in %d of the %d %s.",
                     "En estos datos, %s es mayor en %s que en %s en %d de los %d %s."),
                   say$Q(s$yn), hi$group, lo$group, if (up) sum(d > 0) else sum(d < 0), length(d), s$noun))
  }
  sprintf(B("In these data, if you take one value of %s and one of %s, that of %s is the higher one %s%% of the times, counting ties as half. The medians are %s and %s.",
            "En estos datos, si coges un valor de %s y otro de %s, el de %s es el mayor el %s %% de las veces, contando los empates como la mitad. Las medianas son %s y %s."),
          hi$group, lo$group, hi$group, N(100 * (abs(res$effect$value) + 1) / 2), V(hi$median), V(lo$median))
}

# Two numbers
.dr_test_numbers <- function(s, method, say) {
  B <- say$B
  Q <- say$Q
  if (length(unique(s$x)) < 2) .dr_same_value(s$xn)
  if (length(unique(s$y)) < 2) .dr_same_value(s$yn)
  n <- length(s$y)
  if (n < 4) .dr_few_rows()
  within <- s$design == "within"
  x <- if (within) s$x - stats::ave(s$x, s$u) else s$x
  y <- if (within) s$y - stats::ave(s$y, s$u) else s$y
  other <- NULL
  if (within) res <- .dr_run_within(x, y, s, say)
  shape <- c(.dr_shape(x), .dr_shape(y))
  bent <- .dr_bent(x, y)
  extreme <- any(!shape, na.rm = TRUE)
  use <- if (within) "means" else if (method != "auto") method else if (extreme || isTRUE(bent)) "ranks" else "means"
  if (!within) {
    res <- .dr_run_numbers(x, y, use, say)
    other <- .dr_run_numbers(x, y, setdiff(c("means", "ranks"), use), say)
  }
  why <- if (within) {
    sprintf(B("It relates two numbers that change within each value of %s.",
              "Relaciona dos n\u00fameros que cambian dentro de cada valor de %s."), Q(s$id))
  } else {
    paste0(B("It relates two numbers, and ", "Relaciona dos n\u00fameros, y "), if (method != "auto") say$asked else
      if (isTRUE(bent)) B("they do not follow a straight line", "no siguen una l\u00ednea recta") else
        if (use == "means") B("they do not have extreme values", "no tienen valores extremos") else say$ranks, ".")
  }
  r <- res$effect$value
  inside <- if (within) sprintf(B(" within each value of %s", " dentro de cada valor de %s"), Q(s$id)) else ""
  found <- if (abs(r) < 0.1) {
    sprintf(B("In these data, %s hardly changes when %s rises%s.",
              "En estos datos, %s apenas cambia cuando sube %s%s."), Q(s$yn), Q(s$xn), inside)
  } else {
    sprintf(B("In these data, when %s rises, %s tends to %s%s.", "En estos datos, cuando sube %s, %s tiende a %s%s."),
            Q(s$xn), Q(s$yn),
            if (r > 0) B("rise", "subir") else B("fall", "bajar"), inside)
  }
  list(res = res, other = other, use = use, found = found, why = why, checks = .dr_check_numbers(shape, bent, use, say),
       n = n, few = n, what = B("relation", "relaci\u00f3n"),
       question = sprintf(B("Do %s and %s go together?", "\u00bfVan juntos %s y %s?"), Q(s$yn), Q(s$xn)))
}

.dr_run_numbers <- function(x, y, use, say) {
  if (use == "means") {
    t <- stats::cor.test(x, y)
    ci <- if (is.null(t$conf.int)) c(NA_real_, NA_real_) else t$conf.int
    return(list(key = "pearson", t = t, effect = .dr_effect(say, "r", unname(t$estimate), .dr_r_cuts, "r", ci)))
  }
  t <- suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE))
  list(key = "spearman", t = t, effect = .dr_effect(say, "rho", unname(t$estimate), .dr_r_cuts))
}

# Correlation of what is left without the mean of each unit: the same test as
# that of a linear model with a level for each one.
.dr_run_within <- function(x, y, s, say) {
  df <- length(y) - nlevels(s$u) - 1
  if (df < 3) .dr_few_rows()
  if (sum(y^2) < 1e-12 * sum(s$y^2)) {
    stop("Column '", s$yn, "' does not change within each value of '", s$id, "'.", call. = FALSE)
  }
  r <- max(-1, min(1, sum(x * y) / sqrt(sum(x^2) * sum(y^2))))
  t <- r * sqrt(df / max(1 - r^2, 1e-15))
  ci <- tanh(atanh(max(-1 + 1e-15, min(1 - 1e-15, r))) + c(-1, 1) * stats::qnorm(0.975) / sqrt(df - 1))
  list(key = "within", t = list(statistic = c(t = t), parameter = c(df = df), p.value = 2 * stats::pt(-abs(t), df)),
       effect = .dr_effect(say, "r", r, .dr_r_cuts, "r", ci))
}

# Does the relation follow a curve? NA when there are too few values to tell.
.dr_bent <- function(x, y) {
  if (length(y) < 10 || length(unique(x)) < 4) return(NA)
  z <- as.numeric(scale(x))
  line <- stats::lm(y ~ z)
  curve <- stats::lm(y ~ z + I(z^2))
  left <- sum(stats::residuals(line)^2)
  total <- sum((y - mean(y))^2)
  if (left <= 1e-10 * total) return(FALSE)
  p <- suppressWarnings(stats::anova(line, curve))$`Pr(>F)`[2]
  isTRUE(p < 0.01) && (left - sum(stats::residuals(curve)^2)) / total > 0.05
}

.dr_check_numbers <- function(shape, bent, use, say) {
  B <- say$B
  extreme <- any(!shape, na.rm = TRUE)
  far <- if (extreme) {
    paste(B("There are extreme or very uneven values.", "Hay valores extremos o muy desiguales."),
          if (use == "ranks") B("That is why their order is compared.", "Por eso se compara su orden.") else
            B("One of them can change the result: look at the chart.",
              "Uno solo puede cambiar el resultado: mira el gr\u00e1fico."))
  } else if (anyNA(shape)) {
    B("There are fewer than five values: it cannot be known.", "Hay menos de cinco valores: no se puede saber.")
  } else B("None stands far from the rest.", "Ninguno queda lejos de los dem\u00e1s.")
  straight <- if (is.na(bent)) {
    B("There are too few values to tell: look at the chart.", "Hay pocos valores para saberlo: mira el gr\u00e1fico.")
  } else if (bent) {
    B("The relation bends, and a single number does not describe it well: look at the chart.",
      "La relaci\u00f3n se curva, y un solo n\u00famero no la describe bien: mira el gr\u00e1fico.")
  } else B("No clear curve was found.", "No se ha encontrado una curva clara.")
  rbind(
    .dr_check(B("Without extreme values", "Sin valores extremos"),
              if (extreme) "no" else if (anyNA(shape)) "ask" else "yes", far),
    .dr_check(B("In a straight line", "En l\u00ednea recta"), if (is.na(bent)) "ask" else if (bent) "no" else "yes",
              straight))
}

# The same units, with two values before and after
.dr_test_change <- function(s, say) {
  B <- say$B
  Q <- say$Q
  wide <- s$wide
  gain <- sum(wide[, 1] == 1 & wide[, 2] == 2)
  loss <- sum(wide[, 1] == 2 & wide[, 2] == 1)
  if (gain + loss == 0) stop("The values are the same in all the groups.", call. = FALSE)
  t <- stats::binom.test(gain, gain + loss)
  lev <- colnames(wide)
  table <- data.frame(group = lev, stringsAsFactors = FALSE)
  for (k in 1:2) table[[levels(s$y)[k]]] <- colSums(wide == k)
  list(
    res = list(key = "mcnemar", t = list(statistic = NULL, parameter = NULL, p.value = t$p.value),
               effect = .dr_effect(say, "Cohen's g", gain / (gain + loss) - 0.5, c(0.05, 0.15, 0.25))),
    groups = table, lev = lev, n = nrow(wide), few = nrow(wide), what = B("difference", "diferencia"),
    question = sprintf(B("Does %s change with %s?", "\u00bfCambia %s seg\u00fan %s?"), Q(s$yn), Q(s$xn)),
    why = sprintf(B("It compares two values in the same %s, before and after.",
                    "Compara dos valores en los mismos %s, antes y despu\u00e9s."), s$noun),
    found = sprintf(B("In these data, from %s to %s, %d changed to %s and %d stopped being so.",
                      "En estos datos, de %s a %s, %d pasaron a %s y %d dejaron de serlo."),
                    lev[1], lev[2], gain, Q(levels(s$y)[2]), loss))
}

# Two categories
.dr_test_counts <- function(s, say) {
  B <- say$B
  Q <- say$Q
  x <- factor(s$x)
  y <- factor(s$y)
  if (nlevels(x) < 2) .dr_same_value(s$xn)
  if (nlevels(y) < 2) .dr_same_value(s$yn)
  tab <- table(x, y)
  n <- sum(tab)
  t <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  fits <- mean(t$expected < 5) <= 0.2 && min(t$expected) >= 1
  k <- min(dim(tab)) - 1
  v <- sqrt(unname(t$statistic) / n / k)
  e <- .dr_effect(say, B("Cramer's V", "V de Cramer"), v, .dr_r_cuts, scale = v * sqrt(k))
  exact <- if (!fits && (n <= 500 || all(dim(tab) == 2))) {
    tryCatch(stats::fisher.test(tab, workspace = 2e6), error = function(e) NULL)
  }
  chi <- list(key = "chi", t = t, effect = e)
  res <- if (is.null(exact)) chi else
    list(key = "fisher", t = list(statistic = NULL, parameter = NULL, p.value = exact$p.value), effect = e)
  m <- unclass(tab)
  most <- which(t$stdres == max(t$stdres), arr.ind = TRUE)[1, ]
  few <- if (fits) B("Almost all have five or more expected.", "En casi todas se esperan cinco o m\u00e1s.") else
    if (is.null(exact)) {
    B("Some have too few, and p is only approximate. Put together the less frequent values.",
      "En algunas hay muy pocas, y p es solo aproximada. Junta los valores menos frecuentes.")
  } else B("Some have few. That is why an exact test is used.",
           "En algunas hay pocas. Por eso se usa una prueba exacta.")
  list(
    res = res, other = if (!is.null(exact)) chi, n = n, few = min(rowSums(tab)), what = B("relation", "relaci\u00f3n"),
    groups = cbind(data.frame(group = rownames(m), stringsAsFactors = FALSE), as.data.frame.matrix(m),
                   row.names = NULL),
    question = sprintf(B("Does %s change with %s?", "\u00bfCambia %s seg\u00fan %s?"), Q(s$yn), Q(s$xn)),
    why = if (is.null(exact)) {
      B("It compares two categories by the number of rows of each combination.",
        "Compara dos categor\u00edas por el n\u00famero de filas de cada combinaci\u00f3n.")
    } else B("It compares two categories, and some combinations have few rows.",
             "Compara dos categor\u00edas, y algunas combinaciones tienen pocas filas."),
    checks = .dr_check(B("Enough rows in each combination", "Filas suficientes en cada combinaci\u00f3n"),
                       if (fits) "yes" else "no", few),
    found = sprintf(B("In these data, %s and %s appear together more than expected: %s times, against %s if they had nothing to do with each other.",
                      "En estos datos, %s y %s coinciden m\u00e1s de lo esperado: %s veces, frente a %s si no tuvieran nada que ver."),
                    Q(rownames(tab)[most[1]]), Q(colnames(tab)[most[2]]), say$N(tab[most[1], most[2]]),
                    say$N(t$expected[most[1], most[2]])))
}

# What the result says, and nothing more than it says.
.dr_test_text <- function(r, p, other, trust, say) {
  B <- say$B
  clear <- p < 0.05
  text <- c(r$found, .dr_text_p(p, r$what, trust, say), .dr_text_size(r, say))
  if (clear && trust && !is.null(r$pairs)) text <- c(text, .dr_text_pairs(r$pairs, say))
  if (trust && !is.null(other)) {
    text <- c(text, sprintf(if (other$agrees) {
      B("Another test leads to the same conclusion: %s, p %s.",
        "Con otra prueba se llega a la misma conclusi\u00f3n: %s, p %s.")
    } else B("Be careful: with another test the conclusion changes: %s, p %s.",
             "Cuidado: con otra prueba la conclusi\u00f3n cambia: %s, p %s."),
    other$test, say$P(other$p_value)))
  }
  if (clear && trust) text <- c(text, B("It does not say why: a third thing may explain it.",
                                        "No dice por qu\u00e9: puede explicarlo una tercera cosa."))
  text
}

.dr_text_p <- function(p, what, trust, say) {
  B <- say$B
  share <- if (p < 0.001) B("fewer than 0.1%", "menos del 0,1 %") else
    if (p > 0.999) B("almost 100%", "casi el 100 %") else
    paste0(B("", "el "), say$N(100 * p, 2), B("%", " %"))
  chance <- sprintf(B("If there were really no %s, chance alone would give one at least this large in %s of the studies like this one.",
                      "Si en realidad no hubiera %s, el azar dar\u00eda una al menos as\u00ed de grande en %s de los estudios como este."), what, share)
  # Without independent rows, nothing can be concluded from p.
  so <- if (!trust) {
    B("But the rows are not independent, so this figure cannot be trusted: see the checks.",
      "Pero las filas no son independientes, as\u00ed que esta cifra no es de fiar: mira las comprobaciones.")
  } else if (p < 0.05) {
    sprintf(B("That is seldom, so the data point to a real %s.",
              "Es poco, as\u00ed que los datos apuntan a una %s real."), what)
  } else {
    sprintf(B("That is not rare, so the data do not show a %s. It does not prove that there is none.",
              "No es raro, as\u00ed que los datos no demuestran una %s. Eso no prueba que no la haya."), what)
  }
  paste(chance, so)
}

.dr_text_size <- function(r, say) {
  B <- say$B
  e <- r$res$effect
  measure <- if (say$es) sub("^Cohen's (.+)$", "\\1 de Cohen", e$measure) else e$measure
  # As the first sentence says it: from the larger to the smaller.
  if (e$about %in% "difference" && e$value < 0) {
    e[c("value", "low", "high")] <- list(-e$value, -e$high, -e$low)
    r$lev <- rev(r$lev)
  }
  size <- sprintf(B("The effect in these data is %s (%s = %s).", "El efecto en estos datos es %s (%s = %s)."), e$size,
                  measure, say$F2(e$value))
  if (is.na(e$low)) return(size)
  if (e$about != "difference") {
    return(paste(size, sprintf(B("The real correlation is probably between %s and %s.",
                                 "La correlaci\u00f3n real estar\u00e1 probablemente entre %s y %s."),
                               say$F2(e$low), say$F2(e$high))))
  }
  paste(size, sprintf(B("The real difference between %s and %s is probably between %s and %s.",
                        "La diferencia real entre %s y %s estar\u00e1 probablemente entre %s y %s."), r$lev[1],
                        r$lev[2], say$N(e$low), say$N(e$high)))
}

.dr_text_pairs <- function(pairs, say) {
  B <- say$B
  k <- which(pairs$p_adjusted < 0.05)
  if (!length(k)) {
    return(B("Compared two by two, no pair is clearly different: more data are needed to know which ones are.",
             "Comparados de dos en dos, ninguna pareja es claramente distinta: hacen falta m\u00e1s datos para saber cu\u00e1les lo son."))
  }
  names <- paste(pairs$a[k], B("and", "y"), pairs$b[k])
  paste0(B("Compared two by two, these are different: ", "Comparados de dos en dos, son distintos: "),
         paste(utils::head(names, 6), collapse = "; "),
         if (length(k) > 6) sprintf(B("; and %d more", "; y %d m\u00e1s"), length(k) - 6), ".")
}

# As it is written in a paper.
.dr_test_write <- function(s, r, p, say) {
  B <- say$B
  key <- r$res$key
  e <- r$res$effect
  df <- r$res$t$parameter
  symbol <- switch(key, welch = , paired = , within = , pearson = "t", mann = "U", signed = "W", anova = "F",
                   kruskal = "H",
                   friedman = , chi = "\u03c7\u00b2", "")
  short <- c("eta squared" = "\u03b7\u00b2", "eta cuadrado" = "\u03b7\u00b2", "epsilon squared" = "\u03b5\u00b2",
             "\u00e9psilon cuadrado" = "\u03b5\u00b2",
             "Cohen's d" = "d", "Cohen's dz" = "dz", "Cohen's g" = "g", "Cramer's V" = "V", "V de Cramer" = "V", "Kendall's W" = "W",
             "W de Kendall" = "W", "rho" = "\u03c1")
  sign <- if (e$measure %in% names(short)) short[[e$measure]] else if (e$measure == say$biserial) "r" else e$measure
  # In a perfect correlation the statistic has no limit.
  if (key %in% c("pearson", "within") && abs(e$value) > 1 - 1e-10) symbol <- ""
  one <- function(z) if (abs(z - round(z)) < 1e-6) format(round(z), scientific = FALSE) else say$F2(z)
  dfs <- if (length(df)) paste0("(", paste(vapply(df, one, ""), collapse = B(", ", "; ")), ")")
  between <- if (!is.na(e$low)) {
    diff <- e$about == "difference"
    ends <- if (diff) say$N(c(e$low, e$high)) else say$F2(c(e$low, e$high))
    paste0(B(", 95% CI ", ", IC del 95 % "), if (diff) B("of the difference ", "de la diferencia "), "[", ends[1],
           B(", ", "; "), ends[2], "]")
  }
  out <- paste0(say$tests[[key]], ": ", if (nzchar(symbol)) paste0(symbol, dfs, " = ", say$F2(r$res$t$statistic), ", "),
                "p ", say$P(p), ", ", sign, " = ", say$F2(e$value), between, ", n = ", say$N(r$n), ".")
  if (s$ky != "number" || s$kx != "category" || length(r$lev) > 6) return(out)
  g <- r$groups
  V <- .dr_say_value(s, say)
  each <- if (r$use == "means") sprintf(B("%s: M = %s, SD = %s", "%s: M = %s, DT = %s"), r$lev, V(g$mean),
                                        say$N(g$sd)) else
    sprintf(B("%s: median = %s, n = %s", "%s: mediana = %s, n = %s"), r$lev, V(g$median), say$N(g$n))
  paste0(out, " ", paste(each, collapse = "; "), ".")
}

# The same test without this package, when it is one line.
.dr_test_code <- function(s, key, by, groups) {
  if (s$design != "rows" || isTRUE(s$single) || s$dates[["y"]] || (s$kx == "number" && s$dates[["x"]])) return(NULL)
  tick <- function(k) if (make.names(k) == k) k else paste0("`", k, "`")
  subset <- if (!is.null(groups)) {
    paste0(", subset = ", tick(by), " %in% ", paste(deparse(groups, width.cutoff = 500), collapse = ""))
  }
  f <- paste0("(", tick(s$yn), " ~ ", tick(s$xn), ", data = d", subset, ")")
  numbers <- paste0("cor.test(~ ", tick(s$xn), " + ", tick(s$yn), ", data = d")
  both <- paste0("(table(na.omit(d[c(", paste(encodeString(c(s$xn, s$yn), quote = "\""), collapse = ", "), ")]))")
  switch(key,
    welch = paste0("t.test", f), mann = paste0("wilcox.test", f), anova = paste0("oneway.test", f),
    kruskal = paste0("kruskal.test", f),
    pearson = paste0(numbers, ")"), spearman = paste0(numbers, ", method = \"spearman\", exact = FALSE)"),
    chi = if (is.null(groups)) paste0("chisq.test", both, ", correct = FALSE)"),
    fisher = if (is.null(groups)) paste0("fisher.test", both, ", workspace = 2e6)"))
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
  for (i in seq_len(nrow(x$checks))) say("  [", mark[[x$checks$status[i]]], "] ", x$checks$check[i], ": ",
                                         x$checks$detail[i])
  for (t in x$notes) say("  ", t)
  if (!is.null(x$groups)) {
    cat("\n")
    g <- x$groups
    for (k in names(g)) if (is.numeric(g[[k]])) g[[k]] <- .dr_num(g[[k]], x$lang, 4)
    # A year has no mark for the thousands.
    if (isTRUE(attr(x$groups, "years"))) for (k in setdiff(names(g), c("n", "group"))) g[[k]] <- sub(if (es) "[.]" else ",", "", g[[k]])
    print(g, row.names = FALSE)
  }
  cat("\n", if (es) "Para escribirlo:" else "To write it:", "\n", sep = "")
  say("  ", x$write)
  invisible(x)
}
