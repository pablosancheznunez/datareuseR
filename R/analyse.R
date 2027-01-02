.dr_id_name <- "^(id|pk|fid|objectid|gid|ogc_fid|uuid)$|_(id|pk|uuid)$|^(id|cod|codigo|code|cp)_|^(codigo|code|cp|nif|cif|isbn|issn)$|postal|telefono|telephone|phone|^fax$"
.dr_geo_name <- "^(lat|lon|lng|latitud|latitude|longitud|longitude|coord.*|utm.*|x|y|x_?etrs.*|y_?etrs.*)$"
.dr_year_name <- "^(year|ano|anyo|anio|any|annee|anno|jahr|ejercicio|ar)$|_(year|ano|anyo|anio)$"

# What kind of variable is each column?
.dr_type <- function(v, name) {
  x <- v[!is.na(v) & as.character(v) != ""]
  nm <- .dr_simple_names(name)
  if (!length(x)) return("empty")
  if (inherits(x, "Date")) return("date")
  if (is.logical(x)) return("category")
  u <- length(unique(x))
  if (is.numeric(x)) {
    whole <- all(x == round(x))
    if (grepl(.dr_year_name, nm) && whole && all(x >= 1500 & x <= 2200)) return("year")
    if (grepl(.dr_geo_name, nm)) return("coordinate")
    if (grepl(.dr_id_name, nm) && whole) return("identifier")
    # A run of numbers counts the rows. A short one that starts at another number can be a measure.
    if (whole && u == length(x) && u > 5 && all(diff(x) == 1) && (x[1] %in% 0:1 || u > 20)) return("identifier")
    return("number")
  }
  if (!is.null(.dr_month(x))) return("date")
  if (grepl(.dr_id_name, nm)) return("identifier")
  if (u == length(x) && u > 20) return("text")
  if (mean(nchar(x)) > 60 || u > max(50, 0.5 * length(x))) return("text")
  "category"
}

.dr_types <- function(data) vapply(seq_along(data), function(j) .dr_type(data[[j]], names(data)[j]), character(1))

# Column that names what each row measures, as in long tables where one
# column holds loans, users and population together.
.dr_measure <- function(data) {
  nm <- .dr_simple_names(names(data))
  k <- which(grepl("^(medida|measure|indicador|indicator|variable|magnitud|metrica|metric|unidad|unidades|unit|units|unit_of_measure|unidad_de_medida)$", nm))
  for (j in k) if (!is.numeric(data[[j]]) && length(unique(data[[j]][!is.na(data[[j]])])) > 1) return(names(data)[j])
  NULL
}

.dr_warn_mixed <- function(data, value, fun, used) {
  if (is.null(value) || fun == "count") return(invisible())
  m <- .dr_measure(data[!is.na(data[[value]]), , drop = FALSE])
  if (!is.null(m) && !m %in% c(used, value)) {
    warning("Column '", m, "' says that '", value, "' holds different measures. Keep one of them, or group by '", m,
            "', before summarising.", call. = FALSE)
  }
}

# Signs of personal data that call for care before publishing.
.dr_personal <- function(v, name) {
  x <- as.character(v[!is.na(v)])
  if (!length(x)) return("")
  text <- !is.numeric(v)
  if (text && mean(grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[a-z]{2,}$", x,
                         ignore.case = TRUE)) > 0.2) return("e-mail addresses")
  if (text && mean(grepl("^[0-9]{8}-?[A-Za-z]$|^[XYZxyz]-?[0-9]{7}-?[A-Za-z]$", x)) > 0.2) return("identity numbers")
  if (grepl("telefono|telephone|phone|movil|mobile", .dr_simple_names(name))) return("telephone numbers")
  if (grepl("apellido|surname|last_name|fecha_nacimiento|birth_date|date_of_birth",
            .dr_simple_names(name))) return("data about people")
  ""
}

#' Describe the columns of a dataset
#'
#' One row per column: what kind of variable it is, how complete, and its
#' distribution. It is the first step before any analysis.
#'
#' Kinds: `"number"`, `"year"`, `"date"` (also months, such as `"2025-09"`), `"category"`, `"text"` (free or
#' nearly unique text), `"identifier"` (codes, which should not be added or
#' averaged), `"coordinate"` and `"empty"`. They are inferred from the
#' values and from usual column names, so check them.
#'
#' @param data A data frame, e.g. from [dr_read()].
#' @return A data frame with `column`, `type`, `n` (values present),
#'   `missing`, `share_missing`, `distinct`, `min`, `median`, `mean`, `max`
#'   and `sd` (numbers), `from` and `to` (dates and years), `outliers`
#'   (values beyond 3 interquartile ranges from the quartiles), `top` (most
#'   frequent categories) and `note` (possible personal data, or a constant
#'   column).
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_describe(d)[, c("column", "type", "missing", "median", "top")]
dr_describe <- function(data) {
  data <- .dr_prepare(data)
  data <- .dr_finite(data, names(data))
  types <- .dr_types(data)
  rows <- lapply(seq_along(data), function(j) {
    v <- data[[j]]
    x <- v[!is.na(v) & as.character(v) != ""]
    r <- data.frame(column = names(data)[j], type = types[j], n = length(x), missing = length(v) - length(x),
                    share_missing = if (length(v)) 1 - length(x) / length(v) else NA_real_,
                    distinct = length(unique(x)), min = NA_real_, median = NA_real_, mean = NA_real_, max = NA_real_,
                    sd = NA_real_, from = NA_character_, to = NA_character_, outliers = NA_integer_,
                    top = NA_character_, note = "", stringsAsFactors = FALSE)
    if (types[j] == "number") {
      q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
      r$min <- min(x); r$median <- stats::median(x); r$mean <- mean(x); r$max <- max(x); r$sd <- stats::sd(x)
      r$outliers <- if (q[2] > q[1]) sum(x < q[1] - 3 * diff(q) | x > q[2] + 3 * diff(q)) else 0L
    } else if (types[j] %in% c("date", "year")) {
      r$from <- as.character(min(x)); r$to <- as.character(max(x))
    } else if (types[j] == "category") {
      t <- utils::head(sort(table(as.character(x)), decreasing = TRUE), 3)
      r$top <- paste0(names(t), " (", t, ")", collapse = "; ")
    }
    pers <- .dr_personal(v, names(data)[j])
    r$note <- paste(c(if (nzchar(pers)) paste("Possible personal data:", pers),
                      if (length(x) > 1 && r$distinct == 1) "Constant"), collapse = ". ")
    r
  })
  if (length(rows)) do.call(rbind, rows) else stop("`data` has no columns.", call. = FALSE)
}

.dr_need <- function(data, cols) {
  bad <- setdiff(cols, names(data))
  if (length(bad)) {
    stop("Not a column of `data`: ", paste(bad, collapse = ", "), ". Columns: ", paste(names(data), collapse = ", "),
         call. = FALSE)
  }
}

.dr_funs <- c("sum", "mean", "median", "min", "max", "count")

# Values as text, where a missing one is not the text "NA", which is the code of Namibia.
.dr_known <- function(v) ifelse(is.na(v), "\002", as.character(v))

.dr_apply <- function(v, fun) {
  v <- v[!is.na(v)]
  if (fun == "count") return(length(v))
  if (!length(v)) return(NA_real_)
  as.numeric(match.fun(fun)(v))
}

#' Summarise by groups
#'
#' Counts rows, or summarises a numeric column, for each group.
#'
#' It warns when a column such as `measure` or `unit` says that `value` holds
#' different things, which cannot be added or averaged. It cannot tell
#' whether some rows are totals of others: check it.
#'
#' @param data A data frame.
#' @param by One or more columns that define the groups.
#' @param value Numeric column to summarise; without it, rows are counted.
#' @param fun `"mean"`, `"sum"`, `"median"`, `"min"`, `"max"` or
#'   `"count"`. Think which one makes sense: counts can be added, but rates
#'   and percentages cannot.
#' @return A data frame with the groups, `rows`, `missing` (rows without
#'   value) and `value`, from the largest value to the smallest; without
#'   `value`, also `share` of the rows. A group with one of these names gets a
#'   number, such as `value_1`.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_aggregate(d, "municipality", "loans", "sum")
dr_aggregate <- function(data, by, value = NULL, fun = c("mean", "sum", "median", "min", "max", "count")) {
  fun <- .dr_pick(fun)
  data <- .dr_prepare(data)
  .dr_need(data, c(by, value))
  data <- .dr_finite(data, value)
  if (!is.null(value) && fun != "count" && !is.numeric(data[[value]])) {
    .dr_not_numeric(data, value)
  }
  if (!nrow(data)) stop("`data` has no rows.", call. = FALSE)
  .dr_warn_mixed(data, value, fun, by)
  key <- do.call(paste, c(lapply(by, function(b) .dr_known(data[[b]])), sep = "\r"))
  first <- !duplicated(key)
  g <- factor(key, levels = key[first])
  out <- data[first, by, drop = FALSE]
  # A group called like one of the results would be lost under it.
  own <- c("rows", "missing", "value", "share")
  names(out) <- utils::tail(make.unique(c(own, names(out)), sep = "_"), length(by))
  out$rows <- as.integer(table(g))
  if (is.null(value)) {
    out$value <- out$rows
    out$share <- out$rows / nrow(data)
  } else {
    parts <- split(data[[value]], g)
    out$missing <- vapply(parts, function(v) sum(is.na(v)), integer(1), USE.NAMES = FALSE)
    out$value <- vapply(parts, .dr_apply, numeric(1), fun = fun, USE.NAMES = FALSE)
  }
  out <- out[order(-out$value), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "dr_source") <- NULL
  out
}

.dr_floor <- function(d, unit) {
  u <- unique(d)
  .dr_floor_each(u, unit)[match(d, u)]
}

.dr_floor_each <- function(d, unit) {
  switch(unit, day = d, month = as.Date(format(d, "%Y-%m-01")), year = as.Date(format(d, "%Y-01-01")),
         quarter = as.Date(sprintf("%s-%02d-01", format(d, "%Y"),
                                   3L * ((as.integer(format(d, "%m")) - 1L) %/% 3L) + 1L)))
}

.dr_period_label <- function(d, unit) {
  switch(unit, day = format(d), month = format(d, "%Y-%m"), year = format(d, "%Y"),
         quarter = paste0(format(d, "%Y"), "-Q", (as.integer(format(d, "%m")) + 2L) %/% 3L))
}

#' Evolution over time
#'
#' Summarises a dataset by periods and measures the trend.
#'
#' The trend is the median of the slopes between periods (Theil-Sen), little
#' affected by extreme values, with the Kendall test, both from six periods
#' onwards. The test assumes that periods are independent; with seasonal or
#' autocorrelated data its p-value is too optimistic. The first and last
#' periods may be incomplete in the source: check before drawing
#' conclusions.
#'
#' @param data A data frame.
#' @param date Column with dates, months such as `"2025-09"`, or years.
#' @param value Numeric column; without it, rows are counted.
#' @param fun Summary function, as in [dr_aggregate()].
#' @param unit `"year"`, `"quarter"`, `"month"`, `"day"`, or `"auto"`,
#'   which depends on the time covered.
#' @return A data frame with class `dr_trend`: `period`, `start`, `rows`,
#'   `value`, `change` and `change_pct` (against the previous period). Periods
#'   without rows are included: 0 when counting rows, `NA` otherwise. The
#'   attributes `slope` (change per period) and `p_value` describe the trend.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_trend(d, "year", "loans", "sum")
dr_trend <- function(data, date, value = NULL, fun = c("mean", "sum", "median", "min", "max", "count"),
                     unit = c("auto", "year", "quarter", "month", "day")) {
  fun <- .dr_pick(fun)
  unit <- .dr_pick(unit)
  data <- .dr_prepare(data)
  .dr_need(data, c(date, value))
  data <- .dr_finite(data, value)
  if (!is.null(value) && fun != "count" && !is.numeric(data[[value]])) {
    .dr_not_numeric(data, value)
  }
  .dr_warn_mixed(data, value, fun, date)
  d <- data[[date]]
  if (is.numeric(d) && all(is.na(d) | (d == round(d) & d >= 1500 & d <= 2200))) {
    d <- as.Date(ifelse(is.na(d), NA, paste0(d, "-01-01")))
    unit <- "year"
  }
  months <- .dr_month(d)
  if (!is.null(months)) {
    d <- months
    # The day is not known.
    if (unit == "day" || unit == "auto" && diff(range(d, na.rm = TRUE)) <= 92) unit <- "month"
  }
  if (!inherits(d, "Date")) stop("Column '", date, "' has no dates or years.", call. = FALSE)
  keep <- !is.na(d)
  if (!any(keep)) stop("Column '", date, "' is empty.", call. = FALSE)
  d <- d[keep]
  if (unit == "auto") {
    span <- as.numeric(diff(range(d)))
    unit <- if (span > 3 * 366) "year" else if (span > 92) "month" else "day"
  }
  start <- seq(.dr_floor(min(d), unit), .dr_floor(max(d), unit), by = unit)
  g <- factor(as.character(.dr_floor(d, unit)), levels = as.character(start))
  rows <- as.integer(table(g))
  val <- if (is.null(value)) as.numeric(rows) else
    vapply(split(data[[value]][keep], g), .dr_apply, numeric(1), fun = fun, USE.NAMES = FALSE)
  n <- length(val)
  prev <- c(NA, val[-n])
  out <- data.frame(period = .dr_period_label(start, unit), start = start, rows = rows, value = val,
                    change = val - prev, change_pct = ifelse(prev > 0, 100 * (val - prev) / prev, NA_real_),
                    stringsAsFactors = FALSE)
  i <- which(!is.na(val))
  slope <- p <- NA_real_
  if (length(i) >= 6 && length(unique(val[i])) > 1) {
    use <- if (length(i) > 1000) i[round(seq(1, length(i), length.out = 1000))] else i
    dif <- outer(val[use], val[use], "-") / outer(use, use, "-")
    slope <- stats::median(dif[lower.tri(dif)])
    p <- suppressWarnings(stats::cor.test(i, val[i], method = "kendall", exact = FALSE))$p.value
  }
  structure(out, class = c("dr_trend", "data.frame"), slope = slope, p_value = p, unit = unit,
            omitted = sum(!keep), what = if (is.null(value)) "rows" else paste(fun, "of", value))
}

#' @export
print.dr_trend <- function(x, ...) {
  y <- x
  class(y) <- "data.frame"
  print(y, row.names = FALSE, ...)
  s <- attr(x, "slope")
  if (!is.null(s)) {
    if (is.na(s)) cat("Trend not measured: fewer than six periods, or no variation.\n") else
      cat(sprintf("Trend of %s: %s per %s (Kendall test, p %s).\n", attr(x, "what"),
                  format(signif(s, 3), big.mark = ","),
                  attr(x, "unit"), sub("^([0-9])", "= \\1", format.pval(attr(x, "p_value"), digits = 2, eps = 0.001))))
    if (attr(x, "omitted") > 0) cat(attr(x, "omitted"), "rows without date were left out.\n")
  }
  invisible(x)
}

#' Which variables go together?
#'
#' Measures the association between every pair of numbers and categories of
#' a dataset, to find out what deserves a closer look.
#'
#' Measures, all between 0 (none) and 1 (complete), except Spearman, from
#' -1 to 1:
#' * two numbers: Spearman's correlation;
#' * number and category: epsilon squared, from the Kruskal-Wallis test;
#' * two categories: Cramer's V, corrected for bias.
#'
#' It is an exploration. An association does not prove a cause, it may come
#' from a third variable, and rows that repeat the same place or person over
#' time are not independent, which makes p-values too small.
#'
#' @param data A data frame.
#' @param min_n Minimum number of rows with both values.
#' @param max_levels Categories with more distinct values are left out.
#' @return A data frame from the strongest association to the weakest: `x`,
#'   `y`, `measure`, `strength`, `n`, `p_value` and `p_adjusted` (for the
#'   number of pairs, with the method of Benjamini and Hochberg).
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_relations(d)
dr_relations <- function(data, min_n = 10, max_levels = 20) {
  data <- .dr_prepare(data)
  type <- .dr_types(data)
  type[type == "year"] <- "number"
  lev <- vapply(data, function(v) length(unique(v[!is.na(v)])), integer(1))
  use <- which((type == "number" & lev > 2) | (type == "category" & lev > 1 & lev <= max_levels))
  if (length(use) > 40) {
    warning("Only the first 40 of ", length(use), " usable columns were compared.", call. = FALSE)
    use <- use[1:40]
  }
  none <- data.frame(x = character(), y = character(), measure = character(), strength = numeric(), n = integer(),
                     p_value = numeric(), p_adjusted = numeric())
  if (length(use) < 2) return(none)
  pairs <- utils::combn(use, 2)
  rows <- lapply(seq_len(ncol(pairs)), function(k) {
    i <- pairs[1, k]; j <- pairs[2, k]
    if (type[i] == "category" && type[j] == "number") { t <- i; i <- j; j <- t }
    ok <- !is.na(data[[i]]) & !is.na(data[[j]])
    a <- data[[i]][ok]; b <- data[[j]][ok]
    n <- length(a)
    if (n < min_n || length(unique(a)) < 2 || length(unique(b)) < 2) return(NULL)
    if (type[i] == "number" && type[j] == "number") {
      t <- suppressWarnings(stats::cor.test(a, b, method = "spearman", exact = FALSE))
      m <- "Spearman"; s <- unname(t$estimate); p <- t$p.value
    } else if (type[i] == "number") {
      if (length(unique(b)) >= n) return(NULL)
      t <- stats::kruskal.test(a, factor(b))
      m <- "epsilon squared"; s <- unname(t$statistic) / (n - 1); p <- t$p.value
    } else {
      tab <- table(a, b)
      t <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
      r <- nrow(tab); c <- ncol(tab)
      phi <- max(0, unname(t$statistic) / n - (r - 1) * (c - 1) / (n - 1))
      den <- min(r - (r - 1)^2 / (n - 1), c - (c - 1)^2 / (n - 1)) - 1
      m <- "Cramer's V"; s <- if (den > 0) min(1, sqrt(phi / den)) else 0; p <- t$p.value
    }
    data.frame(x = names(data)[i], y = names(data)[j], measure = m, strength = s, n = n, p_value = p,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(none)
  out$p_adjusted <- stats::p.adjust(out$p_value, "BH")
  out <- out[order(-abs(out$strength)), ]
  rownames(out) <- NULL
  out
}
