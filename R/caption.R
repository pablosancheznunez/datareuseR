#' Describe a chart in words
#'
#' Writes a short description of a chart of [dr_plot()] or
#' [dr_plot_connections()], for the figure
#' caption or as alternative text for people who cannot see it. It states what
#' the chart shows (highest and lowest values, change, association) with the
#' figures of the data. It does not explain why: that is for the author.
#'
#' @param chart What [dr_plot()] or [dr_plot_connections()] returns.
#' @param labels Optional named vector to replace the names of columns, e.g.
#'   `c(loans = "loans of books")`.
#' @param lang `"en"` or `"es"`; by default, that of the chart.
#' @return A character string: one or more sentences that describe the chart.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' f <- tempfile(fileext = ".png")
#' p <- dr_plot(d, "year", "loans", fun = "sum", file = f)
#' dr_caption(p)
#' dr_caption(p, labels = c(loans = "pr\u00e9stamos"), lang = "es")
dr_caption <- function(chart, labels = NULL, lang = NULL) {
  m <- attr(chart, "dr_chart")
  if (is.null(m)) stop("`chart` must be what dr_plot() returns.", call. = FALSE)
  if (is.null(lang)) lang <- m$lang
  lang <- .dr_pick(lang, c("en", "es"))
  if (m$type == "connections") return(.dr_one(.dr_conn_caption(chart, labels, lang)))
  s <- .dr_caption_say(m, labels, lang)
  describe <- switch(m$type,
    line = if (is.null(m$by)) .dr_caption_line else .dr_caption_lines,
    bar = .dr_caption_bar, histogram = .dr_caption_histogram, map = .dr_caption_map, scatter = .dr_caption_scatter)
  # The pieces of a bar chart already have their spaces.
  .dr_one(gsub(" +", " ", paste(describe(chart, m, s), collapse = if (m$type == "bar") "" else " ")))
}

# "1 points" is one point.
.dr_one <- function(x) {
  x <- gsub("los 1 primeros", "el primero", gsub("the first 1 of", "the first one of", x, fixed = TRUE), fixed = TRUE)
  x <- gsub("(?<![0-9.,])1 parejas comparten", "1 pareja comparte", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])1 parejas var\u00edan juntas", "1 pareja var\u00eda junta", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])1 pairs share", "1 pair shares", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])1 pairs vary", "1 pair varies", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])1 (point|value|group|pair|punto|grupo|pareja)s\\b", "1 \\1", x, perl = TRUE)
  gsub("(?<![0-9.,])1 valores\\b", "1 valor", x, perl = TRUE)
}

# Words, figures and names of the columns for a description.
.dr_caption_say <- function(m, labels, lang) {
  w <- .dr_words(lang)
  L <- function(v) if (!is.null(labels) && v %in% names(labels)) labels[[v]] else v
  tx <- function(en, sp, ...) sprintf(if (lang == "es") sp else en, ...)
  # Groups that share the highest or lowest value, up to three.
  who <- function(lab, v, best) {
    g <- lab[v == best]
    if (length(g) > 3) return(tx("%d groups", "%d grupos", length(g)))
    if (length(g) == 1) g else paste(paste(g[-length(g)], collapse = ", "), w[["and"]], g[length(g)])
  }
  what <- if (is.null(m$y)) tx("number of rows", "n\u00famero de filas") else
    paste0(L(m$y), if (!m$plain) paste0(" (", w[[m$fun]], ")"))
  list(w = w, N = function(v) .dr_num(v, lang), L = L, tx = tx, who = who, what = what)
}

.dr_caption_line <- function(chart, m, s) {
  tx <- s$tx
  N <- s$N
  d <- chart[!is.na(chart$value), ]
  d <- d[order(d$start), ]
  n <- nrow(d)
  a <- d$value[1]
  b <- d$value[n]
  pct <- if (a > 0) 100 * (b - a) / a else NA
  change <- if (is.na(pct) || n < 2) "" else if (abs(pct) < 0.5) tx(", almost the same", ", casi lo mismo") else
    if (pct > 0) tx(", %s%% more", ", un %s\u00a0%% m\u00e1s", N(round(pct, if (pct < 10) 1 else 0))) else
      tx(", %s%% less", ", un %s\u00a0%% menos", N(round(-pct, if (pct > -10) 1 else 0)))
  gaps <- sum(is.na(chart$value))
  hi <- which.max(d$value)
  lo <- which.min(d$value)
  c(tx("Line chart of %s, %s.", "Gr\u00e1fico de l\u00edneas de %s, %s.", s$what,
       tx("from %s to %s", "de %s a %s", d$period[1], d$period[n])),
    if (n > 1) tx("It goes from %s (%s) to %s (%s)%s.", "Pasa de %s (%s) a %s (%s)%s.",
                  N(a), d$period[1], N(b), d$period[n], change),
    if (n > 2 && d$value[hi] > d$value[lo]) {
      tx("The highest value is %s (%s) and the lowest, %s (%s).",
         "El valor m\u00e1s alto es %s (%s) y el m\u00e1s bajo, %s (%s).",
         N(d$value[hi]), d$period[hi], N(d$value[lo]), d$period[lo])
    },
    if (gaps) tx("Periods without data: %d.", "Periodos sin dato: %d.", gaps))
}

.dr_caption_lines <- function(chart, m, s) {
  tx <- s$tx
  d <- chart[!is.na(chart$value), ]
  d <- d[order(d$start), ]
  n <- nrow(d)
  g <- split(d, factor(d$group, unique(d$group)))
  end <- d[d$start == d$start[n], ]
  hi <- max(end$value)
  lo <- min(end$value)
  # Compare the same two periods in every group that has both.
  dif <- vapply(g, function(z) {
    i <- match(c(d$start[1], d$start[n]), z$start)
    if (anyNA(i) || i[1] == i[2]) NA_real_ else z$value[i[2]] - z$value[i[1]]
  }, numeric(1))
  c(tx("Line chart of %s by %s, %s, with %d groups.", "Gr\u00e1fico de l\u00edneas de %s por %s, %s, con %d grupos.",
       s$what, s$L(m$by), tx("from %s to %s", "de %s a %s", d$period[1], d$period[n]), length(g)),
    if (nrow(end) > 1) {
      tx("In %s the highest value is that of %s (%s) and the lowest, that of %s (%s).",
         "En %s el valor m\u00e1s alto es el de %s (%s) y el m\u00e1s bajo, el de %s (%s).",
         end$period[1], s$who(end$group, end$value, hi), s$N(hi), s$who(end$group, end$value, lo), s$N(lo))
    },
    if (any(!is.na(dif))) {
      tx("Between the first and the last period, %d go up and %d go down.",
         "Entre el primer periodo y el \u00faltimo, suben %d y bajan %d.",
         sum(dif > 0, na.rm = TRUE), sum(dif < 0, na.rm = TRUE))
    })
}

.dr_caption_bar <- function(chart, m, s) {
  tx <- s$tx
  N <- s$N
  lab <- as.character(chart[[1]])
  lab[is.na(lab) | lab == ""] <- s$w[["missing"]]
  v <- chart$value
  hi <- max(v)
  lo <- min(v)
  n <- length(lab)
  parts <- (m$fun %in% c("sum", "count") || is.null(m$y)) && n == m$total && n > 1 && all(v >= 0) && sum(v) > 0
  share <- if (parts) tx(", %s%% of the total", ", el %s\u00a0%% del total", N(round(100 * hi / sum(v)))) else ""
  c(tx("Bar chart of %s by %s", "Gr\u00e1fico de barras de %s por %s", s$what, s$L(m$x)),
    if (n < m$total) tx(", with the first %d of %d.", ", con los %d primeros de %d.", n, m$total) else ".",
    tx(" The highest value is that of %s (%s%s)", " El valor m\u00e1s alto es el de %s (%s%s)", s$who(lab, v, hi),
       N(hi), share),
    if (n > 1 && hi > lo) {
      tx(" and the lowest%s, that of %s (%s).", " y el m\u00e1s bajo%s, el de %s (%s).",
         if (n < m$total) tx(" of those shown", " de los mostrados") else "", s$who(lab, v, lo), N(lo))
    } else ".",
    if (!is.null(m$y) && sum(chart$missing)) {
      tx(" Values missing in the data: %d.", " Valores que faltan en los datos: %d.", sum(chart$missing))
    })
}

.dr_caption_histogram <- function(chart, m, s) {
  tx <- s$tx
  N <- s$N
  k <- which.max(chart$rows)
  c(tx("Histogram of %s, with %s values from %s to %s.", "Histograma de %s, con %s valores de %s a %s.",
       s$L(m$x), N(m$n), N(m$range[1]), N(m$range[2])),
    tx("The median is %s.", "La mediana es %s.", N(m$median)),
    tx("The most common range is %s to %s (%s%% of the values).",
       "El tramo m\u00e1s frecuente va de %s a %s (%s\u00a0%% de los valores).",
       N(chart$from[k]), N(chart$to[k]), N(round(100 * chart$rows[k] / sum(chart$rows)))))
}

.dr_caption_map <- function(chart, m, s) {
  s$tx("Map with %s points%s, between latitudes %s and %s and longitudes %s and %s.",
       "Mapa con %s puntos%s, entre las latitudes %s y %s y las longitudes %s y %s.", s$N(nrow(chart)),
       if (is.null(m$by)) "" else s$tx(" by %s", " por %s", s$L(m$by)),
       s$N(min(chart[[2]])), s$N(max(chart[[2]])), s$N(min(chart[[1]])), s$N(max(chart[[1]])))
}

.dr_caption_scatter <- function(chart, m, s) {
  tx <- s$tx
  n <- nrow(chart)
  first <- tx("Scatter plot of %s and %s, with %s points.", "Gr\u00e1fico de puntos de %s y %s, con %s puntos.",
              s$L(m$y), s$L(m$x), s$N(n))
  if (n < 10 || length(unique(chart[[1]])) < 2 || length(unique(chart[[2]])) < 2) return(first)
  r <- stats::cor(chart[[1]], chart[[2]], method = "spearman")
  size <- if (abs(r) < 0.1) tx("hardly any association", "apenas hay asociaci\u00f3n") else
    tx("a %s %s association", "asociaci\u00f3n %2$s %1$s",
       if (abs(r) < 0.3) tx("weak", "d\u00e9bil") else if (abs(r) < 0.5) tx("moderate", "moderada") else
         tx("strong", "fuerte"),
       if (r > 0) tx("positive", "positiva") else tx("negative", "negativa"))
  c(first, tx("Spearman's correlation is %s: %s.", "La correlaci\u00f3n de Spearman es %s: %s.", s$N(round(r, 2)),
              size),
    if (abs(r) >= 0.1) tx("This does not show that one causes the other.",
                          "Esto no demuestra que una cosa cause la otra."))
}
