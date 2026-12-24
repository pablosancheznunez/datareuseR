#' Describe a chart in words
#'
#' Writes a short description of a chart of [dr_plot()] or
#' [dr_plot_landscape()], for the figure
#' caption or as alternative text for people who cannot see it. It states what
#' the chart shows (highest and lowest values, change, association) with the
#' figures of the data. It does not explain why: that is for the author.
#'
#' @param chart What [dr_plot()] or [dr_plot_landscape()] returns.
#' @param labels Optional named vector to replace the names of columns, e.g.
#'   `c(loans = "loans of books")`.
#' @param lang `"en"` or `"es"`; by default, that of the chart. Charts of
#'   [dr_plot_landscape()] are always described in their own language.
#' @return A text.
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
  lang <- match.arg(lang, c("en", "es"))
  if (startsWith(m$type, "land_")) return(.dr_land_caption(chart, m))
  es <- lang == "es"
  w <- .dr_words(lang)
  N <- function(v) .dr_num(v, lang)
  L <- function(v) if (!is.null(labels) && v %in% names(labels)) labels[[v]] else v
  tx <- function(en, sp, ...) sprintf(if (es) sp else en, ...)
  # Groups that share the highest or lowest value, up to three.
  who <- function(lab, v, best) {
    g <- lab[v == best]
    if (length(g) > 3) return(tx("%d groups", "%d grupos", length(g)))
    if (length(g) == 1) g else paste(paste(g[-length(g)], collapse = ", "), w[["and"]], g[length(g)])
  }
  what <- if (is.null(m$y)) tx("number of rows", "n\u00famero de filas") else paste0(L(m$y), if (!m$plain) paste0(" (", w[[m$fun]], ")"))
  out <- switch(m$type, line = {
    d <- chart[!is.na(chart$value), ]
    d <- d[order(d$start), ]
    n <- nrow(d)
    range <- tx("from %s to %s", "de %s a %s", d$period[1], d$period[n])
    if (is.null(m$by)) {
      a <- d$value[1]
      b <- d$value[n]
      pct <- if (a > 0) 100 * (b - a) / a else NA
      change <- if (is.na(pct) || n < 2) "" else if (abs(pct) < 0.5) tx(", almost the same", ", casi lo mismo") else
        if (pct > 0) tx(", %s%% more", ", un %s\u00a0%% m\u00e1s", N(round(pct, if (pct < 10) 1 else 0))) else
          tx(", %s%% less", ", un %s\u00a0%% menos", N(round(-pct, if (pct > -10) 1 else 0)))
      gaps <- sum(is.na(chart$value))
      hi <- which.max(d$value)
      lo <- which.min(d$value)
      c(tx("Line chart of %s, %s.", "Gr\u00e1fico de l\u00edneas de %s, %s.", what, range),
        if (n > 1) tx("It goes from %s (%s) to %s (%s)%s.", "Pasa de %s (%s) a %s (%s)%s.", N(a), d$period[1], N(b), d$period[n], change),
        if (n > 2 && d$value[hi] > d$value[lo]) tx("The highest value is %s (%s) and the lowest, %s (%s).", "El valor m\u00e1s alto es %s (%s) y el m\u00e1s bajo, %s (%s).",
                         N(d$value[hi]), d$period[hi], N(d$value[lo]), d$period[lo]),
        if (gaps) tx("Periods without data: %d.", "Periodos sin dato: %d.", gaps))
    } else {
      g <- split(d, factor(d$group, unique(d$group)))
      end <- d[d$start == d$start[n], ]
      hi <- which.max(end$value)
      lo <- which.min(end$value)
      # Compare the same two periods in every group that has both.
      dif <- vapply(g, function(z) {
        i <- match(c(d$start[1], d$start[n]), z$start)
        if (anyNA(i) || i[1] == i[2]) NA_real_ else z$value[i[2]] - z$value[i[1]]
      }, numeric(1))
      c(tx("Line chart of %s by %s, %s, with %d groups.", "Gr\u00e1fico de l\u00edneas de %s por %s, %s, con %d grupos.", what, L(m$by), range, length(g)),
        if (nrow(end) > 1) tx("In %s the highest value is that of %s (%s) and the lowest, that of %s (%s).",
                              "En %s el valor m\u00e1s alto es el de %s (%s) y el m\u00e1s bajo, el de %s (%s).",
                              end$period[1], who(end$group, end$value, end$value[hi]), N(end$value[hi]), who(end$group, end$value, end$value[lo]),
                              N(end$value[lo])),
        if (any(!is.na(dif))) tx("Between the first and the last period, %d go up and %d go down.",
                                 "Entre el primer periodo y el \u00faltimo, suben %d y bajan %d.", sum(dif > 0, na.rm = TRUE), sum(dif < 0, na.rm = TRUE)))
    }
  }, bar = {
    lab <- as.character(chart[[m$x]])
    lab[is.na(lab) | lab == ""] <- w[["missing"]]
    hi <- which.max(chart$value)
    lo <- which.min(chart$value)
    n <- length(lab)
    share <- if ((m$fun %in% c("sum", "count") || is.null(m$y)) && n == m$total && n > 1 && all(chart$value >= 0) && sum(chart$value) > 0)
      tx(", %s%% of the total", ", el %s\u00a0%% del total", N(round(100 * chart$value[hi] / sum(chart$value)))) else ""
    c(tx("Bar chart of %s by %s", "Gr\u00e1fico de barras de %s por %s", what, L(m$x)),
      if (n < m$total) tx(", with the first %d of %d.", ", con los %d primeros de %d.", n, m$total) else ".",
      tx(" The highest value is that of %s (%s%s)", " El valor m\u00e1s alto es el de %s (%s%s)", who(lab, chart$value, chart$value[hi]), N(chart$value[hi]), share),
      if (n > 1 && chart$value[hi] > chart$value[lo]) tx(" and the lowest%s, that of %s (%s).", " y el m\u00e1s bajo%s, el de %s (%s).",
                    if (n < m$total) tx(" of those shown", " de los mostrados") else "", who(lab, chart$value, chart$value[lo]), N(chart$value[lo])) else ".",
      if (!is.null(m$y) && sum(chart$missing)) tx(" Values missing in the data: %d.", " Valores que faltan en los datos: %d.", sum(chart$missing)))
  }, histogram = {
    k <- which.max(chart$rows)
    c(tx("Histogram of %s, with %s values from %s to %s.", "Histograma de %s, con %s valores de %s a %s.", L(m$x), N(m$n), N(m$range[1]), N(m$range[2])),
      tx("The median is %s.", "La mediana es %s.", N(m$median)),
      tx("The most common range is %s to %s (%s%% of the values).", "El tramo m\u00e1s frecuente va de %s a %s (%s\u00a0%% de los valores).",
         N(chart$from[k]), N(chart$to[k]), N(round(100 * chart$rows[k] / sum(chart$rows)))))
  }, map = tx("Map with %s points%s, between latitudes %s and %s and longitudes %s and %s.",
              "Mapa con %s puntos%s, entre las latitudes %s y %s y las longitudes %s y %s.", N(nrow(chart)),
              if (is.null(m$by)) "" else tx(" by %s", " por %s", L(m$by)),
              N(min(chart[[2]])), N(max(chart[[2]])), N(min(chart[[1]])), N(max(chart[[1]]))),
  scatter = {
    n <- nrow(chart)
    r <- if (n >= 10 && length(unique(chart[[1]])) > 1 && length(unique(chart[[2]])) > 1)
      stats::cor(chart[[1]], chart[[2]], method = "spearman") else NA
    size <- if (is.na(r)) "" else if (abs(r) < 0.1) tx("hardly any association", "apenas hay asociaci\u00f3n") else
      tx("a %s %s association", "asociaci\u00f3n %2$s %1$s",
         if (abs(r) < 0.3) tx("weak", "d\u00e9bil") else if (abs(r) < 0.5) tx("moderate", "moderada") else tx("strong", "fuerte"),
         if (r > 0) tx("positive", "positiva") else tx("negative", "negativa"))
    c(tx("Scatter plot of %s and %s, with %s points.", "Gr\u00e1fico de puntos de %s y %s, con %s puntos.", L(m$y), L(m$x), N(n)),
      if (!is.na(r)) tx("Spearman's correlation is %s: %s.", "La correlaci\u00f3n de Spearman es %s: %s.", N(round(r, 2)), size),
      if (!is.na(r) && abs(r) >= 0.1) tx("This does not show that one causes the other.", "Esto no demuestra que una cosa cause la otra."))
  })
  # The pieces of a bar chart already have their spaces.
  gsub(" +", " ", paste(out, collapse = if (m$type == "bar") "" else " "))
}
