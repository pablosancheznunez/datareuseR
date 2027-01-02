# Colours chosen to be told apart with colour blindness, in fixed order.
.dr_pal <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
.dr_ink <- "#191919"
.dr_ink2 <- "#666666"
.dr_grid <- "#e6e6e6"

# Styles of the charts. A style is chosen for one chart and then forgotten.
.dr_styles <- list(
  classic = list(pal = .dr_pal, ink = .dr_ink, ink2 = .dr_ink2, grid = .dr_grid, bg = "white", family = ""),
  # Greys, with other marks and lines, for journals printed in black and white.
  journal = list(pal = c("#111111", "#757575", "#a8a8a8", "#444444", "#8c8c8c", "#5c5c5c", "#c0c0c0", "#2b2b2b"),
                 ink = "#000000", ink2 = "#333333", grid = "#ffffff00",
                 bg = "white", family = "serif", lty = c(1, 2, 3, 4, 5, 6, 1, 2),
                 pch = c(21, 24, 22, 23, 25, 21, 24, 22)),
  minimal = list(pal = .dr_pal, ink = .dr_ink, ink2 = "#6f6f6f", grid = "#ffffff00", bg = "white", family = ""),
  # Okabe and Ito.
  contrast = list(pal = c("#0072b2", "#d55e00", "#009e73", "#cc79a7", "#e69f00", "#56b4e9", "#000000", "#8a7f00"),
                  ink = "#000000", ink2 = "#333333", grid = "#cccccc", bg = "white", family = ""),
  dark = list(pal = c("#6fb1ff", "#ff9a66", "#3fd9b0", "#ffd04d", "#ff9fca", "#8ede7a", "#b7a4ff", "#ff8a8a"),
              ink = "#ffffff", ink2 = "#c9cbd6", grid = "#3b3e4d", bg = "#14161f", family = ""),
  field = list(pal = c("#1c27c4", "#8f97ff", "#e08a00", "#0b8a6a", "#c2185b", "#5b6b00", "#7a4bd1", "#11165e"),
               ink = "#11165e", ink2 = "#4a4f8f", grid = "#e3e5ff", bg = "white", family = "")
)
.dr_s <- function(k) {
  s <- .dr_state$style
  if (is.null(s)) s <- .dr_styles$classic
  s[[k]]
}
.dr_style <- function(style, colours = NULL, font = NULL) {
  s <- .dr_styles[[.dr_pick(style, names(.dr_styles))]]
  if (!is.null(colours)) {
    ok <- tryCatch({ grDevices::col2rgb(colours); TRUE }, error = function(e) FALSE)
    if (!ok || !length(colours)) stop("`colours` must be names of colours or codes such as \"#1c27c4\".", call. = FALSE)
    s$pal <- rep_len(colours, 8)
  }
  if (!is.null(font)) s$family <- font
  s
}
# Marks and lines that change with the group, in the styles without colour.
.dr_mark <- function(i, k) { v <- .dr_s(k); if (is.null(v)) c(lty = 1, pch = 21)[[k]] else v[i] }

.dr_num <- function(v, lang = "en", digits = 3) {
  big <- if (lang == "es") "." else ","
  vapply(v, function(z) {
    if (is.na(z)) return("")
    r <- if (abs(z) >= 1000) round(z) else signif(z, digits)
    # In Spanish, numbers of four digits take no separator.
    format(r, big.mark = if (lang == "es" && abs(r) < 1e4) "" else big, decimal.mark = if (lang == "es") "," else ".",
           scientific = FALSE, trim = TRUE, digits = 15)
  }, character(1), USE.NAMES = FALSE)
}

.dr_short <- function(x, n = 34) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)

.dr_words <- function(lang) {
  en <- c(rows = "Rows", mean = "mean", sum = "sum", median = "median", min = "minimum", max = "maximum",
          count = "count",
          of = "of", by = "by", other = "Other", missing = "(missing)", source = "Source", over = "over time",
          and = "and", first = "first", freq = "Number of rows")
  if (lang == "en") return(en)
  stats::setNames(c("Filas", "media", "suma", "mediana", "m\u00ednimo", "m\u00e1ximo", "recuento", "de", "por", "Otros",
                    "(sin dato)", "Fuente", "a lo largo del tiempo", "y", "primeros", "N\u00famero de filas"),
                    names(en))
}

# Labels of an axis: the same decimals and the same style in all of them.
.dr_ticks <- function(at, lang) {
  dec <- if (length(at) > 1) max(0, -floor(log10(min(diff(at))) + 1e-9)) else 0
  big <- if (max(abs(at)) < 1e4 && lang == "es") "" else if (lang == "es") "." else ","
  formatC(at, format = "f", digits = min(dec, 15), big.mark = big, decimal.mark = if (lang == "es") "," else ".")
}

# Whether cairo works. In a Mac without XQuartz capabilities() says yes, but
# the devices only give a warning and write nothing, so it has to be tried.
.dr_state <- new.env(parent = emptyenv())
.dr_cairo <- function() {
  if (is.null(.dr_state$cairo)) {
    f <- tempfile(fileext = ".svg")
    before <- grDevices::dev.list()
    now <- grDevices::dev.cur()
    ok <- isTRUE(capabilities("cairo")) && tryCatch({
      grDevices::svg(f, 3, 3)
      graphics::plot.new()
      TRUE
    }, error = function(e) FALSE, warning = function(e) FALSE)
    for (d in setdiff(grDevices::dev.list(), before)) grDevices::dev.off(d)
    if (now > 1) grDevices::dev.set(now)
    .dr_state$cairo <- ok && file.exists(f)
    unlink(f)
  }
  .dr_state$cairo
}

# Open a device according to the extension of `file`.
.dr_open <- function(file, width, height, dpi, background = "white") {
  ext <- tolower(sub("^.*\\.", "", basename(file)))
  ext <- switch(ext, jpg = "jpeg", tif = "tiff", ext)
  if (!ext %in% c("png", "jpeg", "tiff", "bmp", "svg", "pdf", "eps")) {
    stop("`file` must end in .png, .jpg, .tiff, .bmp, .svg, .pdf or .eps.", call. = FALSE)
  }
  if (ext %in% c("jpeg", "bmp") && background == "transparent") background <- "white"
  if (ext %in% c("png", "jpeg", "tiff", "bmp")) {
    args <- list(filename = file, width = width, height = height, units = "in", res = dpi, pointsize = 12,
                 bg = background)
    if (.dr_cairo()) args$type <- "cairo"
    if (ext == "jpeg") args$quality <- 92
    # The device of macOS (quartz) writes TIFF without compression.
    if (ext == "tiff" && (.dr_cairo() || .Platform$OS.type == "windows")) args$compression <- "lzw"
    do.call(getExportedValue("grDevices", ext), args)
  } else if (ext == "eps") {
    if (.dr_cairo()) grDevices::cairo_ps(file, width, height, bg = background, onefile = FALSE) else
      grDevices::postscript(file, width = width, height = height, horizontal = FALSE, onefile = FALSE,
                            paper = "special", encoding = "ISOLatin1.enc", bg = background)
  } else if (ext == "svg") {
    if (.dr_cairo()) grDevices::svg(file, width, height, bg = background) else
      if (requireNamespace("svglite", quietly = TRUE)) svglite::svglite(file, width, height, bg = background) else
        stop("On this computer, SVG files need the package svglite: install.packages(\"svglite\"). PNG and PDF work without it.", call. = FALSE)
  } else
    grDevices::pdf(file, width, height, encoding = "ISOLatin1.enc", bg = background)
}

# Run a drawing function on a file or on the current device.
.dr_draw <- function(f, file, width = 8, height = 5, dpi = 300, background = "white", style = NULL) {
  before <- .dr_state$style
  .dr_state$style <- style
  on.exit(.dr_state$style <- before, add = TRUE)
  if (!is.null(file)) {
    .dr_open(file, width, height, dpi, if (background == "white") .dr_s("bg") else background)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old), add = TRUE)
    if (.dr_s("bg") != "white") graphics::par(bg = .dr_s("bg"))
  }
  if (nzchar(.dr_s("family"))) graphics::par(family = .dr_s("family"))
  f()
}

# Title, subtitle and source, aligned to the left edge of the figure.
.dr_titles <- function(title, sub = "", source = "", legend = FALSE) {
  usr <- graphics::par("usr")
  inch <- diff(usr[1:2]) / graphics::par("pin")[1]
  left <- usr[1] - (graphics::par("mai")[2] - 0.12) * inch
  up <- if (legend) 1.8 else 0
  put <- function(txt, side, line, cex, font, col) {
    if (!nzchar(txt)) return(invisible())
    fit <- (graphics::par("fin")[1] - 0.24) / graphics::strwidth(txt, "inches", cex = cex, font = font)
    graphics::mtext(txt, side = side, line = line, at = left, adj = 0, cex = cex * min(1, fit), font = font, col = col)
  }
  put(title, 3, 2.1 + up, 1.2, 2, .dr_s("ink"))
  put(sub, 3, 0.8 + up, 0.9, 1, .dr_s("ink2"))
  put(source, 1, graphics::par("mar")[1] - 1.3, 0.75, 1, .dr_s("ink2"))
}

.dr_axis <- function(side, lang, limits) {
  at <- pretty(limits, 5)
  at <- at[at >= limits[1] & at <= limits[2]]
  if (side == 2) graphics::abline(h = at, col = .dr_s("grid"), lwd = 1) else
    graphics::abline(v = at, col = .dr_s("grid"), lwd = 1)
  graphics::axis(side, at = at, labels = .dr_ticks(at, lang), tick = FALSE, las = 1, col.axis = .dr_s("ink2"),
                 cex.axis = 0.85,
                 line = -0.5)
}

.dr_bars <- function(labels, values, title, sub, source, lang, suffix = "", col = .dr_s("pal")[1]) {
  labels <- .dr_short(labels)
  graphics::par(mar = c(3, 1, 4, 1), xpd = FALSE)
  graphics::plot.new()
  lw <- max(graphics::strwidth(labels, "inches", cex = 0.9)) + 0.35
  graphics::par(mai = c(0.55, lw, 0.85, 0.75))
  n <- length(values)
  lim <- range(0, values, na.rm = TRUE)
  if (diff(lim) == 0) lim <- c(0, 1)
  graphics::par(new = TRUE)
  graphics::plot.new()
  graphics::plot.window(xlim = lim, ylim = c(max(n, 4) + 0.5, 0.5), xaxs = "i", yaxs = "i")
  graphics::rect(pmin(0, values), seq_len(n) - 0.33, pmax(0, values), seq_len(n) + 0.33, col = col, border = NA)
  graphics::abline(v = 0, col = "#bdbdbd")
  graphics::axis(2, at = seq_len(n), labels = labels, tick = FALSE, las = 1, col.axis = .dr_s("ink"), cex.axis = 0.9,
                 line = -0.6)
  graphics::text(pmax(0, values), seq_len(n), paste0(.dr_num(values, lang), suffix), pos = 4, offset = 0.3, cex = 0.85,
                 col = .dr_s("ink"), xpd = NA)
  .dr_titles(title, sub, source)
}

.dr_legend <- function(names) {
  if (length(names) < 2) return(invisible())
  u <- graphics::par("usr")
  graphics::legend(u[1], u[4], legend = .dr_short(names, 22),
                   pch = if (is.null(.dr_s("pch"))) 15 else .dr_s("pch")[seq_along(names)], pt.cex = 1.3,
                   col = .dr_s("pal")[seq_along(names)], pt.bg = .dr_s("pal")[seq_along(names)],
                   text.col = .dr_s("ink"), bty = "n", horiz = FALSE, ncol = min(4, length(names)), cex = 0.85,
                   yjust = 0,
                   x.intersp = 0.7, xpd = NA)
}

# Keep the largest groups and fold the others.
.dr_fold_levels <- function(v, max, w) {
  v <- as.character(v)
  v[is.na(v) | v == ""] <- w[["missing"]]
  t <- sort(table(v), decreasing = TRUE)
  if (length(t) > max) {
    keep <- names(t)[seq_len(max - 1)]
    v[!v %in% keep] <- w[["other"]]
    lev <- c(keep, w[["other"]])
  } else lev <- names(t)
  factor(v, levels = unique(lev))
}

.dr_source_text <- function(data, source, w) {
  if (is.null(source)) {
    s <- attr(data, "dr_source")
    if (is.null(s)) return("")
    of <- c(s$publisher, s$title)
    source <- paste0(paste(of[!is.na(of)], collapse = ", "), if (!is.na(s$date)) paste0(", ", substr(s$date, 1, 4)),
                     if (!is.na(s$licence_id)) paste0(" (", s$licence_id, ")"))
  }
  if (nzchar(source)) paste0(w[["source"]], ": ", source) else ""
}

#' Plot a dataset
#'
#' Draws the chart that suits the columns given, with a title, readable
#' numbers and the source of the data, which open licences ask to credit.
#'
#' With `type = "auto"`:
#' * dates or years in `x`: line over time, with [dr_trend()];
#' * categories in `x`: bars, of `y` summarised with `fun` or of the number
#'   of rows, from the largest to the smallest;
#' * a number in `x`: histogram, or scatter plot when `y` is also a number;
#' * coordinates in `x` (longitude) and `y` (latitude): map of points,
#'   without a background map.
#'
#' Colours can be told apart with the usual kinds of colour blindness. Lines
#' take up to eight groups and points up to three; the smallest ones are
#' folded into "Other".
#'
#' @param data A data frame, e.g. from [dr_read()].
#' @param x,y Names of columns.
#' @param by Optional column to colour lines or points by group.
#' @param type `"auto"`, `"line"`, `"bar"`, `"histogram"`, `"scatter"` or
#'   `"map"`.
#' @param fun Summary function when several rows share the same `x`, as in
#'   [dr_aggregate()]; it is stated in the chart.
#' @param unit Period for dates, as in [dr_trend()].
#' @param top Maximum number of bars.
#' @param title,source Texts; by default, made from the columns and from the
#'   source given to [dr_read()]. Use `""` for none.
#' @param lang `"en"` or `"es"`, for the fixed words and number format.
#' @param file Optional file: `.svg`, `.pdf` or `.eps`, which can be enlarged and
#'   edited, or `.png`, `.jpg`, `.tiff` or `.bmp`. Without it, the chart is drawn on
#'   the current device.
#' @param width,height Size of the file in inches.
#' @param dpi Resolution of the images; journals usually ask for 300 or more.
#' @param background Background of the file: `"white"`, or `"transparent"` to
#'   place the chart on a slide or poster of another light colour.
#' @param style Look: `"classic"`; `"journal"`, in greys with different marks and
#'   lines, for printing in black and white; `"minimal"`, without grid;
#'   `"contrast"`, with the colours of Okabe and Ito; `"dark"`, for slides; or `"field"`,
#'   in blue.
#' @param colours Optional colours of the groups, instead of those of the style.
#' @param font Optional family: `"sans"`, `"serif"`, `"mono"` or one installed.
#' @return The data drawn, invisibly, as a data frame. [dr_ggplot()] and
#'   [dr_chart_export()] take it to other tools.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_plot(d, "year", "loans", fun = "sum")
#' dr_plot(d, "library", "loans", fun = "sum")
#' dr_plot(d, "year", "loans", by = "municipality", fun = "sum")
#' dr_plot(d, "users", "loans")
#' dr_plot(d, "year", "loans", by = "municipality", style = "journal")
dr_plot <- function(data, x, y = NULL, by = NULL, type = c("auto", "line", "bar", "histogram", "scatter", "map"),
                    fun = c("mean", "sum", "median", "min", "max", "count"), unit = "auto", top = 12, title = NULL,
                    source = NULL, lang = c("en", "es"), file = NULL, width = 8, height = 5, dpi = 300,
                    background = c("white", "transparent"),
                    style = c("classic", "journal", "minimal", "contrast", "dark", "field"),
                    colours = NULL, font = NULL) {
  background <- .dr_pick(background)
  look <- .dr_style(.dr_pick(style), colours, font)
  type <- .dr_pick(type)
  fun <- .dr_pick(fun)
  lang <- .dr_pick(lang)
  w <- .dr_words(lang)
  data <- .dr_prepare(data)
  .dr_need(data, c(x, y, by))
  .dr_need_place(file)
  data <- .dr_finite(data, c(x, y))
  source <- .dr_source_text(data, source, w)
  if (!nrow(data)) stop("`data` has no rows.", call. = FALSE)
  if (!is.numeric(top) || length(top) != 1 || is.na(top) || top < 1) stop("`top` must be 1 or more.", call. = FALSE)
  type <- .dr_plot_type(data, x, y, by, type)
  s <- list(x = x, y = y, by = by, type = type, fun = fun, unit = unit, top = top, title = title, source = source,
            lang = lang, w = w, look = look, ring = if (background == "white") look$bg else NA,
            what = if (is.null(y)) w[["rows"]] else paste0(y, " (", w[[fun]], ")"))
  s$draw <- function(f) .dr_draw(f, file, width, height, dpi, background, look)
  r <- switch(type, bar = .dr_plot_bars(data, s), line = .dr_plot_lines(data, s),
              histogram = .dr_plot_histogram(data, s), .dr_plot_points(data, s))
  # Details for dr_caption().
  a <- r$data
  attr(a, "dr_chart") <- c(
    list(type = type, x = x, y = y, by = by, fun = fun, plain = isTRUE(r$plain), lang = lang, title = r$title,
         source = source, look = look), r$more)
  invisible(a)
}

.dr_nothing <- function() stop("There is nothing to draw.", call. = FALSE)

# The chart that suits the columns, or the one asked for if they allow it.
.dr_plot_type <- function(data, x, y, by, type) {
  tx <- .dr_type(data[[x]], x)
  ty <- if (is.null(y)) "" else .dr_type(data[[y]], y)
  if (type == "auto") {
    type <- if (tx %in% c("date", "year")) "line" else if (tx == "coordinate" && ty == "coordinate") "map" else
      if (!is.numeric(data[[x]]) || tx == "identifier") "bar" else if (is.null(y)) "histogram" else "scatter"
  }
  if (type %in% c("histogram", "scatter", "map") && !is.numeric(data[[x]])) {
    .dr_not_numeric(data, x)
  }
  if (type %in% c("scatter", "map") && (is.null(y) || !is.numeric(data[[y]]))) {
    if (!is.null(y) && all(is.na(data[[y]]))) .dr_not_numeric(data, y)
    stop("`y` must be a numeric column.", call. = FALSE)
  }
  if (!is.null(by) && !type %in% c("line", "scatter", "map")) {
    stop("`by` works with lines, scatter plots and maps.", call. = FALSE)
  }
  type
}

.dr_plot_bars <- function(data, s) {
  a <- dr_aggregate(data, s$x, s$y, s$fun)
  a <- a[!is.na(a$value), , drop = FALSE]
  if (!nrow(a)) .dr_nothing()
  total <- nrow(a)
  # One row per bar: there is nothing to summarise.
  what <- if (!is.null(s$y) && all(a$rows == 1)) s$y else s$what
  # Periods and other ordered values keep their order.
  ordered <- .dr_type(data[[s$x]], s$x) %in% c("date", "year", "number")
  a <- if (ordered) a[order(a[[1]]), , drop = FALSE] else utils::head(a, s$top)
  lab <- as.character(a[[1]])
  lab[is.na(lab) | lab == ""] <- s$w[["missing"]]
  title <- if (is.null(s$title)) paste(what, s$w[["by"]], s$x) else s$title
  sub <- if (nrow(a) < total) sprintf("%s %d / %d", s$w[["first"]], nrow(a), total) else ""
  s$draw(function() .dr_bars(lab, a$value, title, sub, s$source, s$lang))
  list(data = a, title = title, plain = identical(what, s$y), more = list(total = total))
}

.dr_plot_lines <- function(data, s) {
  by <- s$by
  g <- if (is.null(by)) factor(rep("", nrow(data))) else .dr_fold_levels(data[[by]], 8, s$w)
  unit <- s$unit
  months <- .dr_month(data[[s$x]])
  if (unit == "day" && !is.null(months)) unit <- "month"
  if (unit == "auto" && (!is.null(months) || inherits(data[[s$x]], "Date"))) unit <- attr(dr_trend(data, s$x), "unit")
  if (!is.null(months)) data[[s$x]] <- months
  parts <- lapply(levels(g), function(l) {
    p <- data[g == l, , drop = FALSE]
    if (all(is.na(p[[s$x]]))) return(NULL)
    t <- dr_trend(p, s$x, s$y, s$fun, unit)
    data.frame(group = l, period = t$period, start = t$start, value = t$value, stringsAsFactors = FALSE)
  })
  a <- do.call(rbind, parts)
  if (is.null(a) || all(is.na(a$value))) .dr_nothing()
  title <- s$title
  if (is.null(title)) title <- paste(s$what, if (is.null(by)) s$w[["over"]] else paste(s$w[["by"]], by))
  s$draw(function() .dr_draw_lines(a, levels(g), title, s))
  if (is.null(by)) a$group <- NULL
  list(data = a, title = title)
}

# Zero is the honest baseline unless the data are far from it.
.dr_line_limits <- function(lim) {
  lim <- if (lim[1] >= 0 && lim[1] < 0.6 * lim[2]) c(0, lim[2]) else
    lim + c(-0.08, 0.08) * max(diff(lim), abs(lim[1]) * 0.05)
  lim[2] <- lim[2] + 0.05 * diff(lim)
  lim
}

.dr_draw_lines <- function(a, groups, title, s) {
  one <- is.null(s$by)
  graphics::par(mar = c(4, 4.6, if (one) 4 else 5.6, 2))
  lim <- .dr_line_limits(range(a$value, na.rm = TRUE))
  if (diff(lim) == 0) lim <- c(0, 1)
  graphics::plot.new()
  graphics::plot.window(range(a$start), lim, yaxs = "i")
  .dr_axis(2, s$lang, lim)
  u <- unique(a[order(a$start), c("start", "period")])
  i <- rev(seq(nrow(u), 1, by = -max(1, ceiling(nrow(u) / (graphics::par("pin")[1] / 0.6)))))
  graphics::axis(1, at = u$start[i], labels = u$period[i], tick = FALSE, col.axis = .dr_s("ink2"), cex.axis = 0.85,
                 line = -0.6)
  graphics::abline(h = lim[1], col = "#bdbdbd")
  for (j in seq_along(groups)) {
    k <- a$group == groups[j]
    col <- .dr_s("pal")[j]
    graphics::lines(a$start[k], a$value[k], col = col, lwd = 2.5, lend = 1, lty = .dr_mark(j, "lty"))
    if (sum(k) <= 24) {
      graphics::points(a$start[k], a$value[k], pch = .dr_mark(j, "pch"), bg = col, col = s$ring, cex = 1.3)
    }
  }
  if (one) {
    z <- utils::tail(which(!is.na(a$value)), 1)
    below <- z > 1 && isTRUE(a$value[z] < a$value[z - 1])
    graphics::text(a$start[z], a$value[z], .dr_num(a$value[z], s$lang), pos = if (below) 1 else 3, cex = 0.85,
                   col = .dr_s("ink"), xpd = NA)
  } else .dr_legend(groups)
  .dr_titles(title, "", s$source, !one)
}

.dr_plot_histogram <- function(data, s) {
  v <- data[[s$x]][!is.na(data[[s$x]])]
  if (!length(v)) .dr_nothing()
  # The usual rule for the width of the bars needs more than one value.
  h <- graphics::hist(v, breaks = if (length(v) > 1) "FD" else 1, plot = FALSE)
  if (length(h$counts) > 40) h <- graphics::hist(v, breaks = 40, plot = FALSE)
  title <- if (is.null(s$title)) s$x else s$title
  s$draw(function() {
    graphics::par(mar = c(4, 4.6, 4, 2))
    lim <- c(0, max(h$counts) * 1.05)
    graphics::plot.new()
    graphics::plot.window(range(h$breaks), lim, yaxs = "i")
    .dr_axis(2, s$lang, lim)
    graphics::rect(utils::head(h$breaks, -1), 0, h$breaks[-1], h$counts, col = .dr_s("pal")[1], border = s$look$bg,
                   lwd = 1.5)
    at <- pretty(h$breaks, 6)
    graphics::axis(1, at = at, labels = .dr_ticks(at, s$lang), tick = FALSE, col.axis = .dr_s("ink2"), cex.axis = 0.85,
                   line = -0.6)
    .dr_titles(title, s$w[["freq"]], s$source)
  })
  list(data = data.frame(from = utils::head(h$breaks, -1), to = h$breaks[-1], rows = h$counts), title = title,
       more = list(n = length(v), range = range(v), median = stats::median(v)))
}

# Scatter plots and maps
.dr_plot_points <- function(data, s) {
  ok <- !is.na(data[[s$x]]) & !is.na(data[[s$y]])
  if (!any(ok)) .dr_nothing()
  g <- if (is.null(s$by)) factor(rep("", sum(ok))) else .dr_fold_levels(data[[s$by]][ok], 3, s$w)
  a <- data.frame(x = data[[s$x]][ok], y = data[[s$y]][ok], group = as.character(g), stringsAsFactors = FALSE)
  title <- s$title
  if (is.null(title)) {
    title <- if (s$type == "map") paste(sum(ok), tolower(s$w[["rows"]])) else paste(s$y, s$w[["and"]], s$x)
  }
  s$draw(function() .dr_draw_points(a, levels(g), title, s))
  if (is.null(s$by)) a$group <- NULL
  names(a)[1:2] <- c(s$x, s$y)
  list(data = a, title = title)
}

.dr_draw_points <- function(a, groups, title, s) {
  one <- is.null(s$by)
  map <- s$type == "map"
  graphics::par(mar = c(4.8, 4.6, if (one) 4 else 5.6, 2))
  graphics::plot.new()
  deg <- map && all(abs(a$x) <= 180) && all(abs(a$y) <= 90)
  asp <- if (!map) NA else if (deg) 1 / cos(mean(a$y) * pi / 180) else 1
  pad <- function(v) range(v) + c(-1, 1) * max(0.04 * diff(range(v)), 1e-6)
  graphics::plot.window(pad(a$x), pad(a$y), asp = asp)
  u <- graphics::par("usr")
  .dr_axis(2, s$lang, u[3:4])
  .dr_axis(1, s$lang, u[1:2])
  j <- match(a$group, groups)
  col <- .dr_s("pal")[j]
  if (nrow(a) > 500) {
    graphics::points(a$x, a$y, pch = 16, bg = col, col = grDevices::adjustcolor(col, 0.4), cex = 0.7)
  } else {
    graphics::points(a$x, a$y, pch = .dr_mark(j, "pch"), bg = col, col = s$ring, cex = 1.3)
  }
  if (!map) graphics::mtext(s$x, 1, line = 1.7, cex = 0.9, col = .dr_s("ink2"))
  if (!one) .dr_legend(groups)
  .dr_titles(title, if (map) "" else s$y, s$source, !one)
}
