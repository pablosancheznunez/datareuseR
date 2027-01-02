# Values of a key in one form: without case, accents, punctuation or, when it
# is a number on the other side, leading zeros. The signs that change what is
# said stay: -5 is not 5, "A+" is not "A-" and "<18" is not ">18".
.dr_key <- function(v, zeros = FALSE) {
  s <- if (is.numeric(v)) format(v, scientific = FALSE, trim = TRUE, digits = 15) else as.character(v)
  s <- trimws(s)
  # The minus sign, and not a hyphen, is before a number or at the end.
  simple <- gsub("~", " ", .dr_fold(s), fixed = TRUE)
  simple <- sub("^[-\u2212] ?(?=[.,]?[0-9])", "~", simple, perl = TRUE)
  simple <- sub("(?<=[[:alnum:]]) ?[-\u2212]$", "~", simple, perl = TRUE)
  simple <- sub("^[+](?=[.,]?[0-9])", "", simple, perl = TRUE)
  simple <- gsub("[^[:alnum:]~+<>\u2264\u2265]+", "_", simple)
  simple <- gsub("^_+|_+$", "", gsub("_*([~+<>\u2264\u2265])_*", "\\1", simple))
  s <- ifelse(nzchar(simple), simple, s)
  if (zeros) s <- sub("^(~?)0+(?=.)", "\\1", s, perl = TRUE)
  s[is.na(v)] <- NA
  s
}

#' Find what connects the columns of one or more datasets
#'
#' Looks for two kinds of connection: columns of the same dataset that vary
#' together, and columns of different datasets that have the same
#' values, which is what allows them to be joined. It is a first step to find
#' research questions, not an answer to them: an association does not show that
#' one thing causes the other.
#'
#' Names do not need to be the same: `town` and `municipality` are connected if
#' they have the same places, although written with other accents or
#' capitals. When two datasets can be joined, the result says with which columns;
#' use them in [dr_join()].
#'
#' @param x A data frame, or a list of them with names.
#' @param ... More data frames.
#' @param min_strength Smallest association to keep, from 0 to 1. Those that
#'   chance can explain (adjusted p of 0.05 or more) are left out.
#' @param min_shared Smallest part of the values, from 0 to 1, that two columns
#'   of different datasets must share.
#' @return A data frame with class `dr_connections` and one row for each
#'   connection, the strongest first: `data_x`, `x`, `data_y`, `y`, `kind`
#'   (`"together"` or `"values"`), `measure`, `strength` (from -1 to 1), `n`
#'   (rows compared, or values shared) and `key` (`TRUE` when the column
#'   identifies each row of one of the datasets). The attribute `joins` has the
#'   keys to join each pair of datasets.
#' @seealso [dr_relations()] for all the pairs of a dataset, with their tests;
#'   [dr_plot_connections()] to draw them.
#' @export
#' @examples
#' loans <- dr_read(dr_example("loans_csv"))
#' towns <- dr_read(dr_example("towns_csv"))
#' k <- dr_connections(loans, towns)
#' k
#' j <- dr_join(loans, towns, by = attr(k, "joins")[[1]]$by)
#' dr_connections(j$data)
dr_connections <- function(x, ..., min_strength = 0.1, min_shared = 0.5) {
  d <- .dr_sets(x, list(...), as.list(substitute(list(x, ...)))[-1])
  types <- lapply(d, .dr_types)
  out <- list()
  for (a in names(d)) {
    r <- suppressWarnings(dr_relations(d[[a]]))
    r <- r[!is.na(r$strength) & abs(r$strength) >= min_strength & r$p_adjusted < 0.05, ]
    if (nrow(r)) out[[length(out) + 1]] <- data.frame(data_x = a, x = r$x, data_y = a, y = r$y, kind = "together",
                                                      measure = r$measure, strength = r$strength, n = r$n, key = FALSE)
  }
  joins <- list()
  if (length(d) > 1) for (k in utils::combn(length(d), 2, simplify = FALSE)) {
    a <- names(d)[k[1]]
    b <- names(d)[k[2]]
    r <- .dr_shared(d[[a]], d[[b]], types[[a]], types[[b]], min_shared)
    if (!nrow(r)) next
    out[[length(out) + 1]] <- data.frame(data_x = a, x = r$x, data_y = b, y = r$y, kind = "values",
                                         measure = "shared values", strength = r$strength, n = r$n, key = r$key)
    j <- .dr_join_keys(d[[a]], d[[b]], r)
    if (length(j)) joins[[length(joins) + 1]] <- list(x = a, y = b, by = j)
  }
  out <- if (length(out)) do.call(rbind, out) else
    data.frame(data_x = character(), x = character(), data_y = character(), y = character(), kind = character(),
               measure = character(), strength = numeric(), n = integer(), key = logical())
  out <- out[order(out$kind != "values", -abs(out$strength), -out$n), ]
  rownames(out) <- NULL
  structure(out, joins = joins, columns = lapply(d, names), class = c("dr_connections", "data.frame"))
}

# Pairs of columns of two datasets with values in common.
.dr_shared <- function(x, y, tx, ty, min_shared) {
  family <- function(t) ifelse(t %in% c("category", "text", "identifier"), "name",
                               ifelse(t %in% c("year", "date"), t, NA))
  fx <- family(tx)
  fy <- family(ty)
  none <- data.frame(x = character(), y = character(), strength = numeric(), n = integer(), key = logical())
  rows <- list()
  for (i in which(!is.na(fx))) for (j in which(!is.na(fy) & fy %in% fx[i])) {
    mix <- is.numeric(x[[i]]) != is.numeric(y[[j]])
    a <- .dr_key(x[[i]], mix)
    b <- .dr_key(y[[j]], mix)
    ua <- unique(a[!is.na(a)])
    ub <- unique(b[!is.na(b)])
    n <- sum(ua %in% ub)
    # One value in common can be chance.
    if (n < 2 || n / min(length(ua), length(ub)) < min_shared) next
    rows[[length(rows) + 1]] <- data.frame(x = names(x)[i], y = names(y)[j],
                                           strength = n / min(length(ua), length(ub)), n = n,
                                           key = !anyDuplicated(a[!is.na(a)]) || !anyDuplicated(b[!is.na(b)]))
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# Columns that join `y` to `x` without repeating rows of `x`, or NULL.
.dr_join_keys <- function(x, y, r) {
  # Each column once. Names of places or codes say more than years.
  year <- vapply(r$y, function(k) is.numeric(y[[k]]) || inherits(y[[k]], "Date"), NA)
  same <- .dr_key(r$x) == .dr_key(r$y)
  r <- r[order(year, !same, -r$strength, -r$n), ]
  r <- r[!duplicated(r$x), ]
  r <- r[!duplicated(r$y), ]
  once <- function(k) !anyDuplicated(do.call(paste, c(lapply(k, function(z) .dr_key(y[[z]])), sep = "\r")))
  for (i in seq_len(nrow(r))) if (once(r$y[i])) return(stats::setNames(r$y[i], r$x[i]))
  for (i in seq_len(nrow(r))[-1]) if (once(r$y[seq_len(i)])) return(stats::setNames(r$y[seq_len(i)], r$x[seq_len(i)]))
  NULL
}

#' @export
print.dr_connections <- function(x, ...) {
  # Some rows or columns of the result are no longer connections.
  if (!all(c("data_x", "x", "data_y", "y", "kind", "strength", "n") %in%
           names(x))) return(print(as.data.frame(unclass(x), stringsAsFactors = FALSE)))
  many <- length(attr(x, "columns")) > 1
  v <- x[x$kind == "values", ]
  g <- x[x$kind == "together", ]
  if (!nrow(x)) cat("No connections were found.\n")
  if (nrow(v)) {
    cat("Columns with the same values in different datasets:\n")
    v <- utils::head(v, 10)
    cat(sprintf("  %s$%s - %s$%s: %d values in common (%d%%)", v$data_x, v$x, v$data_y, v$y, v$n,
                floor(100 * v$strength)), sep = "\n")
  }
  if (length(attr(x, "columns")) > 2 && length(attr(x, "joins"))) {
    cat("To combine them: dr_combine(", paste(vapply(names(attr(x, "columns")),
                                                     function(k) if (make.names(k) == k) k else paste0("`", k, "`"),
                                                     ""), collapse = ", "), ")\n", sep = "")
  } else for (j in attr(x, "joins")) {
    q <- function(k) if (make.names(k) == k) k else paste0("`", k, "`")
    cat("To join them: dr_join(", q(j$x), ", ", q(j$y), ", by = c(",
        paste(paste0(vapply(names(j$by), q, ""), " = \"", j$by, "\""), collapse = ", "), "))\n", sep = "")
  }
  if (nrow(g)) {
    cat("Columns that vary together:\n")
    s <- utils::head(g, 10)
    lab <- function(d, k) if (many) paste0(d, "$", k) else k
    cat(sprintf("  %s - %s: %s %.2f, %d rows", lab(s$data_x, s$x), lab(s$data_y, s$y), s$measure, s$strength, s$n),
        sep = "\n")
    if (nrow(g) > 10) cat("  ... and", nrow(g) - 10, "more\n")
    cat("Varying together does not show that one causes the other.\n")
  }
  invisible(x)
}

# Where each column and each connection goes: a stack of columns for each
# dataset, with curves between them. Units: a square of 1 by 1, y downwards.
.dr_conn_layout <- function(x, max_columns = 24) {
  cols <- attr(x, "columns")
  if (is.null(cols)) stop("`x` must be what dr_connections() returns.", call. = FALSE)
  used <- function(a) unique(c(x$x[x$data_x == a], x$y[x$data_y == a]))
  nodes <- do.call(rbind, lapply(seq_along(cols), function(i) {
    # Connected columns first in the choice, but in the order of the data.
    k <- utils::head(c(intersect(cols[[i]], used(names(cols)[i])), setdiff(cols[[i]], used(names(cols)[i]))),
                     max_columns)
    k <- cols[[i]][cols[[i]] %in% k]
    data.frame(data = names(cols)[i], column = k, set = i, row = seq_along(k), of = length(k), stringsAsFactors = FALSE)
  }))
  n <- length(cols)
  high <- max(nodes$of)
  # With three or more, what goes together inside each one is left for its own drawing.
  if (n > 2) x <- structure(x[x$kind == "values", ], columns = cols)
  nodes$px <- if (n == 1) 0.4 else if (n == 2) 0.3 + 0.4 * (nodes$set - 1) else (nodes$set - 0.5) / n
  nodes$py <- (nodes$row - 0.5 + (high - nodes$of) / 2) / high
  nodes$linked <- paste(nodes$data, nodes$column) %in% c(paste(x$data_x, x$x), paste(x$data_y, x$y))
  at <- function(d, k) match(paste(d, k, sep = "\r"), paste(nodes$data, nodes$column, sep = "\r"))
  l <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  l$from <- at(l$data_x, l$x)
  l$to <- at(l$data_y, l$y)
  l$row <- seq_len(nrow(l))
  l <- l[!is.na(l$from) & !is.na(l$to), ]
  list(nodes = nodes, links = l, sets = names(cols), high = high)
}

#' Draw the connections between columns
#'
#' Each dataset is a stack with its columns. Curves join the columns that are
#' connected: across datasets, those with the same values; within a dataset,
#' those that vary together. The wider the curve, the stronger the
#' connection.
#'
#' @param x The output of [dr_connections()].
#' @param title,source Optional title and source of the data.
#' @param lang `"en"` or `"es"`.
#' @param file Optional file: `.png`, `.jpg`, `.tiff`, `.bmp`, `.svg`, `.pdf`
#'   or `.eps`.
#' @param width,height Size in inches; the height follows the number of columns
#'   by default.
#' @param dpi Resolution of images.
#' @param background `"white"` or `"transparent"`.
#' @param style Style of the chart, as in [dr_plot()].
#' @return `x`, invisibly, so that [dr_caption()] can describe it.
#' @export
#' @examples
#' loans <- dr_read(dr_example("loans_csv"))
#' towns <- dr_read(dr_example("towns_csv"))
#' k <- dr_connections(loans, towns)
#' f <- tempfile(fileext = ".png")
#' p <- dr_plot_connections(k, file = f)
#' dr_caption(p)
dr_plot_connections <- function(x, title = NULL, source = "", lang = c("en", "es"), file = NULL, width = 8,
                                height = NULL, dpi = 300,
                                background = c("white", "transparent"), style = "classic") {
  lang <- .dr_pick(lang)
  background <- .dr_pick(background)
  .dr_need_place(file)
  es <- lang == "es"
  L <- .dr_conn_layout(x)
  if (!nrow(L$links)) stop("There are no connections to draw.", call. = FALSE)
  if (is.null(title)) title <- if (es) "Conexiones entre columnas" else "Connections between columns"
  if (is.null(height)) height <- max(4, min(14, 1.9 + 0.36 * L$high))
  n <- length(L$sets)
  s <- .dr_style(style)
  if (nzchar(source)) source <- paste0(.dr_words(lang)[["source"]], ": ", source)
  draw <- function() {
    kinds <- intersect(c("values", "together"), L$links$kind)
    graphics::par(mai = c(0.55, 0.12, if (length(kinds) > 1) 1.2 else 0.85, 0.12))
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, 1), ylim = c(1, -1.2 / L$high), xaxs = "i", yaxs = "i")
    N <- L$nodes
    lab <- .dr_short(N$column, if (n > 2) max(8, round(64 / n)) else 24)
    box <- graphics::strwidth(lab, cex = 0.85)
    off <- 0.018
    # The first stack has its names and curves on the left; the others, on the right.
    side <- ifelse(n == 1 | N$set == 1, -1, 1)
    # Curves of a dataset leave from a line beyond its names, not to cross them.
    rail <- if (n == 1) N$px else N$px + side * (stats::ave(box, N$set, FUN = max) + 2 * off)
    # Curves of Bezier between two points; inside a stack they go out and back.
    curve <- function(l) {
      a <- N[l$from, ]
      b <- N[l$to, ]
      t <- seq(0, 1, length.out = 60)
      if (a$set != b$set) {
        # With three or more, the names are the ends of the curves.
        gap <- if (n > 2) c(box[l$from], -box[l$to]) / 2 + c(0.006, -0.006) else c(0, 0)
        m <- (a$px + b$px) / 2
        cx <- c(a$px + gap[1], m, m, b$px + gap[2])
      } else {
        out <- (if (n == 1) 1 else side[l$from]) * (0.04 + (if (n == 1) 0.6 else 0.2) * abs(a$py - b$py))
        cx <- rail[l$from] + c(0, out, out, 0)
      }
      cy <- c(a$py, a$py, b$py, b$py)
      w <- cbind((1 - t)^3, 3 * t * (1 - t)^2, 3 * t^2 * (1 - t), t^3)
      col <- .dr_s("pal")[match(l$kind, kinds)]
      graphics::lines(w %*% cx, w %*% cy, lwd = 1 + 7 * abs(l$strength), col = grDevices::adjustcolor(col, 0.55),
                      lty = if (l$kind == "together" && l$strength < 0) 2 else 1, lend = 1)
    }
    for (i in rev(seq_len(nrow(L$links)))) curve(L$links[i, ])
    if (n > 2) {
      # What passes behind a name must not cross it out.
      if (background != "transparent") graphics::rect(N$px - box / 2 - 0.004, N$py - 0.3 / L$high,
                                                      N$px + box / 2 + 0.004, N$py + 0.3 / L$high, col = .dr_s("bg"),
                                                      border = NA)
      graphics::text(N$px, N$py, lab, cex = 0.85, font = ifelse(N$linked, 2, 1), col = .dr_s("ink"))
    } else {
      graphics::points(N$px, N$py, pch = 21, cex = 1.3, bg = ifelse(N$linked, .dr_s("ink"), .dr_s("bg")),
                       col = .dr_s("ink"))
    for (i in seq_len(nrow(N))) graphics::text(N$px[i] + side[i] * off, N$py[i], lab[i],
                                               adj = c(if (side[i] < 0) 1 else 0, 0.5), cex = 0.85, col = .dr_s("ink"))
    }
    if (n > 1) for (k in seq_len(n)) graphics::text(N$px[N$set == k][1], -0.7 / L$high,
                                                    .dr_short(L$sets[k], max(10, round(70 / n))), font = 2, cex = 0.95,
                                                    col = .dr_s("ink"))
    say <- c(values = if (es) "mismos valores" else "same values",
             together = if (es) "var\u00edan juntas" else "vary together")[kinds]
    dash <- if (any(L$links$kind == "together" &
                    L$links$strength < 0)) if (es) "A trazos: cuando una sube, la otra baja" else
                      "Dashed: when one goes up, the other goes down" else ""
    .dr_titles(title, dash, source, legend = length(kinds) > 1)
    .dr_legend(unname(say))
  }
  .dr_draw(draw, file, width, height, dpi, background, s)
  attr(x, "dr_chart") <- list(type = "connections", lang = lang)
  invisible(x)
}

.dr_conn_caption <- function(x, labels, lang) {
  es <- lang == "es"
  tx <- function(en, sp, ...) sprintf(if (es) sp else en, ...)
  nm <- function(v) if (!is.null(labels) && v %in% names(labels)) labels[[v]] else v
  v <- x[x$kind == "values", ]
  g <- x[x$kind == "together", ]
  sets <- names(attr(x, "columns"))
  j <- attr(x, "joins")
  out <- c(
    if (length(sets) > 1) tx("Diagram of the connections between the columns of %s.",
                             "Diagrama de las conexiones entre las columnas de %s.",
                             paste(sets, collapse = tx(" and ", " y "))) else
      tx("Diagram of the connections between %d columns.", "Diagrama de las conexiones entre %d columnas.",
         length(attr(x, "columns")[[1]])),
    if (nrow(v)) tx("%d pairs share values; the first is %s with %s (%d in common).",
                    "%d parejas comparten valores; la primera es %s con %s (%d en com\u00fan).", nrow(v), nm(v$x[1]),
                    nm(v$y[1]), v$n[1]),
    if (length(j)) tx("They can be joined by %s.", "Se pueden unir por %s.",
                      paste(vapply(names(j[[1]]$by), nm, ""), collapse = tx(" and ", " y "))),
    if (nrow(g)) paste(tx("%d pairs vary together; the strongest is %s with %s (%s, %s).",
                          "%d parejas var\u00edan juntas; la m\u00e1s fuerte es %s con %s (%s, %s).", nrow(g),
                          nm(g$x[1]), nm(g$y[1]),
                          if (es) switch(g$measure[1], "epsilon squared" = "\u00e9psilon cuadrado",
                                         "Cramer's V" = "V de Cramer", g$measure[1]) else g$measure[1],
                                         .dr_num(round(g$strength[1], 2), lang)),
                       tx("This does not show that one causes the other.", "Esto no demuestra que una cause la otra.")))
  paste(out, collapse = " ")
}
