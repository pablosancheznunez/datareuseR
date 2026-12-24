.dr_land_words <- function(lang) {
  en <- list(format = c("CSV", "Spreadsheet", "JSON or XML", "Map", "Other", "Not stated"), licence = c("Open", "Other or unclear", "No licence"),
             none = "(not stated)", undated = "no date", before = "before %d", publisher = "Publisher", theme = "Theme", country = "Country", year = "Last update",
             fmt = "Format", lic = "Licence", others = "Others", sets = "datasets", of = "of which ready to use", field = "Datasets by year of the last update",
             flows = "From the publisher to the licence", words = "Keywords used together", by = "Datasets by %s", ready = "ready to use: open licence and a table that can be read")
  if (lang == "en") return(en)
  list(format = c("CSV", "Hoja de c\u00e1lculo", "JSON o XML", "Mapa", "Otro", "Sin declarar"), licence = c("Abierta", "Otra o dudosa", "Sin licencia"),
       none = "(sin declarar)", undated = "sin fecha", before = "antes de %d", publisher = "Publicador", theme = "Tema", country = "Pa\u00eds", year = "\u00daltima actualizaci\u00f3n",
       fmt = "Formato", lic = "Licencia", others = "Otros", sets = "conjuntos de datos", of = "de ellos, listos para usar", field = "Conjuntos de datos por a\u00f1o de la \u00faltima actualizaci\u00f3n",
       flows = "Del publicador a la licencia", words = "Palabras clave que van juntas", by = "Conjuntos de datos por %s", ready = "listos para usar: licencia abierta y tabla legible")
}
.dr_land_lang <- function(l) if (levels(l$licence)[1] == "Abierta") "es" else "en"
.dr_land_check <- function(l) {
  if (!is.data.frame(l) || !all(c("id", "publisher", "theme", "year", "format", "licence", "ready", "keywords") %in% names(l))) {
    stop("`x` must be what dr_landscape() returns, or some of its rows.", call. = FALSE)
  }
  if (!nrow(l)) stop("There are no datasets.", call. = FALSE)
}
# Colours of open, other and missing licences.
.dr_land_pal <- c("#00a07a", "#f08a00", "#d81e5b")

#' The datasets of a topic as a whole
#'
#' Turns the results of a search into one table to study a topic, a country
#' or a publisher: who publishes, about what, in which formats, under which
#' licences, when it was last updated, and which datasets can be used now.
#' Rows can be filtered like those of any data frame before using
#' [dr_landscape_by()], [dr_keywords()] or [dr_plot_landscape()].
#'
#' It describes what publishers declare, not the data
#' themselves. When a search has more results than were retrieved, these are
#' the first ones by relevance, not a random sample.
#'
#' @param x The output of [dr_search()] or [dr_parse_search()].
#' @param lang `"en"` or `"es"`, for the names of the categories.
#' @return A data frame with one row per dataset: `id`, `title`, `publisher`,
#'   `country`, `theme` (the first one declared), `year` (of the last update,
#'   or of publication when there is none), `format` (the easiest to use among
#'   those offered), `licence`, `ready` (`TRUE` when a file has both an open
#'   licence and a format that [dr_read()] opens), `quality` (metadata score of
#'   data.europa.eu), `keywords` (in the preferred language of
#'   the search, when there are any) and `source`. In research repositories, the
#'   publisher is the repository.
#' @export
#' @examples
#' l <- dr_landscape(dr_parse_search(dr_example("search_bibliotecas")))
#' l
#' l[l$ready, c("title", "publisher", "year")]
dr_landscape <- function(x, lang = c("en", "es")) {
  lang <- match.arg(lang)
  w <- .dr_land_words(lang)
  ds <- x$datasets
  dist <- x$distributions
  if (is.null(ds) || !nrow(ds)) stop("There are no datasets.", call. = FALSE)
  # Rank of each format, from the easiest to use to the hardest.
  f <- dist$format
  rank <- ifelse(is.na(f), 6, ifelse(f %in% c("CSV", "TSV"), 1, ifelse(f %in% c("XLSX", "XLS", "ODS"), 2,
    ifelse(grepl("^(JSON|JSON-LD|XML|RDF|TTL|N3|NT|SPARQL)", f), 3, ifelse(grepl("GEOJSON|SRVC|SHP|KML|KMZ|GML|GPKG|WMS|WFS|WMTS|GEOTIFF", f), 4, 5)))))
  id <- factor(dist$dataset_id, unique(ds$id))
  best <- function(v, none) { r <- tapply(v, id, min); r <- as.integer(r[match(ds$id, names(r))]); ifelse(is.na(r), none, r) }
  open <- dist$open_licence %in% TRUE
  # Licences that are not recognised count as unclear, not as absent.
  lic <- ifelse(open, 1, ifelse(is.na(dist$licence_id) & is.na(dist$licence_declared), 3, 2))
  can <- open & f %in% c("CSV", "TSV", "XLSX", "XLS", "JSON", "GEOJSON")
  date <- ifelse(is.na(ds$modified), ds$issued, ds$modified)
  year <- suppressWarnings(as.integer(substr(date, 1, 4)))
  # Dates that cannot be true, such as year 1 or 9999.
  year[!is.na(year) & (year < 1980 | year > as.integer(format(Sys.Date(), "%Y")) + 1)] <- NA
  th <- dr_themes()
  code <- sub(";.*$", "", ds$categories)
  theme <- th[[paste0("label_", lang)]][match(code, th$theme)]
  blank <- function(v) ifelse(is.na(v) | !nzchar(v), w$none, v)
  kw <- if (is.null(ds$keywords_lang)) ds$keywords else ds$keywords_lang
  # In research repositories, who publishes is the repository, not each author.
  who <- if (is.null(ds$doi)) ds$publisher else ifelse(is.na(ds$doi) | is.na(ds$catalog), ds$publisher, ds$catalog)
  out <- data.frame(id = ds$id, title = ds$title, publisher = blank(who), country = blank(toupper(ds$country)), theme = blank(theme), year = year,
                    format = factor(w$format[best(rank, 6)], w$format), licence = factor(w$licence[best(lic, 3)], w$licence),
                    ready = ds$id %in% dist$dataset_id[can], quality = ds$mqa_score, keywords = kw,
                    source = if (is.null(ds$source)) "data.europa.eu" else ds$source, stringsAsFactors = FALSE)
  out <- out[!duplicated(out$id), ]
  rownames(out) <- NULL
  class(out) <- c("dr_landscape", "data.frame")
  out
}

#' @export
print.dr_landscape <- function(x, ...) {
  if (!all(c("publisher", "format", "licence", "ready", "year") %in% names(x)) || !nrow(x)) return(print(as.data.frame(x), ...))
  y <- range(c(x$year, NA), na.rm = !all(is.na(x$year)))
  cat("Datasets: ", nrow(x), ", from ", length(unique(x$publisher)), " publishers\n", sep = "")
  cat("Ready to use (open licence and readable table): ", sum(x$ready), " (", round(100 * mean(x$ready)), "%)\n", sep = "")
  if (!anyNA(y)) cat("Last updates: ", y[1], "-", y[2], "; without date: ", sum(is.na(x$year)), "\n", sep = "")
  for (k in c("format", "licence")) { t <- table(x[[k]]); t <- t[t > 0]; cat(k, ": ", paste0(names(t), " ", t, collapse = ", "), "\n", sep = "") }
  t <- utils::head(sort(table(x$publisher), decreasing = TRUE), 5)
  cat("Main publishers:\n", paste0("  ", names(t), " ", t, "\n"), sep = "")
  invisible(x)
}

#' Compare publishers, themes, countries or years
#'
#' @param x The output of [dr_landscape()], or some of its rows.
#' @param by What to compare: `"publisher"`, `"theme"`, `"country"`,
#'   `"format"`, `"licence"` or `"year"`.
#' @return A data frame with one row per group: `datasets`, `ready` and
#'   `open` (how many can be used now, and how many have an open licence),
#'   `ready_pct`, `open_pct`, `quality` (median score) and `last_year`.
#' @export
#' @examples
#' l <- dr_landscape(dr_parse_search(dr_example("search_europe")))
#' dr_landscape_by(l, "country")
dr_landscape_by <- function(x, by = c("publisher", "theme", "country", "format", "licence", "year")) {
  .dr_land_check(x)
  by <- match.arg(by)
  g <- if (by == "year") ifelse(is.na(x$year), .dr_land_words(.dr_land_lang(x))$undated, x$year) else as.character(x[[by]])
  k <- unique(g)
  i <- factor(g, k)
  n <- as.integer(table(i))
  med <- function(v) as.numeric(tapply(v, i, function(z) if (all(is.na(z))) NA else stats::median(z, na.rm = TRUE)))
  open <- as.integer(tapply(x$licence == levels(x$licence)[1], i, sum))
  ready <- as.integer(tapply(x$ready, i, sum))
  out <- data.frame(group = k, datasets = n, ready = ready, open = open, ready_pct = 100 * ready / n, open_pct = 100 * open / n, quality = med(x$quality),
                    last_year = as.integer(tapply(x$year, i, function(z) if (all(is.na(z))) NA else max(z, na.rm = TRUE))), stringsAsFactors = FALSE)
  names(out)[1] <- by
  out <- out[if (by == "year") order(out$year) else order(-out$datasets, out[[by]]), ]
  rownames(out) <- NULL
  out
}

.dr_split_keywords <- function(x) lapply(strsplit(ifelse(is.na(x$keywords), "", x$keywords), "; ", fixed = TRUE), function(k) {
  k <- unique(tolower(trimws(k)))
  # Internal labels of the portals and codes are not subjects.
  k[nchar(k) > 1 & nchar(k) <= 80 & !grepl("_|^[0-9 .,/-]+$|^https?:", k)]
})

#' Keywords that go together
#'
#' Finds the most used keywords in a set of datasets and which ones appear in
#' the same datasets, which shows the subjects of a topic. Keywords that
#' appear in exactly the same datasets are shown as one. Groups come from
#' hierarchical clustering (average linkage) of the Jaccard similarity between
#' keywords: the share of datasets with either keyword that have both.
#'
#' Keywords depend on how each publisher labels its data: a publisher with
#' many datasets labelled in the same way can make a group by itself.
#'
#' @inheritParams dr_landscape_by
#' @param top Maximum number of keywords.
#' @param min_n Minimum number of datasets with the keyword.
#' @return A list with `keywords` (`keyword`, `datasets`, `group`, `same_as`,
#'   and the position `x`, `y` in the chart) and `links` (`from`, `to`,
#'   `datasets` with both, `jaccard`).
#' @export
#' @examples
#' l <- dr_landscape(dr_parse_search(dr_example("search_bibliotecas")))
#' dr_keywords(l)$keywords[, c("keyword", "datasets", "group")]
dr_keywords <- function(x, top = 30, min_n = 2) {
  .dr_land_check(x)
  k <- .dr_split_keywords(x)
  t <- table(factor(unlist(k)))
  t <- t[t >= min_n]
  none <- list(keywords = data.frame(keyword = character(), datasets = integer(), group = integer(), same_as = character(), x = numeric(), y = numeric(), stringsAsFactors = FALSE),
               links = data.frame(from = character(), to = character(), datasets = integer(), jaccard = numeric(), stringsAsFactors = FALSE))
  if (!length(t)) return(none)
  t <- t[order(-t, nchar(names(t)), names(t))]
  t <- t[seq_len(min(length(t), 300))]
  sets <- split(rep(seq_along(k), lengths(k)), factor(unlist(k), names(t)))
  key <- vapply(sets, paste, "", collapse = " ")
  first <- !duplicated(key)
  same <- vapply(key[first], function(z) paste(names(t)[key == z][-1], collapse = "; "), "")
  sets <- sets[first][seq_len(min(top, sum(first)))]
  n <- length(sets)
  M <- vapply(sets, function(s) seq_len(nrow(x)) %in% s, logical(nrow(x)))
  M <- matrix(as.numeric(M), nrow(x), n)
  both <- crossprod(M)
  size <- diag(both)
  J <- both / (outer(size, size, "+") - both)
  group <- if (n > 2) stats::cutree(stats::hclust(stats::as.dist(1 - J), "average"), h = 0.88) else rep(1L, n)
  # Groups in order of size; those of a single keyword come last.
  o <- order(-as.integer(table(group)), as.integer(names(table(group))))
  group <- match(group, as.integer(names(table(group)))[o])
  nodes <- data.frame(keyword = names(sets), datasets = as.integer(size), group = group, same_as = unname(same[seq_len(n)]), stringsAsFactors = FALSE)
  p <- .dr_place(J, group, nchar(.dr_short(nodes$keyword, 28)), size)
  nodes$x <- p[, 1]
  nodes$y <- p[, 2]
  e <- which(upper.tri(J) & both >= min_n & J >= 0.08, arr.ind = TRUE)
  e <- e[order(-J[e]), , drop = FALSE]
  # The strongest links of each keyword are enough to read the chart.
  use <- integer(n)
  keep <- logical(nrow(e))
  for (i in seq_len(nrow(e))) if (min(use[e[i, ]]) < 4) { keep[i] <- TRUE; use[e[i, ]] <- use[e[i, ]] + 1L }
  e <- e[keep, , drop = FALSE]
  links <- data.frame(from = nodes$keyword[e[, 1]], to = nodes$keyword[e[, 2]], datasets = as.integer(both[e]), jaccard = J[e], stringsAsFactors = FALSE)
  list(keywords = nodes, links = links)
}

# Places the keywords on a sheet of 100 x 60 with no text over another.
# It starts from a circle in order of group, so that the result is always the same.
.dr_place <- function(J, group, chars, size) {
  n <- nrow(J)
  if (n == 1) return(cbind(50, 30))
  a <- 2 * pi * (rank(group * 1000 + seq_len(n)) - 1) / n
  p <- cbind(cos(a) * 30, sin(a) * 18)
  diag(J) <- 0
  for (s in seq_len(250)) {
    dx <- outer(p[, 1], p[, 1], "-")
    dy <- outer(p[, 2], p[, 2], "-")
    d2 <- dx^2 + 2.6 * dy^2 + 0.1
    f <- 110 / d2 - J * 0.3 - outer(group, group, "==") * 0.03
    diag(f) <- 0
    mv <- cbind(rowSums(f * dx), rowSums(f * dy)) - p * 0.06
    len <- sqrt(rowSums(mv^2))
    p <- p + mv / pmax(len, 1e-9) * pmin(len, 3 * (1 - s / 260))
  }
  fit <- function(p) cbind(50 + (p[, 1] - mean(range(p[, 1]))) * 78 / max(diff(range(p[, 1])), 1), 30 + (p[, 2] - mean(range(p[, 2]))) * 50 / max(diff(range(p[, 2])), 1))
  p <- fit(p)
  big <- sqrt(size / max(size))
  w <- pmax(chars, 3) * (0.8 + 0.42 * big) + 3
  h <- 4 + 1.6 * big
  for (s in seq_len(400)) {
    dx <- outer(p[, 1], p[, 1], "-")
    dy <- outer(p[, 2], p[, 2], "-")
    ox <- outer(w, w, "+") / 2 - abs(dx)
    oy <- outer(h, h, "+") / 2 - abs(dy)
    hit <- ox > 0 & oy > 0
    diag(hit) <- FALSE
    if (!any(hit)) break
    side <- outer(seq_len(n), seq_len(n), function(i, j) ifelse(i < j, -1, 1))
    sy <- ifelse(dy == 0, side, sign(dy))
    sx <- ifelse(dx == 0, side, sign(dx))
    flat <- ox < oy
    p[, 1] <- p[, 1] + rowSums(hit * flat * sx * ox) * 0.3
    p[, 2] <- p[, 2] + rowSums(hit * (!flat) * sy * oy) * 0.3
    p[, 1] <- pmin(pmax(p[, 1], w / 2), 100 - w / 2)
    p[, 2] <- pmin(pmax(p[, 2], h / 2), 60 - h / 2)
  }
  unname(p)
}

# Years as shown in the field: without date, before the first, and each year.
.dr_land_bins <- function(year, w, max = 12) {
  y <- year[!is.na(year)]
  first <- if (length(y)) max(min(y), max(y) - max + 1) else 0
  bin <- ifelse(is.na(year), w$undated, ifelse(year < first, sprintf(w$before, as.integer(first)), as.character(year)))
  lev <- c(if (anyNA(year)) w$undated, if (any(y < first)) sprintf(w$before, as.integer(first)), if (length(y)) as.character(seq(first, max(y))))
  factor(bin, lev)
}

# Categories of the four steps of the flow, with the smallest folded.
.dr_land_steps <- function(x, w, max = c(9, 8)) {
  fold <- function(v, k) {
    t <- sort(table(v), decreasing = TRUE)
    if (length(t) > k) { v[!v %in% names(t)[seq_len(k - 1)]] <- w$others; t <- sort(table(v), decreasing = TRUE) }
    lev <- names(t)
    factor(v, c(setdiff(lev, w$others), intersect(w$others, lev)))
  }
  list(publisher = fold(x$publisher, max[1]), theme = fold(x$theme, max[2]), format = droplevels(x$format), licence = droplevels(x$licence))
}

#' Draw a set of datasets
#'
#' @param x The output of [dr_landscape()], or some of its rows.
#' @param type `"field"`: one mark per dataset, by year of the last update,
#'   with its shape for the format and its colour for the licence;
#'   `"flows"`: from publisher to theme, format and licence;
#'   `"keywords"`: the keywords used together, see [dr_keywords()];
#'   `"compare"`: number of datasets by group, and how many are ready to use.
#' @param by For `"compare"`, the groups; see [dr_landscape_by()].
#' @param top For `"compare"`, maximum number of groups.
#' @inheritParams dr_plot
#' @return The data drawn, invisibly; [dr_caption()] describes them.
#' @export
#' @examples
#' l <- dr_landscape(dr_parse_search(dr_example("search_bibliotecas")))
#' dr_plot_landscape(l, "field")
#' p <- dr_plot_landscape(l, "flows")
#' dr_caption(p)
dr_plot_landscape <- function(x, type = c("field", "flows", "keywords", "compare"), by = "publisher", top = 12, title = NULL, source = NULL, lang = NULL,
                              file = NULL, width = 9, height = 5.6, dpi = 300, background = c("white", "transparent")) {
  .dr_land_check(x)
  type <- match.arg(type)
  background <- match.arg(background)
  if (is.null(lang)) lang <- .dr_land_lang(x)
  lang <- match.arg(lang, c("en", "es"))
  if (lang != .dr_land_lang(x)) stop("`lang` must be that of dr_landscape().", call. = FALSE)
  w <- .dr_land_words(lang)
  src <- paste0(.dr_words(lang)[["source"]], ": ", if (is.null(source)) (if (is.null(x$source)) "data.europa.eu" else paste(unique(x$source), collapse = ", ")) else source)
  sub <- paste(.dr_num(nrow(x), lang), w$sets)
  done <- function(d, ...) {
    attr(d, "dr_chart") <- list(type = paste0("land_", type), lang = lang, n = nrow(x), ready = sum(x$ready), ...)
    invisible(d)
  }
  canvas <- function(title, sub, bottom = 0.55, top = 0.9) {
    graphics::par(mai = c(bottom, 0.12, top, 0.12))
    graphics::plot.new()
    pin <- graphics::par("pin")
    graphics::plot.window(c(0, pin[1]), c(0, pin[2]), xaxs = "i", yaxs = "i")
    .dr_titles(title, sub, src)
    pin
  }
  if (type == "field") {
    if (is.null(title)) title <- w$field
    bin <- .dr_land_bins(x$year, w)
    .dr_draw(function() {
      pin <- canvas(title, sub, 1.25)
      n <- as.integer(table(bin))
      col <- .dr_land_pal[as.integer(x$licence)]
      wide <- (sqrt(n) + 1.4) / sum(sqrt(n) + 1.4) * pin[1]
      left <- c(0, cumsum(wide)[-length(wide)])
      # The largest mark with which every year fits.
      st <- 0.2
      while (any(ceiling(n / pmax(1, floor((wide - 0.08) / st))) * st > pin[2] - 0.05) && st > 0.02) st <- st * 0.97
      cex <- st / 0.2 * 1.25
      mark <- function(px, py, f, bg, cex) {
        for (k in unique(f)) {
          i <- f == k
          if (k == 6) graphics::segments(px[i] - 0.055 * cex, py[i], px[i] + 0.055 * cex, py[i], col = bg[i], lwd = 2.2 * cex, lend = 1, xpd = NA) else
            graphics::points(px[i], py[i], pch = c(22, 22, 23, 24, 21)[k], bg = bg[i], col = bg[i], cex = cex * c(1, 1, 0.8, 0.8, 1)[k], lwd = 0.5, xpd = NA)
          if (k == 2) { graphics::segments(px[i] - 0.06 * cex, py[i], px[i] + 0.06 * cex, py[i], col = "white", lwd = cex, xpd = NA)
            graphics::segments(px[i], py[i] - 0.06 * cex, px[i], py[i] + 0.06 * cex, col = "white", lwd = cex, xpd = NA) }
        }
      }
      for (b in seq_along(n)) if (n[b]) {
        i <- which(as.integer(bin) == b)
        i <- i[order(as.integer(x$licence[i]), as.integer(x$format[i]))]
        per <- max(1, floor((wide[b] - 0.08) / st))
        k <- seq_along(i) - 1
        row <- k %/% per
        inrow <- pmin(per, length(i) - row * per)
        mark(left[b] + wide[b] / 2 + (k %% per - (inrow - 1) / 2) * st, 0.1 + row * st, as.integer(x$format[i]), col[i], cex)
      }
      lab <- levels(bin)
      # Names that do not fit in their column go on the line below.
      odd <- graphics::strwidth(lab, cex = 0.8) > wide
      graphics::mtext(lab, 1, line = ifelse(odd, 0.95, 0.1), at = left + wide / 2, cex = 0.8, col = .dr_ink2)
      key <- function(y, lab, f, col) {
        at <- 0.08
        for (j in seq_along(lab)) {
          mark(at, y, f[j], col[j], 1)
          graphics::text(at + 0.12, y, lab[j], adj = c(0, 0.5), cex = 0.8, col = .dr_ink, xpd = NA)
          at <- at + 0.4 + graphics::strwidth(lab[j], cex = 0.8)
        }
      }
      key(-0.62, w$format, 1:6, rep("#555555", 6))
      key(-0.85, w$licence, rep(1, 3), .dr_land_pal)
    }, file, width, height, dpi, background)
    d <- data.frame(year = bin, format = x$format, licence = x$licence)
    d <- stats::aggregate(list(datasets = rep(1L, nrow(d))), d, sum)
    return(done(d[order(d$year, d$licence, d$format), ]))
  }
  if (type == "flows") {
    if (is.null(title)) title <- w$flows
    s <- .dr_land_steps(x, w)
    heads <- c(w$publisher, w$theme, w$fmt, w$lic)
    .dr_draw(function() {
      pin <- canvas(title, sub, 0.5)
      H <- pin[2] - 0.3
      bw <- 0.13
      gap <- (pin[1] - 1.35 - bw) / 3
      pos <- lapply(s, function(f) {
        n <- as.integer(table(f))
        pad <- 0.06
        u <- (H - pad * (length(n) - 1)) / nrow(x)
        y <- H - c(0, cumsum(n * u + pad)[-length(n)])
        list(top = y, h = n * u, u = u, n = n, lab = levels(f))
      })
      t <- seq(0, 1, length.out = 40)
      ease <- t^2 * (3 - 2 * t)
      for (i in 1:3) {
        a <- as.integer(s[[i]]); b <- as.integer(s[[i + 1]]); l <- as.integer(x$licence)
        d <- stats::aggregate(list(n = rep(1, nrow(x))), list(a = a, b = b, l = l), sum)
        A <- pos[[i]]; B <- pos[[i + 1]]
        o <- order(d$a, d$b, d$l)
        ya <- numeric(nrow(d)); yb <- ya
        ya[o] <- A$top[d$a[o]] - stats::ave(d$n[o], d$a[o], FUN = function(z) cumsum(z) - z) * A$u
        o <- order(d$b, d$a, d$l)
        yb[o] <- B$top[d$b[o]] - stats::ave(d$n[o], d$b[o], FUN = function(z) cumsum(z) - z) * B$u
        x1 <- (i - 1) * gap + bw; x2 <- i * gap
        for (j in seq_len(nrow(d))) {
          px <- x1 + (x2 - x1) * t
          up <- ya[j] + (yb[j] - ya[j]) * ease
          lo <- ya[j] - d$n[j] * A$u + (yb[j] - d$n[j] * B$u - ya[j] + d$n[j] * A$u) * ease
          graphics::polygon(c(px, rev(px)), c(up, rev(lo)), col = grDevices::adjustcolor(.dr_land_pal[d$l[j]], 0.55), border = NA)
        }
      }
      for (i in 1:4) {
        p <- pos[[i]]; x0 <- (i - 1) * gap
        graphics::rect(x0, p$top - p$h, x0 + bw, p$top, col = if (i == 4) .dr_land_pal[match(p$lab, w$licence)] else .dr_ink, border = NA)
        graphics::text(x0, H + 0.17, heads[i], adj = c(0, 0.5), font = 2, cex = 0.95, col = .dr_ink)
        show <- p$h > 0.1
        if (any(show)) {
          lab <- paste(.dr_short(p$lab, 30), p$n)[show]
          lx <- x0 + bw + 0.06; ly <- (p$top - p$h / 2)[show]
          # Light edge, so that the names can be read over the flows.
          for (q in seq(0, 2 * pi, length.out = 13)[-1]) graphics::text(lx + cos(q) * 0.016, ly + sin(q) * 0.016, lab, adj = c(0, 0.5), cex = 0.78, col = "white")
          graphics::text(lx, ly, lab, adj = c(0, 0.5), cex = 0.78, col = .dr_ink)
        }
      }
    }, file, width, height, dpi, background)
    d <- stats::aggregate(list(datasets = rep(1L, nrow(x))), lapply(s, as.character), sum)
    return(done(d[order(-d$datasets), ], main = vapply(s[1:3], function(f) names(which.max(table(f[!f %in% c(w$others, w$none)]))), ""),
                share = vapply(s[1:3], function(f) max(table(f[!f %in% c(w$others, w$none)])) / nrow(x), 0)))
  }
  if (type == "keywords") {
    k <- dr_keywords(x)
    if (nrow(k$keywords) < 2) stop("There are not enough keywords.", call. = FALSE)
    if (is.null(title)) title <- w$words
    v <- k$keywords
    .dr_draw(function() {
      pin <- canvas(title, sub, 0.5)
      px <- v$x / 100 * pin[1]
      py <- (1 - v$y / 60) * pin[2]
      a <- match(k$links$from, v$keyword); b <- match(k$links$to, v$keyword)
      graphics::segments(px[a], py[a], px[b], py[b], col = "#d5d5df", lwd = 0.6 + 4 * k$links$jaccard)
      col <- .dr_land_groups(v$group)
      cex <- 0.62 + 0.33 * sqrt(v$datasets / max(v$datasets))
      lab <- .dr_short(v$keyword, 28)
      tw <- mapply(function(z, k) graphics::strwidth(z, cex = k, font = 2), lab, cex) / 2 + 0.06
      th <- 0.075 + 0.07 * cex
      graphics::rect(px - tw, py - th, px + tw, py + th, col = col, border = "white", lwd = 1)
      graphics::text(px, py, lab, cex = cex, font = 2, col = "white")
    }, file, width, height, dpi, background)
    return(done(v, groups = as.integer(table(v$group))))
  }
  d <- dr_landscape_by(x, by)
  total <- nrow(d)
  d <- if (by == "year") utils::tail(d, top) else utils::head(d, top)
  if (is.null(title)) title <- sprintf(w$by, tolower(c(publisher = w$publisher, theme = w$theme, country = w$country, year = w$year, format = w$fmt, licence = w$lic)[[by]]))
  if (nrow(d) < total) sub <- paste0(sub, " (", nrow(d), " / ", total, ")")
  .dr_draw(function() {
    lab <- .dr_short(as.character(d[[by]]), 40)
    pin <- canvas(title, sub, 0.55, 0.95)
    lw <- max(graphics::strwidth(lab, cex = 0.85)) + 0.12
    h <- min(0.42, (pin[2] - 0.3) / nrow(d))
    y <- pin[2] - 0.3 - (seq_len(nrow(d)) - 0.5) * h
    sc <- (pin[1] - lw - 1.25) / max(d$datasets)
    graphics::rect(lw, y - h * 0.34, lw + d$datasets * sc, y + h * 0.34, col = "#c9ccf5", border = NA)
    graphics::rect(lw, y - h * 0.34, lw + d$ready * sc, y + h * 0.34, col = "#1c27c4", border = NA)
    graphics::text(lw - 0.08, y, lab, adj = c(1, 0.5), cex = 0.85, col = .dr_ink)
    graphics::text(lw + d$datasets * sc + 0.06, y, paste0(d$datasets, " (", .dr_num(round(d$ready_pct), lang), " %)"), adj = c(0, 0.5), cex = 0.8, col = .dr_ink)
    graphics::rect(lw, pin[2] - 0.17, lw + 0.12, pin[2] - 0.05, col = "#1c27c4", border = NA)
    graphics::text(lw + 0.18, pin[2] - 0.11, w$ready, adj = c(0, 0.5), cex = 0.8, col = .dr_ink2)
  }, file, width, height, dpi, background)
  done(d, by = by, total = total)
}

# One colour for each of the first groups; the others share a grey.
.dr_land_groups <- function(g) {
  p <- c("#2f3de0", "#c2185b", "#00707f", "#8a4b00", "#6a2fb0", "#2f7a1f")
  big <- as.integer(names(which(table(g) > 1)))
  ifelse(g %in% big & g <= length(p), p[pmin(g, length(p))], "#5f6070")
}

# Text of dr_caption() for the charts of this file.
.dr_land_caption <- function(d, m) {
  es <- m$lang == "es"
  tx <- function(en, sp, ...) sprintf(if (es) sp else en, ...)
  N <- function(v) .dr_num(v, m$lang)
  P <- function(v) N(round(100 * v))
  ready <- tx("%s%% are ready to use, with an open licence and a table that can be read.", "El %s\u00a0%% est\u00e1 listo para usar, con licencia abierta y una tabla legible.", P(m$ready / m$n))
  paste(switch(m$type, land_field = {
    y <- tapply(d$datasets, d$year, sum)
    k <- names(which.max(y))
    f <- tapply(d$datasets, d$format, sum)
    c(tx("Chart of %s datasets by year of the last update; the shape shows the format and the colour, the licence.",
         "Gr\u00e1fico de %s conjuntos de datos por a\u00f1o de la \u00faltima actualizaci\u00f3n; la forma indica el formato y el color, la licencia.", N(m$n)),
      tx("The largest group is \u201c%s\u201d, with %s.", "El grupo mayor es \u00ab%s\u00bb, con %s.", k, N(max(y, na.rm = TRUE))),
      tx("The most common format is \u201c%s\u201d (%s).", "El formato m\u00e1s frecuente es \u00ab%s\u00bb (%s).", names(which.max(f)), N(max(f, na.rm = TRUE))), ready)
  }, land_flows = c(tx("Flow diagram of %s datasets from publisher to theme, format and licence.", "Diagrama de flujo de %s conjuntos de datos, del publicador al tema, el formato y la licencia.", N(m$n)),
    tx("The main publisher is %s (%s%%), the main theme, \u201c%s\u201d (%s%%), and the main format, \u201c%s\u201d (%s%%).",
       "El publicador principal es %s (%s\u00a0%%); el tema, \u00ab%s\u00bb (%s\u00a0%%), y el formato, \u00ab%s\u00bb (%s\u00a0%%).",
       m$main[1], P(m$share[1]), m$main[2], P(m$share[2]), m$main[3], P(m$share[3])), ready),
  land_keywords = {
    g <- which(m$groups > 1)
    big <- vapply(utils::head(g, 3), function(i) paste(utils::head(d$keyword[d$group == i], 3), collapse = ", "), "")
    c(tx("Map of the %d most used keywords in %s datasets; those that appear together are linked.", "Mapa de las %d palabras clave m\u00e1s usadas en %s conjuntos de datos; se unen las que aparecen juntas.", nrow(d), N(m$n)),
      tx("The most used is \u201c%s\u201d (%s datasets).", "La m\u00e1s usada es \u00ab%s\u00bb (%s conjuntos).", d$keyword[1], N(d$datasets[1])),
      if (length(big)) tx("Main groups: %s.", "Grupos principales: %s.", paste(big, collapse = " / ")))
  }, land_compare = {
    k <- as.character(d[[m$by]])
    i <- which.max(d$datasets)
    big <- which(d$datasets >= 5)
    j <- if (length(big) > 1) big[which.max(d$ready_pct[big])]
    c(tx("Bar chart of %s datasets by %s, with the part that is ready to use.", "Gr\u00e1fico de barras de %s conjuntos de datos por %s, con la parte que est\u00e1 lista para usar.", N(m$n),
         tolower(.dr_land_words(m$lang)[[c(publisher = "publisher", theme = "theme", country = "country", year = "year", format = "fmt", licence = "lic")[[m$by]]]])),
      if (nrow(d) < m$total) tx("It shows %d of %d groups.", "Muestra %d de %d grupos.", nrow(d), m$total),
      tx("The largest group is %s, with %s.", "El grupo mayor es %s, con %s.", k[i], N(d$datasets[i])),
      if (length(j) && d$ready_pct[j] > 0) tx("Among groups with five or more datasets, %s has the highest share ready to use (%s%%).",
                         "Entre los grupos con cinco conjuntos o m\u00e1s, %s tiene la mayor proporci\u00f3n lista para usar (%s\u00a0%%).", k[j], N(round(d$ready_pct[j]))), ready)
  }), collapse = " ")
}
