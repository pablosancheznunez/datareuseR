# Charts for other tools.

.dr_chart_of <- function(p) {
  m <- attr(p, "dr_chart")
  if (is.null(m) || is.null(m$look)) stop("`p` must be the output of dr_plot().", call. = FALSE)
  m
}

.dr_chart_y <- function(m) if (is.null(m$y)) .dr_words(m$lang)[["rows"]] else if (isTRUE(m$plain)) m$y else
  paste0(m$y, " (", .dr_words(m$lang)[[m$fun]], ")")

# The table of a chart with one row for each mark and readable names.
.dr_chart_long <- function(p, m) {
  y <- .dr_chart_y(m)
  d <- as.data.frame(p)
  attr(d, "dr_chart") <- NULL
  out <- switch(m$type,
    line = data.frame(d$period, d$value, stringsAsFactors = FALSE),
    bar = data.frame(as.character(d[[m$x]]), d$value, stringsAsFactors = FALSE),
    histogram = data.frame(paste0(format(d$from, trim = TRUE), " - ", format(d$to, trim = TRUE)), d$rows,
                           stringsAsFactors = FALSE), data.frame(d[[1]], d[[2]]))
  names(out) <- if (m$type %in% c("scatter", "map")) c(m$x, m$y) else c(m$x, y)
  if (!is.null(m$by)) out[[m$by]] <- d$group
  out
}

#' Turn a chart into a ggplot2 object
#'
#' Rebuilds a chart of [dr_plot()] with the package 'ggplot2', with the same data,
#' texts and colours, to go on changing it: add layers, change its theme or join
#' it with others.
#'
#' @param p The output of [dr_plot()].
#' @return A 'ggplot2' object.
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' d <- dr_read(dr_example("loans_csv"))
#' p <- dr_plot(d, "year", "loans", by = "municipality", fun = "sum")
#' g <- dr_ggplot(p)
#' g + ggplot2::theme_classic()
dr_ggplot <- function(p) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("This needs the package 'ggplot2': install.packages(\"ggplot2\").", call. = FALSE)
  }
  m <- .dr_chart_of(p)
  d <- as.data.frame(p)
  s <- m$look
  grouped <- !is.null(m$by)
  if (grouped) d$group <- factor(d$group, unique(d$group))
  aes <- function(...) do.call(ggplot2::aes, lapply(list(...), as.name))
  first <- s$pal[1]
  g <- switch(m$type,
    line = {
      u <- unique(d[order(d$start), c("start", "period")])
      u <- u[unique(round(seq(1, nrow(u), length.out = min(nrow(u), 10)))), ]
      g <- ggplot2::ggplot(d, if (grouped) aes(x = "start", y = "value", colour = "group", linetype = "group") else
                           aes(x = "start", y = "value"))
      g <- if (grouped) g + ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 2) else
        g + ggplot2::geom_line(linewidth = 1, colour = first) + ggplot2::geom_point(size = 2, colour = first)
      g + (if (inherits(d$start, "Date")) ggplot2::scale_x_date else ggplot2::scale_x_continuous)(breaks = u$start,
        labels = u$period)
    },
    bar = {
      d$label <- as.character(d[[m$x]])
      d$label[is.na(d$label) | d$label == ""] <- .dr_words(m$lang)[["missing"]]
      d$label <- factor(d$label, rev(unique(d$label)))
      ggplot2::ggplot(d, aes(x = "value", y = "label")) + ggplot2::geom_col(fill = first, width = 0.7)
    },
    histogram = ggplot2::ggplot(d) + ggplot2::geom_rect(do.call(ggplot2::aes,
      list(xmin = as.name("from"), xmax = as.name("to"), ymin = 0, ymax = as.name("rows"))), fill = first,
      colour = s$bg),
    {
      g <- ggplot2::ggplot(d, if (grouped) aes(x = m$x, y = m$y, colour = "group", shape = "group") else
                           aes(x = m$x, y = m$y))
      g <- if (grouped) g + ggplot2::geom_point(size = 2, alpha = 0.8) else
        g + ggplot2::geom_point(size = 2, alpha = 0.8, colour = first)
      if (m$type == "map") g <- g + ggplot2::coord_fixed(if (all(abs(d[[1]]) <= 180) &&
        all(abs(d[[2]]) <= 90)) 1 / cos(mean(d[[2]]) * pi / 180) else 1)
      g
    })
  if (grouped) {
    n <- nlevels(d$group)
    g <- g + ggplot2::scale_colour_manual(values = rep_len(s$pal, n))
    g <- g + if (m$type == "line") ggplot2::scale_linetype_manual(values = if (is.null(s$lty)) rep(1, n) else
      rep_len(s$lty, n)) else
      ggplot2::scale_shape_manual(values = if (is.null(s$pch)) rep(16, n) else rep_len(c(16, 17, 15, 18), n))
  }
  y <- .dr_chart_y(m)
  lab <- switch(m$type, line = list(x = NULL, y = y), bar = list(x = y, y = NULL),
                histogram = list(x = m$x, y = .dr_words(m$lang)[["freq"]]), list(x = m$x, y = m$y))
  if (grouped) lab <- c(lab, if (m$type == "line") list(colour = m$by, linetype = m$by) else
                        list(colour = m$by, shape = m$by))
  g <- g + do.call(ggplot2::labs, c(list(title = m$title, caption = if (length(m$source) &&
    nzchar(m$source)) m$source), lab))
  g + ggplot2::theme_minimal(base_family = s$family) + ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = s$bg, colour = NA), text = ggplot2::element_text(colour = s$ink),
    axis.text = ggplot2::element_text(colour = s$ink2),
    plot.title = ggplot2::element_text(face = "bold"), panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(colour = s$grid), legend.position = "top")
}

#' Take a chart to Flourish, Datawrapper, RAWGraphs or Vega-Lite
#'
#' Writes the data of a chart in the shape that each tool expects, or the whole
#' chart in the open format Vega-Lite.
#'
#' * `"flourish"` and `"datawrapper"`: a CSV file with one column for each group,
#'   ready to upload to their web pages. Points and maps have one row for each
#'   point.
#' * `"rawgraphs"`: a CSV file with one row for each mark.
#' * `"vegalite"`: a JSON file with the chart and its data, which the Vega
#'   editor, Observable, Jupyter and Altair open. With a file ending in `.html`, a web page with
#'   the interactive chart, which needs the internet to show it.
#'
#' Nothing is sent: you upload the file in the page of the tool.
#'
#' @param p The output of [dr_plot()].
#' @param file File to write; without it, the result is only returned.
#' @param tool One of the above.
#' @return A data frame, or the text of the Vega-Lite chart; invisibly when a
#'   file is written.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' p <- dr_plot(d, "year", "loans", by = "municipality", fun = "sum")
#' head(dr_chart_export(p, tool = "flourish"))
#' f <- tempfile(fileext = ".json")
#' dr_chart_export(p, f, "vegalite")
dr_chart_export <- function(p, file = NULL, tool = c("flourish", "datawrapper", "rawgraphs", "vegalite")) {
  tool <- .dr_pick(tool)
  .dr_need_place(file)
  m <- .dr_chart_of(p)
  d <- .dr_chart_long(p, m)
  if (tool == "vegalite") {
    out <- .dr_vegalite(p, m, d)
    if (is.null(file)) return(out)
    if (grepl("[.]html?$", file, ignore.case = TRUE)) {
      cdn <- "https://cdn.jsdelivr.net/npm/"
      out <- c("<!DOCTYPE html>", paste0("<html lang=\"", m$lang, "\"><head><meta charset=\"utf-8\"><title>",
                                         .dr_esc(if (is.null(m$title)) m$x else m$title), "</title>"),
               paste0("<script src=\"", cdn, c("vega@5", "vega-lite@5", "vega-embed@6"), "\"></script>"),
               "</head><body><div id=\"chart\" style=\"width:100%\"></div><script>",
               paste0("vegaEmbed('#chart', ", gsub("</", "<\\/", out, fixed = TRUE), ");"), "</script></body></html>")
    }
    con <- base::file(file, open = "wb")
    on.exit(close(con), add = TRUE)
    writeLines(enc2utf8(out), con, useBytes = TRUE)
    return(invisible(out))
  }
  if (tool != "rawgraphs" && !is.null(m$by) && m$type == "line") {
    k <- unique(d[[m$by]])
    x <- unique(as.data.frame(p)[order(as.data.frame(p)$start), "period"])
    wide <- data.frame(x, stringsAsFactors = FALSE)
    for (g in k) wide[[g]] <- d[[2]][d[[m$by]] == g][match(x, d[[1]][d[[m$by]] == g])]
    names(wide) <- c(m$x, k)
    d <- wide
  }
  if (is.null(file)) return(d)
  if (!grepl("[.](csv|tsv|xlsx|json)$", file,
             ignore.case = TRUE)) stop("`file` must end in .csv, .tsv, .xlsx or .json.", call. = FALSE)
  dr_export(d, file)
  invisible(d)
}

.dr_vegalite <- function(p, m, d) {
  s <- m$look
  x <- names(d)[1]
  y <- names(d)[2]
  num <- m$type %in% c("scatter", "map")
  # Dots and brackets in names mean something else in Vega.
  esc <- function(v) gsub("([\\[\\].\\\\'\"])", "\\\\\\1", v, perl = TRUE)
  ax <- function(f, type, ...) list(field = esc(f), type = type, title = f, ...)
  enc <- switch(m$type,
    bar = list(y = ax(x, "nominal", sort = NULL), x = ax(y, "quantitative")),
    line = list(x = ax(x, "ordinal", sort = NULL), y = ax(y, "quantitative")),
    histogram = list(x = ax(x, "ordinal", sort = NULL), y = ax(y, "quantitative")),
    list(x = c(ax(x, "quantitative"), list(scale = list(zero = FALSE))),
         y = c(ax(y, "quantitative"), list(scale = list(zero = FALSE)))))
  if (!is.null(m$by)) {
    k <- unique(d[[m$by]])
    enc$color <- c(ax(m$by, "nominal"), list(scale = list(domain = I(k), range = I(rep_len(s$pal, length(k))))))
  }
  enc$tooltip <- lapply(names(d), function(n) ax(n, if (is.numeric(d[[n]])) "quantitative" else "nominal"))
  mark <- switch(m$type, line = list(type = "line", point = TRUE), bar = list(type = "bar"),
                 histogram = list(type = "bar"), list(type = "point", filled = TRUE))
  mark$color <- s$pal[1]
  title <- list(text = if (is.null(m$title)) "" else m$title)
  if (length(m$source) && nzchar(m$source)) title$subtitle <- m$source
  spec <- list(`$schema` = "https://vega.github.io/schema/vega-lite/v5.json", title = title,
               description = dr_caption(p), width = if (m$type == "bar" || num) 560 else 620,
               height = if (m$type == "bar") list(step = 26) else 340,
               background = s$bg, data = list(values = d), mark = mark, encoding = enc,
               config = list(axis = list(labelColor = s$ink2, titleColor = s$ink2, gridColor = s$grid),
                             title = list(color = s$ink, subtitleColor = s$ink2, anchor = "start"),
                             legend = list(labelColor = s$ink2, titleColor = s$ink2), view = list(stroke = NULL)))
  as.character(jsonlite::toJSON(spec, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE))
}

#' Work with OpenRefine
#'
#' `dr_openrefine()` sends a table to OpenRefine, the free program to clean data,
#' which must be running on your computer. After working on it there,
#' `dr_from_openrefine()` brings it back, together with the list of the changes
#' made, which joins the record of [dr_read()].
#'
#' The data go only to the address in `server`, by default your own computer.
#' They use the commands of the web page of OpenRefine, which its authors can change
#' in new versions. If they fail, save the table with [dr_export()] and open it in OpenRefine, and
#' read with [dr_read()] the file that OpenRefine exports. Both need the package
#' 'curl'.
#'
#' @param data A data frame.
#' @param name Name of the project.
#' @param open Open the project in the browser?
#' @param server Address of OpenRefine.
#' @param project The output of `dr_openrefine()`, or the number of a project,
#'   which is at the end of its address.
#' @param ... Arguments for [dr_read()], such as `decimal`.
#' @return `dr_openrefine()`, the project, invisibly: a list with class
#'   `dr_openrefine`, with `id`, `name` and `url`. `dr_from_openrefine()`, a data frame, with the
#'   changes in the attribute `dr_log` and, in `dr_operations`, the operations in the format of
#'   OpenRefine, to apply them to other data.
#' @export
#' @examplesIf interactive()
#' d <- dr_read(dr_example("bad_csv"))
#' p <- dr_openrefine(d, "Loans")
#' # ... work in OpenRefine ...
#' d <- dr_from_openrefine(p)
#' attr(d, "dr_log")
dr_openrefine <- function(data, name = "datareuseR", open = interactive(), server = "http://127.0.0.1:3333") {
  if (!is.data.frame(data) || !ncol(data)) stop("`data` must be a data frame.", call. = FALSE)
  server <- sub("/+$", "", server)
  token <- .dr_refine_token(server)
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  dr_export(data, f)
  h <- curl::new_handle(followlocation = FALSE)
  curl::handle_setform(h, `project-file` = curl::form_file(f, "text/csv"), `project-name` = name,
                       format = "text/line-based/*sv",
                       options = "{\"separator\":\",\",\"encoding\":\"UTF-8\",\"headerLines\":1,\"storeBlankCellsAsNulls\":true,\"guessCellValueTypes\":true,\"processQuotes\":true}")
  r <- .dr_refine_ask(paste0(server, "/command/core/create-project-from-upload?csrf_token=", .dr_enc(token)), h)
  to <- grep("^location:", curl::parse_headers(r$headers), ignore.case = TRUE, value = TRUE)
  id <- if (length(to)) .dr_part(to[1], "[?&]project=([0-9]+)")
  if (is.null(id)) stop("OpenRefine did not create the project. Save the table with dr_export() and open it there.",
                        call. = FALSE)
  out <- structure(list(id = id, name = name, url = paste0(server, "/project?project=", id), server = server),
                   class = "dr_openrefine")
  if (open) utils::browseURL(out$url)
  invisible(out)
}

#' @rdname dr_openrefine
#' @export
dr_from_openrefine <- function(project, server = "http://127.0.0.1:3333", ...) {
  if (inherits(project, "dr_openrefine")) { server <- project$server; project <- project$id }
  project <- format(project, scientific = FALSE, trim = TRUE)
  if (length(project) != 1 || !grepl("^[0-9]+$", project)) stop("`project` must be the number of a project.", call. = FALSE)
  server <- sub("/+$", "", server)
  token <- .dr_refine_token(server)
  h <- curl::new_handle()
  curl::handle_setform(h, project = project, format = "csv", engine = "{\"facets\":[],\"mode\":\"row-based\"}")
  r <- .dr_refine_ask(paste0(server, "/command/core/export-rows/data.csv?csrf_token=", .dr_enc(token)), h)
  if (r$status_code != 200 || !length(r$content)) stop("OpenRefine has no project ", project, ".", call. = FALSE)
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  writeBin(r$content, f)
  data <- dr_read(f, ...)
  ops <- tryCatch(jsonlite::fromJSON(rawToChar(.dr_refine_ask(paste0(server, "/command/core/get-operations?project=",
    project), curl::new_handle())$content), simplifyVector = FALSE)$entries,
                  error = function(e) NULL)
  if (length(ops)) {
    col <- vapply(ops, function(o) .dr_chr(o$operation$columnName), "")
    attr(data, "dr_log") <- rbind(data.frame(step = "openrefine", column = col, n = NA_integer_,
                                             detail = vapply(ops, function(o) .dr_chr(o$description), ""),
                                             stringsAsFactors = FALSE), attr(data, "dr_log"))
    attr(data, "dr_operations") <- as.character(jsonlite::toJSON(Filter(Negate(is.null),
      lapply(ops, `[[`, "operation")), auto_unbox = TRUE, null = "null", pretty = TRUE))
  }
  data
}

#' @export
print.dr_openrefine <- function(x, ...) {
  cat(x$name, "\n", x$url, "\nBring it back with dr_from_openrefine().\n", sep = "")
  invisible(x)
}

.dr_refine_ask <- function(url, h) tryCatch(curl::curl_fetch_memory(url, h), error = function(e) {
  stop("OpenRefine does not answer at ", .dr_root(url), ". Start it and try again.", call. = FALSE)
})

.dr_refine_token <- function(server) {
  if (!requireNamespace("curl", quietly = TRUE)) {
    stop("This needs the package 'curl': install.packages(\"curl\").", call. = FALSE)
  }
  r <- .dr_refine_ask(paste0(server, "/command/core/get-csrf-token"), curl::new_handle(connecttimeout = 5))
  t <- tryCatch(.dr_chr(jsonlite::fromJSON(rawToChar(r$content))$token), error = function(e) NA_character_)
  if (is.na(t)) stop("What answers at ", server, " is not OpenRefine 3.3 or later.", call. = FALSE)
  t
}
