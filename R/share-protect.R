#' Protect the people in the data
#'
#' Removes, shortens or groups values, and compares the risk and the usefulness
#' before and after. Only what you ask for is changed. The order is always the
#' same: remove, mask, code, dates, bands, shorten, group and, at the end,
#' `small`.
#'
#' Replacing names with codes does not make data anonymous: whoever knows
#' other details can still recognise the person, and the codes join all their
#' rows. The codes are given in random order and the list of equivalences is
#' not kept.
#'
#' @param data A data frame.
#' @param remove Names of the columns to remove.
#' @param mask Names of text columns where e-mail addresses, telephones, bank
#'   accounts and Spanish identity documents are hidden. Names of people are not detected.
#' @param code Names of the columns whose values become codes such as `P001`.
#' @param dates Named vector, `"month"` or `"year"`, such as
#'   `c(loan_date = "month")`. The rows are then mixed within each period,
#'   because their order could tell the exact date.
#' @param bands Named vector with the width of the bands of numbers, such as
#'   `c(birth_year = 10)`.
#' @param shorten Named vector with how many characters are kept, such as
#'   `c(postcode = 3)`.
#' @param group Names of the columns whose categories with fewer than `k`
#'   people are joined.
#' @param small What to do with people who are still in a group of fewer than
#'   `k`: `"keep"`, `"blank"` (empty the columns of the combination) or
#'   `"drop"` (remove their rows). It is repeated until nobody is left in a
#'   small group, so it may reach people who were not in one at first.
#' @inheritParams ds_privacy
#' @return A list of class `ds_protected` with `data`, `log` (what was done,
#'   without original values), `before` and `after` (see [ds_privacy()]),
#'   `usefulness` (what each column lost) and `repeated` (rows that have become
#'   equal to others because they say less).
#' @export
#' @examples
#' d <- ds_read(ds_example("loans"))
#' p <- ds_protect(d, id = "carne", remove = c("nombre", "correo", "observaciones"),
#'                 code = "carne", dates = c(fecha_prestamo = "month"),
#'                 bands = c(anio_nacimiento = 10), shorten = c(codigo_postal = 3),
#'                 group = "titulacion", small = "drop")
#' p
#' head(p$data, 3)
ds_protect <- function(data, id = NULL, quasi = NULL, sensitive = NULL, k = 5, remove = NULL, mask = NULL, code = NULL,
                       dates = NULL, bands = NULL, shorten = NULL, group = NULL, small = c("keep", "blank", "drop"),
                       lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  small <- .dr_pick(small)
  for (a in list(dates, bands, shorten)) {
    if (length(a) && is.null(names(a))) .ds_stop("`dates`, `bands` and `shorten` need the names of the columns.")
  }
  .ds_need(data, c(id, quasi, sensitive, remove, mask, code, names(dates), names(bands), names(shorten), group))
  if (!all(dates %in% c("month", "year"))) .ds_stop("`dates` must be \"month\" or \"year\".")
  if (length(bands) && (!is.numeric(bands) || any(is.na(bands) | bands <= 0))) .ds_stop("`bands` must be positive numbers.")
  if (length(shorten) && (!is.numeric(shorten) || any(is.na(shorten) | shorten < 1))) .ds_stop("`shorten` must be 1 or more.")
  before <- ds_privacy(data, id, quasi, sensitive, k, lang)
  person <- .ds_person(data, id)
  d <- data
  log <- list()
  note <- function(step, column, n, detail) {
    log[[length(log) + 1L]] <<- data.frame(step = step, column = column, n = as.integer(n), detail = detail,
                                           stringsAsFactors = FALSE)
  }
  put <- function(step, column, new, detail) {
    old <- d[[column]]
    n <- sum(is.na(old) != is.na(new) | (!is.na(old) & !is.na(new) & as.character(old) != as.character(new)))
    d[[column]] <<- new
    note(step, column, n, detail)
  }
  left <- function(x) setdiff(x, remove)
  for (z in unique(remove)) {
    note("remove", z, sum(!is.na(d[[z]])), .ds_w(lang, "s_remove"))
    d[[z]] <- NULL
  }
  for (z in left(mask)) {
    v <- as.character(d[[z]])
    for (p in .ds_pat) v <- gsub(p, .ds_w(lang, "hidden"), v, perl = TRUE)
    put("mask", z, v, .ds_w(lang, "s_mask"))
  }
  for (z in left(code)) put("code", z, .ds_codes(d[[z]]), .ds_w(lang, "s_code"))
  for (z in left(names(dates))) {
    iso <- .ds_dates(d[[z]])
    bad <- sum(is.na(iso) & !is.na(d[[z]]))
    put("dates", z, substr(iso, 1, if (dates[[z]] == "month") 7 else 4),
        paste(c(.ds_w(lang, paste0("s_", dates[[z]])), if (bad) .ds_w(lang, "s_bad", bad)), collapse = " "))
  }
  for (z in left(names(bands))) {
    if (!is.numeric(d[[z]])) .ds_stop("`", z, "` is not numeric: it cannot be grouped in bands.")
    put("bands", z, .ds_band(d[[z]], bands[[z]]), .ds_w(lang, "s_band", format(bands[[z]])))
  }
  for (z in left(names(shorten))) {
    v <- as.character(d[[z]])
    n <- as.integer(shorten[[z]])
    long <- !is.na(v) & nchar(v) > n
    v[long] <- paste0(substr(v[long], 1, n), strrep("*", nchar(v[long]) - n))
    put("shorten", z, v, .ds_w(lang, "s_short", n))
  }
  top <- as.integer(ceiling(k))
  for (z in left(group)) {
    v <- as.character(d[[z]])
    n <- tapply(person, v, function(p) length(unique(p)))
    v[v %in% names(n)[n < k]] <- .ds_w(lang, "other")
    put("group", z, v, .ds_w(lang, "s_group", top, .ds_w(lang, "other")))
  }
  q <- intersect(before$quasi, names(d))
  s <- intersect(before$sensitive, names(d))
  if (small != "keep" && length(q)) {
    out <- rep(FALSE, nrow(d))
    repeat {
      # Those who go leave their other groups smaller, so it is counted again.
      now <- if (small == "drop") !out else rep(TRUE, nrow(d))
      if (!any(now)) break
      n <- .ds_count(d[now, , drop = FALSE], person[now], q, s, k)
      more <- setdiff(n$who, person[out])
      if (!length(more)) {
        # Too few people without values would stand out too: the smallest group joins them.
        if (small == "drop" || !n$exposed || all(out)) break
        more <- .ds_smallest(d[!out, q, drop = FALSE], person[!out])
      }
      new <- person %in% more
      out <- out | new
      if (small == "blank") d[new, q] <- NA
    }
    if (small == "drop") {
      d <- d[!out, , drop = FALSE]
      person <- person[!out]
      rownames(d) <- NULL
    }
    note(small, paste(q, collapse = " + "), sum(out), .ds_w(lang, paste0("s_", small), top))
  }
  # The order of the rows would still tell the exact dates.
  if (nrow(d) && length(left(names(dates)))) {
    o <- do.call(order, c(unname(lapply(left(names(dates)), function(z) d[[z]])), list(sample.int(nrow(d)))))
    d <- d[o, , drop = FALSE]
    person <- person[o]
    rownames(d) <- NULL
  }
  if (!nrow(d) || !ncol(d)) {
    .ds_stop(if (lang == "es") "No quedar\u00eda ning\u00fan dato. Agrupa m\u00e1s los valores antes de eliminar filas." else
               "Nothing would be left. Group the values more before removing rows.")
  }
  # The codes given here no longer identify by themselves.
  about <- .ds_columns(d, lang)
  coded <- about$column %in% code
  about$role[coded] <- "other"
  after <- .ds_result(about, .ds_count(d, person, q, s, k), intersect(id, names(d)), q, s, k, lang)
  log <- if (length(log)) do.call(rbind, log) else
    data.frame(step = character(), column = character(), n = integer(), detail = character(), stringsAsFactors = FALSE)
  structure(list(data = d, log = log, before = before, after = after, usefulness = .ds_usefulness(data, d),
                 repeated = max(0L, sum(duplicated(d)) - sum(duplicated(data))), lang = lang),
            class = "ds_protected")
}

# People of the smallest combination of values.
.ds_smallest <- function(shown, person) {
  key <- do.call(paste, c(lapply(unname(shown), as.character), sep = "\u001f"))
  size <- tapply(person, key, function(p) length(unique(p)))
  unique(person[key == names(size)[which.min(size)]])
}

.ds_codes <- function(v) {
  u <- unique(v[!is.na(v)])
  code <- sprintf(paste0("P%0", max(3, nchar(length(u))), "d"), sample.int(max(1, length(u)), length(u)))
  # A code equal to the identifier of another person would point at them.
  for (new in c("C", "X", "code_")) if (any(code %in% u)) code <- sub("^[PCX]", new, code)
  code[match(v, u)]
}

.ds_band <- function(v, w) {
  # Each different value is written only once.
  u <- unique(v)
  if (length(u) < length(v)) return(.ds_band(u, w)[match(v, u)])
  a <- floor(v / w) * w
  whole <- all(v == round(v), na.rm = TRUE) && w == round(w)
  f <- function(z) format(z, trim = TRUE, scientific = FALSE, drop0trailing = TRUE, digits = 12)
  one <- function(z) vapply(z, f, "")
  # "-5--1" would be hard to read.
  out <- if (whole && w == 1) one(a) else if (whole && !any(a < 0, na.rm = TRUE)) paste0(one(a), "-", one(a + w - 1)) else
    paste0("[", one(a), ", ", one(a + w), ")")
  ifelse(is.na(v), NA_character_, out)
}

# `change`: percentage of the values that would have to move from one category to another to go back to the original
# distribution. Only for columns that keep the same categories.
.ds_usefulness <- function(old, new) {
  one <- function(z) {
    a <- old[[z]]
    b <- new[[z]]
    row <- data.frame(column = z, distinct_before = length(unique(a[!is.na(a)])),
                      distinct_after = if (is.null(b)) 0L else length(unique(b[!is.na(b)])),
                      missing_before = mean(is.na(a)), missing_after = if (is.null(b)) 1 else mean(is.na(b)),
                      change = NA_real_, stringsAsFactors = FALSE)
    u <- unique(as.character(a[!is.na(a)]))
    if (!is.null(b) && length(u) <= 60 && any(!is.na(b)) && all(as.character(b[!is.na(b)]) %in% u)) {
      p <- function(v) as.numeric(table(factor(as.character(v), u))) / sum(!is.na(v))
      row$change <- 50 * sum(abs(p(a) - p(b)))
    }
    row
  }
  out <- do.call(rbind, lapply(names(old), one))
  attr(out, "rows") <- c(before = nrow(old), after = nrow(new))
  out
}

#' @export
print.ds_protected <- function(x, ...) {
  es <- x$lang == "es"
  for (i in seq_len(nrow(x$log))) cat("- ", x$log$column[i], ": ", x$log$detail[i], "\n", sep = "")
  r <- attr(x$usefulness, "rows")
  k <- as.integer(ceiling(x$after$k))
  cat(if (es) "\nFilas: " else "\nRows: ", r[[1]], " -> ", r[[2]], "\n",
      if (es) sprintf("Personas en grupos de menos de %d: ", k) else sprintf("People in groups of fewer than %d: ", k),
      x$before$exposed, " -> ", x$after$exposed, "\n", sep = "")
  invisible(x)
}
